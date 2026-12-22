module SBTests.SuperBasicConformanceTests

// Runs the snippets in Fixtures/ql-rom-answers.txt through every back end and compares what they
// print with what the QL ROM's own SuperBASIC printed. The file explains its format and how the
// answers were recorded.

open System
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions

open NUnit.Framework

open TurboExecutionHarness

type private Snippet = { Code: string; Answer: string; Turbo: bool }

let private snippets =
    File.ReadAllLines(Path.Combine(__SOURCE_DIRECTORY__, "Fixtures", "ql-rom-answers.txt"))
    |> Array.filter (fun line -> line.Trim() <> "" && not (line.StartsWith '#'))
    |> Array.map (fun line ->
        let notTurbo = "not turbo: "
        let code, answer =
            match line.Split " => " with
            | [| code; answer |] -> code, answer
            | _ -> failwith $"Not a snippet and its answer: {line}"
        { Code = if code.StartsWith notTurbo then code.Substring notTurbo.Length else code
          Answer = answer
          Turbo = not (code.StartsWith notTurbo) })

/// One program with every snippet. It marks where each begins, prints a trapped error's number and
/// goes on. Turbo's CONTINUE ends the program with the error, so for Turbo the handler RETRYs with
/// failed% set, which skips the line.
let private program turbo (snippets: Snippet array) =
    [ yield! [ "WHEN ERRor"; "PRINT \"error\";ERNUM;\" \";" ]
      yield! if turbo then [ "failed%=1"; "RETRY" ] else [ "CONTINUE" ]
      yield "END WHEN"
      for index, snippet in Array.indexed snippets do
          yield $"PRINT:PRINT \"@{index}@\";"
          for line in snippet.Code.Split " // " do
              if turbo then
                  yield! [ "failed%=0"; "RETRY_HERE"; $"IF failed%%=0 THEN {line}" ]
              else
                  yield line
      yield "PRINT:PRINT \"@end@\""
      yield "STOP" ]
    |> List.mapi (fun index line -> $"{100 + 10 * index} {line}\n")
    |> String.concat ""

let private words (text: string) =
    text.Split([| ' '; '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries) |> String.concat " "

let private assertAnswers (snippets: Snippet array) (output: string) =
    let printed =
        Regex.Matches(output, @"@(\d+)@(.*?)(?=@\d+@|@end@|\z)", RegexOptions.Singleline)
        |> Seq.map (fun found -> int found.Groups[1].Value, words found.Groups[2].Value)
        |> Map.ofSeq
    let differences =
        [ for index, snippet in Array.indexed snippets do
              match Map.tryFind index printed with
              | Some answer when answer = snippet.Answer -> ()
              | Some answer -> $"{snippet.Code}\n    the QL prints {snippet.Answer}\n    this prints   {answer}"
              | None -> $"{snippet.Code}\n    was not reached" ]
    if not differences.IsEmpty then
        let all = String.concat "\n" differences
        Assert.Fail($"{differences.Length} of {snippets.Length} snippets differ from the QL ROM:\n{all}")

let private interpret (source: string) =
    let path = Path.Combine(Path.GetTempPath(), $"conformance-{Guid.NewGuid():N}.bas")
    File.WriteAllText(path, source)
    try
        let start = ProcessStartInfo("dotnet", UseShellExecute = false, RedirectStandardOutput = true, RedirectStandardError = true)
        for argument in [ typeof<TurboCodegen.TurboCodegenOutput>.Assembly.Location; path; "unused"; "false"; "interpret"; "console" ] do
            start.ArgumentList.Add argument
        use interpreter = Process.Start start
        let errors = interpreter.StandardError.ReadToEndAsync()
        let output = interpreter.StandardOutput.ReadToEnd()
        interpreter.WaitForExit()
        output + errors.Result
    finally
        File.Delete path

[<Test>]
let ``the interpreter answers as the QL ROM does`` () =
    program false snippets |> interpret |> assertAnswers snippets

[<Test>]
let ``generated C# answers as the QL ROM does`` () =
    let _, output, errors = GeneratedCSharpExecutionTests.generateCompileAndRun (program false snippets) None
    assertAnswers snippets (output + errors)

[<Test>]
let ``generated C answers as the QL ROM does`` () =
    // gcc is slow with one large main, so the snippets go in groups. The compiler keeps state for the
    // program it is compiling, so the groups go one after another.
    snippets
    |> Array.chunkBySize 24
    |> Array.iter (fun snippets ->
        let _, output, errors = GeneratedCExecutionTests.generateCompileAndRun (program false snippets) None
        assertAnswers snippets (output + errors))

[<Test>]
let ``compiled QDOS code answers as the QL ROM does`` () =
    match installedJsRom () with
    | None -> Assert.Ignore($"No QL JS ROM at {jsRomPath}; set SB_QL_ROM to run real-ROM tests.")
    | Some rom ->
        let snippets = snippets |> Array.filter _.Turbo
        GeneratedTurboExecutionTests.withCompiledProgram ".bas" (program true snippets) (fun executable ->
            assertAnswers snippets (runWithRom (Some rom) 100_000_000L executable).Output)
