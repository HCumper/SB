module SBTests.SuperBasicConformanceTests

// Runs the snippets in Fixtures/ql-rom-answers.txt and the programs in ql-rom-programs.txt through every
// back end and compares what they print with what the QL ROM's own SuperBASIC printed. The files explain
// their format and how the answers were recorded.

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
              // A definition, and the REFERENCE before it, cannot stand in an IF.
              if turbo && not (line.StartsWith "DEFine " || line.StartsWith "REFERENCE ") then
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
    // The program may write files, so it gets a folder of its own.
    let folder = Directory.CreateTempSubdirectory "conformance-"
    let path = Path.Combine(folder.FullName, "program.bas")
    File.WriteAllText(path, source)
    try
        let start = ProcessStartInfo("dotnet", UseShellExecute = false, RedirectStandardOutput = true, RedirectStandardError = true, WorkingDirectory = folder.FullName)
        for argument in [ typeof<TurboCodegen.TurboCodegenOutput>.Assembly.Location; path; "unused"; "false"; "interpret"; "console" ] do
            start.ArgumentList.Add argument
        use interpreter = Process.Start start
        let errors = interpreter.StandardError.ReadToEndAsync()
        let output = interpreter.StandardOutput.ReadToEnd()
        interpreter.WaitForExit()
        output + errors.Result
    finally
        folder.Delete true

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

type RomProgram =
    { Name: string; Source: string; Prints: string; OnTurbo: bool }
    override this.ToString() = this.Name

// The JS ROM's WHEN ERRor does not see an error in one of the ROM's own functions, so Record-RomAnswers.py cannot
// record these. SB's QDOS code calls the same functions in the ROM, which gives the answers for the other back ends.
let private limits =
    [| for code in [ "INT(2147483648)"; "INT(-2147483652)"; "INT(1E10)"; "SIN(70000)"; "COS(-70000)"; "TAN(40000)"
                     "COT(-32768)"; "EXP(512)"; "EXP(-512.5)"; "CODE(CHR$(-2^15-1))"
                     "LEN(FILL$(\"ab\",2^15))"; "2^2047"; "2^3000"; "LN(0)" ] do
           { Code = $"PRINT {code}"; Answer = "error-18"; Turbo = true }
       for code, answer in [ "INT(2147483647)-2147483647", "0"; "INT(-2147483648)+2147483647", "-1"; "ABS(SIN(65535))>.9", "1"
                             "SIN(-65536)<-.6", "1"; "TAN(-32768)<-2", "1"; "COT(32768)<.5", "1"; "EXP(511)>1E221", "1"; "EXP(-512)<1E-222", "1"; "(-2)^-32768", "0"; "2^-5000", "0"
                             "CODE(CHR$(32767))", "255"; "LEN(FILL$(\"ab\",0))", "0" ] do
           { Code = $"PRINT {code}"; Answer = answer; Turbo = true } |]

[<Test>]
let ``every back end has the limits of the ROM's functions`` () =
    assertAnswers limits (interpret (program false limits))
    let _, output, errors = GeneratedCSharpExecutionTests.generateCompileAndRun (program false limits) None
    assertAnswers limits (output + errors)
    let _, output, errors = GeneratedCExecutionTests.generateCompileAndRun (program false limits) None
    assertAnswers limits (output + errors)
    match installedJsRom () with
    | None -> Assert.Ignore($"No QL JS ROM at {jsRomPath}; set SB_QL_ROM to run real-ROM tests.")
    | Some rom ->
        GeneratedTurboExecutionTests.withCompiledProgram ".bas" (program true limits) (fun executable ->
            assertAnswers limits (runWithRom (Some rom) 100_000_000L executable).Output)

let private lines (text: string) =
    text.Replace("\r\n", "\n").Split '\n' |> Array.map _.TrimEnd() |> Array.filter ((<>) "") |> String.concat "\n"

let private allPrograms =
    let text = File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "Fixtures", "ql-rom-programs.txt")).Replace("\r\n", "\n")
    text.Split "\n=== "
    |> Array.skip 1
    |> Array.map (fun part ->
        let nameEnd = part.IndexOf '\n'
        let name = part.Substring(0, nameEnd)
        let code = part.Substring(nameEnd + 1).Split "\n--- prints\n"
        { Name = name.Replace(", not turbo", "")
          Source = code[0] + "\n"
          Prints = lines code[1]
          OnTurbo = not (name.EndsWith ", not turbo") })

let private assertPrints program (output: string) =
    Assert.That(lines output, Is.EqualTo program.Prints)

let romPrograms = allPrograms
let turboRomPrograms = allPrograms |> Array.filter _.OnTurbo

[<TestCaseSource("romPrograms")>]
let ``the interpreter runs a whole program as the QL ROM does`` (program: RomProgram) =
    // The compiler's warnings, such as of a block left unfinished, are not the program's output.
    (interpret program.Source).Split '\n'
    |> Array.filter (fun line -> not (line.StartsWith "Warning "))
    |> String.concat "\n"
    |> assertPrints program

// The QL ROM has no hexadecimal numbers, so its programs cannot show this.
[<TestCase("$FF", "$100", "255\nrest\n256\nrest\nafter")>]
[<TestCase("$FF", "3", "rest\nafter")>]
[<TestCase("3E0", ".5", "rest\nafter")>]
[<TestCase("255", "256", "255\nrest\n256\nrest\nafter")>]
let ``a loop that shares its line takes bounds in any form`` (first: string) (last: string) (expected: string) =
    let output = interpret $"10 FOR i={first} TO {last}:FOR j=1 TO 1:PRINT i\n20 PRINT \"rest\"\n30 NEXT i\n40 PRINT \"after\"\n"
    Assert.That(lines output, Is.EqualTo expected)

[<TestCaseSource("romPrograms")>]
let ``generated C# runs a whole program as the QL ROM does`` (program: RomProgram) =
    let _, output, errors = GeneratedCSharpExecutionTests.generateCompileAndRun program.Source None
    assertPrints program (output + errors)

[<TestCaseSource("romPrograms")>]
let ``generated C runs a whole program as the QL ROM does`` (program: RomProgram) =
    let _, output, errors = GeneratedCExecutionTests.generateCompileAndRun program.Source None
    assertPrints program (output + errors)

[<TestCaseSource("turboRomPrograms")>]
let ``compiled QDOS code runs a whole program as the QL ROM does`` (program: RomProgram) =
    match installedJsRom () with
    | None -> Assert.Ignore($"No QL JS ROM at {jsRomPath}; set SB_QL_ROM to run real-ROM tests.")
    | Some rom ->
        GeneratedTurboExecutionTests.withCompiledProgram ".bas" program.Source (fun executable ->
            (runWithRom (Some rom) 100_000_000L executable).Output |> assertPrints program)

/// Runs a program on every back end that runs on a PC.
let private assertPrintsOnPc program =
    assertPrints program (interpret program.Source)
    let _, output, errors = GeneratedCSharpExecutionTests.generateCompileAndRun program.Source None
    assertPrints program (output + errors)
    let _, output, errors = GeneratedCExecutionTests.generateCompileAndRun program.Source None
    assertPrints program (output + errors)

// The answers are those of the JS ROM without Toolkit II, whose own OPEN_NEW and COPY ask whether to replace the file.
[<Test>]
let ``OPEN_NEW and COPY never replace a file`` () =
    assertPrintsOnPc
        { Name = "files"
          Source =
            """90 DELETE win1_n1:DELETE win1_n2:DELETE win1_n3
100 OPEN_NEW #6,win1_n1:PRINT #6,"one":CLOSE #6
110 OPEN_NEW #6,win1_n2:PRINT #6,"two":CLOSE #6
120 WHEN ERRor
130 PRINT n;" error ";ERNUM:CONTINUE
140 END WHEN
150 n=1:OPEN_NEW #6,win1_n1
160 n=2:COPY win1_n1 TO win1_n2
170 n=3:COPY win1_n1 TO win1_n1
180 n=4:COPY win1_n3 TO win1_n2
190 OPEN_IN #6,win1_n1
200 n=5:OPEN_NEW #7,win1_n1
210 CLOSE #6
220 OPEN_IN #6,win1_n1:INPUT #6,a$:CLOSE #6
230 OPEN_IN #6,win1_n2:INPUT #6,b$:CLOSE #6
240 PRINT a$;" ";b$
990 DELETE win1_n1:DELETE win1_n2
"""
          Prints = "1 error -8\n2 error -8\n3 error -8\n4 error -7\n5 error -8\none two"
          OnTurbo = false }

// The JS ROM has no FOR with an integer variable, but one with any other makes a single pass here.
[<Test>]
let ``a FOR loop sees its integer variable under a parameter's name`` () =
    let program =
        { Name = "integer FOR"
          Source =
            """10 i%=5
20 runloop i%:other i%
30 STOP
40 REFERENCE p%
50 DEFine PROCedure runloop(p%)
60 FOR i%=1 TO p%
70 PRINT i%;"/";p%
80 END FOR i%
90 END DEFine
100 DEFine PROCedure other(q%)
110 LOCal i%
120 FOR i%=2 TO 4 STEP q%
130 PRINT i%;"/";q%
140 END FOR i%
150 END DEFine
"""
          Prints = "1/1\n2/1\n3/1\n4/1"
          OnTurbo = true }
    assertPrintsOnPc program
    ``compiled QDOS code runs a whole program as the QL ROM does`` program

[<TestCase("1E-10000")>]
[<TestCase("1E400")>]
[<TestCase("-2E99999")>]
let ``a number that is out of range is an error with its line`` (number: string) =
    for source in [ $"10 PRINT 1\n20 PRINT {number}\n"; $"10 PRINT 1\n20 x={number}:PRINT x\n" ] do
        Assert.That(interpret source, Does.Contain($"The number {number.TrimStart '-'} is out of range. at line 20"))
