module SBRuntimeTests.QlPictureTests

// Draws the pictures in Fixtures/ql-rom-pictures.txt with the interpreter and compares the screen
// memory with what the QL ROM's own SuperBASIC left there. The file explains its format and how the
// pictures were recorded.

open System
open System.IO
open System.IO.Compression

open NUnit.Framework
open Serilog

open CompilerPipeline
open Interpreter
open SBRuntime

let private lines =
    File.ReadAllLines(Path.Combine(__SOURCE_DIRECTORY__, "Fixtures", "ql-rom-pictures.txt"))
    |> Array.filter (fun line -> line <> "" && not (line.StartsWith '#'))

let private start =
    let prefix = "start: "
    (lines |> Array.find _.StartsWith(prefix)).Substring prefix.Length

let private decompress (picture: string) =
    use compressed = new MemoryStream(Convert.FromBase64String picture)
    use source = new ZLibStream(compressed, CompressionMode.Decompress)
    use screen = new MemoryStream()
    source.CopyTo screen
    screen.ToArray()

let pictures =
    [ for line in lines do
          match line.LastIndexOf " => ", line.IndexOf ": " with
          | -1, _ -> ()
          | arrow, colon ->
              let code = line.Substring(colon + 2, arrow - colon - 2)
              TestCaseData(code, line.Substring(arrow + 4)).SetName($"interpreter draws as the QL does - {line.Substring(0, colon)}") ]

let private screenAfter (code: string) =
    let path = Path.Combine(Path.GetTempPath(), $"picture-{Guid.NewGuid():N}.bas")
    start :: List.ofArray (code.Split " // ")
    |> List.mapi (fun index line -> $"{100 + 10 * index} {line}\n")
    |> String.concat ""
    |> fun source -> File.WriteAllText(path, source)
    try
        use logger = LoggerConfiguration().CreateLogger()
        match loadRuntimeProgram Relaxed false logger path with
        | Result.Error error -> failwith $"The program does not load: {error}"
        | Result.Ok program ->
            let host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = ignore
                    ReadKey = fun () -> None
                    KeyAvailable = fun () -> false
                    KeyRowState = fun _ -> 0
                    WriteLine = ignore
                }
            match interpretProgramWithOptions { defaultRuntimeOptions with Host = host } program.Hir with
            | Result.Error error -> failwith $"The program stops: %A{error}"
            | Result.Ok _ ->
                Array.init 32768 (fun offset ->
                    match host.Memory.Peek8(0x20000 + offset) with
                    | Result.Ok value -> byte value
                    | Result.Error error -> failwith $"%A{error}")
    finally
        File.Delete path

[<TestCaseSource(nameof pictures)>]
let ``interpreter draws as the QL does`` (code: string) (picture: string) =
    let expected, drawn = decompress picture, screenAfter code
    let different = [ for offset in 0 .. 32767 do if expected[offset] <> drawn[offset] then offset ]
    if not different.IsEmpty then
        let first, last = List.head different, List.last different
        Assert.Fail($"{different.Length} of 32768 bytes of the screen differ from the QL's, in rows {first / 128} to {last / 128}. The first, at 131072+{first}, is {drawn[first]} and not {expected[first]}.")
