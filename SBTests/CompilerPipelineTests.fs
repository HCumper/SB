module SBTests.CompilerPipelineTests

open System
open System.IO

open NUnit.Framework

open CompilerPipeline

[<Test>]
let ``local register allocation defaults on and has independent CLI switches`` () =
    Assert.That((getSettings [|"input.bas";"out_exe"|]).TurboLocalRegisterAllocation, Is.True)
    let off=getSettings [|"input.bas";"out_exe";"--no-regalloc";"--native-regions"|]
    Assert.That(off.TurboLocalRegisterAllocation, Is.False)
    Assert.That(off.TurboNativeRegions, Is.True)
    let on=getSettings [|"--no-regalloc";"input.bas";"out_exe";"--regalloc";"--no-native-regions"|]
    Assert.That(on.TurboLocalRegisterAllocation, Is.True)
    Assert.That(on.TurboNativeRegions, Is.False)

[<Test>]
let ``extension keywords come from the command line or a file`` () =
    Assert.That((getSettings [| "input.bas"; "out_exe" |]).Extensions, Is.Empty)
    let file = Path.GetTempFileName()
    try
        File.WriteAllText(file, "more upper$\r\nchan_w%\n")
        let settings = getSettings [| "input.bas"; "--extensions=ramtop,qdos$ more"; "out_exe"; "--extensions=" + file |]
        Assert.That(Path.GetFileName settings.OutputFileName, Is.EqualTo "out_exe")
        Assert.That(settings.Extensions, Is.EquivalentTo [ "MORE"; "RAMTOP"; "QDOS$"; "UPPER$"; "CHAN_W%" ])
    finally
        File.Delete file

[<Test>]
let ``--extensions=* is kept among the extension names`` () =
    Assert.That((getSettings [| "input.bas"; "out_exe"; "--extensions=*"; "--extensions=ramtop" |]).Extensions, Is.EquivalentTo [ "*"; "RAMTOP" ])

[<Test>]
[<NonParallelizable>]
let ``the interpreter keeps undefined names as errors with --extensions=*`` () =
    let path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.bas")
    File.WriteAllText(path, "10 MYPROC 3\n")
    use errors = new StringWriter()
    let previous = Console.Error
    try
        Console.SetError(errors)
        Assert.That(Program.main [| path; "unused"; "false"; "interpret"; "console"; "--extensions=*" |], Is.EqualTo 1)
        Assert.That(errors.ToString(), Does.Contain "Unresolved call 'MYPROC'")
        Assert.That(errors.ToString(), Does.Not.Contain "--extensions=* to take")
    finally
        Console.SetError(previous)
        File.Delete path

/// What a command line makes the compiler report, with its exit code. The program is ok.bas in a folder of its own.
let private commandLineReport (program: string) (arguments: string -> string array) =
    let folder = Directory.CreateTempSubdirectory("sb-cli-").FullName
    let input = Path.Combine(folder, "ok.bas")
    File.WriteAllText(input, program)
    use errors = new StringWriter()
    let previous = Console.Error
    try
        Console.SetError(errors)
        let exitCode = Program.main (arguments input)
        exitCode, errors.ToString().Trim()
    finally
        Console.SetError(previous)
        Directory.Delete(folder, true)

let private badCommandLines =
    [ [| "x.c"; "maybe"; "c" |], "The third argument is true or false"
      [| "x.c"; "false"; "cobol" |], "Unknown backend 'cobol'."
      [| "x"; "false"; "interpret"; "consol" |], "Unknown runtime host 'consol'."
      [| "x.cs"; "--nonsense" |], "Unknown option '--nonsense'."
      [| "x"; "false"; "c"; "console"; "extra" |], "Too many arguments: 'extra' is the sixth."
      [| "x.c"; "--extensions=no-such-file.txt" |], "there is no file 'no-such-file.txt'."
      [| "x.c"; "--extensions=MORE,UP.PER$" |], "--extensions needs names of keywords"
      [| "x.ir"; "--dump-hir=" |], "--dump-hir needs a nonempty output prefix."
      [| Path.Combine(Path.GetTempPath(), "sb-no-such-folder", "x.c"); "false"; "c" |], "for the output does not exist." ]
    |> List.map (fun (arguments, message) -> TestCaseData(arguments, message).SetArgDisplayNames(String.concat " " arguments[.. 0] + " " + message))

[<TestCaseSource("badCommandLines")>]
let ``a command line that makes no sense is explained`` (arguments: string array, message: string) =
    let exitCode, report = commandLineReport "10 PRINT 1\n" (fun input -> Array.append [| input |] arguments)
    Assert.That(exitCode, Is.EqualTo 1)
    Assert.That(report, Does.Contain message)
    Assert.That(report, Does.Not.Contain "Exception")

[<Test>]
let ``a program that does not parse is reported as an error`` () =
    let exitCode, report = commandLineReport "10 PRINT(\n" (fun input -> [| input; "x"; "false"; "interpret"; "console" |])
    Assert.That(exitCode, Is.EqualTo 1)
    Assert.That(report, Does.Contain "Parsing failed with error: line 10")

[<Test>]
let ``audited native regions default on and have independent CLI switches`` () =
    Assert.That((getSettings [| "input.sb"; "output.ir" |]).TurboNativeRegions, Is.True)
    let off = getSettings [| "input.sb"; "output.ir"; "--no-native-regions"; "--hir-opt" |]
    Assert.That(off.Backend, Is.EqualTo("turboir"))
    Assert.That(off.TurboNativeRegions, Is.False)
    Assert.That(off.TurboHirOptimization.Enabled, Is.True)
    let on = getSettings [| "--no-native-regions"; "input.sb"; "output.ir"; "--native-regions"; "--no-hir-opt" |]
    Assert.That(on.TurboNativeRegions, Is.True)
    Assert.That(on.TurboHirOptimization.Enabled, Is.False)

[<Test>]
let ``Turbo HIR optimization defaults on and CLI flags override it`` () =
    Assert.That((getSettings [| "input.sb"; "output.ir" |]).TurboHirOptimization.Enabled, Is.True)
    let disabled = getSettings [| "input.sb"; "output.ir"; "--no-hir-opt" |]
    Assert.That(disabled.Backend, Is.EqualTo("turboir"))
    Assert.That(disabled.TurboHirOptimization.Enabled, Is.False)
    let enabled = getSettings [| "--no-hir-opt"; "input.sb"; "output.ir"; "--hir-opt"; "--dump-hir=out/trace" |]
    Assert.That(enabled.TurboHirOptimization.Enabled, Is.True)
    Assert.That(enabled.TurboHirOptimization.DumpPrefix, Is.EqualTo(Some "out/trace"))

[<Test>]
let ``getSettings accepts explicit backend argument`` () =
    let settings = getSettings [| "input.sb"; "output.cs"; "false"; "csharp" |]

    Assert.That(settings.InputFileName, Is.EqualTo("input.sb"))
    Assert.That(settings.OutputFileName, Is.EqualTo("output.cs"))
    Assert.That(settings.Verbose, Is.False)
    Assert.That(settings.Backend, Is.EqualTo("csharp"))
    Assert.That(settings.RuntimeHost, Is.Not.Empty)
    Assert.That(settings.SyntaxChecking, Is.EqualTo(Relaxed))

[<Test>]
let ``getSettings keeps three-argument cli compatibility`` () =
    let settings = getSettings [| "input.sb"; "output.txt"; "true" |]

    Assert.That(settings.InputFileName, Is.EqualTo("input.sb"))
    Assert.That(settings.OutputFileName, Is.EqualTo("output.txt"))
    Assert.That(settings.Verbose, Is.True)
    Assert.That(settings.Backend, Is.Not.Empty)
    Assert.That(settings.RuntimeHost, Is.Not.Empty)
    Assert.That(settings.SyntaxChecking, Is.EqualTo(Relaxed))

[<Test>]
let ``getSettings accepts one argument input shorthand`` () =
    let settings = getSettings [| "golfer.sb" |]

    Assert.That(settings.InputFileName, Is.EqualTo("golfer.sb"))
    Assert.That(settings.Backend, Is.EqualTo("interpret"))
    Assert.That(settings.RuntimeHost, Is.Not.Empty)

[<Test>]
let ``getSettings resolves extensionless input and defaults to interpret`` () =
    let tempDirectory = Path.Combine(Path.GetTempPath(), "sb-cli-" + Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory(tempDirectory) |> ignore
    let originalDirectory = Directory.GetCurrentDirectory()

    try
        let sourcePath = Path.Combine(tempDirectory, "myprog.bas")
        File.WriteAllText(sourcePath, "10 PRINT 1" + Environment.NewLine)
        Directory.SetCurrentDirectory(tempDirectory)

        let settings = getSettings [| "myprog" |]

        Assert.That(settings.InputFileName, Is.EqualTo("myprog.bas"))
        Assert.That(settings.Backend, Is.EqualTo("interpret"))
    finally
        Directory.SetCurrentDirectory(originalDirectory)
        if Directory.Exists(tempDirectory) then
            Directory.Delete(tempDirectory, true)

[<Test>]
let ``getSettings infers c backend from second argument and writes beside input`` () =
    let tempDirectory = Path.Combine(Path.GetTempPath(), "sb-cli-" + Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory(tempDirectory) |> ignore
    let originalDirectory = Directory.GetCurrentDirectory()

    try
        let sourcePath = Path.Combine(tempDirectory, "demo.sb")
        File.WriteAllText(sourcePath, "10 PRINT 1" + Environment.NewLine)
        Directory.SetCurrentDirectory(tempDirectory)

        let settings = getSettings [| "demo"; "demo.c" |]

        Assert.That(settings.InputFileName, Is.EqualTo("demo.sb"))
        Assert.That(settings.OutputFileName, Is.EqualTo(Path.Combine(tempDirectory, "demo.c")))
        Assert.That(settings.Backend, Is.EqualTo("c"))
    finally
        Directory.SetCurrentDirectory(originalDirectory)
        if Directory.Exists(tempDirectory) then
            Directory.Delete(tempDirectory, true)

[<Test>]
let ``getSettings infers csharp backend from second argument and writes beside input`` () =
    let tempDirectory = Path.Combine(Path.GetTempPath(), "sb-cli-" + Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory(tempDirectory) |> ignore
    let originalDirectory = Directory.GetCurrentDirectory()

    try
        let sourcePath = Path.Combine(tempDirectory, "demo.ssb")
        File.WriteAllText(sourcePath, "PRINT 1" + Environment.NewLine)
        Directory.SetCurrentDirectory(tempDirectory)

        let settings = getSettings [| "demo"; "demo.cs" |]

        Assert.That(settings.InputFileName, Is.EqualTo("demo.ssb"))
        Assert.That(settings.OutputFileName, Is.EqualTo(Path.Combine(tempDirectory, "demo.cs")))
        Assert.That(settings.Backend, Is.EqualTo("csharp"))
    finally
        Directory.SetCurrentDirectory(originalDirectory)
        if Directory.Exists(tempDirectory) then
            Directory.Delete(tempDirectory, true)

[<TestCase("--help", "SB hello.bas hello_exe false turbo")>]
[<TestCase("--version", "SB ")>]
[<NonParallelizable>]
let ``CLI information commands write to stdout and succeed`` (option: string, expected: string) =
    use output = new StringWriter()
    let previous = Console.Out
    try
        Console.SetOut(output)
        Assert.That(Program.main [| option |], Is.Zero)
        Assert.That(output.ToString(), Does.Contain(expected))
        if option = "--version" then
            Assert.That(output.ToString().Trim(), Does.Match(@"^SB \d+\.\d+\.\d+"))
    finally
        Console.SetOut(previous)

[<TestCase("csharp", "false")>]
[<TestCase("c", "false")>]
[<TestCase("turboir", "false")>]
[<TestCase("turbo", "false")>]
[<TestCase("dotnetexe", "false")>]
[<TestCase("interpret", "true")>]
[<NonParallelizable>]
let ``the program is not replaced by the output`` (backend: string, verbose: string) =
    let source = "10 PRINT 1\n"
    let folder = Directory.CreateTempSubdirectory "sb-output-"
    let path = Path.Combine(folder.FullName, "program.bas")
    File.WriteAllText(path, source)
    use errors = new StringWriter()
    let previous = Console.Error
    try
        Console.SetError(errors)
        // The same file by another way of writing its name.
        let output = Path.Combine(folder.FullName, ".", (if OperatingSystem.IsWindows() then "PROGRAM.BAS" else "program.bas"))
        Assert.That(Program.main [| path; output; verbose; backend |], Is.EqualTo 1)
        Assert.That(errors.ToString(), Does.Contain "is the program itself")
        Assert.That(File.ReadAllText path, Is.EqualTo source)
        Assert.That(folder.GetFiles().Length, Is.EqualTo 1)
    finally
        Console.SetError(previous)
        folder.Delete true
