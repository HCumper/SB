module SBTests.GeneratedCSharpExecutionTests

open System
open System.Diagnostics
open System.IO

open NUnit.Framework

open Program
open SBRuntime
open Types
open HIR
open HirCSharpBackend

let private pos =
    { BasicLineNo = None
      EditorLineNo = 1
      Column = 0 }

/// The position of another statement. Statements that follow each other and have the same one are parts of one.
let private otherPos = { pos with Column = pos.Column + 1 }

let private literalInt value = Literal(ConstInt value, HirType.Int, pos)
let private literalString value = Literal(ConstString value, HirType.String, pos)

let private storage symbol name hirType storageClass =
    { Symbol = symbol
      Slot = StorageSlotId 0
      Name = name
      Type = hirType
      Dimensions = None
      Class = storageClass
      Position = pos }

let private parameter symbol name hirType storageClass binding =
    { Storage = storage symbol name hirType storageClass
      Binding = binding }

let private withTempDirectory action =
    let path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}")
    Directory.CreateDirectory(path) |> ignore
    try
        action path
    finally
        if Directory.Exists(path) then
            Directory.Delete(path, true)

let private runProcess (workingDirectory: string) (fileName: string) (arguments: string) (standardInput: string option) =
    let psi = ProcessStartInfo()
    psi.WorkingDirectory <- workingDirectory
    psi.FileName <- fileName
    psi.Arguments <- arguments
    psi.UseShellExecute <- false
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    psi.RedirectStandardInput <- true
    use proc = new Process()
    proc.StartInfo <- psi

    if not (proc.Start()) then
        failwith $"Failed to start process '{fileName}'."

    match standardInput with
    | Some text ->
        proc.StandardInput.Write(text)
        proc.StandardInput.Close()
    | None ->
        proc.StandardInput.Close()

    let stdout = proc.StandardOutput.ReadToEnd()
    let stderr = proc.StandardError.ReadToEnd()
    proc.WaitForExit()
    proc.ExitCode, stdout, stderr

let private writeGeneratedCSharpProject directory =
    let sbruntimePath = typeof<SBValue>.Assembly.Location
    let fsharpCorePath = typeof<Microsoft.FSharp.Core.Unit>.Assembly.Location
    let projectText =
        $"""
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net10.0</TargetFramework>
    <ImplicitUsings>disable</ImplicitUsings>
    <Nullable>enable</Nullable>
    <AssemblyName>GeneratedProgram</AssemblyName>
  </PropertyGroup>
  <ItemGroup>
    <Reference Include="SBRuntime">
      <HintPath>{sbruntimePath}</HintPath>
    </Reference>
    <Reference Include="FSharp.Core">
      <HintPath>{fsharpCorePath}</HintPath>
    </Reference>
  </ItemGroup>
</Project>
"""

    File.WriteAllText(Path.Combine(directory, "GeneratedProgram.csproj"), projectText.Replace("\n", Environment.NewLine))

let private compileAndRunGeneratedCSharp (directory: string) (stdinText: string option) =
    writeGeneratedCSharpProject directory

    let buildExitCode, buildStdout, buildStderr =
        runProcess directory "dotnet" "build .\\GeneratedProgram.csproj --nologo" None

    Assert.That(
        buildExitCode,
        Is.EqualTo(0),
        $"dotnet build failed.{Environment.NewLine}stdout:{Environment.NewLine}{buildStdout}{Environment.NewLine}stderr:{Environment.NewLine}{buildStderr}")

    let runExitCode, stdout, stderr =
        runProcess directory "dotnet" "run --project .\\GeneratedProgram.csproj --no-build" stdinText

    runExitCode, stdout.Replace("\r\n", "\n"), stderr.Replace("\r\n", "\n")

let generateCompileAndRun (source: string) (stdinText: string option) =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, "program.sb")
        let generatedSourcePath = Path.Combine(dir, "program.cs")

        File.WriteAllText(sourcePath, source.Replace("\n", Environment.NewLine))

        let generateExitCode = Program.main [| sourcePath; generatedSourcePath; "false"; "csharp" |]
        Assert.That(generateExitCode, Is.EqualTo(0), "C# generation failed.")
        Assert.That(File.Exists(generatedSourcePath), Is.True)
        Assert.That(File.Exists(Path.Combine(dir, HirCSharpBackend.cSharpRuntimeFileName)), Is.True)

        compileAndRunGeneratedCSharp dir stdinText)

let private generateHirCompileAndRun className (program: HirProgram) (stdinText: string option) =
    withTempDirectory (fun dir ->
        let generatedSourcePath = Path.Combine(dir, "program.cs")
        let runtimePath = Path.Combine(dir, HirCSharpBackend.cSharpRuntimeFileName)

        File.WriteAllText(generatedSourcePath, generateCSharpFromHir className program)
        File.Copy(Path.Combine(__SOURCE_DIRECTORY__, "..", "SB", "CSharpRuntime", HirCSharpBackend.cSharpRuntimeFileName), runtimePath)

        compileAndRunGeneratedCSharp dir stdinText)

let private generateHirInDirectory directory className (program: HirProgram) =
    let generatedSourcePath = Path.Combine(directory, "program.cs")
    let runtimePath = Path.Combine(directory, HirCSharpBackend.cSharpRuntimeFileName)

    File.WriteAllText(generatedSourcePath, generateCSharpFromHir className program)
    File.Copy(Path.Combine(__SOURCE_DIRECTORY__, "..", "SB", "CSharpRuntime", HirCSharpBackend.cSharpRuntimeFileName), runtimePath, true)

let private generateSourceInDirectory directory (source: string) =
    let sourcePath = Path.Combine(directory, "program.sb")
    let generatedSourcePath = Path.Combine(directory, "program.cs")

    File.WriteAllText(sourcePath, source.Replace("\n", Environment.NewLine))

    let generateExitCode = Program.main [| sourcePath; generatedSourcePath; "false"; "csharp" |]
    Assert.That(generateExitCode, Is.EqualTo(0), "C# generation failed.")
    Assert.That(File.Exists(generatedSourcePath), Is.True)
    Assert.That(File.Exists(Path.Combine(directory, HirCSharpBackend.cSharpRuntimeFileName)), Is.True)

[<Test>]
let ``generated csharp executable runs simple print program`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 PRINT 1+2\n20 STOP\n" None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("3"))

[<Test>]
let ``generated csharp executable compares with == ignoring case and float rounding`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 a$ = \"abc\" : b = 1.00000001 : i% = 3\n20 PRINT a$ == \"ABC\"\n30 PRINT a$ = \"ABC\"\n40 PRINT b == 1\n50 PRINT b = 1\n60 PRINT b == 1.001\n70 PRINT i% == 3\n80 STOP\n" None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Replace("\r\n", "\n"), Is.EqualTo("1\n0\n1\n0\n0\n1\n"))

[<Test>]
let ``generated csharp executable continues PRINT columns per channel`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 PRINT \"abc\";\n20 PRINT #2, \"t\";\n30 PRINT \"d\",\"x\"\n40 PRINT #2, \"u\" TO 4;\"v\"\n50 PRINT \"a\",\"b\"\n60 STOP\n" None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Replace("\r\n", "\n"), Is.EqualTo("abctd    x\nu  v\na       b\n"))

[<Test>]
let ``generated csharp executable prints the comma, pling and TO separators`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 PRINT \"a\"!\"b\"\n20 PRINT \"ab\" TO 6;\"x\"\n30 PRINT 1,2\n40 PRINT \"p\";\n50 PRINT \"q\"\n60 STOP\n" None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Replace("\r\n", "\n"), Is.EqualTo("a b\nab    x\n1       2\npq\n"))

// Numbers come out as the QL ROM writes them, and items after ';' meet (RuntimeValues.formatNumber).
[<Test>]
let ``generated csharp executable prints numbers as the QL does`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 a=1 : k=1\n20 PRINT a/2;\" \";a/3;\" \";-a/4;\" \";1E6*a;\" \";1234567*a;\" \";a/100\n30 PRINT \"k\";k;\"/\";k+.25\n40 b$=a/4 : PRINT b$;LEN(b$)\n50 STOP\n" None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Replace("\r\n", "\n"), Is.EqualTo(".5 .3333333 -.25 1E6 1.234567E6 1E-2\nk1/1.25\n.253\n"))

[<Test>]
let ``generated csharp executable keeps an omitted argument's place`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 test 1,,3\n20 STOP\n30 DEFine PROCedure test(p,q,r)\n40 PRINT p\n50 PRINT r\n60 END DEFine\n" None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Replace("\r\n", "\n"), Is.EqualTo("1\n3\n"))

[<Test>]
let ``generated csharp executable passes whole arrays to procedures and functions`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 DIM a(3)\n20 fill a\n30 PRINT a(1)\n40 PRINT total(a)\n50 STOP\n60 DEFine PROCedure fill(x)\n70 x(1) = 7\n80 END DEFine\n90 DEFine FuNction total(y)\n100 RETurn y(1) * 2\n110 END DEFine\n" None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Replace("\r\n", "\n"), Is.EqualTo("7\n14\n"))

[<Test>]
let ``generated csharp executable takes DIMN with or without a dimension`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 DIM a(3,5)\n20 PRINT DIMN(a)\n30 PRINT DIMN(a,2)\n40 STOP\n" None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Replace("\r\n", "\n"), Is.EqualTo("3\n5\n"))

[<Test>]
let ``generated csharp executable supports dynamic goto and gosub`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 t=40\n20 GOTO t\n30 PRINT \"BAD\"\n40 s=100\n50 GOSUB s\n60 PRINT \"DONE\"\n70 STOP\n100 PRINT \"SUB\"\n110 RETURN\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("SUB\nDONE".Replace("\n", Environment.NewLine).Replace("\r\n", "\n").Trim()))

[<Test>]
let ``generated csharp executable returns from a gosub inside a single-line if`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 x=1\n20 IF x=1 THEN GO SUB 100\n30 PRINT \"DONE\"\n40 STOP\n100 PRINT \"SUB\"\n110 RETURN\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("SUB\nDONE"))

[<Test>]
let ``generated csharp executable returns from gosubs in two procedures and the main program`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            ("10 GO SUB 100\n20 p\n25 q\n30 STOP\n100 PRINT \"MAIN SUB\"\n110 RETURN\n"
             + "200 DEFine PROCedure p\n210 GO SUB 240\n220 PRINT \"P DONE\"\n230 RETurn\n240 PRINT \"P SUB\"\n250 RETurn\n260 END DEFine\n"
             + "300 DEFine PROCedure q\n310 GO SUB 340\n320 PRINT \"Q DONE\"\n330 RETurn\n340 PRINT \"Q SUB\"\n350 RETurn\n360 END DEFine\n")
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("MAIN SUB\nP SUB\nP DONE\nQ SUB\nQ DONE"))

[<Test>]
let ``generated csharp executable returns from a gosub while a when error handler is active`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 WHEN ERRor\n20 CONTINUE\n30 END WHEN\n40 GO SUB 100\n50 PRINT \"DONE\"\n60 STOP\n100 PRINT \"SUB\"\n110 RETURN\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("SUB\nDONE"))

[<Test>]
let ``generated csharp executable compiles a gosub inside a when error handler`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 WHEN ERRor\n20 GO SUB 40\n30 PRINT \"BAD\"\n40 PRINT \"HANDLED\"\n50 CONTINUE\n60 END WHEN\n70 z = 0\n80 x = 1 DIV z\n90 PRINT \"DONE\"\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("HANDLED\nDONE"))

[<Test>]
let ``generated csharp executable runs a numbered sequence for loop while a when error handler is active`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 WHEN ERRor\n20 CONTINUE\n30 END WHEN\n40 FOR i = 1, 5 TO 6\n50 PRINT i\n60 END FOR i\n70 PRINT \"DONE\"\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1\n5\n6\nDONE"))

[<Test>]
let ``generated csharp executable jumps out of a single-line sequence for loop`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 FOR i = 1, 2 TO 3 : PRINT i : IF i = 2 THEN GO TO 30\n20 PRINT \"BAD\"\n30 PRINT \"DONE\"\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1\n2\nDONE"))

[<Test>]
let ``generated csharp executable returns a function value from inside a single-line sequence for loop`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 PRINT f\n20 STOP\n100 DEFine FuNction f\n110 FOR i = 1, 2 TO 5 : PRINT i : IF i = 3 THEN RETurn i * 10\n120 RETurn 0\n130 END DEFine\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1\n2\n3\n30"))

[<Test>]
let ``generated csharp executable formats print commas as tab stops`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 PRINT ,,\"A\"\n20 PRINT \"B\",\"C\"\n30 STOP\n" None

    let lines =
        stdout.Split('\n')
        |> Array.map (fun line -> line.TrimEnd('\r'))
        |> Array.filter (fun line -> line.Length > 0)

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(lines[0].IndexOf('A'), Is.EqualTo(16))
    Assert.That(lines[1].IndexOf('C'), Is.EqualTo(8))
    Assert.That(stdout, Does.Not.Contain("PRINT_COMMA"))

[<Test>]
let ``generated csharp executable aligns numbered jumps into nested structured scopes with the interpreter`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 T=100\n20 GOTO T\n30 PRINT \"BAD\"\n40 STOP\n50 IF 1 THEN\n100 PRINT \"NESTED\"\n110 STOP\n120 END IF\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("NESTED"))

[<Test>]
let ``generated csharp executable reports the end of a FOR loop that was never started`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 COUNT=0\n15 GOTO 30\n20 FOR I=1 TO 1\n30 COUNT=COUNT+1\n40 END FOR I\n50 PRINT \"WRONG\"\n"
            None

    // The QL stops with "not found" as well.
    Assert.That(exitCode, Is.Not.EqualTo(0))
    Assert.That(stderr, Does.Contain "Not found")
    Assert.That(stdout.Trim(), Is.EqualTo(String.Empty))

[<Test>]
let ``generated csharp executable supports numbered line targets inside sequence for loops`` () =
    let counterSymbol = SymbolId 0

    let program =
        { SymbolNames = [ counterSymbol, "I" ] |> Map.ofList
          Globals = [ storage counterSymbol "I" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ ForSequence(
                LoopId 0,
                counterSymbol,
                [ ForValue(literalInt 1); ForValue(literalInt 2); ForRange(literalInt 5, literalInt 6, literalInt 1); ForValue(literalInt 9) ],
                [ LineNumber(30, pos)
                  BuiltInCall(Print, None, [ ReadVar(counterSymbol, HirType.Int, pos) ], pos)
                  Next(LoopId 0, pos) ],
                pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "SequenceForLineTargetProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1\n2\n5\n6\n9".Replace("\n", Environment.NewLine).Replace("\r\n", "\n").Trim()))

[<Test>]
let ``generated csharp executable supports jumps into sequence for loop bodies`` () =
    let countSymbol = SymbolId 0
    let counterSymbol = SymbolId 1

    let program =
        { SymbolNames = [ countSymbol, "COUNT"; counterSymbol, "I" ] |> Map.ofList
          Globals =
            [ storage countSymbol "COUNT" HirType.Int GlobalStorage
              storage counterSymbol "I" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(countSymbol, HirType.Int, pos), literalInt 0, pos)
              Goto(literalInt 30, pos)
              ForSequence(
                LoopId 0,
                counterSymbol,
                [ ForValue(literalInt 1); ForValue(literalInt 2); ForRange(literalInt 5, literalInt 6, literalInt 1); ForValue(literalInt 9) ],
                [ LineNumber(30, pos)
                  Assign(WriteVar(countSymbol, HirType.Int, pos), Binary(Add, ReadVar(countSymbol, HirType.Int, pos), literalInt 1, HirType.Int, pos), pos)
                  Goto(literalInt 100, pos) ],
                pos)
              LineNumber(50, pos)
              BuiltInCall(Print, None, [ literalString "BAD" ], pos)
              LineNumber(100, pos)
              BuiltInCall(Print, None, [ ReadVar(countSymbol, HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "JumpIntoSequenceForProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1"))

[<Test>]
let ``generated csharp executable treats goto to routine end line as routine exit`` () =
    let routineSymbol = SymbolId 0

    let program =
        { SymbolNames = [ routineSymbol, "WATER" ] |> Map.ofList
          Globals = []
          Routines =
            [ { Name = "WATER"
                Symbol = routineSymbol
                Parameters = []
                Locals = []
                Body =
                    [ LineNumber(1920, pos)
                      Goto(literalInt 1970, pos)
                      LineNumber(1960, pos)
                      BuiltInCall(Print, None, [ literalString "BAD" ], pos) ]
                ReturnType = None
                EndLineNumber = Some 1970
                Position = pos } ]
          DataEntries = []
          RestorePoints = []
          Main =
            [ ProcCall(routineSymbol, None, [], pos)
              BuiltInCall(Print, None, [ literalString "DONE" ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "RoutineEndDispatchProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("DONE"))

[<Test>]
let ``generated csharp executable preserves dimn semantics`` () =
    let arraySymbol = SymbolId 0
    let dimnSymbol = SymbolId 1
    let firstSymbol = SymbolId 2
    let secondSymbol = SymbolId 3

    let program =
        { SymbolNames = [ arraySymbol, "A"; dimnSymbol, "DIMN"; firstSymbol, "FIRST"; secondSymbol, "SECOND" ] |> Map.ofList
          Globals =
            [ { storage arraySymbol "A" (HirType.Array HirType.Int) GlobalStorage with Dimensions = Some [ 10; 17 ] }
              storage firstSymbol "FIRST" HirType.Int GlobalStorage
              storage secondSymbol "SECOND" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(
                WriteVar(firstSymbol, HirType.Int, pos),
                CallFunc(dimnSymbol, [ ValueArg(ReadVar(arraySymbol, HirType.Array HirType.Int, pos)); ValueArg(literalInt 1) ], HirType.Int, pos),
                pos)
              Assign(
                WriteVar(secondSymbol, HirType.Int, pos),
                CallFunc(dimnSymbol, [ ValueArg(ReadVar(arraySymbol, HirType.Array HirType.Int, pos)); ValueArg(literalInt 2) ], HirType.Int, pos),
                pos)
              BuiltInCall(Print, None, [ ReadVar(firstSymbol, HirType.Int, pos); ReadVar(secondSymbol, HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "DimnProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1017"))

[<Test>]
let ``generated csharp executable supports instr`` () =
    let instrSymbol = SymbolId 0
    let resultSymbol = SymbolId 1

    let program =
        { SymbolNames = [ instrSymbol, "INSTR"; resultSymbol, "RESULT" ] |> Map.ofList
          Globals = [ storage resultSymbol "RESULT" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(
                WriteVar(resultSymbol, HirType.Int, pos),
                CallFunc(instrSymbol, [ ValueArg(literalString "HELLO"); ValueArg(literalString "LL") ], HirType.Int, pos),
                pos)
              BuiltInCall(Print, None, [ ReadVar(resultSymbol, HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "InstrProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("3"))

[<Test>]
let ``generated csharp executable supports beeping function`` () =
    let beepingSymbol = SymbolId 0
    let resultSymbol = SymbolId 1

    let program =
        { SymbolNames = [ beepingSymbol, "BEEPING"; resultSymbol, "RESULT" ] |> Map.ofList
          Globals = [ storage resultSymbol "RESULT" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(resultSymbol, HirType.Int, pos), CallFunc(beepingSymbol, [], HirType.Int, pos), pos)
              BuiltInCall(Print, None, [ ReadVar(resultSymbol, HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "BeepingProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("0"))

[<Test>]
let ``generated csharp executable supports host helper functions`` () =
    let getenvSymbol = SymbolId 0
    let keyrowSymbol = SymbolId 1
    let resultSymbol = SymbolId 2

    let program =
        { SymbolNames = [ getenvSymbol, "GETENV$"; keyrowSymbol, "KEYROW"; resultSymbol, "RESULT$" ] |> Map.ofList
          Globals = [ storage resultSymbol "RESULT$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(resultSymbol, HirType.String, pos), CallFunc(getenvSymbol, [ ValueArg(literalString "PATH") ], HirType.String, pos), pos)
              BuiltInCall(Print, None, [ CallFunc(keyrowSymbol, [ ValueArg(literalInt 1) ], HirType.Int, pos) ], pos)
              BuiltInCall(Print, None, [ CallFunc(getenvSymbol, [ ValueArg(literalString "PATH") ], HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "HostFunctionProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    let lines = stdout.Trim().Split('\n')
    Assert.That(lines.Length, Is.EqualTo(2))
    Assert.That(lines[0].Trim(), Is.EqualTo("0"))
    Assert.That(lines[1].Trim().Length, Is.GreaterThan(0))

[<Test>]
let ``generated csharp executable supports inkey helpers with redirected input`` () =
    let inkeySymbol = SymbolId 0
    let inkeyStringSymbol = SymbolId 1
    let firstSymbol = SymbolId 2
    let secondSymbol = SymbolId 3

    let program =
        { SymbolNames = [ inkeySymbol, "INKEY"; inkeyStringSymbol, "INKEY$"; firstSymbol, "FIRST"; secondSymbol, "SECOND$" ] |> Map.ofList
          Globals =
            [ storage firstSymbol "FIRST" HirType.Int GlobalStorage
              storage secondSymbol "SECOND$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(firstSymbol, HirType.Int, pos), CallFunc(inkeySymbol, [], HirType.Int, pos), pos)
              Assign(WriteVar(secondSymbol, HirType.String, pos), CallFunc(inkeyStringSymbol, [], HirType.String, pos), pos)
              BuiltInCall(Print, None, [ ReadVar(firstSymbol, HirType.Int, pos); ReadVar(secondSymbol, HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "InkeyProgram" program (Some "AZ")

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("65Z"))

[<Test>]
let ``generated csharp executable supports graphics helper functions`` () =
    let pointSymbol = SymbolId 0
    let pointRSymbol = SymbolId 1

    let program =
        { SymbolNames = [ pointSymbol, "POINT"; pointRSymbol, "POINT_R" ] |> Map.ofList
          Globals = []
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(Print, None, [ CallFunc(pointSymbol, [ ValueArg(literalInt 10); ValueArg(literalInt 20) ], HirType.Int, pos) ], pos)
              BuiltInCall(Print, None, [ CallFunc(pointRSymbol, [ ValueArg(literalInt 1); ValueArg(literalInt 2) ], HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "GraphicsFunctionProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("0\n0".Replace("\n", Environment.NewLine).Replace("\r\n", "\n").Trim()))

[<Test>]
let ``generated csharp executable tracks statement side graphics state`` () =
    let pointSymbol = SymbolId 0
    let pointRSymbol = SymbolId 1

    let program =
        { SymbolNames = [ pointSymbol, "POINT"; pointRSymbol, "POINT_R" ] |> Map.ofList
          Globals = []
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "PLOT", None, [ literalInt 10; literalInt 20 ], pos)
              BuiltInCall(Print, None, [ CallFunc(pointSymbol, [ ValueArg(literalInt 10); ValueArg(literalInt 20) ], HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "DRAW", None, [ literalInt 3; literalInt 0 ], pos)
              BuiltInCall(Print, None, [ CallFunc(pointRSymbol, [ ValueArg(literalInt 0); ValueArg(literalInt 0) ], HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "LINE", None, [ literalInt 30; literalInt 40; literalInt 32; literalInt 40 ], pos)
              BuiltInCall(Print, None, [ CallFunc(pointSymbol, [ ValueArg(literalInt 31); ValueArg(literalInt 40) ], HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "CLS", None, [], pos)
              BuiltInCall(Print, None, [ CallFunc(pointSymbol, [ ValueArg(literalInt 10); ValueArg(literalInt 20) ], HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "GraphicsStatementProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1\n1\n1\n0".Replace("\n", Environment.NewLine).Replace("\r\n", "\n").Trim()))

[<Test>]
let ``generated csharp executable accepts shared bridged screen statements`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 WINDOW 512,256,0,0\n20 AT 0,0\n30 INK 7\n40 PAPER 4\n50 OPEN #5,scr_200x100a0x0:PAPER#5,2:CLOSE #5\n60 CLS\n70 PRINT \"OK\"\n80 STOP\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("OK"))

[<Test>]
let ``generated csharp executable accepts remaining shared screen control statements`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 CSIZE 1,0\n20 CHAR_USE -1,-1\n30 STRIP 7,4,1\n40 BORDER 2,7,0,1\n50 CLEAR\n60 SCROLL 2\n70 WIDTH 40\n80 PAN 1\n90 RECOL 1,2,3\n100 PALETTE 4,5,6\n110 PRINT \"OK\"\n120 STOP\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("OK"))

[<Test>]
let ``generated csharp executable accepts remaining graphics statements`` () =
    let pointSymbol = SymbolId 0

    let program =
        { SymbolNames = [ pointSymbol, "POINT" ] |> Map.ofList
          Globals = []
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "FILL", None, [ literalInt 1 ], pos)
              BuiltInCall(NamedBuiltIn "SCALE", None, [ literalInt 100; literalInt 0; literalInt 0 ], pos)
              BuiltInCall(NamedBuiltIn "CIRCLE", None, [ literalInt 20; literalInt 20; literalInt 5 ], pos)
              BuiltInCall(NamedBuiltIn "ELLIPSE", None, [ literalInt 40; literalInt 40; literalInt 6; literalInt 1; literalInt 0 ], pos)
              BuiltInCall(NamedBuiltIn "BLOCK", None, [ literalInt 3; literalInt 2; literalInt 50; literalInt 50; literalInt 7 ], pos)
              BuiltInCall(NamedBuiltIn "ARC", None, [ literalInt 60; literalInt 60; literalInt 70; literalInt 60; Literal(ConstFloat 1.0, HirType.Float, pos) ], pos)
              BuiltInCall(NamedBuiltIn "PLOT", None, [ literalInt 80; literalInt 80 ], pos)
              BuiltInCall(NamedBuiltIn "CIRCLE_R", None, [ literalInt 5; literalInt 0; literalInt 3 ], pos)
              BuiltInCall(NamedBuiltIn "ELLIPSE_R", None, [ literalInt 10; literalInt 0; literalInt 4; Literal(ConstFloat 0.5, HirType.Float, pos); literalInt 0 ], pos)
              BuiltInCall(NamedBuiltIn "ARC_R", None, [ literalInt 0; literalInt 0; literalInt 5; literalInt 5; Literal(ConstFloat 0.5, HirType.Float, pos) ], pos)
              BuiltInCall(NamedBuiltIn "OVER", None, [ literalInt -1 ], pos)
              BuiltInCall(NamedBuiltIn "UNDER", None, [ literalInt 1 ], pos)
              BuiltInCall(NamedBuiltIn "FLASH", None, [ literalInt 3 ], pos)
              BuiltInCall(NamedBuiltIn "PENUP", None, [], pos)
              BuiltInCall(NamedBuiltIn "PENDOWN", None, [], pos)
              BuiltInCall(NamedBuiltIn "TURN", None, [ literalInt 30 ], pos)
              BuiltInCall(NamedBuiltIn "TURNTO", None, [ literalInt 45 ], pos)
              BuiltInCall(Print, None, [ CallFunc(pointSymbol, [ ValueArg(literalInt 20); ValueArg(literalInt 20) ], HirType.Int, pos)
                                         CallFunc(pointSymbol, [ ValueArg(literalInt 40); ValueArg(literalInt 40) ], HirType.Int, pos)
                                         CallFunc(pointSymbol, [ ValueArg(literalInt 51); ValueArg(literalInt 51) ], HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "RemainingGraphicsProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("111"))

[<Test>]
let ``generated csharp executable keeps default graphics state when clearing another channel`` () =
    let pointSymbol = SymbolId 0

    let program =
        { SymbolNames = [ pointSymbol, "POINT" ] |> Map.ofList
          Globals = []
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "PLOT", None, [ literalInt 10; literalInt 20 ], pos)
              BuiltInCall(NamedBuiltIn "CLS", Some(ExplicitChannel(literalInt 0)), [], pos)
              BuiltInCall(Print, None, [ CallFunc(pointSymbol, [ ValueArg(literalInt 10); ValueArg(literalInt 20) ], HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "ChannelClearPreservesGraphicsProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1"))

[<Test>]
let ``generated csharp executable supports data read and restore`` () =
    let firstSymbol = SymbolId 0
    let textSymbol = SymbolId 1
    let thirdSymbol = SymbolId 2
    let fourthSymbol = SymbolId 3

    let program =
        { SymbolNames = [ firstSymbol, "A"; textSymbol, "B$"; thirdSymbol, "C"; fourthSymbol, "D" ] |> Map.ofList
          Globals =
            [ storage firstSymbol "A" HirType.Int GlobalStorage
              storage textSymbol "B$" HirType.String GlobalStorage
              storage thirdSymbol "C" HirType.Int GlobalStorage
              storage fourthSymbol "D" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries =
            [ { Slot = DataSlotId 0; Value = Literal(ConstInt 4, HirType.Int, pos); Position = pos; LineNumber = Some 10 }
              { Slot = DataSlotId 1; Value = Literal(ConstString "HELLO", HirType.String, pos); Position = pos; LineNumber = Some 10 }
              { Slot = DataSlotId 2; Value = Literal(ConstInt 9, HirType.Int, pos); Position = pos; LineNumber = Some 10 } ]
          RestorePoints = [ { LineNumber = 10; Slot = DataSlotId 0 } ]
          Main =
            [ Read([ WriteVar(firstSymbol, HirType.Int, pos); WriteVar(textSymbol, HirType.String, pos); WriteVar(thirdSymbol, HirType.Int, pos) ], pos)
              Restore(Some(literalInt 10), pos)
              Read([ WriteVar(fourthSymbol, HirType.Int, pos) ], pos)
              BuiltInCall(Print, None, [ ReadVar(firstSymbol, HirType.Int, pos); ReadVar(textSymbol, HirType.String, pos); ReadVar(thirdSymbol, HirType.Int, pos); ReadVar(fourthSymbol, HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "DataRestoreProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("4HELLO94"))

[<Test>]
let ``generated csharp executable supports when error continue`` () =
    let errorFlagSymbol = SymbolId 0
    let ernumSymbol = SymbolId 1

    let program =
        { SymbolNames = [ errorFlagSymbol, "FLAG"; ernumSymbol, "ERNUM" ] |> Map.ofList
          Globals = [ storage errorFlagSymbol "FLAG" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ WhenError(0,
                [ Assign(WriteVar(errorFlagSymbol, HirType.Int, pos), CallFunc(ernumSymbol, [], HirType.Int, pos), pos)
                  BuiltInCall(Print, None, [ ReadVar(errorFlagSymbol, HirType.Int, pos) ], pos)
                  BuiltInCall(NamedBuiltIn "CONTINUE", None, [], pos) ],
                pos)
              BuiltInCall(NamedBuiltIn "POKE_W", None, [ literalInt -1; literalInt 1 ], otherPos)
              BuiltInCall(Print, None, [ literalString "DONE" ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "WhenErrorProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("-15\nDONE".Replace("\n", Environment.NewLine).Replace("\r\n", "\n").Trim()))

[<TestCase("single-line FOR", "50 FOR i = 1 TO 3 : PRINT i : x = i DIV z\n")>]
[<TestCase("single-line FOR sequence", "50 FOR i = 1, 2 TO 3 : PRINT i : x = i DIV z\n")>]
[<TestCase("numbered FOR", "50 FOR i = 1 TO 3\n60 PRINT i\n70 x = i DIV z\n80 END FOR i\n")>]
[<TestCase("numbered FOR sequence", "50 FOR i = 1, 2 TO 3\n60 PRINT i\n70 x = i DIV z\n80 END FOR i\n")>]
[<TestCase("numbered REPeat", "50 REPeat lp\n60 i = i + 1 : PRINT i\n70 IF i = 3 THEN EXIT lp\n80 x = i DIV z\n90 END REPeat lp\n")>]
let ``generated csharp executable continues a loop after an error in the last statement of its body`` (shape: string) (loop: string) =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            ("10 WHEN ERRor\n20 CONTINUE\n30 END WHEN\n40 z = 0 : i = 0\n" + loop + "100 PRINT \"DONE\"\n")
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1\n2\n3\nDONE"), shape)

// As on the QL, each value of the list is worked out once, when the loop comes to it: for a range the start,
// the end and the step.
[<TestCase("single-line FOR", "10 FOR i = f(1) TO f(2) STEP f(3) : PRINT \"BODY\"\n", "1\n2\n3\nBODY")>]
[<TestCase("numbered FOR", "10 FOR i = f(1) TO f(2) STEP f(3)\n20 PRINT \"BODY\"\n30 END FOR i\n", "1\n2\n3\nBODY")>]
[<TestCase("single-line FOR sequence", "10 FOR i = f(1), f(2) TO f(3) STEP f(4), f(5) : PRINT \"BODY\"\n", "1\nBODY\n2\n3\n4\nBODY\n5\nBODY")>]
[<TestCase("numbered FOR sequence", "10 FOR i = f(1), f(2) TO f(3) STEP f(4), f(5)\n20 PRINT \"BODY\"\n30 END FOR i\n", "1\nBODY\n2\n3\n4\nBODY\n5\nBODY")>]
let ``generated csharp executable evaluates for bounds in the same order as the interpreter`` (shape: string) (loop: string) (expected: string) =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            (loop + "50 STOP\n100 DEFine FuNction f(n)\n110 PRINT n\n120 RETurn n\n130 END DEFine\n")
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo(expected), shape)

// Each expectation is the interpreter's output for the same program.
[<TestCase("restart_next_outer",
            "10 FOR i = 1 TO 2\n20 FOR j = 1 TO 3\n30 IF j = 2 THEN NEXT i\n40 PRINT i & \",\" & j\n50 END FOR j\n60 END FOR i\n70 PRINT \"DONE\"\n",
            "1,1\n2,1\n2,2\n2,3\nDONE")>]
[<TestCase("restart_next_outer_seq",
            "10 FOR i = 1 TO 2\n20 FOR j = 1, 2 TO 3\n30 IF j = 2 THEN NEXT i\n40 PRINT i & \",\" & j\n50 END FOR j\n60 END FOR i\n70 PRINT \"DONE\"\n",
            "1,1\n2,1\n2,2\n2,3\nDONE")>]
[<TestCase("restart_goto",
            "10 n = 0\n20 FOR i = 1 TO 3\n30 IF i = 2 AND n = 0 THEN n = 1 : GO TO 20\n40 PRINT i\n50 END FOR i\n",
            "1\n1\n2\n3")>]
[<TestCase("restart_goto_seq",
            "10 n = 0\n20 FOR i = 1, 2 TO 3\n30 IF i = 2 AND n = 0 THEN n = 1 : GO TO 20\n40 PRINT i\n50 END FOR i\n",
            "1\n1\n2\n3")>]
[<TestCase("counter_after",
            "10 FOR i = 1 TO 3\n20 END FOR i\n30 PRINT i\n40 FOR j = 5 TO 1\n50 END FOR j\n60 PRINT j\n70 FOR k = 1 TO 3 : PRINT \"k\" & k\n80 PRINT k\n90 FOR m = 1 TO 5 : IF m = 2 THEN EXIT m\n100 PRINT m\n110 FOR q = 1 TO 2 : NEXT q\n120 PRINT q\n",
            "3\n5\nk1\nk2\nk3\n3\n2\n2")>]
[<TestCase("float_literals",
            "10 a = 1\n20 PRINT 1E10 * a\n30 b = 3E9 : PRINT b + a\n40 PRINT 2.0 * a, 1E15 * a\n50 DATA 1E10, 2.5\n60 READ c, d : PRINT c, d\n",
            "1E10\n3E9\n2       1E15\n1E10    2.5")>]
[<TestCase("string_plus",
            "10 a$ = \"6\"\n20 PRINT a$ + 1, 1 + a$\n30 PRINT \"2\" + \"3\"\n",
            "7       7\n5")>]
[<TestCase("instr",
            "10 a$ = \"HELLO\"\n20 PRINT \"LL\" INSTR a$, \"Z\" INSTR a$, \"ll\" INSTR a$\n",
            "3       0       3")>]
[<TestCase("restore",
            "10 DATA 1, 2\n20 DATA 3\n30 READ a, b\n40 RESTORE\n50 READ c\n60 RESTORE 20\n70 READ d\n80 PRINT a & \" \" & b & \" \" & c & \" \" & d\n",
            "1 2 1 3")>]
[<TestCase("int_results",
            "10 a = 1\n20 PRINT 2147483647 + a\n30 b% = 7 : c% = 2\n40 PRINT b% * c%, b% - c%, -b%\n50 x = 2.5 : PRINT x * 2, -x\n",
            "2.147484E9\n14      5       -7\n5       -2.5")>]
let ``generated csharp executable matches the interpreter`` (name: string) (source: string) (expected: string) =
    let exitCode, stdout, stderr = generateCompileAndRun source None
    let actual =
        stdout.Split('\n')
        |> Array.map (fun line -> line.TrimEnd())
        |> String.concat "\n"

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(actual.Trim(), Is.EqualTo(expected), name)

[<Test>]
let ``generated csharp executable continues a single-line repeat loop after an error in the last statement of its body`` () =
    let countSymbol = SymbolId 0
    let count = ReadVar(countSymbol, HirType.Int, pos)

    let program =
        { SymbolNames = [ countSymbol, "COUNT" ] |> Map.ofList
          Globals = [ storage countSymbol "COUNT" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ WhenError(0, [ BuiltInCall(NamedBuiltIn "CONTINUE", None, [], pos) ], pos)
              Assign(WriteVar(countSymbol, HirType.Int, pos), literalInt 0, pos)
              Repeat(
                LoopId 0,
                NamedLoop "lp",
                [ Assign(WriteVar(countSymbol, HirType.Int, pos), Binary(Add, count, literalInt 1, HirType.Int, pos), pos)
                  BuiltInCall(Print, None, [ count ], pos)
                  If(Binary(Equal, count, literalInt 3, HirType.Int, pos), [ Exit(LoopId 0, pos) ], None, pos)
                  BuiltInCall(NamedBuiltIn "POKE_W", None, [ literalInt -1; literalInt 1 ], otherPos) ],
                pos)
              BuiltInCall(Print, None, [ literalString "DONE" ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "WhenErrorRepeatContinueProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1\n2\n3\nDONE"))

[<Test>]
let ``generated csharp executable supports numbered line jumps inside when error handlers`` () =
    let ernumSymbol = SymbolId 0

    let program =
        { SymbolNames = [ ernumSymbol, "ERNUM" ] |> Map.ofList
          Globals = []
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ WhenError(0,
                [ LineNumber(200, pos)
                  Goto(literalInt 210, pos)
                  LineNumber(205, pos)
                  BuiltInCall(Print, None, [ literalString "BAD" ], pos)
                  LineNumber(210, pos)
                  BuiltInCall(Print, None, [ CallFunc(ernumSymbol, [], HirType.Int, pos) ], pos)
                  BuiltInCall(NamedBuiltIn "CONTINUE", None, [], pos) ],
                pos)
              BuiltInCall(NamedBuiltIn "POKE_W", None, [ literalInt -1; literalInt 1 ], otherPos)
              BuiltInCall(Print, None, [ literalString "DONE" ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "WhenErrorLineDispatchProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("-15\nDONE".Replace("\n", Environment.NewLine).Replace("\r\n", "\n").Trim()))

[<Test>]
let ``generated csharp executable rejects string character by reference actuals`` () =
    let textSymbol = SymbolId 0
    let routineSymbol = SymbolId 1
    let parameterSymbol = SymbolId 2

    let program =
        { SymbolNames = [ textSymbol, "TEXT$"; routineSymbol, "BUMP"; parameterSymbol, "P$" ] |> Map.ofList
          Globals = [ storage textSymbol "TEXT$" HirType.String GlobalStorage ]
          Routines =
            [ { Name = "BUMP"
                Symbol = routineSymbol
                Parameters = [ parameter parameterSymbol "P$" HirType.String (RoutineParameterStorage "BUMP") FlexibleBinding ]
                Locals = []
                Body = [ Return(None, pos) ]
                ReturnType = None
                EndLineNumber = None
                Position = pos } ]
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(textSymbol, HirType.String, pos), literalString "AB", pos)
              ProcCall(routineSymbol, None, [ RefArg(WriteStringChar(textSymbol, literalInt 1, HirType.String, pos)) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "InvalidRefProgram" program None

    Assert.That(exitCode, Is.Not.EqualTo(0))
    Assert.That(stdout.Trim(), Is.EqualTo(String.Empty))
    Assert.That(stderr, Does.Contain("String character targets cannot be used as by-reference storage locations."))

[<Test>]
let ``generated csharp executable supports dynamic on goto and on gosub`` () =
    let targetSymbol = SymbolId 0
    let selectorSymbol = SymbolId 1

    let program =
        { SymbolNames = [ targetSymbol, "TARGET"; selectorSymbol, "SEL" ] |> Map.ofList
          Globals =
            [ storage targetSymbol "TARGET" HirType.Int GlobalStorage
              storage selectorSymbol "SEL" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(selectorSymbol, HirType.Int, pos), literalInt 1, pos)
              Assign(WriteVar(targetSymbol, HirType.Int, pos), literalInt 100, pos)
              OnGoto(ReadVar(selectorSymbol, HirType.Int, pos), [ ReadVar(targetSymbol, HirType.Int, pos) ], pos)
              BuiltInCall(Print, None, [ literalString "BAD" ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos)
              LineNumber(100, pos)
              BuiltInCall(Print, None, [ literalString "GOTO" ], pos)
              Assign(WriteVar(targetSymbol, HirType.Int, pos), literalInt 200, pos)
              OnGosub(ReadVar(selectorSymbol, HirType.Int, pos), [ ReadVar(targetSymbol, HirType.Int, pos) ], pos)
              BuiltInCall(Print, None, [ literalString "DONE" ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos)
              LineNumber(200, pos)
              BuiltInCall(Print, None, [ literalString "SUB" ], pos)
              Return(None, pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "DynamicOnLineProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("GOTO\nSUB\nDONE".Replace("\n", Environment.NewLine).Replace("\r\n", "\n").Trim()))

[<Test>]
let ``generated csharp executable supports file channel write and read`` () =
    let textSymbol = SymbolId 0
    let channel9 = ExplicitChannel(literalInt 9)

    let program =
        { SymbolNames = [ textSymbol, "A$" ] |> Map.ofList
          Globals = [ storage textSymbol "A$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "OPEN_NEW", Some channel9, [ literalString "sample.txt" ], pos)
              BuiltInCall(Print, Some channel9, [ literalString "HELLO" ], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(NamedBuiltIn "OPEN_IN", Some channel9, [ literalString "sample.txt" ], pos)
              Input(Some channel9, [], [ WriteVar(textSymbol, HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(Print, None, [ ReadVar(textSymbol, HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "FileIoProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("HELLO"))

[<Test>]
let ``generated csharp executable supports eof on channels`` () =
    let beforeSymbol = SymbolId 0
    let afterSymbol = SymbolId 1
    let textSymbol = SymbolId 2
    let eofSymbol = SymbolId 3
    let channel9 = ExplicitChannel(literalInt 9)

    let program =
        { SymbolNames = [ beforeSymbol, "BEFORE"; afterSymbol, "AFTER"; textSymbol, "TEXT$"; eofSymbol, "EOF" ] |> Map.ofList
          Globals =
            [ storage beforeSymbol "BEFORE" HirType.Int GlobalStorage
              storage afterSymbol "AFTER" HirType.Int GlobalStorage
              storage textSymbol "TEXT$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "OPEN_NEW", Some channel9, [ literalString "eof.txt" ], pos)
              BuiltInCall(Print, Some channel9, [ literalString "HELLO" ], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(NamedBuiltIn "OPEN_IN", Some channel9, [ literalString "eof.txt" ], pos)
              Assign(WriteVar(beforeSymbol, HirType.Int, pos), CallFunc(eofSymbol, [ ValueArg(literalInt 9) ], HirType.Int, pos), pos)
              Input(Some channel9, [], [ WriteVar(textSymbol, HirType.String, pos) ], pos)
              Assign(WriteVar(afterSymbol, HirType.Int, pos), CallFunc(eofSymbol, [ ValueArg(literalInt 9) ], HirType.Int, pos), pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(Print, None, [ ReadVar(beforeSymbol, HirType.Int, pos); ReadVar(afterSymbol, HirType.Int, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "EofProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("01"))

[<Test>]
let ``generated csharp executable supports append mode files`` () =
    let firstSymbol = SymbolId 0
    let secondSymbol = SymbolId 1
    let channel9 = ExplicitChannel(literalInt 9)

    let program =
        { SymbolNames = [ firstSymbol, "FIRST$"; secondSymbol, "SECOND$" ] |> Map.ofList
          Globals =
            [ storage firstSymbol "FIRST$" HirType.String GlobalStorage
              storage secondSymbol "SECOND$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "OPEN_NEW", Some channel9, [ literalString "append.txt" ], pos)
              BuiltInCall(Print, Some channel9, [ literalString "FIRST" ], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(NamedBuiltIn "APPEND", Some channel9, [ literalString "append.txt" ], pos)
              BuiltInCall(Print, Some channel9, [ literalString "SECOND" ], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(NamedBuiltIn "OPEN_IN", Some channel9, [ literalString "append.txt" ], pos)
              Input(Some channel9, [], [ WriteVar(firstSymbol, HirType.String, pos) ], pos)
              Input(Some channel9, [], [ WriteVar(secondSymbol, HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(Print, None, [ ReadVar(firstSymbol, HirType.String, pos); ReadVar(secondSymbol, HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "AppendProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("FIRSTSECOND"))

[<Test>]
let ``generated csharp executable reports run as unsupported`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 RUN\n" None

    Assert.That(exitCode, Is.Not.EqualTo(0))
    Assert.That(stdout.Trim(), Is.EqualTo(String.Empty))
    Assert.That(stderr, Does.Contain("Program-management built-ins are not meaningful in generated C# programs."))

[<TestCase("SEXEC", "10 SEXEC \"demo_job\"\n")>]
[<TestCase("SBYTES", "10 SBYTES 1024\n")>]
[<TestCase("CALL", "10 CALL 131072\n")>]
[<TestCase("RESPR", "10 RESPR 1024\n")>]
[<TestCase("LOADMEM", "10 LOADMEM \"image\", 131072\n")>]
[<TestCase("SAVEMEM", "10 SAVEMEM \"image\", 131072, 16\n")>]
[<TestCase("SYSVAR", "10 SYSVAR 0, 1\n")>]
let ``generated csharp executable reports host-specific statements as explicitly unsupported`` name source =
    let exitCode, stdout, stderr =
        generateCompileAndRun source None

    Assert.That(exitCode, Is.Not.EqualTo(0))
    Assert.That(stdout.Trim(), Is.EqualTo(String.Empty))
    Assert.That(stderr, Does.Contain($"Host-specific built-in statement '{name}' is explicitly unsupported by the generated C# backend."))

[<Test>]
let ``generated csharp executable reports unsupported graphics statements with a specific category`` () =
    let program =
        { SymbolNames = Map.empty
          Globals = []
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "POINT", None, [ literalInt 10; literalInt 20 ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "UnsupportedGraphicsProgram" program None

    Assert.That(exitCode, Is.Not.EqualTo(0))
    Assert.That(stdout.Trim(), Is.EqualTo(String.Empty))
    Assert.That(stderr, Does.Contain("Graphics built-in statement 'POINT' is not supported by the generated C# backend yet."))

[<Test>]
let ``generated csharp executable reports unsupported turbo statements with a specific category`` () =
    let program =
        { SymbolNames = Map.empty
          Globals = []
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "TURBO_TASKN", None, [ literalInt 1 ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "UnsupportedTurboProgram" program None

    Assert.That(exitCode, Is.Not.EqualTo(0))
    Assert.That(stdout.Trim(), Is.EqualTo(String.Empty))
    Assert.That(stderr, Does.Contain("Turbo toolkit built-in statement 'TURBO_TASKN' is not supported by the generated C# backend yet."))

[<Test>]
let ``generated csharp executable supports copy rename and delete`` () =
    withTempDirectory (fun dir ->
        let textSymbol = SymbolId 0
        let channel9 = ExplicitChannel(literalInt 9)

        let program =
            { SymbolNames = [ textSymbol, "A$" ] |> Map.ofList
              Globals = [ storage textSymbol "A$" HirType.String GlobalStorage ]
              Routines = []
              DataEntries = []
              RestorePoints = []
              Main =
                [ BuiltInCall(NamedBuiltIn "OPEN_NEW", Some channel9, [ literalString "source.txt" ], pos)
                  BuiltInCall(Print, Some channel9, [ literalString "HELLO" ], pos)
                  BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
                  BuiltInCall(NamedBuiltIn "COPY", None, [ literalString "source.txt"; literalString "copy1.txt" ], pos)
                  BuiltInCall(NamedBuiltIn "COPY_N", None, [ literalString "copy1.txt"; literalString "copy2.txt" ], pos)
                  BuiltInCall(NamedBuiltIn "RENAME", None, [ literalString "copy2.txt"; literalString "renamed.txt" ], pos)
                  BuiltInCall(NamedBuiltIn "DELETE", None, [ literalString "copy1.txt" ], pos)
                  BuiltInCall(NamedBuiltIn "OPEN_IN", Some channel9, [ literalString "renamed.txt" ], pos)
                  Input(Some channel9, [], [ WriteVar(textSymbol, HirType.String, pos) ], pos)
                  BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
                  BuiltInCall(Print, None, [ ReadVar(textSymbol, HirType.String, pos) ], pos)
                  BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

        generateHirInDirectory dir "CopyRenameDeleteProgram" program

        let exitCode, stdout, stderr =
            compileAndRunGeneratedCSharp dir None

        Assert.That(exitCode, Is.EqualTo(0), stderr)
        Assert.That(stdout.Trim(), Is.EqualTo("HELLO"))
        Assert.That(File.Exists(Path.Combine(dir, "source.txt")), Is.True)
        Assert.That(File.Exists(Path.Combine(dir, "copy1.txt")), Is.False)
        Assert.That(File.Exists(Path.Combine(dir, "copy2.txt")), Is.False)
        Assert.That(File.Exists(Path.Combine(dir, "renamed.txt")), Is.True))

[<Test>]
let ``generated csharp executable supports move`` () =
    withTempDirectory (fun dir ->
        let textSymbol = SymbolId 0
        let channel9 = ExplicitChannel(literalInt 9)

        let program =
            { SymbolNames = [ textSymbol, "A$" ] |> Map.ofList
              Globals = [ storage textSymbol "A$" HirType.String GlobalStorage ]
              Routines = []
              DataEntries = []
              RestorePoints = []
              Main =
                [ BuiltInCall(NamedBuiltIn "OPEN_NEW", Some channel9, [ literalString "source.txt" ], pos)
                  BuiltInCall(Print, Some channel9, [ literalString "HELLO" ], pos)
                  BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
                  BuiltInCall(NamedBuiltIn "MOVE", None, [ literalString "source.txt"; literalString "moved.txt" ], pos)
                  BuiltInCall(NamedBuiltIn "OPEN_IN", Some channel9, [ literalString "moved.txt" ], pos)
                  Input(Some channel9, [], [ WriteVar(textSymbol, HirType.String, pos) ], pos)
                  BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
                  BuiltInCall(Print, None, [ ReadVar(textSymbol, HirType.String, pos) ], pos)
                  BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

        generateHirInDirectory dir "MoveProgram" program

        let exitCode, stdout, stderr =
            compileAndRunGeneratedCSharp dir None

        Assert.That(exitCode, Is.EqualTo(0), stderr)
        Assert.That(stdout.Trim(), Is.EqualTo("HELLO"))
        Assert.That(File.Exists(Path.Combine(dir, "source.txt")), Is.False)
        Assert.That(File.Exists(Path.Combine(dir, "moved.txt")), Is.True))

[<Test>]
let ``generated csharp executable supports wait slug and sdate`` () =
    let dateSymbol = SymbolId 0
    let resultSymbol = SymbolId 1

    let program =
        { SymbolNames = [ dateSymbol, "DATE"; resultSymbol, "RESULT" ] |> Map.ofList
          Globals = [ storage resultSymbol "RESULT" HirType.Float GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "WAIT", None, [ literalInt 1 ], pos)
              BuiltInCall(NamedBuiltIn "SLUG", None, [ literalInt 1 ], pos)
              BuiltInCall(NamedBuiltIn "SDATE", None, [ literalInt 123456789 ], pos)
              Assign(WriteVar(resultSymbol, HirType.Float, pos), CallFunc(dateSymbol, [], HirType.Float, pos), pos)
              BuiltInCall(Print, None, [ ReadVar(resultSymbol, HirType.Float, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "WaitSlugSdateProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("1.234568E8"))

[<Test>]
let ``generated csharp executable supports set position and truncate`` () =
    let textSymbol = SymbolId 0
    let channel9 = ExplicitChannel(literalInt 9)

    let program =
        { SymbolNames = [ textSymbol, "A$" ] |> Map.ofList
          Globals = [ storage textSymbol "A$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "OPEN_NEW", Some channel9, [ literalString "truncate.txt" ], pos)
              BuiltInCall(Print, Some channel9, [ literalString "HELLO" ], pos)
              BuiltInCall(NamedBuiltIn "SET_POSITION", Some channel9, [ literalInt 2 ], pos)
              BuiltInCall(NamedBuiltIn "TRUNCATE", Some channel9, [], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(NamedBuiltIn "OPEN_IN", Some channel9, [ literalString "truncate.txt" ], pos)
              Input(Some channel9, [], [ WriteVar(textSymbol, HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(Print, None, [ ReadVar(textSymbol, HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "TruncateProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("HE"))

[<Test>]
let ``generated csharp executable supports set channel aliases`` () =
    let firstSymbol = SymbolId 0
    let secondSymbol = SymbolId 1
    let channel9 = ExplicitChannel(literalInt 9)
    let channel10 = ExplicitChannel(literalInt 10)

    let program =
        { SymbolNames = [ firstSymbol, "FIRST$"; secondSymbol, "SECOND$" ] |> Map.ofList
          Globals =
            [ storage firstSymbol "FIRST$" HirType.String GlobalStorage
              storage secondSymbol "SECOND$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "OPEN_NEW", Some channel9, [ literalString "alias.txt" ], pos)
              BuiltInCall(Print, Some channel9, [ literalString "FIRST" ], pos)
              BuiltInCall(NamedBuiltIn "SET_CHANNEL", Some channel10, [ literalInt 9 ], pos)
              BuiltInCall(Print, Some channel10, [ literalString "SECOND" ], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel10, [], pos)
              BuiltInCall(NamedBuiltIn "OPEN_IN", Some channel9, [ literalString "alias.txt" ], pos)
              Input(Some channel9, [], [ WriteVar(firstSymbol, HirType.String, pos) ], pos)
              Input(Some channel9, [], [ WriteVar(secondSymbol, HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "CLOSE", Some channel9, [], pos)
              BuiltInCall(Print, None, [ ReadVar(firstSymbol, HirType.String, pos); ReadVar(secondSymbol, HirType.String, pos) ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let exitCode, stdout, stderr =
        generateHirCompileAndRun "SetChannelProgram" program None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Trim(), Is.EqualTo("FIRSTSECOND"))


[<Test>]
let ``source user function accepts a single string character`` () =
    let source = "10 w$=\"apple\"\n20 PRINT isvowel(w$(1))\n30 PRINT isvowel(w$(2))\n40 STOP\n50 DEFine FuNction isvowel(c$)\n60 RETurn c$=\"a\"\n70 END DEFine\n"
    let exitCode, stdout, stderr = generateCompileAndRun source None
    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.TrimEnd(), Is.EqualTo("1\n0"))

[<Test>]
let ``source parenthesized actuals pass values while bare actuals pass references`` () =
    let source = "10 n=3\n20 s$=\"keep\"\n30 change (n),(s$)\n40 single (n)\n50 PRINT n\n60 PRINT s$\n70 single n\n80 PRINT n\n90 STOP\n100 DEFine PROCedure change(a,b$)\n110 a=99\n120 b$=\"changed\"\n130 END DEFine\n140 DEFine PROCedure single(a)\n150 a=8\n160 END DEFine\n"
    let exitCode, stdout, stderr = generateCompileAndRun source None
    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.TrimEnd(), Is.EqualTo("3\nkeep\n8"))

[<Test>]
let ``source numeric looking MANIFEST values remain strings`` () =
    let source = "10 MANIFEST : digits$=\"123\" : real$=\"1.5\" : hex$=\"$ff\"\n20 PRINT digits$ & \"|\" & real$ & \"|\" & hex$\n"
    let exitCode, stdout, stderr = generateCompileAndRun source None
    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.TrimEnd(), Is.EqualTo("123|1.5|$ff"))

[<Test>]
let ``source SELECT supports exact matching string ranges and REMAINDER`` () =
    let source = "10 x=2\n20 SELect ON x\n30 =3:PRINT \"wrong\"\n40 =2:PRINT \"number\"\n50 =REMAINDER:PRINT \"wrong\"\n60 END SELect\n70 s$=\"m\"\n80 SELect ON s$\n90 =\"a\" TO \"f\":PRINT \"wrong\"\n100 =\"g\" TO \"z\":PRINT \"string\"\n110 =REMAINDER:PRINT \"wrong\"\n120 END SELect\n130 SELect ON 99\n140 =1:PRINT \"wrong\"\n150 =REMAINDER:PRINT \"remainder\"\n160 END SELect\n"
    let exitCode, stdout, stderr = generateCompileAndRun source None
    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.TrimEnd(), Is.EqualTo("number\nstring\nremainder"))

// Turbo's WHEN_ERROR 1 is tried first; unless it RETRYs, the error passes on to WHEN ERROR.
[<Test>]
let ``generated csharp executable tries a when_error 1 handler before when error`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 n=0 : z=0\n20 WHEN ERRor\n30 PRINT \"level 0\"\n40 CONTINUE\n50 END WHEN\n60 WHEN_ERROR 1\n70 n=n+1 : PRINT \"level 1\"\n80 IF n=1 THEN z=1 : RETRY\n90 END_WHEN\n100 x=1 DIV z : PRINT \"retried\"\n110 z=0 : x=1 DIV z\n120 PRINT \"end\"\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Replace("\r\n", "\n").Trim(), Is.EqualTo("level 1\nretried\nlevel 1\nlevel 0\nend"))

[<Test>]
let ``generated csharp executable passes a slice to a procedure as a value`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun
            "10 d$=\"2026-12-21\" : DIM a$(2,10) : a$(1)=\"abcdef\"\n20 word d$(1 TO 4) : show a$(1,2 TO 4) : show d$(9 TO)\n30 DEFine PROCedure word(n)\n40 PRINT n+1\n50 END DEFine\n60 DEFine PROCedure show(s$)\n70 PRINT s$\n80 END DEFine\n"
            None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Replace("\r\n", "\n").Trim(), Is.EqualTo("2027\nbcd\n21"))

[<Test>]
let ``generated csharp pause counts fifty units a second and ends without a value when input does`` () =
    let exitCode, stdout, stderr =
        generateCompileAndRun "10 t=DATE:PAUSE 0:PAUSE 125:PRINT DATE-t>1\n20 PAUSE\n30 PRINT \"ended\"\n" None

    Assert.That(exitCode, Is.EqualTo(0), stderr)
    Assert.That(stdout.Split([| '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries) |> String.concat " ", Is.EqualTo("1 ended"))
