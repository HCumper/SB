module SBTests.PipelineSourceTests

open System
open System.IO
open NUnit.Framework
open Serilog
open Serilog.Core
open Serilog.Events

open CompilerPipeline
open SSB
open SyntaxAst

let private fixturePath fileName =
    let candidates =
        [ Path.Combine(__SOURCE_DIRECTORY__, "..", fileName)
          Path.Combine(__SOURCE_DIRECTORY__, "..", "SB", fileName)
          Path.Combine(__SOURCE_DIRECTORY__, "..", "SB", Path.GetFileName(fileName)) ]
        |> List.map Path.GetFullPath

    match candidates |> List.tryFind File.Exists with
    | Some path -> path
    | None -> failwith $"Fixture file not found: {fileName}"

let private testSettings inputFile =
    { InputFileName = inputFile
      OutputFileName = Path.GetTempFileName()
      Verbose = false
      Backend = "interpret"
      RuntimeHost = "console"
      ExecutionThrottleEnabled = false
      ExecutionThrottleTargetStatementsPerSecond = 10000
      ExecutionThrottleMaxRunAheadMilliseconds = 2
      SyntaxChecking = Relaxed
      TurboLocalRegisterAllocation = false; TurboArguments = false; Extensions = Set.empty; TurboNativeRegions = false; TurboHirOptimization = HirTurboOptimizer.defaultOptions; AppName = "Test"
      Logger = LoggerConfiguration().CreateLogger() }

let private testSettingsWithSyntaxChecking syntaxChecking inputFile =
    { testSettings inputFile with
        SyntaxChecking = syntaxChecking }

type private CollectingSink() =
    let messages = ResizeArray<string>()

    member _.Messages = messages |> Seq.toList

    interface ILogEventSink with
        member _.Emit(logEvent: LogEvent) =
            messages.Add(logEvent.RenderMessage())

let private withTempSource (content: string) action =
    let path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.sb")
    File.WriteAllText(path, content)
    try
        action path
    finally
        if File.Exists(path) then
            File.Delete(path)

let private withTempDirectory action =
    let path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}")
    Directory.CreateDirectory(path) |> ignore
    try
        action path
    finally
        if Directory.Exists(path) then
            Directory.Delete(path, true)

[<Test>]
let ``loadAstFromInput preprocesses ssb source before parsing`` () =
    withTempSource "PRINT 1\n" (fun path ->
        match loadAstFromInput (testSettings path) with
        | Error err -> Assert.Fail($"Expected transformed SSB input to parse successfully, got %A{err}")
        | Ok(_, _, Program(_, [ Line(_, Some 1000, [ ProcedureCall(_, "PRINT", [ NumberLiteral(_, _, "1") ]) ]) ])) -> ()
        | Ok(_, _, ast) -> Assert.Fail($"Unexpected AST for transformed SSB input: %A{ast}")
    )

[<Test>]
let ``loadAstFromInput verbose ssb prints preprocessed superbasic`` () =
    withTempSource "PRINT 1\n" (fun path ->
        let originalOut = Console.Out
        let writer = new StringWriter()
        Console.SetOut(writer)
        try
            let settings =
                { testSettings path with
                    Verbose = true }

            match loadAstFromInput settings with
            | Error err -> Assert.Fail($"Expected transformed SSB input to parse successfully, got %A{err}")
            | Ok _ ->
                let output = writer.ToString()
                Assert.That(output, Does.Contain("Preprocessed SuperBASIC:"))
                Assert.That(output, Does.Contain("1000 PRINT 1"))
        finally
            Console.SetOut(originalOut)
    )

[<Test>]
let ``loadAstFromInput keeps numbered superbasic source unchanged`` () =
    withTempSource "10 PRINT 1\n" (fun path ->
        match loadAstFromInput (testSettings path) with
        | Error err -> Assert.Fail($"Expected numbered SuperBasic input to parse successfully, got %A{err}")
        | Ok(_, _, Program(_, [ Line(_, Some 10, [ ProcedureCall(_, "PRINT", [ NumberLiteral(_, _, "1") ]) ]) ])) -> ()
        | Ok(_, _, ast) -> Assert.Fail($"Unexpected AST for numbered SuperBasic input: %A{ast}")
    )

[<Test>]
let ``ssb272 fixture is classified as ssb source`` () =
    let lines =
        File.ReadAllLines(fixturePath "ssb272.ssb")
        |> Array.toList

    Assert.That(Ssb.classifySource lines, Is.EqualTo(Ssb.SourceKind.Ssb))

[<Test>]
let ``transformFile preprocesses ssb272 fixture when include stubs are available`` () =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, "ssb272.ssb")
        File.Copy(fixturePath "ssb272.ssb", sourcePath)

        for includeName in [ "ram1_ssblang_ssb"; "ram1_ssbpass1_ssb"; "ram1_ssbpass2_ssb" ] do
            File.WriteAllText(Path.Combine(dir, includeName), "")

        let originalCurrentDirectory = Directory.GetCurrentDirectory()
        Directory.SetCurrentDirectory(dir)
        try
            let transformed = Ssb.transformFile sourcePath
            Assert.That(transformed, Does.StartWith("1000 TURBO_taskn \"ssb 2.7.2\""))
            Assert.That(transformed, Does.Contain("DEF PROCedure abort_out"))
            Assert.That(transformed, Does.Not.Contain("#INCLUDE ram1_ssblang_ssb"))
        finally
            Directory.SetCurrentDirectory(originalCurrentDirectory)
    )

[<Test>]
let ``loadAstFromInput does not crash on ssb272 recovery parse`` () =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, "ssb272.ssb")
        File.Copy(fixturePath "ssb272.ssb", sourcePath)

        for includeName in [ "ram1_ssblang_ssb"; "ram1_ssbpass1_ssb"; "ram1_ssbpass2_ssb" ] do
            File.WriteAllText(Path.Combine(dir, includeName), "")

        let originalCurrentDirectory = Directory.GetCurrentDirectory()
        Directory.SetCurrentDirectory(dir)
        try
            let mutable result = None
            Assert.DoesNotThrow(fun () -> result <- Some(loadAstFromInput (testSettings sourcePath)))

            match result with
            | Some(Ok(_, _, Program(_, lines))) -> Assert.That(lines, Is.Not.Empty)
            | Some(Error err) -> Assert.Fail($"Expected visitor construction to complete, got %A{err}")
            | None -> Assert.Fail("Expected pipeline result to be captured.")
        finally
            Directory.SetCurrentDirectory(originalCurrentDirectory)
    )

[<Test>]
let ``loadAstFromInput relaxed syntax checking keeps parser recovery behavior`` () =
    withTempSource "10 FOR i = 1 TO 2\n20 PRINT i\n30 END\n" (fun path ->
        match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
        | Error err -> Assert.Fail($"Expected relaxed syntax checking to allow parser recovery, got %A{err}")
        | Ok(_, _, Program(_, lines)) -> Assert.That(lines, Is.Not.Empty)
    )

[<Test>]
let ``loadAstFromInput rigorous syntax checking reports parse errors`` () =
    withTempSource "10 FOR i = 1 TO 2\n20 PRINT i\n30 END\n" (fun path ->
        match loadAstFromInput (testSettingsWithSyntaxChecking Rigorous path) with
        | Error(ParseError message) -> Assert.That(message, Does.Contain("line"))
        | Error(FileNotFound fileName) -> Assert.Fail($"Expected parse failure, got missing file %s{fileName}")
        | Ok _ -> Assert.Fail("Expected rigorous syntax checking to reject parser recovery input.")
    )

[<Test>]
let ``loadAstFromInput rigorous syntax checking ignores eof only parser noise`` () =
    withTempSource "10 PRINT 1" (fun path ->
        match loadAstFromInput (testSettingsWithSyntaxChecking Rigorous path) with
        | Error err -> Assert.Fail($"Expected EOF-only parser noise to be ignored, got %A{err}")
        | Ok(_, _, Program(_, [ Line(_, Some 10, [ ProcedureCall(_, "PRINT", [ NumberLiteral(_, _, "1") ]) ]) ])) -> ()
        | Ok(_, _, ast) -> Assert.Fail($"Unexpected AST for rigorous EOF-only input: %A{ast}")
    )

[<Test>]
let ``loadAstFromInput rigorous syntax checking reports non-newline eof parse errors`` () =
    withTempSource "10 PRINT 1 +" (fun path ->
        match loadAstFromInput (testSettingsWithSyntaxChecking Rigorous path) with
        | Error(ParseError message) -> Assert.That(message, Does.Contain("<EOF>"))
        | Error(FileNotFound fileName) -> Assert.Fail($"Expected parse failure, got missing file %s{fileName}")
        | Ok _ -> Assert.Fail("Expected rigorous syntax checking to reject a non-newline EOF parse error.")
    )

[<Test>]
let ``loadAstFromInput relaxed syntax checking logs parser recovery warnings`` () =
    withTempSource "10 FOR i = 1 TO 2\n20 PRINT i\n30 END\n" (fun path ->
        let sink = CollectingSink()
        let logger = LoggerConfiguration().WriteTo.Sink(sink).CreateLogger()
        let settings =
            { testSettingsWithSyntaxChecking Relaxed path with
                Logger = logger }

        match loadAstFromInput settings with
        | Error err -> Assert.Fail($"Expected relaxed syntax checking to recover, got %A{err}")
        | Ok _ ->
            Assert.That(sink.Messages, Has.Some.Contains("line 30 (3:6): missing 'FOR'"))
    )

// Lines out of order are put in number order, as LOAD puts them; a later copy of a line
// replaces an earlier one.
let private topLevelLineNumbers source =
    withTempSource source (fun path ->
        match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
        | Ok(_, _, Program(_, lines)) -> lines |> List.choose (fun (Line(_, number, _)) -> number)
        | Error problem -> failwithf "%A" problem)

[<Test>]
let ``loadAstFromInput puts out of sequence top level line numbers in order`` () =
    Assert.That(topLevelLineNumbers "20 PRINT 2\n10 PRINT 1\n20 PRINT 3\n", Is.EqualTo<int list>([ 10; 20 ]))

[<Test>]
let ``loadAstFromInput puts out of sequence routine body line numbers in order`` () =
    Assert.That(topLevelLineNumbers "10 DEFine PROCedure demo\n30 PRINT 3\n20 PRINT 2\n40 END DEFine\n", Is.EqualTo<int list>([ 10 ]))

[<Test>]
let ``loadAstFromInput relaxed syntax checking rejects out of sequence line numbers among unnumbered lines`` () =
    withTempSource "20 PRINT 2\n10 PRINT 1\nPRINT 3\n" (fun path ->
        match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
        | Error(ParseError message) -> Assert.That(message, Does.Contain("Out-of-sequence line number 10 after 20"))
        | Error(FileNotFound fileName) -> Assert.Fail($"Expected line sequence error, got missing file %s{fileName}")
        | Ok _ -> Assert.Fail("Expected relaxed mode to reject out-of-sequence line numbers.")
    )

[<Test>]
let ``loadAstFromInput relaxed syntax checking reports the syntax errors when the recovered tree cannot become an AST`` () =
    // STEP follows only a TO range (For_List, P 23742-23758), so FOR j = 1, 2 STEP 3 is a syntax
    // error. Inside another FOR loop, the tree ANTLR builds while recovering has a FOR body with no
    // END FOR or NEXT.
    withTempSource "10 FOR i = 1 TO 2\n20 FOR j = 1, 2 STEP 3\n30 END FOR j\n40 END FOR i\n" (fun path ->
        match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
        | Error(ParseError message) ->
            Assert.That(message, Does.Contain("line 20 (2:"))
            Assert.That(message, Does.Contain("has no END FOR or NEXT."))
        | Error(FileNotFound fileName) -> Assert.Fail($"Expected a parse error, got missing file %s{fileName}")
        | Ok _ -> Assert.Fail("Expected the malformed FOR list to be rejected.")
    )

[<Test>]
let ``loadAstFromInput relaxed syntax checking accepts compact select clauses with comma separated matches`` () =
    withTempSource "10 REPeat keyLoop\n20 SELect ON keyCode\n30 =32,200\n40 PRINT keyCode\n50 =192\n60 PRINT 0\n70 END SELect\n80 END REPeat keyLoop\n" (fun path ->
        match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
        | Error(ParseError message) -> Assert.Fail($"Expected compact SELECT comma clauses to preserve line ordering, got %s{message}")
        | Error(FileNotFound fileName) -> Assert.Fail($"Expected parsed source, got missing file %s{fileName}")
        | Ok(_, _, Program(_, lines)) -> Assert.That(lines, Is.Not.Empty)
    )

[<Test>]
let ``loadAstFromInput treats open device names as string literals`` () =
    withTempSource "10 OPEN #10,con__1\n20 OPEN #5,scr_\n" (fun path ->
        match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
        | Error err -> Assert.Fail($"Expected OPEN device literals to parse, got %A{err}")
        | Ok(_, _, Program(_, [ Line(_, Some 10, [ ChannelProcedureCall(_, "OPEN", NumberLiteral(_, _, "10"), [ StringLiteral(_, _, "\"con__1\"") ]) ])
                               ; Line(_, Some 20, [ ChannelProcedureCall(_, "OPEN", NumberLiteral(_, _, "5"), [ StringLiteral(_, _, "\"scr_\"") ]) ]) ])) -> ()
        | Ok(_, _, ast) -> Assert.Fail($"Unexpected AST for OPEN device literals: %A{ast}")
    )

[<Test>]
let ``loadAstFromInput accepts double colon empty separators in short form if bodies`` () =
    withTempSource
        "10 IF c(100,104)::c_s::inven:EXIT loop\n"
        (fun path ->
            match loadAstFromInput (testSettingsWithSyntaxChecking Rigorous path) with
            | Error err -> Assert.Fail($"Expected double colon short-form IF source to parse, got %A{err}")
            | Ok(_, _, Program(_, [ Line(_, Some 10, [ IfStmt(_, _, StatementBlock thenStmts, None) ]) ])) ->
                Assert.That(thenStmts, Has.Length.EqualTo(3))
                match thenStmts with
                | [ ProcedureCall(_, "c_s", [])
                    ProcedureCall(_, "inven", [])
                    ExitStmt(_, "loop") ] -> ()
                | other -> Assert.Fail($"Unexpected THEN statements for double-colon IF: %A{other}")
            | Ok(_, _, ast) -> Assert.Fail($"Unexpected AST for double-colon IF source: %A{ast}")
        )

[<Test>]
let ``loadAstFromInput accepts short form for with trailing end for marker`` () =
    withTempSource
        "10 FOR i=2 TO 4 : PRINT i : END FOR i\n"
        (fun path ->
            match loadAstFromInput (testSettingsWithSyntaxChecking Rigorous path) with
            | Error err -> Assert.Fail($"Expected short-form FOR with trailing END FOR to parse, got %A{err}")
            | Ok(_, _, Program(_, [ Line(_, Some 10, [ ForStmt(_, "i", [], NumberLiteral(_, _, "2"), NumberLiteral(_, _, "4"), [], None, StatementBlock bodyStmts, _) ]) ])) ->
                Assert.That(bodyStmts, Has.Length.EqualTo(1))
                match bodyStmts with
                | [ ProcedureCall(_, "PRINT", [ Identifier(_, _, "i") ]) ] -> ()
                | other -> Assert.Fail($"Unexpected short-form FOR body with trailing END FOR: %A{other}")
            | Ok(_, _, ast) -> Assert.Fail($"Unexpected AST for short-form FOR with trailing END FOR: %A{ast}")
        )

[<Test>]
let ``loadAstFromInput accepts short form for with empty body and trailing end for marker`` () =
    withTempSource
        "10 FOR i=1 TO 120 : END FOR i\n"
        (fun path ->
            match loadAstFromInput (testSettingsWithSyntaxChecking Rigorous path) with
            | Error err -> Assert.Fail($"Expected empty short-form FOR with trailing END FOR to parse, got %A{err}")
            | Ok(_, _, Program(_, [ Line(_, Some 10, [ ForStmt(_, "i", [], NumberLiteral(_, _, "1"), NumberLiteral(_, _, "120"), [], None, StatementBlock bodyStmts, _) ]) ])) ->
                Assert.That(bodyStmts, Is.Empty)
            | Ok(_, _, ast) -> Assert.Fail($"Unexpected AST for empty short-form FOR with trailing END FOR: %A{ast}")
        )

// As on the QL, a loop with statements on its line ends there, whatever NEXT comes later.
[<Test>]
let ``loadAstFromInput ends a for loop with the line that has its statements`` () =
    withTempSource
        "10 DEFine PROCedure demo\n20 FOR n=1 TO 3:PRINT n\n30 PRINT n+10\n40 NEXT n\n50 END DEFine\n"
        (fun path ->
            match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
            | Error err -> Assert.Fail($"Expected numbered FOR/NEXT source to parse, got %A{err}")
            | Ok(_, _, Program(_, [ Line(_, Some 10, [ ProcedureDef(_, "demo", _, body, _, _) ]) ])) ->
                match body with
                | [ Line(_, Some 20, [ ForStmt(_, "n", [], NumberLiteral(_, _, "1"), NumberLiteral(_, _, "3"), [], None, StatementBlock [ ProcedureCall(_, "PRINT", _) ], _) ])
                    Line(_, Some 30, [ ProcedureCall(_, "PRINT", _) ])
                    Line(_, Some 40, [ NextStmt _ ]) ] -> ()
                | other -> Assert.Fail($"Unexpected AST for a FOR on one line: %A{other}")
            | Ok(_, _, ast) -> Assert.Fail($"Unexpected AST root for a FOR on one line: %A{ast}")
        )

// The outer of two loops on a line goes on to its own NEXT.
[<Test>]
let ``loadAstFromInput nests the lines up to the next of the outer of two loops on a line`` () =
    withTempSource
        "20 FOR n=1 TO 3:FOR m=1 TO 2:PRINT n;m\n30 PRINT n+10\n40 NEXT n:PRINT 1\n"
        (fun path ->
            match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
            | Error err -> Assert.Fail($"Expected two loops on a line to parse, got %A{err}")
            | Ok(_, _, Program(_, lines)) ->
                match lines with
                | [ Line(_, Some 20, [ ForStmt(_, "n", _, _, _, _, _, LineBlock loopLines, _) ]); Line(_, None, [ ProcedureCall(_, "PRINT", _) ]) ] ->
                    (match loopLines with
                     | [ Line(_, None, [ ForStmt(_, "m", _, _, _, _, _, _, _) ]); Line(_, Some 30, [ ProcedureCall _ ]); Line(_, Some 40, []) ] -> ()
                     | other -> Assert.Fail($"Unexpected lines in the outer loop: %A{other}"))
                | other -> Assert.Fail($"Unexpected AST for two loops on a line: %A{other}")
        )

[<Test>]
let ``runSemanticAnalysis accepts numbered for next loops normalized by pipeline`` () =
    withTempSource
        "10 DEFine PROCedure demo\n20 FOR n=1 TO 3:PRINT n\n30 PRINT n+10\n40 NEXT n\n50 END DEFine\n"
        (fun path ->
            match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
            | Error err -> Assert.Fail($"Expected numbered FOR/NEXT source to parse, got %A{err}")
            | Ok(_, _, ast) ->
                let analyzed = runSemanticAnalysis ast
                Assert.That(analyzed.Errors |> List.filter (fun message -> message.Contains("Loop control target")), Is.Empty)
        )

[<Test>]
let ``loadAstFromInput expands chained end if closers on one numbered line`` () =
    withTempSource
        "12510 REPeat lp\n12514 IF Invalid_Address(link_ptr)\n12518 para_base = ALLOCATION(comms_area_sz,0,0)\n12546 EXIT lp : END IF\n12550 work_ptr = PEEK_L(4+link_ptr)\n12554 IF NOT Invalid_Address(work_ptr)\n12558 IF PEEK$(work_ptr+2,20) = watermark$\n12566 IF work_ptr > 0\n12570 IF PEEK_W(work_ptr) = 999\n12578 POKE_L work_ptr, 0\n12582 END IF : END IF\n12586 para_base = link_ptr : EXIT lp\n12590 END IF : END IF\n12594 prior_link = link_ptr\n12598 link_ptr = PEEK_L(link_ptr)\n12602 END REPeat lp\n"
        (fun path ->
            match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
            | Error err -> Assert.Fail($"Expected chained END IF source to parse, got %A{err}")
            | Ok(_, _, Program(_, lines)) -> Assert.That(lines, Is.Not.Empty))

[<Test>]
let ``loadAstFromInput expands numbered else lines with inline body and chained end if closers`` () =
    withTempSource
        "12718 IF OPTION_CMD$<>\"*\"\n12702 prog$ = OPTION_CMD$\n12706 IF LEN(prog$)>31:prog$=prog$(1 TO 31)\n12710 ELSE : restart_flag = 1 : END IF : END IF\n12714 i=buffer_size%\n"
        (fun path ->
            match loadAstFromInput (testSettingsWithSyntaxChecking Relaxed path) with
            | Error err -> Assert.Fail($"Expected numbered ELSE inline-body source to parse, got %A{err}")
            | Ok(_, _, Program(_, lines)) -> Assert.That(lines, Is.Not.Empty))


let private executeNumberedProgram source =
    withTempSource source (fun path ->
        let unwrap = function Ok value -> value | Error problem -> failwithf "%A" problem
        let _, _, ast = loadAstFromInput (testSettingsWithSyntaxChecking Rigorous path) |> unwrap
        let state = runSemanticAnalysis ast
        Assert.That(state.Errors, Is.Empty)
        let hir = runHirLowering state |> unwrap
        let _, executable = generateTurboExecutableFromLoweredHirWithRegisterAllocation HirTurboOptimizer.defaultOptions true true state "test" hir |> unwrap
        let result = SBTests.TurboExecutionHarness.run 1000000L (TurboCodegen.executableFile executable)
        Assert.That(result.ExitCode, Is.Zero)
        result.Output)

[<TestCase(1, "true\n")>]
[<TestCase(0, "false\n")>]
let ``a mid-line ELSE has one address for its BASIC line`` (flag: int, expected: string) =
    let source = $"100 x={flag}\n110 IF x=1\n120 GO TO 140\n130 PRINT \"wrong\"\n140 PRINT \"true\": ELSE : PRINT \"false\"\n150 END IF\n160 STOP\n"
    Assert.That(executeNumberedProgram source, Is.EqualTo(expected))

[<Test>]
let ``DEBUG declarations in remarks and text leave conditional compilation active`` () =
    let source = "10 REMark DEFine PROCedure DEBUG\n20 a$=\": DEFine FuNction DEBUG\"\n30 DEBUG 1\n40 NOSUCH_KEYWORD 5\n50 DEBUG 0\n60 PRINT \"ok\"\n70 STOP\n"
    Assert.That(executeNumberedProgram source, Is.EqualTo("ok\n"))

[<Test>]
let ``an abbreviated DEBUG procedure declaration keeps its calls`` () =
    let source = "10 DEBUG 1\n20 PRINT \"after\"\n30 STOP\n40 DEF PROC DEBUG(n)\n50 PRINT n\n60 END DEF\n"
    Assert.That(executeNumberedProgram source, Is.EqualTo("1\nafter\n"))

[<TestCase("10 remark_1=5:PRINT remark_1\n", "5\n")>]
[<TestCase("10 n=0\n20 REPeat remarkLoop\n30 n=n+1:IF n=3 THEN EXIT remarkLoop\n40 END REPeat remarkLoop\n50 PRINT n\n", "3\n")>]
[<TestCase("10 x=0\n20 IF x\n30 remarkA=1:ELSE :remarkA=2\n40 END IF\n50 PRINT remarkA\n", "2\n")>]
// The IF is never closed, so the block check runs; the short FOR must not count as an open one.
[<TestCase("10 FOR j=1 TO 2\n20 FOR i=1 TO 3:remaining=i\n30 PRINT remaining\n40 IF j=1\n50 PRINT \"one\"\n60 END FOR j\n", "3\none\n3\n")>]
[<TestCase("10 FOR j=1 TO 2\n20 FOR i=1 TO 3:REMark count\n30 PRINT i\n40 IF i=3\n50 PRINT \"three\"\n60 END IF\n70 END FOR i\n80 END FOR j\n", "1\n2\n3\nthree\n1\n2\n3\nthree\n")>]
let ``names that begin with REM run as ordinary statements`` (source: string) (expected: string) =
    Assert.That(executeNumberedProgram source, Is.EqualTo expected)

[<Test>]
let ``a function in a target's index takes a whole array`` () =
    let source =
        String.concat "\n"
            [ "10 DIM n$(3,5),k(3)"
              "20 n$(1)=\"xy\":n$(2)=\"ab\":n$(3)=\"cd\""
              "30 k(find(\"ab\",n$,3))=5:n$(find(\"cd\",n$,3))=\"zz\""
              "40 READ k(find(\"ab\",n$,3)+1)"
              "50 PRINT k(2);\" \";k(3);\" \";n$(3)"
              "60 DATA 4"
              "70 STOP"
              "80 REFERENCE b$(0,0)"
              "90 DEFine FuNction find(w$,b$,n)"
              "100 LOCal i"
              "110 FOR i=1 TO n:IF b$(i)=w$:RETurn i"
              "120 RETurn 0"
              "130 END DEFine"
              "" ]
    Assert.That(executeNumberedProgram source, Is.EqualTo "5 4 zz\n")

[<Test>]
let ``a FOR list runs its values and ranges in order`` () =
    let source = "10 FOR i=1 TO 3,7,10 TO 6 STEP -2,20\n20 PRINT i\n30 END FOR i\n"
    Assert.That(executeNumberedProgram source, Is.EqualTo("1\n2\n3\n7\n10\n8\n6\n20\n"))

[<Test>]
let ``a string literal can be sliced`` () =
    let source = "10 PRINT \"JanFebMar\"(4 TO 6)\n20 PRINT \"abcdef\"(3)\n30 a$=\"abcdef\":PRINT a$( TO 2);a$(5 TO )\n"
    Assert.That(executeNumberedProgram source, Is.EqualTo("Feb\nc\nabef\n"))

[<Test>]
let ``short SELect forms test the value on the SELect line`` () =
    let source = "10 j=8\n20 SELect ON j=0,8,32:PRINT \"hit\"\n30 SELect ON j:=1:PRINT \"one\":=8:PRINT \"eight\"\n40 SELect ON j=1:PRINT \"wrong\"\n50 PRINT \"end\"\n"
    Assert.That(executeNumberedProgram source, Is.EqualTo("hit\neight\nend\n"))

[<Test>]
let ``an empty THEN still runs the ELSE part`` () =
    let source = "10 a=0\n20 IF a THEN PRINT \"t\":ELSE PRINT \"f\"\n30 IF a: ELSE PRINT \"e\"\n40 IF a THEN ELSE PRINT \"g\"\n"
    Assert.That(executeNumberedProgram source, Is.EqualTo("f\ne\ng\n"))

[<Test>]
let ``a one-line DEFine called with a channel gets the channel as its first argument`` () =
    let source = "10 pp #1\n20 STOP\n30 DEFine PROCedure pp(ch):PRINT ch:END DEFine\n"
    Assert.That(executeNumberedProgram source, Is.EqualTo("1\n"))

[<Test>]
let ``RUN restarts the program and RUN n goes to line n`` () =
    let source = "10 n=n+1:PRINT n\n20 IF n<2:RUN\n30 IF n<4:RUN 10\n"
    Assert.That(executeNumberedProgram source, Is.EqualTo("1\n2\n3\n4\n"))

[<Test>]
let ``a line SB cannot read stops the compile`` () =
    withTempSource "10 PRINT 1\n20 PRINT (2\n" (fun path ->
        match loadProgramFromInput (testSettingsWithSyntaxChecking Relaxed path) with
        | Ok _ -> Assert.Fail("Expected the unreadable line to be an error")
        | Error problem -> Assert.That($"%A{problem}", Does.Contain("line 20 (2:11): no viable alternative")))

[<Test>]
let ``syntax errors are reported without the line order errors their recovery causes`` () =
    // Recovering from "STEP 3" leaves a line numbered 3 after line 30.
    withTempSource "10 PRINT 1\n20 PRINT (2\n30 FOR i=1,2 STEP 3:PRINT i\n" (fun path ->
        match loadProgramFromInput (testSettingsWithSyntaxChecking Relaxed path) with
        | Ok _ -> Assert.Fail("Expected the unreadable lines to be errors")
        | Error problem ->
            let message = $"%A{problem}"
            Assert.That(message, Does.Contain("line 20 (2:11): no viable alternative"))
            Assert.That(message, Does.Contain("line 30 (3:13): extraneous input 'STEP'"))
            Assert.That(message, Does.Not.Contain("Out-of-sequence")))
