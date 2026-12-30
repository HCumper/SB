module SBRuntimeTests.InterpreterControlFlowTests

open NUnit.Framework

open SyntaxAst
open Interpreter
open SBRuntimeTests.TestSupport

[<Test>]
let ``interpreter executes for loops`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "sum", num "0") ])
              Line(
                pos,
                Some 20,
                [ ForStmt(
                    pos,
                    "i",
                    [],
                    num "1",
                    num "3",
                    [],
                    None,
                    StatementBlock [ Assignment(pos, id "sum", binary "+" (id "sum") (id "i")) ],
                    None) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ id "sum" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("6"))

[<Test>]
let ``interpreter executes for sequence loops`` () =
    let ast =
        Program(
            pos,
            [ Line(
                pos,
                Some 10,
                [ ForStmt(
                    pos,
                    "x",
                    [ num "1"; num "2" ],
                    num "5",
                    num "7",
                    [ num "9" ],
                    None,
                    StatementBlock [ ProcedureCall(pos, "PRINT", [ id "x" ]) ],
                    None) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("1|2|5|6|7|9"))

[<Test>]
let ``interpreter goto jumps to numbered line target`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ GotoStmt(pos, num "30") ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ str "\"wrong\"" ]) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ str "\"right\"" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("right"))

[<Test>]
let ``interpreter backward goto can iterate without growing the runtime stack`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "count", num "0") ])
              Line(pos, Some 20, [ Assignment(pos, id "count", binary "+" (id "count") (num "1")) ])
              Line(
                pos,
                Some 30,
                [ IfStmt(
                    pos,
                    binary "<" (id "count") (num "5000"),
                    LineBlock [ Line(pos, Some 35, [ GotoStmt(pos, num "20") ]) ],
                    None) ])
              Line(pos, Some 40, [ ProcedureCall(pos, "PRINT", [ id "count" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("5000"))

[<Test>]
let ``interpreter not treats minus one qualification flag as false when negated`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "qualify", num "-1") ])
              Line(
                pos,
                Some 20,
                [ IfStmt(
                    pos,
                    mkUnaryExpr pos "NOT" (id "qualify"),
                    LineBlock [ Line(pos, Some 25, [ ProcedureCall(pos, "PRINT", [ str "\"blocked\"" ]) ]) ],
                    None) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ str "\"ok\"" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("ok"))

[<Test>]
let ``interpreter procedure call can shadow callable built in statement name`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ ProcedureCall(pos, "time", [ num "7" ]) ])
              Line(
                pos,
                Some 900,
                [ ProcedureDef(
                    pos,
                    "time",
                    [ "type" ],
                    [ Line(pos, Some 910, [ ProcedureCall(pos, "PRINT", [ id "type" ]) ]) ],
                    None, None) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("7"))

[<Test>]
let ``interpreter gosub returns to following statement`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ GosubStmt(pos, num "100") ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ str "\"after\"" ]) ])
              Line(pos, Some 30, [ GotoStmt(pos, num "200") ])
              Line(pos, Some 100, [ ProcedureCall(pos, "PRINT", [ str "\"sub\"" ]) ])
              Line(pos, Some 110, [ ReturnStmt(pos, None) ])
              Line(pos, Some 200, [ Remark(pos, "done") ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("sub|after"))

[<Test>]
let ``interpreter nested gosub returns in stack order`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ GosubStmt(pos, num "100") ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ str "\"done\"" ]) ])
              Line(pos, Some 30, [ GotoStmt(pos, num "300") ])
              Line(pos, Some 100, [ ProcedureCall(pos, "PRINT", [ str "\"outer\"" ]) ])
              Line(pos, Some 110, [ GosubStmt(pos, num "200") ])
              Line(pos, Some 120, [ ReturnStmt(pos, None) ])
              Line(pos, Some 200, [ ProcedureCall(pos, "PRINT", [ str "\"inner\"" ]) ])
              Line(pos, Some 210, [ ReturnStmt(pos, None) ])
              Line(pos, Some 300, [ Remark(pos, "done") ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("outer|inner|done"))

[<Test>]
let ``interpreter return without active gosub reports runtime error`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ ReturnStmt(pos, None) ]) ])

    let hir = lowerProgram ast

    interpretProgramWithOptions defaultRuntimeOptions hir
    |> assertRuntimeError EscapedReturn
    |> ignore

[<TestCase(true, 15, "20|30", TestName = "interpreter goto a missing line goes to the next one")>]
[<TestCase(true, 999, "", TestName = "interpreter goto past the last line ends the program")>]
[<TestCase(false, 25, "30", TestName = "interpreter gosub a missing line goes to the next one")>]
[<TestCase(false, 999, "", TestName = "interpreter gosub past the last line ends the program")>]
let ``interpreter jumps to missing lines`` (isGoto: bool) (target: int) (expected: string) =
    let jump = if isGoto then GotoStmt(pos, num (string target)) else GosubStmt(pos, num (string target))
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ jump ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ str "\"20\"" ]) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ str "\"30\"" ]); ProcedureCall(pos, "STOP", []) ]) ])

    Assert.That(String.concat "|" (runProgram ast), Is.EqualTo expected)

[<TestCase(true)>]
[<TestCase(false)>]
let ``interpreter jump into a procedure reports runtime error`` (isGoto: bool) =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ if isGoto then GotoStmt(pos, num "30") else GosubStmt(pos, num "30") ])
              Line(pos, Some 20, [ ProcedureDef(pos, "P", [], [ Line(pos, Some 30, [ Remark(pos, "in P") ]) ], None, Some 40) ]) ])

    interpretProgramWithOptions defaultRuntimeOptions (lowerProgram ast)
    |> assertRuntimeError (if isGoto then MissingGotoTarget else MissingGosubTarget)
    |> ignore

[<Test>]
let ``interpreter on goto selects target by one based index`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ OnGotoStmt(pos, num "2", [ num "100"; num "200"; num "300" ]) ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ str "\"wrong\"" ]) ])
              Line(pos, Some 100, [ ProcedureCall(pos, "PRINT", [ str "\"one\"" ]) ])
              Line(pos, Some 110, [ GotoStmt(pos, num "400") ])
              Line(pos, Some 200, [ ProcedureCall(pos, "PRINT", [ str "\"two\"" ]) ])
              Line(pos, Some 210, [ GotoStmt(pos, num "400") ])
              Line(pos, Some 300, [ ProcedureCall(pos, "PRINT", [ str "\"three\"" ]) ])
              Line(pos, Some 400, [ Remark(pos, "done") ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("two"))

[<TestCase(true, "0")>]
[<TestCase(true, "3")>]
[<TestCase(false, "0")>]
[<TestCase(false, "3")>]
let ``interpreter on goto and on gosub report a selector outside their list`` (isGoto: bool) (selector: string) =
    let targets = [ num "100"; num "200" ]
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ if isGoto then OnGotoStmt(pos, num selector, targets) else OnGosubStmt(pos, num selector, targets) ])
              Line(pos, Some 100, [ ProcedureCall(pos, "PRINT", [ str "\"wrong\"" ]) ])
              Line(pos, Some 200, [ ProcedureCall(pos, "PRINT", [ str "\"wrong\"" ]) ]) ])

    interpretProgramWithOptions defaultRuntimeOptions (lowerProgram ast)
    |> assertRuntimeError OutOfRange
    |> ignore

[<Test>]
let ``interpreter on gosub selects target and returns to caller flow`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ OnGosubStmt(pos, num "2", [ num "100"; num "200" ]) ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ str "\"after\"" ]) ])
              Line(pos, Some 30, [ GotoStmt(pos, num "300") ])
              Line(pos, Some 100, [ ProcedureCall(pos, "PRINT", [ str "\"one\"" ]) ])
              Line(pos, Some 110, [ ReturnStmt(pos, None) ])
              Line(pos, Some 200, [ ProcedureCall(pos, "PRINT", [ str "\"two\"" ]) ])
              Line(pos, Some 210, [ ReturnStmt(pos, None) ])
              Line(pos, Some 300, [ Remark(pos, "done") ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("two|after"))

[<Test>]
let ``interpreter goto can jump out of for body`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "count", num "0") ])
              Line(
                pos,
                Some 20,
                [ ForStmt(
                    pos,
                    "i",
                    [],
                    num "1",
                    num "3",
                    [],
                    None,
                    LineBlock
                        [ Line(pos, Some 30, [ Assignment(pos, id "count", binary "+" (id "count") (num "1")) ])
                          Line(pos, Some 40, [ GotoStmt(pos, num "100") ]) ],
                    None) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ str "\"wrong\"" ]) ])
              Line(pos, Some 100, [ ProcedureCall(pos, "PRINT", [ id "count" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("1"))

[<Test>]
let ``interpreter goto can jump into for body line block`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "count", num "0") ])
              Line(pos, Some 15, [ GotoStmt(pos, num "30") ])
              Line(
                pos,
                Some 20,
                [ ForStmt(
                    pos,
                    "i",
                    [],
                    num "1",
                    num "1",
                    [],
                    None,
                    LineBlock
                        [ Line(pos, Some 30, [ Assignment(pos, id "count", binary "+" (id "count") (num "1")) ])
                          Line(pos, Some 40, [ GotoStmt(pos, num "50") ]) ],
                    None) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ id "count" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("1"))

[<Test>]
let ``interpreter gosub from for body returns and loop continues`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "sum", num "0") ])
              Line(
                pos,
                Some 20,
                [ ForStmt(
                    pos,
                    "i",
                    [],
                    num "1",
                    num "2",
                    [],
                    None,
                    LineBlock
                        [ Line(pos, Some 30, [ GosubStmt(pos, num "100") ])
                          Line(pos, Some 40, [ Assignment(pos, id "sum", binary "+" (id "sum") (num "10")) ]) ],
                    None) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ id "sum" ]) ])
              Line(pos, Some 60, [ GotoStmt(pos, num "200") ])
              Line(pos, Some 100, [ Assignment(pos, id "sum", binary "+" (id "sum") (id "i")) ])
              Line(pos, Some 110, [ ReturnStmt(pos, None) ])
              Line(pos, Some 200, [ Remark(pos, "done") ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("23"))

[<Test>]
let ``interpreter goto can jump out of repeat body`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "count", num "0") ])
              Line(
                pos,
                Some 20,
                [ RepeatStmt(
                    pos,
                    "loop",
                    LineBlock
                        [ Line(pos, Some 30, [ Assignment(pos, id "count", binary "+" (id "count") (num "1")) ])
                          Line(pos, Some 40, [ GotoStmt(pos, num "100") ]) ],
                    None) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ str "\"wrong\"" ]) ])
              Line(pos, Some 100, [ ProcedureCall(pos, "PRINT", [ id "count" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("1"))

[<Test>]
let ``interpreter goto can jump into repeat body line block`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "count", num "0") ])
              Line(pos, Some 15, [ GotoStmt(pos, num "30") ])
              Line(
                pos,
                Some 20,
                [ RepeatStmt(
                    pos,
                    "loop",
                    LineBlock
                        [ Line(pos, Some 30, [ Assignment(pos, id "count", binary "+" (id "count") (num "1")) ])
                          Line(pos, Some 40, [ GotoStmt(pos, num "50") ]) ],
                    None) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ id "count" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("1"))

[<Test>]
let ``interpreter gosub from repeat body returns and loop can exit`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "count", num "0") ])
              Line(
                pos,
                Some 20,
                [ RepeatStmt(
                    pos,
                    "loop",
                    LineBlock
                        [ Line(pos, Some 30, [ GosubStmt(pos, num "100") ])
                          Line(pos, Some 40, [ ExitStmt(pos, "loop") ]) ],
                    None) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ id "count" ]) ])
              Line(pos, Some 60, [ GotoStmt(pos, num "200") ])
              Line(pos, Some 100, [ Assignment(pos, id "count", binary "+" (id "count") (num "1")) ])
              Line(pos, Some 110, [ ReturnStmt(pos, None) ])
              Line(pos, Some 200, [ Remark(pos, "done") ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("1"))

[<Test>]
let ``interpreter goto can jump into if line block`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "count", num "0") ])
              Line(pos, Some 15, [ GotoStmt(pos, num "30") ])
              Line(
                pos,
                Some 20,
                [ IfStmt(
                    pos,
                    num "1",
                    LineBlock [ Line(pos, Some 30, [ Assignment(pos, id "count", num "7") ]) ],
                    Some(LineBlock [ Line(pos, Some 40, [ Assignment(pos, id "count", num "9") ]) ])) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ id "count" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("7"))

[<Test>]
let ``interpreter goto can jump out of if line block`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "count", num "0") ])
              Line(
                pos,
                Some 20,
                [ IfStmt(
                    pos,
                    num "1",
                    LineBlock
                        [ Line(pos, Some 30, [ Assignment(pos, id "count", num "1") ])
                          Line(pos, Some 40, [ GotoStmt(pos, num "100") ]) ],
                    None) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ str "\"wrong\"" ]) ])
              Line(pos, Some 100, [ ProcedureCall(pos, "PRINT", [ id "count" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("1"))

[<Test>]
let ``interpreter gosub from if body returns to branch flow`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "count", num "0") ])
              Line(
                pos,
                Some 20,
                [ IfStmt(
                    pos,
                    num "1",
                    LineBlock
                        [ Line(pos, Some 30, [ GosubStmt(pos, num "100") ])
                          Line(pos, Some 40, [ Assignment(pos, id "count", binary "+" (id "count") (num "10")) ]) ],
                    None) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ id "count" ]) ])
              Line(pos, Some 60, [ GotoStmt(pos, num "200") ])
              Line(pos, Some 100, [ Assignment(pos, id "count", binary "+" (id "count") (num "1")) ])
              Line(pos, Some 110, [ ReturnStmt(pos, None) ])
              Line(pos, Some 200, [ Remark(pos, "done") ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("11"))

[<Test>]
let ``interpreter return after goto inside gosub still returns to caller`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ GosubStmt(pos, num "100") ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ str "\"after\"" ]) ])
              Line(pos, Some 30, [ GotoStmt(pos, num "300") ])
              Line(pos, Some 100, [ ProcedureCall(pos, "PRINT", [ str "\"sub\"" ]) ])
              Line(pos, Some 110, [ GotoStmt(pos, num "120") ])
              Line(pos, Some 120, [ ReturnStmt(pos, None) ])
              Line(pos, Some 300, [ Remark(pos, "done") ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("sub|after"))

[<Test>]
let ``interpreter goto to end define line exits the routine`` () =
    let ast =
        Program(
            pos,
            [ Line(
                pos,
                Some 10,
                [ ProcedureDef(
                    pos,
                    "water",
                    [],
                    [ Line(pos, Some 1920, [ Assignment(pos, id "x", num "1") ])
                      Line(pos, Some 1950, [ GotoStmt(pos, num "1970") ])
                      Line(pos, Some 1960, [ Assignment(pos, id "x", num "2") ]) ],
                    None,
                    Some 1970) ])
              Line(pos, Some 20, [ ProcedureCall(pos, "water", []) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ num "42" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("42"))

/// Runs source through the whole pipeline, as LOAD does, then the interpreter.
let private runSourceWithInput (inputs: string list) (source: string) =
    let path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), $"{System.Guid.NewGuid():N}.bas")
    System.IO.File.WriteAllText(path, source)
    try
        match CompilerPipeline.loadRuntimeProgram CompilerPipeline.Relaxed false (Serilog.LoggerConfiguration().CreateLogger()) path with
        | Result.Ok loaded -> runProgramWithInput inputs loaded.Ast
        | Result.Error error -> Assert.Fail($"Loading failed: {error}"); []
    finally
        System.IO.File.Delete path

let private runSource source = runSourceWithInput [] source

[<Test>]
let ``FuNction and LOCal may be shortened to FN and LOC`` () =
    let output = runSource "10 PRINT sq(4)\n20 p\n30 DEF FN sq(x)\n40 RETurn x*x\n50 END DEFine\n60 DEFine PROCedure p\n70 LOC a$\n80 a$=\"p1\":PRINT a$\n90 END DEFine\n"
    Assert.That(String.concat "|" output, Is.EqualTo("16|p1"))

[<Test>]
let ``a backslash after INPUT is a newline before its prompt, not a channel`` () =
    let output = runSourceWithInput [ "Bob" ] "10 INPUT\\\"Name? \";a$\n20 PRINT a$\n"
    Assert.That(List.last output, Is.EqualTo("Bob"))

[<Test>]
let ``a name with no suffix holds a floating point value`` () =
    Assert.That(String.concat "|" (runSource "10 n=1:n=n/2:PRINT n\n"), Is.EqualTo(".5"))

// The QL writes numbers in up to 7 digits, without a leading 0 (RuntimeValues.formatNumber),
// and puts nothing between items after ';'.
[<Test>]
let ``PRINT writes numbers as the QL does`` () =
    let output = runSource "10 a=1 : k=1\n20 PRINT a/3;\" \";1E6*a;\" \";-a/2\n30 PRINT \"k\";k;\"/\";k+.25\n40 b$=a/4 : PRINT b$;LEN(b$)\n"
    Assert.That(String.concat "|" output, Is.EqualTo(".3333333 1E6 -.5|k1/1.25|.253"))

[<Test>]
let ``a string is converted where a number is expected`` () =
    let output = runSource "10 PRINT ABS(\"-7\")\n20 s=0:FOR i=1 TO \"3\":s=s+i\n30 PRINT s\n"
    Assert.That(String.concat "|" output, Is.EqualTo("7|6"))

// SuperBASIC passes a variable by reference, so a call can create the variable it sets.
[<Test>]
let ``a variable first set through a procedure argument is created`` () =
    let output = runSource "10 p e:PRINT e\n20 DEFine PROCedure p(x)\n30 x=3\n40 END DEFine\n"
    Assert.That(String.concat "|" output, Is.EqualTo("3"))

[<Test>]
let ``LOCal of a parameter keeps the value passed`` () =
    let output = runSource "10 correct 5\n20 DEFine PROCedure correct(x)\n30 LOCal x\n40 PRINT x\n50 END DEFine\n"
    Assert.That(String.concat "|" output, Is.EqualTo("5"))

[<Test>]
let ``lines out of order run in number order, as LOAD puts them`` () =
    Assert.That(String.concat "|" (runSource "20 PRINT 2\n10 PRINT 1\n30 PRINT 3\n"), Is.EqualTo("1|2|3"))

// Turbo closes an unfinished block where its parser would, and ignores a spare END or ELSE.
[<Test>]
let ``END DEFine closes an IF left open`` () =
    let output = runSource "10 PRINT f(3):PRINT f(1)\n20 DEFine FuNction f(j)\n30 IF j>2 THEN\n40 RETurn 1\n50 ELSE : RETurn 0\n60 END DEFine\n"
    Assert.That(String.concat "|" output, Is.EqualTo("1|0"))

[<Test>]
let ``a spare END IF or ELSE is ignored`` () =
    let output = runSource "10 PRINT \"a\"\n20 END IF\n30 IF 1 THEN PRINT \"b\"\n40 ELSE : PRINT \"c\"\n50 END IF\n60 PRINT \"d\"\n"
    Assert.That(String.concat "|" output, Is.EqualTo("a|b|c|d"))

[<Test>]
let ``END FOR inside an unfinished IF ends that pass of the loop`` () =
    let output = runSource "10 FOR i=1 TO 3\n20 IF i<3 THEN\n30 PRINT i\n40 END FOR i\n50 PRINT \"done\"\n"
    Assert.That(String.concat "|" output, Is.EqualTo("1|2|done"))

// Turbo's WHEN_ERROR 1 is tried first; unless it RETRYs, the error passes to WHEN ERROR.
[<Test>]
let ``a WHEN_ERROR 1 handler is tried before WHEN ERROR`` () =
    let output =
        runSource "10 n=0 : z=0\n20 WHEN ERRor\n30 PRINT \"level 0\"\n40 CONTINUE\n50 END WHEN\n60 WHEN_ERROR 1\n70 n=n+1 : PRINT \"level 1\"\n80 IF n=1 THEN z=1 : RETRY\n90 END_WHEN\n100 x=1 DIV z : PRINT \"retried\"\n110 z=0 : x=1 DIV z\n120 PRINT \"end\"\n"
    Assert.That(String.concat "|" output, Is.EqualTo("level 1|retried|level 1|level 0|end"))

// Turbo's RETRY_HERE sets where RETRY resumes (lib537 retry): after it, not at the statement that failed.
[<Test>]
let ``RETRY resumes after RETRY_HERE`` () =
    let output =
        runSource "10 z=0\n20 WHEN ERRor\n30 z=1 : RETRY\n40 END WHEN\n50 RETRY_HERE : PRINT \"here\";z\n60 x=1 DIV z : PRINT \"done\"\n"
    Assert.That(String.concat "|" output, Is.EqualTo("here0|here1|done"))

// RETRY_HERE 1 sets the point of WHEN_ERROR 1's RETRY only; plain RETRY_HERE sets both.
[<Test>]
let ``RETRY in WHEN_ERROR 1 resumes after RETRY_HERE 1`` () =
    let output =
        runSource "10 z=0\n20 WHEN_ERROR 1\n30 z=1 : RETRY\n40 END_WHEN\n50 RETRY_HERE 1 : PRINT \"one\"\n60 RETRY_HERE 0 : PRINT \"zero\"\n70 x=1 DIV z : PRINT \"done\"\n"
    Assert.That(String.concat "|" output, Is.EqualTo("one|zero|one|zero|done"))

[<Test>]
let ``RETRY in a function or procedure resumes after the caller's RETRY_HERE`` () =
    let source =
        "10 WHEN ERRor\n20 PRINT \"handler\";ERNUM : z%=1 : RETRY\n30 END WHEN\n40 FOR i=1 TO 2\n50 z%=0 : RETRY_HERE\n60 PRINT \"pass\";i;\" z\";z%\n"
        + "70 IF i=1 THEN PRINT \"fn\";f(z%)\n80 IF i=2 THEN p z%\n90 END FOR i\n100 PRINT \"end\"\n"
        + "110 DEFine FuNction f(a)\n120 RETurn 10 DIV a\n130 END DEFine\n140 DEFine PROCedure p(a)\n150 LOCal q\n160 q=5 DIV a : PRINT \"proc\";q\n170 END DEFine\n"
    Assert.That(
        String.concat "|" (runSource source),
        Is.EqualTo("pass1 z0|handler-18|pass1 z1|fn10|pass2 z0|handler-18|pass2 z1|proc5|end"))

// RETRY and CONTINUE go on in the loop whose body failed.
[<Test>]
let ``RETRY and CONTINUE in a loop body go on with the loop`` () =
    let retried = runSource "10 WHEN ERRor\n20 z%=1 : RETRY\n30 END WHEN\n40 FOR i=1 TO 3\n50 z%=0 : x%=1 DIV z% : PRINT i\n60 END FOR i\n70 PRINT \"end\"\n"
    Assert.That(String.concat "|" retried, Is.EqualTo("1|2|3|end"))
    let continued = runSource "10 WHEN ERRor\n20 CONTINUE\n30 END WHEN\n40 z%=0 : FOR i=1 TO 3\n50 x%=1 DIV z% : PRINT i\n60 END FOR i\n70 PRINT \"end\"\n"
    Assert.That(String.concat "|" continued, Is.EqualTo("1|2|3|end"))

// Turbo's RETRY finds no retry point (err.nf) where the interpreter has no running block to resume.
[<Test>]
let ``RETRY resumes after a RETRY_HERE in a finished block`` () =
    let output = runSource "10 WHEN ERRor\n20 RETRY\n30 END WHEN\n40 IF 1 THEN\n50 RETRY_HERE\n60 n=n+1\n70 END IF\n80 IF n<3:x%=1 DIV 0\n90 PRINT n\n"
    Assert.That(String.concat "|" output, Is.EqualTo("3"))

[<Test>]
let ``RETRY to a RETRY_HERE in a finished routine is not found`` () =
    let path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), $"{System.Guid.NewGuid():N}.bas")
    System.IO.File.WriteAllText(path, "10 WHEN ERRor\n20 RETRY\n30 END WHEN\n40 mark\n50 x%=1 DIV 0\n60 DEFine PROCedure mark\n70 RETRY_HERE\n80 END DEFine\n")
    try
        match CompilerPipeline.loadRuntimeProgram CompilerPipeline.Relaxed false (Serilog.LoggerConfiguration().CreateLogger()) path with
        | Result.Ok loaded -> interpretProgram (lowerProgram loaded.Ast) |> assertRuntimeError RetryPointNotFound |> ignore
        | Result.Error error -> Assert.Fail($"Loading failed: {error}")
    finally
        System.IO.File.Delete path

[<Test>]
let ``DIV by zero is an overflow error`` () =
    let path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), $"{System.Guid.NewGuid():N}.bas")
    System.IO.File.WriteAllText(path, "10 PRINT 7 DIV 0\n")
    try
        match CompilerPipeline.loadRuntimeProgram CompilerPipeline.Relaxed false (Serilog.LoggerConfiguration().CreateLogger()) path with
        | Result.Ok loaded -> interpretProgram (lowerProgram loaded.Ast) |> assertRuntimeError Overflow |> ignore
        | Result.Error error -> Assert.Fail($"Loading failed: {error}")
    finally
        System.IO.File.Delete path

// SuperBASIC skips over a definition among a loop's lines; the routine is the program's.
[<Test>]
let ``a routine defined inside a loop can be called`` () =
    let output = runSource "10 n=0\n20 REPeat loop\n30 n=n+1:show\n40 DEFine PROCedure show\n50 PRINT n\n60 END DEFine\n70 IF n=3:EXIT loop\n80 END REPeat loop\n90 PRINT \"done\"\n"
    Assert.That(String.concat "|" output, Is.EqualTo("1|2|3|done"))

// A slice has no storage of its own, so it goes to a procedure as a value.
[<Test>]
let ``a slice is passed to a procedure as a value`` () =
    let output = runSource "10 d$=\"2026-12-21\" : DIM a$(2,10) : a$(1)=\"abcdef\"\n20 word d$(1 TO 4) : show a$(1,2 TO 4) : show d$(9 TO)\n30 DEFine PROCedure word(n)\n40 PRINT n+1\n50 END DEFine\n60 DEFine PROCedure show(s$)\n70 PRINT s$\n80 END DEFine\n"
    Assert.That(String.concat "|" output, Is.EqualTo("2027|bcd|21"))
