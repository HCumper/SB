module SBRuntimeTests.InterpreterBuiltInTests

open System
open Antlr4.Runtime
open NUnit.Framework

open SyntaxAst
open CompilerPipeline
open Interpreter
open ParseTreeVisitor
open SBRuntime
open SBRuntimeTests.TestSupport

module H = HIR

let private parseProgram (source: string) =
    let inputStream = AntlrInputStream(source)
    let lexer = CompilerPipeline.createLexer inputStream
    let tokenStream = CommonTokenStream(lexer)
    let parser = SBParser(tokenStream)

    parser.program()
    |> convertTreeToAst
    |> List.head

[<Test>]
let ``interpreter evaluates arithmetic and print`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "x", binary "+" (num "1") (num "2")) ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ id "x" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("3"))

[<Test>]
let ``interpreter coerces string assignment into typed real target`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "total", num "0.5") ])
              Line(pos, Some 20, [ Assignment(pos, id "total", str "\"3.25\"") ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ binary "+" (id "total") (num "1") ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("4.25"))

[<Test>]
let ``interpreter coerces numeric assignment into typed string target`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "name$", binary "+" (num "1") (num "2")) ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ id "name$" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("3"))

[<Test>]
let ``interpreter print backslash separator starts a new line and single quoted strings are not printed with quotes`` () =
    let ast =
        parseProgram "10 PRINT 'The object'\\'continues'\n"

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("The object\ncontinues"))

[<Test>]
let ``interpreter calls user functions`` () =
    let ast =
        Program(
            pos,
            [ Line(
                pos,
                Some 10,
                [ FunctionDef(
                    pos,
                    "add1",
                    [ "a" ],
                    [ Line(pos, Some 100, [ ReturnStmt(pos, Some(binary "+" (id "a") (num "1"))) ]) ],
                    None, None) ])
              Line(pos, Some 20, [ Assignment(pos, id "x", call "add1" [ num "3" ]) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ id "x" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("4"))

[<Test>]
let ``interpreter built in numeric functions preserve real results`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a", call "ABS" [ num "-1.5" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "b", call "INT" [ num "3.9" ]) ])
              Line(pos, Some 30, [ Assignment(pos, id "c", call "ROUND" [ num "3.4" ]) ])
              Line(pos, Some 40, [ ProcedureCall(pos, "PRINT", [ id "a"; id "b"; id "c" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("1.533"))

[<Test>]
let ``interpreter val parses numeric text and returns zero for non numeric text`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a", call "VAL" [ str "\"12.5\"" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "b", call "VAL" [ str "\"nope\"" ]) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ id "a"; id "b" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("12.50"))

[<Test>]
let ``interpreter instr returns one based position and zero when not found`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a", binary "INSTR" (str "\"na\"") (str "\"banana\"")) ])
              Line(pos, Some 20, [ Assignment(pos, id "b", binary "INSTR" (str "\"zz\"") (str "\"banana\"")) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ id "a"; id "b" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("30"))

[<Test>]
let ``runtime instr callable built in returns one based position`` () =
    match BuiltInFunctions.evaluate "INSTR" true (fun () -> DateTime.UnixEpoch) (fun () -> Random(1234)) (fun _ -> None) (fun () -> None) ignore (fun _ -> 0) (fun _ -> false) false [ RuntimeValues.ofString "na"; RuntimeValues.ofString "banana" ] with
    | Result.Ok(Numeric(IntNumber number)) -> Assert.That(number, Is.EqualTo(3))
    | Result.Ok other -> Assert.Fail($"Expected INSTR to return int, got %A{other}")
    | Result.Error err -> Assert.Fail($"Expected INSTR to succeed, got %A{err}")

[<Test>]
let ``interpreter left and right clamp lengths to string bounds`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a$", call "LEFT$" [ str "\"abc\""; num "5" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "b$", call "RIGHT$" [ str "\"abc\""; num "-1" ]) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ id "a$"; id "b$" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("abc"))

[<Test>]
let ``interpreter date uses runtime clock`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "d", call "DATE" []) ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ id "d" ]) ]) ])

    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> None
                    KeyAvailable = fun () -> false
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                }
            Clock = fun () -> DateTime(2024, 1, 2, 3, 4, 5, DateTimeKind.Utc) }

    let hir = lowerProgram ast
    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo("1.988161E9"))

[<Test>]
let ``interpreter date string built ins support zero argument forms`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "d$", call "DATE$" []) ])
              Line(pos, Some 20, [ Assignment(pos, id "e$", call "DAY$" []) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ id "d$"; id "e$" ]) ]) ])

    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> None
                    KeyAvailable = fun () -> false
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                }
            Clock = fun () -> DateTime(2024, 1, 2, 3, 4, 5, DateTimeKind.Utc) }

    let hir = lowerProgram ast
    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo("2024 Jan 02 03:04:05Tue"))

[<Test>]
let ``interpreter rnd supports deterministic float integer and range forms`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a", call "RND" [ num "5" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "b", call "RND" [ mkSliceRange pos (num "2") (num "4") ]) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ id "a"; id "b" ]) ]) ])

    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> None
                    KeyAvailable = fun () -> false
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                }
            Random = Random(1234) }

    let hir = lowerProgram ast
    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo("24"))

[<Test>]
let ``interpreter rnd range accepts mixed numeric bound types`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "b", num "2.0") ])
              Line(pos, Some 20, [ Assignment(pos, id "a", call "RND" [ mkSliceRange pos (num "0") (id "b") ]) ])
              Line(pos, Some 30, [ ProcedureCall(pos, "PRINT", [ id "a" ]) ]) ])

    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> None
                    KeyAvailable = fun () -> false
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                }
            Random = Random(1234) }

    let hir = lowerProgram ast
    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo("1"))

[<Test>]
let ``interpreter rnd without arguments returns deterministic float`` () =
    let rndId = H.SymbolId 0
    let xId = H.SymbolId 1
    let xStorage = makeStorage xId 0 "X" H.HirType.Float H.GlobalStorage
    let hir =
        makeProgram
            (Map.ofList [ rndId, "RND"; xId, "X" ])
            [ xStorage ]
            [ H.Assign(H.WriteVar(xId, H.HirType.Float, pos), H.CallFunc(rndId, [], H.HirType.Float, pos), pos)
              H.BuiltInCall(H.Print, None, [ H.ReadVar(xId, H.HirType.Float, pos) ], pos) ]

    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> None
                    KeyAvailable = fun () -> false
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                }
            Random = Random(1234) }

    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo(".399081"))

[<Test>]
let ``interpreter trig functions handle standard angles`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a", call "SIN" [ num "0" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "b", call "COS" [ num "0" ]) ])
              Line(pos, Some 30, [ Assignment(pos, id "c", call "TAN" [ num "0" ]) ])
              Line(pos, Some 40, [ Assignment(pos, id "d", call "DEG" [ num "3.141592653589793" ]) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ id "a"; id "b"; id "c"; id "d" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("010180"))

[<Test>]
let ``runtime trig inverse and angle conversion functions return expected values`` () =
    let evaluateOne name value =
        match BuiltInFunctions.evaluate name true (fun () -> DateTime.UnixEpoch) (fun () -> Random(1234)) (fun _ -> None) (fun () -> None) ignore (fun _ -> 0) (fun _ -> false) false [ RuntimeValues.ofFloat value ] with
        | Result.Ok(Numeric(FloatNumber number)) -> number
        | Result.Ok other -> Assert.Fail($"Expected numeric float result for {name}, got %A{other}"); 0.0
        | Result.Error err -> Assert.Fail($"Expected {name} to succeed, got %A{err}"); 0.0

    let asinHalf = evaluateOne "ASIN" 0.5
    let acosHalf = evaluateOne "ACOS" 0.5
    let atanOne = evaluateOne "ATAN" 1.0
    let acotOne = evaluateOne "ACOT" 1.0
    let cotQuarterPi = evaluateOne "COT" (Math.PI / 4.0)
    let rad180 = evaluateOne "RAD" 180.0

    Assert.That(asinHalf, Is.EqualTo(Math.PI / 6.0).Within(1e-8))
    Assert.That(acosHalf, Is.EqualTo(Math.PI / 3.0).Within(1e-8))
    Assert.That(atanOne, Is.EqualTo(Math.PI / 4.0).Within(1e-8))
    Assert.That(acotOne, Is.EqualTo(Math.PI / 4.0).Within(1e-8))
    Assert.That(cotQuarterPi, Is.EqualTo(1.0).Within(1e-8))
    Assert.That(rad180, Is.EqualTo(Math.PI).Within(1e-8))

[<Test>]
let ``interpreter remaining math functions handle simple numeric cases`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a", call "SGN" [ num "-4" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "b", call "SQRT" [ num "9" ]) ])
              Line(pos, Some 30, [ Assignment(pos, id "c", call "EXP" [ num "0" ]) ])
              Line(pos, Some 40, [ Assignment(pos, id "d", call "LOG10" [ num "1000" ]) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ id "a"; id "b"; id "c"; id "d" ]) ]) ])

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("-1313"))

[<Test>]
let ``runtime remaining math functions return expected values`` () =
    let evaluateNoArg name =
        match BuiltInFunctions.evaluate name true (fun () -> DateTime.UnixEpoch) (fun () -> Random(1234)) (fun _ -> None) (fun () -> None) ignore (fun _ -> 0) (fun _ -> false) false [] with
        | Result.Ok(Numeric(FloatNumber number)) -> number
        | Result.Ok other -> Assert.Fail($"Expected numeric float result for {name}, got %A{other}"); 0.0
        | Result.Error err -> Assert.Fail($"Expected {name} to succeed, got %A{err}"); 0.0

    let evaluateOne name value =
        match BuiltInFunctions.evaluate name true (fun () -> DateTime.UnixEpoch) (fun () -> Random(1234)) (fun _ -> None) (fun () -> None) ignore (fun _ -> 0) (fun _ -> false) false [ RuntimeValues.ofFloat value ] with
        | Result.Ok(Numeric(FloatNumber number)) -> number
        | Result.Ok other -> Assert.Fail($"Expected numeric float result for {name}, got %A{other}"); 0.0
        | Result.Error err -> Assert.Fail($"Expected {name} to succeed, got %A{err}"); 0.0

    let expZero = evaluateOne "EXP" 0.0
    let lnE = evaluateOne "LN" Math.E
    let logHundred = evaluateOne "LOG" 100.0
    let log10Thousand = evaluateOne "LOG10" 1000.0
    let sqrtNine = evaluateOne "SQRT" 9.0
    let sgnNegative = evaluateOne "SGN" -5.0
    let sgnZero = evaluateOne "SGN" 0.0
    let sgnPositive = evaluateOne "SGN" 7.0
    let piValue = evaluateNoArg "PI"

    Assert.That(expZero, Is.EqualTo(1.0).Within(1e-12))
    Assert.That(lnE, Is.EqualTo(1.0).Within(1e-12))
    Assert.That(logHundred, Is.EqualTo(2.0).Within(1e-12))
    Assert.That(log10Thousand, Is.EqualTo(3.0).Within(1e-12))
    Assert.That(sqrtNine, Is.EqualTo(3.0).Within(1e-12))
    Assert.That(sgnNegative, Is.EqualTo(-1.0).Within(1e-12))
    Assert.That(sgnZero, Is.EqualTo(0.0).Within(1e-12))
    Assert.That(sgnPositive, Is.EqualTo(1.0).Within(1e-12))
    Assert.That(piValue, Is.EqualTo(Math.PI).Within(1e-9))

[<Test>]
let ``interpreter date string family and character functions work`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a", call "ADATE" [ num "10" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "b$", call "CHR$" [ num "65" ]) ])
              Line(pos, Some 30, [ Assignment(pos, id "c", call "ASC" [ str "\"AZ\"" ]) ])
              Line(pos, Some 40, [ Assignment(pos, id "d", call "CODE" [ str "\"BC\"" ]) ])
              Line(pos, Some 50, [ Assignment(pos, id "e$", call "DATE$" [ num "1988161445" ]) ])
              Line(pos, Some 60, [ Assignment(pos, id "f$", call "DAY$" [ num "1988161445" ]) ])
              Line(pos, Some 70, [ Assignment(pos, id "g", call "EOF" [ num "1" ]) ])
              Line(pos, Some 80, [ ProcedureCall(pos, "PRINT", [ id "a"; id "b$"; id "c"; id "d"; id "e$"; id "f$"; id "g" ]) ]) ])

    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> None
                    KeyAvailable = fun () -> false
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                }
            Clock = fun () -> DateTime(2024, 1, 2, 3, 4, 5, DateTimeKind.Utc) }

    let hir = lowerProgram ast
    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo("1.988161E9A65662024 Jan 02 03:04:05Tue0"))

[<Test>]
let ``runtime date and eof built ins return expected values`` () =
    let clock () = DateTime(2024, 1, 2, 3, 4, 5, DateTimeKind.Utc)

    let evaluate name args eof =
        BuiltInFunctions.evaluate name true clock (fun () -> Random(1234)) (fun _ -> None) (fun () -> None) ignore (fun _ -> 0) eof false args

    let expectInt name args eof (expected: int) =
        match evaluate name args eof with
        | Result.Ok(Numeric(IntNumber number)) -> Assert.That(number, Is.EqualTo(expected))
        | Result.Ok(Numeric(FloatNumber number)) -> Assert.That(number, Is.EqualTo(float expected))
        | Result.Ok other -> Assert.Fail($"Expected numeric result for {name}, got %A{other}")
        | Result.Error err -> Assert.Fail($"Expected {name} to succeed, got %A{err}")

    let expectText name args eof (expected: string) =
        match evaluate name args eof with
        | Result.Ok(Text text) -> Assert.That(text, Is.EqualTo(expected))
        | Result.Ok other -> Assert.Fail($"Expected text result for {name}, got %A{other}")
        | Result.Error err -> Assert.Fail($"Expected {name} to succeed, got %A{err}")

    expectInt "ADATE" [ RuntimeValues.ofInt 10 ] (fun _ -> false) 1988161455
    expectInt "ASC" [ RuntimeValues.ofString "AZ" ] (fun _ -> false) 65
    expectInt "CODE" [ RuntimeValues.ofString "BC" ] (fun _ -> false) 66
    expectText "CHR$" [ RuntimeValues.ofInt 65 ] (fun _ -> false) "A"
    expectText "DATE$" [ RuntimeValues.ofInt 1988161445 ] (fun _ -> false) "2024 Jan 02 03:04:05"
    expectText "DAY$" [ RuntimeValues.ofInt 1988161445 ] (fun _ -> false) "Tue"
    expectInt "EOF" [ RuntimeValues.ofInt 5 ] (fun channel -> channel = 5) 1
    expectInt "EOF" [ RuntimeValues.ofInt 6 ] (fun channel -> channel = 5) 0

[<Test>]
let ``interpreter getenv len inkey and keyrow functions work`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a$", call "GETENV$" [ str "\"SB_TEST_ENV\"" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "b", call "LEN" [ str "\"abcd\"" ]) ])
              Line(pos, Some 30, [ Assignment(pos, id "c", call "INKEY" [ num "-1" ]) ])
              Line(pos, Some 40, [ Assignment(pos, id "d", call "KEYROW" [ num "3" ]) ])
              Line(pos, Some 50, [ ProcedureCall(pos, "PRINT", [ id "a$"; id "b"; id "c"; id "d" ]) ]) ])

    let outputs = ResizeArray<string>()
    let keyQueue =
        Collections.Generic.Queue<KeyInfo>(
            [ { KeyCode = 65; Character = Some 'A'; Shift = false; Control = false } ])

    let previous = Environment.GetEnvironmentVariable("SB_TEST_ENV")

    try
        Environment.SetEnvironmentVariable("SB_TEST_ENV", "hello")

        let options =
            { defaultRuntimeOptions with
                Host =
                    DefaultHost.create {
                        ReadLine = fun () -> None
                        ReadScreenLine = fun _ -> None
                        FlushInput = fun () -> ()
                        ReadKey = fun () -> if keyQueue.Count > 0 then Some(keyQueue.Dequeue()) else None
                        KeyAvailable = fun () -> keyQueue.Count > 0
                        KeyRowState = fun row -> row * 10
                        WriteLine = fun line -> outputs.Add(line)
                    } }

        let hir = lowerProgram ast
        let output = runHirProgramWithOptions options hir

        Assert.That(String.concat "|" output, Is.EqualTo("hello46530"))
    finally
        Environment.SetEnvironmentVariable("SB_TEST_ENV", previous)

[<Test>]
let ``interpreter getenv maps ql environment aliases to host values`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a$", call "GETENV$" [ str "\"HOME\"" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "b$", call "GETENV$" [ str "\"TMPDIR\"" ]) ])
              Line(pos, Some 30, [ Assignment(pos, id "c$", call "GETENV$" [ str "\"PROG_USE\"" ]) ])
              Line(pos, Some 40, [ ProcedureCall(pos, "PRINT", [ id "a$"; id "b$"; id "c$" ]) ]) ])

    let outputs = ResizeArray<string>()
    // HOME, which Git Bash sets, comes before USERPROFILE.
    let previousHome = Environment.GetEnvironmentVariable("HOME")
    let previousUserProfile = Environment.GetEnvironmentVariable("USERPROFILE")
    let previousTemp = Environment.GetEnvironmentVariable("TEMP")

    try
        Environment.SetEnvironmentVariable("HOME", null)
        Environment.SetEnvironmentVariable("USERPROFILE", @"C:\MappedHome")
        Environment.SetEnvironmentVariable("TEMP", @"C:\MappedTemp")

        let options =
            { defaultRuntimeOptions with
                Host =
                    DefaultHost.create {
                        ReadLine = fun () -> None
                        ReadScreenLine = fun _ -> None
                        FlushInput = fun () -> ()
                        ReadKey = fun () -> None
                        KeyAvailable = fun () -> false
                        KeyRowState = fun _ -> 0
                        WriteLine = fun line -> outputs.Add(line)
                    } }

        let hir = lowerProgram ast
        let output = runHirProgramWithOptions options hir

        Assert.That(String.concat "|" output, Is.EqualTo($@"C:\MappedHomeC:\MappedTemp{Environment.CurrentDirectory}"))
    finally
        Environment.SetEnvironmentVariable("HOME", previousHome)
        Environment.SetEnvironmentVariable("USERPROFILE", previousUserProfile)
        Environment.SetEnvironmentVariable("TEMP", previousTemp)

[<Test>]
let ``runtime getenv len inkey and keyrow built ins return expected values`` () =
    let evaluate name args =
        BuiltInFunctions.evaluate
            name
            true
            (fun () -> DateTime.UnixEpoch)
            (fun () -> Random(1234))
            (fun variable -> if variable = "SB_TEST_ENV" then Some "hello" else None)
            (fun () -> Some { KeyCode = 65; Character = Some 'A'; Shift = false; Control = false })
            ignore
            (fun row -> row * 10)
            (fun _ -> false)
            false
            args

    match evaluate "GETENV$" [ RuntimeValues.ofString "SB_TEST_ENV" ] with
    | Result.Ok(Text text) -> Assert.That(text, Is.EqualTo("hello"))
    | other -> Assert.Fail($"Expected GETENV$ to return text, got %A{other}")

    match evaluate "LEN" [ RuntimeValues.ofString "abcd" ] with
    | Result.Ok(Numeric(IntNumber number)) -> Assert.That(number, Is.EqualTo(4))
    | other -> Assert.Fail($"Expected LEN to return int, got %A{other}")

    match evaluate "INKEY" [ RuntimeValues.ofInt -1 ] with
    | Result.Ok(Numeric(IntNumber number)) -> Assert.That(number, Is.EqualTo(65))
    | other -> Assert.Fail($"Expected INKEY to return int, got %A{other}")

    match evaluate "KEYROW" [ RuntimeValues.ofInt 3 ] with
    | Result.Ok(Numeric(IntNumber number)) -> Assert.That(number, Is.EqualTo(30))
    | other -> Assert.Fail($"Expected KEYROW to return int, got %A{other}")

[<Test>]
let ``runtime inkey family returns zero and an empty string when no key is available`` () =
    let evaluate name args =
        BuiltInFunctions.evaluate
            name
            true
            (fun () -> DateTime.UnixEpoch)
            (fun () -> Random(1234))
            (fun _ -> None)
            (fun () -> None)
            ignore
            (fun _ -> 0)
            (fun _ -> false)
            false
            args

    match evaluate "INKEY" [] with
    | Result.Ok(Numeric(IntNumber number)) -> Assert.That(number, Is.EqualTo(0))
    | other -> Assert.Fail($"Expected INKEY to return int, got %A{other}")

    match evaluate "INKEY$" [] with
    | Result.Ok(Text text) -> Assert.That(text, Is.Empty)
    | other -> Assert.Fail($"Expected INKEY$ to return text, got %A{other}")

[<Test>]
let ``interpreter time and string helper functions work`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ Assignment(pos, id "a", call "TIME" []) ])
              Line(pos, Some 20, [ Assignment(pos, id "b", call "TIME" [ num "-11046" ]) ])
              Line(pos, Some 30, [ Assignment(pos, id "c$", call "FILL$" [ str "\"*\""; num "4" ]) ])
              Line(pos, Some 40, [ Assignment(pos, id "d$", call "MID$" [ str "\"abcdef\""; num "2"; num "3" ]) ])
              Line(pos, Some 50, [ Assignment(pos, id "e$", call "REPL$" [ str "\"abcdef\""; str "\"ZZ\""; num "3"; num "2" ]) ])
              Line(pos, Some 60, [ ProcedureCall(pos, "PRINT", [ id "a"; id "b"; id "c$"; id "d$"; id "e$" ]) ]) ])

    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> None
                    KeyAvailable = fun () -> false
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                }
            Clock = fun () -> DateTime(2024, 1, 2, 3, 4, 5, DateTimeKind.Utc) }

    let hir = lowerProgram ast
    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo("1104586399****bcdabZZef"))

[<Test>]
let ``interpreter string postfix slices support bounded and open ended ranges`` () =
    let ast =
        parseProgram
            "10 ut$=\"2024 Jan 02 03:04:05\"\n20 PRINT ut$(19 TO)\n30 PRINT ut$(6 TO 8)\n"

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("05|Jan"))

[<Test>]
let ``interpreter slices string array elements in both SuperBASIC forms`` () =
    let ast =
        parseProgram
            "10 DIM c$(3,10)\n20 c$(1) = \"Hello\"\n30 PRINT c$(1)(2 TO 4)\n40 PRINT c$(1, 1 TO 2)\n50 PRINT c$(1)(3 TO)\n"

    let output = runProgram ast

    // The last slice goes to the end of the room that DIM made, which is spaces.
    Assert.That(String.concat "|" output, Is.EqualTo("ell|He|llo     "))

[<Test>]
let ``interpreter prints the pling and TO separators`` () =
    let ast =
        parseProgram
            "10 PRINT \"a\"!\"b\"!\"c\"\n20 PRINT \"ab\" TO 6;\"x\"\n30 PRINT TO 3,\"y\"\n40 PRINT \"p\"!\n50 PRINT \"q\"\n60 PRINT 1,2!3\n70 PRINT \"z\" TO 4\n80 PRINT \"w\"\n"

    let output = runProgram ast

    // The test host records each PRINT as one line, so the cursor kept by a trailing '!' or
    // 'TO n' shows only as the padding written before it.
    Assert.That(String.concat "|" output, Is.EqualTo("a b c|ab    x|   y|p|q|1       2 3|z   |w"))

[<Test>]
let ``interpreter passes whole arrays by reference and leaves an omitted argument empty`` () =
    let ast =
        parseProgram
            "10 DIM a(3)\n20 fill a\n30 PRINT a(1)\n40 PRINT DIMN(a)\n50 PRINT total(a)\n60 test 1,,\"c\"\n70 DEFine PROCedure fill(x)\n80 x(1) = 7\n90 END DEFine\n100 DEFine FuNction total(y)\n110 RETurn y(1) + DIMN(y)\n120 END DEFine\n130 DEFine PROCedure test(p,q$,r$)\n140 PRINT p\n150 PRINT \"[\" & q$ & \"]\"\n160 PRINT r$\n170 END DEFine\n"

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("7|3|10|1|[]|c"))

[<Test>]
let ``interpreter == ignores case and tolerates float rounding where = does not`` () =
    let ast =
        parseProgram
            "10 a$ = \"abc\" : b = 1.00000001 : i% = 3\n20 PRINT a$ == \"ABC\"\n30 PRINT a$ = \"ABC\"\n40 PRINT b == 1\n50 PRINT b = 1\n60 PRINT b == 1.001\n70 PRINT i% == 3\n80 PRINT \"Q\" == \"q\"\n"

    let output = runProgram ast

    Assert.That(String.concat "|" output, Is.EqualTo("1|0|1|0|0|1|1"))

[<Test>]
let ``almost equal floats follow Turbo's 127-unit mantissa tolerance`` () =
    // 127 units of a 31-bit mantissa: about 1.18e-7 from 1.0 up to 2.0, twice that from 2.0.
    Assert.That(RuntimeValues.almostEqualFloats 1.0 (1.0 + 1.1e-7), Is.True)
    Assert.That(RuntimeValues.almostEqualFloats 1.0 (1.0 + 1.3e-7), Is.False)
    Assert.That(RuntimeValues.almostEqualFloats 2.0 (2.0 + 2.3e-7), Is.True)
    Assert.That(RuntimeValues.almostEqualFloats 2.0 (2.0 + 2.5e-7), Is.False)
    Assert.That(RuntimeValues.almostEqualFloats 0.0 1e-300, Is.False)
    Assert.That(RuntimeValues.almostEqualFloats 1e-8 (-1e-8), Is.False)
    Assert.That(RuntimeValues.almostEqualFloats 0.0 0.0, Is.True)

[<Test>]
let ``runtime time and string helper built ins return expected values`` () =
    let evaluate name args =
        BuiltInFunctions.evaluate
            name
            true
            (fun () -> DateTime(2024, 1, 2, 3, 4, 5, DateTimeKind.Utc))
            (fun () -> Random(1234))
            (fun _ -> None)
            (fun () -> None)
            ignore
            (fun _ -> 0)
            (fun _ -> false)
            false
            args

    match evaluate "TIME" [] with
        | Result.Ok(Numeric(FloatNumber number)) -> Assert.That(number, Is.EqualTo(11045.0).Within(1e-12))
        | other -> Assert.Fail($"Expected TIME to return float, got %A{other}")

    match evaluate "TIME" [ RuntimeValues.ofInt -11046 ] with
    | Result.Ok(Numeric(FloatNumber number)) -> Assert.That(number, Is.EqualTo(86399.0).Within(1e-12))
    | other -> Assert.Fail($"Expected TIME to return wrapped float, got %A{other}")

    match evaluate "FILL$" [ RuntimeValues.ofString "*"; RuntimeValues.ofInt 4 ] with
    | Result.Ok(Text text) -> Assert.That(text, Is.EqualTo("****"))
    | other -> Assert.Fail($"Expected FILL$ to return text, got %A{other}")

    match evaluate "MID$" [ RuntimeValues.ofString "abcdef"; RuntimeValues.ofInt 2; RuntimeValues.ofInt 3 ] with
    | Result.Ok(Text text) -> Assert.That(text, Is.EqualTo("bcd"))
    | other -> Assert.Fail($"Expected MID$ to return text, got %A{other}")

    match evaluate "REPL$" [ RuntimeValues.ofString "abcdef"; RuntimeValues.ofString "ZZ"; RuntimeValues.ofInt 3; RuntimeValues.ofInt 2 ] with
    | Result.Ok(Text text) -> Assert.That(text, Is.EqualTo("abZZef"))
    | other -> Assert.Fail($"Expected REPL$ to return text, got %A{other}")

[<Test>]
let ``interpreter sdate adjusts date family and time built ins`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ ProcedureCall(pos, "SDATE", [ num "1988161445" ]) ])
              Line(pos, Some 20, [ Assignment(pos, id "d", call "DATE" []) ])
              Line(pos, Some 30, [ Assignment(pos, id "d$", call "DATE$" []) ])
              Line(pos, Some 40, [ Assignment(pos, id "weekday$", call "DAY$" []) ])
              Line(pos, Some 50, [ Assignment(pos, id "t", call "TIME" []) ])
              Line(pos, Some 60, [ ProcedureCall(pos, "PRINT", [ id "d"; id "d$"; id "weekday$"; id "t" ]) ]) ])

    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> None
                    KeyAvailable = fun () -> false
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                }
            Clock = fun () -> DateTime.UnixEpoch }

    let hir = lowerProgram ast
    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo("1.988161E92024 Jan 02 03:04:05Tue11045"))

[<Test>]
let ``interpreter wait counts milliseconds`` () =
    let waits = ResizeArray<int>()
    let hir =
        makeProgram
            Map.empty
            []
            [ H.BuiltInCall(H.NamedBuiltIn "WAIT", None, [ H.Literal(H.ConstInt 50, H.HirType.Int, pos) ], pos)
              H.BuiltInCall(H.NamedBuiltIn "WAIT", None, [ H.Literal(H.ConstInt -3, H.HirType.Int, pos) ], pos) ]

    let result =
        interpretProgramWithOptions
            { defaultRuntimeOptions with
                Sleeper = fun milliseconds -> waits.Add(milliseconds) }
            hir

    match result with
    | Result.Ok _ ->
        Assert.That(waits |> Seq.toList, Is.EqualTo(box [ 20; 20; 10 ]))
    | Result.Error err ->
        Assert.Fail($"Expected interpretation to succeed, got %A{err}")

[<Test>]
let ``interpreter built in function arity mismatch reports coded runtime error`` () =
    let absId = H.SymbolId 0
    let xId = H.SymbolId 1
    let xStorage = makeStorage xId 0 "X" H.HirType.Float H.GlobalStorage
    let hir =
        makeProgram
            (Map.ofList [ absId, "ABS"; xId, "X" ])
            [ xStorage ]
            [ H.Assign(
                H.WriteVar(xId, H.HirType.Float, pos),
                H.CallFunc(absId, [ H.ValueArg(H.Literal(H.ConstInt 1, H.HirType.Int, pos)); H.ValueArg(H.Literal(H.ConstInt 2, H.HirType.Int, pos)) ], H.HirType.Float, pos),
                pos) ]

    interpretProgramWithOptions defaultRuntimeOptions hir
    |> assertRuntimeError BuiltInArityMismatch
    |> ignore

[<Test>]
let ``interpreter dimn returns declared array dimensions`` () =
    let dimnId = H.SymbolId 0
    let arrayId = H.SymbolId 1
    let firstId = H.SymbolId 2
    let secondId = H.SymbolId 3
    let arrayStorage =
        { makeStorage arrayId 0 "A" (H.HirType.Array H.HirType.Int) H.GlobalStorage with
            Dimensions = Some [ 10; 17 ] }
    let firstStorage = makeStorage firstId 1 "FIRST" H.HirType.Int H.GlobalStorage
    let secondStorage = makeStorage secondId 2 "SECOND" H.HirType.Int H.GlobalStorage
    let hir =
        makeProgram
            (Map.ofList [ dimnId, "DIMN"; arrayId, "A"; firstId, "FIRST"; secondId, "SECOND" ])
            [ arrayStorage; firstStorage; secondStorage ]
            [ H.Assign(
                H.WriteVar(firstId, H.HirType.Int, pos),
                H.CallFunc(
                    dimnId,
                    [ H.ValueArg(H.ReadVar(arrayId, H.HirType.Array H.HirType.Int, pos))
                      H.ValueArg(H.Literal(H.ConstInt 1, H.HirType.Int, pos)) ],
                    H.HirType.Int,
                    pos),
                pos)
              H.Assign(
                H.WriteVar(secondId, H.HirType.Int, pos),
                H.CallFunc(
                    dimnId,
                    [ H.ValueArg(H.ReadVar(arrayId, H.HirType.Array H.HirType.Int, pos))
                      H.ValueArg(H.Literal(H.ConstInt 2, H.HirType.Int, pos)) ],
                    H.HirType.Int,
                    pos),
                pos)
              H.BuiltInCall(H.Print, None, [ H.ReadVar(firstId, H.HirType.Int, pos); H.ReadVar(secondId, H.HirType.Int, pos) ], pos) ]

    let output = runHirProgramWithOptions defaultRuntimeOptions hir

    Assert.That(String.concat "|" output, Is.EqualTo("1017"))

[<Test>]
let ``interpreter beep and beeping use host sound state`` () =
    let beepingId = H.SymbolId 0
    let beforeId = H.SymbolId 1
    let afterId = H.SymbolId 2
    let beforeStorage = makeStorage beforeId 0 "BEFORE" H.HirType.Int H.GlobalStorage
    let afterStorage = makeStorage afterId 1 "AFTER" H.HirType.Int H.GlobalStorage
    let host, screenState = createScreenHost []
    let hir =
        makeProgram
            (Map.ofList [ beepingId, "BEEPING"; beforeId, "BEFORE"; afterId, "AFTER" ])
            [ beforeStorage; afterStorage ]
            [ H.Assign(H.WriteVar(beforeId, H.HirType.Int, pos), H.CallFunc(beepingId, [], H.HirType.Int, pos), pos)
              H.BuiltInCall(H.NamedBuiltIn "BEEP", None, [ H.Literal(H.ConstInt 1000, H.HirType.Int, pos); H.Literal(H.ConstInt 10, H.HirType.Int, pos) ], pos)
              H.Assign(H.WriteVar(afterId, H.HirType.Int, pos), H.CallFunc(beepingId, [], H.HirType.Int, pos), pos)
              H.BuiltInCall(H.Print, None, [ H.ReadVar(beforeId, H.HirType.Int, pos); H.ReadVar(afterId, H.HirType.Int, pos) ], pos) ]

    let output = runHirProgramWithOptions { defaultRuntimeOptions with Host = host } hir

    Assert.That(String.concat "|" output, Is.EqualTo("01"))
    Assert.That(screenState.Beeps.Count, Is.EqualTo(1))
    // BEEP duration, pitch: 1000 units of 72 millionths of a second.
    Assert.That(screenState.Beeps[0], Is.EqualTo((10, 72)))

[<Test>]
let ``interpreter input preserves decimal values for unsuffixed numeric targets`` () =
    let ast =
        Program(
            pos,
            [ Line(pos, Some 10, [ ProcedureCall(pos, "INPUT", [ UnaryExpr(freshNodeId(), pos, ";", str "\"ANGLE?\""); id "angle" ]) ])
              Line(pos, Some 20, [ ProcedureCall(pos, "PRINT", [ id "angle" ]) ]) ])

    let output = runProgramWithInput [ "10.5" ] ast

    Assert.That(String.concat "|" output, Is.EqualTo("ANGLE?|10.5"))

[<Test>]
let ``interpreter rnd unsupported arguments reports coded runtime error`` () =
    let rndId = H.SymbolId 0
    let xId = H.SymbolId 1
    let xStorage = makeStorage xId 0 "X" H.HirType.Float H.GlobalStorage
    let hir =
        makeProgram
            (Map.ofList [ rndId, "RND"; xId, "X" ])
            [ xStorage ]
            [ H.Assign(
                H.WriteVar(xId, H.HirType.Float, pos),
                H.CallFunc(
                    rndId,
                    [ H.ValueArg(H.Literal(H.ConstInt 1, H.HirType.Int, pos))
                      H.ValueArg(H.Literal(H.ConstInt 2, H.HirType.Int, pos)) ],
                    H.HirType.Float,
                    pos),
                pos) ]

    interpretProgramWithOptions defaultRuntimeOptions hir
    |> assertRuntimeError BuiltInUnsupportedArguments
    |> ignore

[<Test>]
let ``interpreter inkey$ returns queued key and then an empty string`` () =
    let inkeyId = H.SymbolId 0
    let aId = H.SymbolId 1
    let bId = H.SymbolId 2
    let aStorage = makeStorage aId 0 "A$" H.HirType.String H.GlobalStorage
    let bStorage = makeStorage bId 1 "B$" H.HirType.String H.GlobalStorage
    let keys =
        Collections.Generic.Queue<KeyInfo>(
            [ { KeyCode = int 'A'; Character = Some 'A'; Shift = false; Control = false } ])
    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> if keys.Count > 0 then Some(keys.Dequeue()) else None
                    KeyAvailable = fun () -> keys.Count > 0
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                } }
    let hir =
        makeProgram
            (Map.ofList [ inkeyId, "INKEY$"; aId, "A$"; bId, "B$" ])
            [ aStorage; bStorage ]
            [ H.Assign(H.WriteVar(aId, H.HirType.String, pos), H.CallFunc(inkeyId, [], H.HirType.String, pos), pos)
              H.Assign(H.WriteVar(bId, H.HirType.String, pos), H.CallFunc(inkeyId, [], H.HirType.String, pos), pos)
              H.BuiltInCall(H.Print, None, [ H.ReadVar(aId, H.HirType.String, pos) ], pos)
              H.BuiltInCall(H.Print, None, [ H.ReadVar(bId, H.HirType.String, pos) ], pos) ]

    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo("A|"))

[<Test>]
let ``interpreter inkey$ accepts timeout and channel arguments`` () =
    let inkeyId = H.SymbolId 0
    let aId = H.SymbolId 1
    let bId = H.SymbolId 2
    let aStorage = makeStorage aId 0 "A$" H.HirType.String H.GlobalStorage
    let bStorage = makeStorage bId 1 "B$" H.HirType.String H.GlobalStorage
    let keys =
        Collections.Generic.Queue<KeyInfo>(
            [ { KeyCode = int 'X'; Character = Some 'X'; Shift = false; Control = false }
              { KeyCode = int 'Y'; Character = Some 'Y'; Shift = false; Control = false } ])
    let outputs = ResizeArray<string>()
    let options =
        { defaultRuntimeOptions with
            Host =
                DefaultHost.create {
                    ReadLine = fun () -> None
                    ReadScreenLine = fun _ -> None
                    FlushInput = fun () -> ()
                    ReadKey = fun () -> if keys.Count > 0 then Some(keys.Dequeue()) else None
                    KeyAvailable = fun () -> keys.Count > 0
                    KeyRowState = fun _ -> 0
                    WriteLine = fun line -> outputs.Add(line)
                } }
    let hir =
        makeProgram
            (Map.ofList [ inkeyId, "INKEY$"; aId, "A$"; bId, "B$" ])
            [ aStorage; bStorage ]
            [ H.Assign(
                H.WriteVar(aId, H.HirType.String, pos),
                H.CallFunc(inkeyId, [ H.ValueArg(H.Literal(H.ConstInt -1, H.HirType.Int, pos)) ], H.HirType.String, pos),
                pos)
              H.Assign(
                H.WriteVar(bId, H.HirType.String, pos),
                H.CallFunc(
                    inkeyId,
                    [ H.ValueArg(H.Literal(H.ConstInt 3, H.HirType.Int, pos))
                      H.ValueArg(H.Literal(H.ConstInt -1, H.HirType.Int, pos)) ],
                    H.HirType.String,
                    pos),
                pos)
              H.BuiltInCall(H.Print, None, [ H.ReadVar(aId, H.HirType.String, pos) ], pos)
              H.BuiltInCall(H.Print, None, [ H.ReadVar(bId, H.HirType.String, pos) ], pos) ]

    let output = runHirProgramWithOptions options hir

    Assert.That(String.concat "|" output, Is.EqualTo("X|Y"))

[<Test>]
let ``interpreter randomise reseeds rnd deterministically`` () =
    let rndId = H.SymbolId 0
    let aId = H.SymbolId 1
    let bId = H.SymbolId 2
    let aStorage = makeStorage aId 0 "A" H.HirType.Int H.GlobalStorage
    let bStorage = makeStorage bId 1 "B" H.HirType.Int H.GlobalStorage
    let hir =
        makeProgram
            (Map.ofList [ rndId, "RND"; aId, "A"; bId, "B" ])
            [ aStorage; bStorage ]
            [ H.BuiltInCall(H.NamedBuiltIn "RANDOMISE", None, [ H.Literal(H.ConstInt 123, H.HirType.Int, pos) ], pos)
              H.Assign(H.WriteVar(aId, H.HirType.Int, pos), H.CallFunc(rndId, [ H.ValueArg(H.Literal(H.ConstInt 100, H.HirType.Int, pos)) ], H.HirType.Int, pos), pos)
              H.BuiltInCall(H.NamedBuiltIn "RANDOMISE", None, [ H.Literal(H.ConstInt 123, H.HirType.Int, pos) ], pos)
              H.Assign(H.WriteVar(bId, H.HirType.Int, pos), H.CallFunc(rndId, [ H.ValueArg(H.Literal(H.ConstInt 100, H.HirType.Int, pos)) ], H.HirType.Int, pos), pos)
              H.BuiltInCall(H.Print, None, [ H.ReadVar(aId, H.HirType.Int, pos); H.ReadVar(bId, H.HirType.Int, pos) ], pos) ]

    let output = runHirProgramWithOptions defaultRuntimeOptions hir

    Assert.That(String.concat "|" output, Is.EqualTo("6767"))

[<Test>]
let ``ql random matches expected seeded sequence`` () =
    let rnd = QlRandom(123)

    let values =
        [ rnd.Next(1, 101)
          rnd.Next(1, 101)
          rnd.Next(1, 101) ]

    Assert.That(String.concat "," (values |> List.map string), Is.EqualTo("67,54,60"))

// What the QL JS ROM's CN.FTOD writes for each number, run in SB's 68000 emulator.
[<TestCase(0.5, ".5")>]
[<TestCase(-0.5, "-.5")>]
[<TestCase(1.0, "1")>]
[<TestCase(0.0, "0")>]
[<TestCase(32768.0, "32768")>]
[<TestCase(99999.5, "99999.5")>]
[<TestCase(999999.9, "999999.9")>]
[<TestCase(123456.7, "123456.7")>]
[<TestCase(12345.678, "12345.68")>]
[<TestCase(-123.456, "-123.456")>]
[<TestCase(0.1, ".1")>]
[<TestCase(0.12345678, ".1234568")>]
[<TestCase(0.099999999, ".1")>]
[<TestCase(0.09999994, "9.999994E-2")>]
[<TestCase(0.01, "1E-2")>]
[<TestCase(0.0055, "5.5E-3")>]
[<TestCase(-2.5e-7, "-2.5E-7")>]
[<TestCase(1e6, "1E6")>]
[<TestCase(-1e6, "-1E6")>]
[<TestCase(1234567.0, "1.234567E6")>]
[<TestCase(12345678.0, "1.234568E7")>]
[<TestCase(2147483648.0, "2.147484E9")>]
[<TestCase(3000000001.0, "3E9")>]
[<TestCase(1.5e20, "1.5E20")>]
[<TestCase(3.141592653589793, "3.141593")>]
let ``numbers are written as the QL ROM writes them`` (value: float) (expected: string) =
    Assert.That(RuntimeValues.formatNumber value, Is.EqualTo(expected))

[<Test>]
let ``integers beyond 16 bits are written as the QL writes floats`` () =
    Assert.That(RuntimeValues.toText (RuntimeValues.ofInt 7), Is.EqualTo("7"))
    Assert.That(RuntimeValues.toText (RuntimeValues.ofInt(-999999)), Is.EqualTo("-999999"))
    Assert.That(RuntimeValues.toText (RuntimeValues.ofInt 2000000), Is.EqualTo("2E6"))

[<Test>]
let ``PRINT items after a semicolon meet, as on the QL`` () =
    let comma = "\uE000PRINT_COMMA\uE000"
    let pling = "\uE000PRINT_PLING\uE000"
    let line values = BuiltInStatements.formatPrintLine (values |> List.map (function
        | Choice1Of2(text: string) -> RuntimeValues.ofString text
        | Choice2Of2(number: float) -> RuntimeValues.ofFloat number))
    Assert.That(line [ Choice1Of2 "k"; Choice2Of2 1.0; Choice2Of2 0.5 ], Is.EqualTo("k1.5"))
    Assert.That(line [ Choice1Of2 "a"; Choice1Of2 comma; Choice1Of2 "b"; Choice1Of2 pling; Choice1Of2 "c" ], Is.EqualTo("a       b c"))
