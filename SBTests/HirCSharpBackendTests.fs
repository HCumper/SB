module SBTests.HirCSharpBackendTests

open System
open NUnit.Framework

open Types
open HIR
open HirCSharpBackend

let private pos =
    { BasicLineNo = None
      EditorLineNo = 1
      Column = 0 }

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

[<Test>]
let ``generateCSharpFromHir coerces string assignment into real target`` () =
    let valueSymbol = SymbolId 0

    let program: HirProgram =
        { SymbolNames = [ valueSymbol, "VALUE" ] |> Map.ofList
          Globals = [ storage valueSymbol "VALUE" HirType.Float GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main = [ Assign(WriteVar(valueSymbol, HirType.Float, pos), literalString "3.25", pos) ] }

    let generated = generateCSharpFromHir "CoercionProgram" program

    Assert.That(generated, Does.Contain("v0_VALUE.Value = CoerceAssignmentValue(\"float\", \"3.25\");"))

[<Test>]
let ``generateCSharpFromHir coerces numeric assignment into string target`` () =
    let valueSymbol = SymbolId 0

    let program: HirProgram =
        { SymbolNames = [ valueSymbol, "VALUE$" ] |> Map.ofList
          Globals = [ storage valueSymbol "VALUE$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main = [ Assign(WriteVar(valueSymbol, HirType.String, pos), literalInt 3, pos) ] }

    let generated = generateCSharpFromHir "StringCoercionProgram" program

    Assert.That(generated, Does.Contain("v0_VALUE_.Value = CoerceAssignmentValue(\"string\", 3);"))

[<Test>]
let ``generateCSharpFromHir emits globals routines data and structured control flow`` () =
    let globalSymbol = SymbolId 0
    let routineSymbol = SymbolId 1
    let parameterSymbol = SymbolId 2

    let program =
        { SymbolNames =
            [ globalSymbol, "X"
              routineSymbol, "PROC"
              parameterSymbol, "P" ]
            |> Map.ofList
          Globals = [ storage globalSymbol "X" HirType.Int GlobalStorage ]
          Routines =
            [ { Name = "PROC"
                Symbol = routineSymbol
                Parameters = [ parameter parameterSymbol "P" HirType.Int (RoutineParameterStorage "PROC") FlexibleBinding ]
                Locals = []
                Body = [ Return(Some(ReadVar(parameterSymbol, HirType.Int, pos)), pos) ]
                ReturnType = Some HirType.Int
                EndLineNumber = None
                Position = pos } ]
          DataEntries =
            [ { Slot = DataSlotId 0
                Value = literalInt 2
                Position = pos
                LineNumber = Some 20 }
              { Slot = DataSlotId 1
                Value = literalString "HELLO"
                Position = pos
                LineNumber = Some 20 } ]
          RestorePoints = [ { LineNumber = 20; Slot = DataSlotId 0 } ]
          Main =
            [ LineNumber(10, pos)
              Assign(WriteVar(globalSymbol, HirType.Int, pos), literalInt 1, pos)
              For(LoopId 0, globalSymbol, literalInt 1, literalInt 3, literalInt 1, [ Next(LoopId 0, pos) ], pos)
              Repeat(LoopId 1, AnonymousLoop, [ Exit(LoopId 1, pos) ], pos)
              Input(None, [ literalString "How many?" ], [ WriteVar(globalSymbol, HirType.Int, pos) ], pos)
              Read([ WriteVar(globalSymbol, HirType.Int, pos) ], pos)
              Restore(Some(literalInt 20), pos)
              Goto(literalInt 10, pos)
              OnGoto(literalInt 2, [ literalInt 10; literalInt 20 ], pos)
              Gosub(literalInt 10, pos) ] }

    let generated = generateCSharpFromHir "SampleProgram" program

    Assert.That(generated, Does.Contain("public static class SampleProgram"))
    Assert.That(generated, Does.Contain("using SBGeneratedRuntime;"))
    Assert.That(generated, Does.Contain("using static SBGeneratedRuntime.GeneratedRuntime;"))
    Assert.That(generated, Does.Contain("private static readonly Cell v0_X = new Cell(0, CellType.Integer);"))
    Assert.That(generated, Does.Contain("private static readonly object?[] __data = new object?[] { 2, \"HELLO\" };"))
    Assert.That(generated, Does.Contain("private static readonly Dictionary<int, int> __restorePoints = new Dictionary<int, int> { { 20, 0 } };"))
    Assert.That(generated, Does.Contain("private static object? r1_PROC(Cell v2_P)"))
    Assert.That(generated, Does.Contain("return CoerceAssignmentValue(\"int\", v2_P.Value);"))
    Assert.That(generated, Does.Contain("line_10: ;"))
    Assert.That(generated, Does.Contain("if (__loop0Advance()) goto __loop0Body;"))
    Assert.That(generated, Does.Contain("throw new LoopControlException(1, false);"))
    Assert.That(generated, Does.Contain("ExecuteInput(null, new object?[] { \"How many?\" }, true);"))
    Assert.That(generated, Does.Contain("v0_X.Value = ReadDataValue(\"int\");"))
    Assert.That(generated, Does.Contain("RestoreToLine(AsInteger(20));"))
    Assert.That(generated, Does.Contain("__dispatchLine = 10;"))
    Assert.That(generated, Does.Contain("goto __dispatch;"))
    // There is no line 20 or later here, so the program ends.
    Assert.That(generated, Does.Match("case 2:\\s+throw EndOfProgram\\(\\);"))
    Assert.That(generated, Does.Contain("var __gosubStack = new Stack<int>();"))
    Assert.That(generated, Does.Contain("__gosubStack.Push(0);"))
    Assert.That(generated, Does.Contain("__gosub_return_0: ;"))
    Assert.That(generated, Does.Contain("InitializeProgramState(__data, __restorePoints);"))
    Assert.That(generated, Does.Contain("RegisterGlobal(\"X\", v0_X);"))

[<Test>]
let ``generateCSharpFromHir emits array access routine calls and builtin function calls from hir expressions`` () =
    let globalSymbol = SymbolId 0
    let arraySymbol = SymbolId 1
    let routineSymbol = SymbolId 2
    let builtInSymbol = SymbolId 3

    let program =
        { SymbolNames =
            [ globalSymbol, "TOTAL"
              arraySymbol, "A"
              routineSymbol, "DOUBLEIT"
              builtInSymbol, "ABS" ]
            |> Map.ofList
          Globals =
            [ storage globalSymbol "TOTAL" HirType.Int GlobalStorage
              storage arraySymbol "A" (HirType.Array HirType.Int) GlobalStorage ]
          Routines =
            [ { Name = "DOUBLEIT"
                Symbol = routineSymbol
                Parameters = []
                Locals = []
                Body = [ Return(Some(Binary(Add, literalInt 1, literalInt 1, HirType.Int, pos)), pos) ]
                ReturnType = Some HirType.Int
                EndLineNumber = None
                Position = pos } ]
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteArrayElem(arraySymbol, [ literalInt 1 ], HirType.Int, pos), CallFunc(routineSymbol, [], HirType.Int, pos), pos)
              Assign(WriteVar(globalSymbol, HirType.Int, pos), CallFunc(builtInSymbol, [ ValueArg(Unary(Negate, literalInt 4, HirType.Int, pos)) ], HirType.Int, pos), pos)
              BuiltInCall(Print, None, [ ReadArrayElem(arraySymbol, [ literalInt 1 ], HirType.Int, pos); ReadVar(globalSymbol, HirType.Int, pos) ], pos) ] }

    let generated = generateCSharpFromHir "ExprProgram" program

    Assert.That(generated, Does.Contain("private static readonly Cell v1_A = new Cell();"))
    Assert.That(generated, Does.Contain("DimensionArray(v1_A, CellType.Integer);"))
    Assert.That(generated, Does.Contain("SetArrayValue(v1_A, CoerceAssignmentValue(\"int\", r2_DOUBLEIT()), 1);"))
    Assert.That(generated, Does.Contain("v0_TOTAL.Value = CoerceAssignmentValue(\"int\", InvokeBuiltInFunction(\"ABS\", IntegerResult(Negate(4))));"))
    Assert.That(generated, Does.Contain("ExecuteBuiltInStatement(\"PRINT\", null, GetArrayValue(v1_A, 1), v0_TOTAL.Value);"))
    Assert.That(generated, Does.Contain("GetArrayValue(v1_A, 1)"))
    Assert.That(generated, Does.Not.Contain("__dispatchLine"))
    Assert.That(generated, Does.Not.Contain("__dispatch:"))
    Assert.That(generated, Does.Not.Contain("__gosubStack"))

[<Test>]
let ``generateCSharpFromHir includes expanded runtime support for memory channels and built-ins`` () =
    let memorySymbol = SymbolId 0

    let program =
        { SymbolNames = [ memorySymbol, "PEEK_W" ] |> Map.ofList
          Globals = []
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "POKE_W", None, [ literalInt 200; literalInt 4660 ], pos)
              BuiltInCall(NamedBuiltIn "RANDOMISE", None, [ literalInt 1234 ], pos)
              BuiltInCall(NamedBuiltIn "OPEN_NEW", Some(ExplicitChannel(literalInt 9)), [ literalString "out.txt" ], pos)
              BuiltInCall(NamedBuiltIn "LINE", None, [ literalInt 0; literalInt 0; literalInt 10; literalInt 10 ], pos)
              Assign(WriteVar(memorySymbol, HirType.Int, pos), CallFunc(memorySymbol, [ ValueArg(literalInt 200) ], HirType.Int, pos), pos) ] }

    let generated = generateCSharpFromHir "RuntimeSupportProgram" program

    Assert.That(generated, Does.Contain("using static SBGeneratedRuntime.GeneratedRuntime;"))
    Assert.That(generated, Does.Contain("ExecuteBuiltInStatement(\"POKE_W\", null, 200, 4660);"))
    Assert.That(generated, Does.Contain("ExecuteBuiltInStatement(\"RANDOMISE\", null, 1234);"))
    Assert.That(generated, Does.Contain("ExecuteBuiltInStatement(\"OPEN_NEW\", 9, \"out.txt\");"))
    Assert.That(generated, Does.Contain("ExecuteBuiltInStatement(\"LINE\", null, 0, 0, 10, 10);"))
    Assert.That(generated, Does.Contain("v0_PEEK_W.Value = CoerceAssignmentValue(\"int\", InvokeBuiltInFunction(\"PEEK_W\", 200));"))

[<Test>]
let ``generateCSharpFromHir emits string character reads and writes`` () =
    let textSymbol = SymbolId 0
    let charSymbol = SymbolId 1

    let program =
        { SymbolNames = [ textSymbol, "TEXT$"; charSymbol, "CH$" ] |> Map.ofList
          Globals =
            [ storage textSymbol "TEXT$" HirType.String GlobalStorage
              storage charSymbol "CH$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(textSymbol, HirType.String, pos), literalString "AB", pos)
              Assign(WriteStringChar(textSymbol, literalInt 2, HirType.String, pos), literalString "Z", pos)
              Assign(WriteVar(charSymbol, HirType.String, pos), ReadStringChar(textSymbol, literalInt 2, HirType.String, pos), pos)
              Input(None, [], [ WriteStringChar(textSymbol, literalInt 1, HirType.String, pos) ], pos)
              Read([ WriteStringChar(textSymbol, literalInt 1, HirType.String, pos) ], pos) ] }

    let generated = generateCSharpFromHir "StringCharProgram" program

    Assert.That(generated, Does.Contain("SetStringCharValue(v0_TEXT_, 2, \"Z\");"))
    Assert.That(generated, Does.Contain("v1_CH_.Value = GetStringCharValue(v0_TEXT_, 2);"))
    Assert.That(generated, Does.Contain("SetStringCharValue(v0_TEXT_, 1, ReadInputValue(\"string\"));"))
    Assert.That(generated, Does.Contain("SetStringCharValue(v0_TEXT_, 1, ReadDataValue(\"string\"));"))

[<Test>]
let ``generateCSharpFromHir emits dynamic scope lookups and sequence for support`` () =
    let counterSymbol = SymbolId 0

    let program =
        { SymbolNames = [ counterSymbol, "COUNTER" ] |> Map.ofList
          Globals = [ storage counterSymbol "COUNTER" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(DynamicWriteVar("SCORE", HirType.Int, pos), literalInt 1, pos)
              Assign(WriteVar(counterSymbol, HirType.Int, pos), DynamicReadVar("SCORE", HirType.Int, pos), pos)
              ForSequence(LoopId 0, counterSymbol, [ ForValue(literalInt 1); ForValue(literalInt 2); ForRange(literalInt 5, literalInt 6, literalInt 1); ForValue(literalInt 9) ], [ Next(LoopId 0, pos) ], pos) ] }

    let generated = generateCSharpFromHir "DynamicProgram" program

    Assert.That(generated, Does.Contain("LookupDynamicCell(\"SCORE\").Value = 1;"))
    Assert.That(generated, Does.Contain("v0_COUNTER.Value = CoerceAssignmentValue(\"int\", LookupDynamicCell(\"SCORE\").Value);"))
    Assert.That(generated, Does.Contain("__loop0 = new ForLoop(v0_COUNTER, false, 0, 4, false);"))
    Assert.That(generated, Does.Contain("if (!ForLoop.HasPass(__loop0)) switch (__loop0!.Item)"))
    // Each value is worked out when the loop comes to it.
    Assert.That(generated, Does.Contain("case 1: __loop0!.Take(2); break;"))
    Assert.That(generated, Does.Contain("case 2: __loop0!.Start(5); __loop0!.End(6); if (__loop0!.Step(1)) break; goto case 3;"))
    Assert.That(generated, Does.Contain("default: return false;"))

[<Test>]
let ``generateCSharpFromHir flattens sequence for loops when the body has numbered line targets`` () =
    let counterSymbol = SymbolId 0

    let program =
        { SymbolNames = [ counterSymbol, "COUNTER" ] |> Map.ofList
          Globals = [ storage counterSymbol "COUNTER" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Goto(literalInt 30, pos)
              ForSequence(
                LoopId 0,
                counterSymbol,
                [ ForValue(literalInt 1); ForValue(literalInt 2); ForRange(literalInt 5, literalInt 6, literalInt 1); ForValue(literalInt 9) ],
                [ LineNumber(30, pos)
                  BuiltInCall(Print, None, [ ReadVar(counterSymbol, HirType.Int, pos) ], pos) ],
                pos) ] }

    let generated = generateCSharpFromHir "FlatSequenceForProgram" program

    Assert.That(generated, Does.Contain("case 30: goto line_30;"))
    Assert.That(generated, Does.Contain("__loop0 = new ForLoop(v0_COUNTER, false, 0, 4, false);"))
    Assert.That(generated, Does.Contain("if (!ForLoop.HasPass(__loop0)) switch (__loop0!.Item)"))
    Assert.That(generated, Does.Contain("default: goto __loop0Exit;"))
    Assert.That(generated, Does.Not.Contain("FOR ... TO ... with prefix/suffix sequence"))

[<Test>]
let ``generateCSharpFromHir emits gosub dispatch and when error runtime hooks`` () =
    let valueSymbol = SymbolId 0

    let program =
        { SymbolNames = [ valueSymbol, "VALUE" ] |> Map.ofList
          Globals = [ storage valueSymbol "VALUE" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ WhenError(0, [ BuiltInCall(NamedBuiltIn "CONTINUE", None, [], pos) ], pos)
              LineNumber(100, pos)
              BuiltInCall(NamedBuiltIn "POKE_W", None, [ literalInt -1; literalInt 1 ], pos)
              OnGosub(literalInt 1, [ literalInt 100 ], pos)
              Return(None, pos) ] }

    let generated = generateCSharpFromHir "ErrorProgram" program

    Assert.That(generated, Does.Contain("private static Func<Exception, ErrorAction>? __activeErrorHandler;"))
    Assert.That(generated, Does.Contain("ErrorAction __whenError0(Exception __sbError)"))
    Assert.That(generated, Does.Contain("RecordLastError(__sbError, null, 100);"))
    Assert.That(generated, Does.Contain("__activeErrorHandler = __whenError0;"))
    Assert.That(generated, Does.Contain("catch (Exception __sbError)"))
    Assert.That(generated, Does.Contain("var __errorAction = __activeErrorHandler(__sbError);"))
    Assert.That(generated, Does.Contain("ExecuteBuiltInStatement(\"CONTINUE\", null);"))
    Assert.That(generated, Does.Contain("catch (RetryControlException ex)"))
    Assert.That(generated, Does.Contain("catch (ContinueControlException ex)"))
    Assert.That(generated, Does.Contain("var __chosen = AsInteger(1);"))
    Assert.That(generated, Does.Contain("case 1:"))
    Assert.That(generated, Does.Contain("__dispatchLine = 100;"))
    Assert.That(generated, Does.Contain("switch (__gosubStack.Pop())"))

[<Test>]
let ``generateCSharpFromHir emits local dispatch for numbered lines inside when error handlers`` () =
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
              BuiltInCall(NamedBuiltIn "POKE_W", None, [ literalInt -1; literalInt 1 ], pos)
              BuiltInCall(NamedBuiltIn "STOP", None, [], pos) ] }

    let generated = generateCSharpFromHir "WhenErrorLineDispatchProgram" program

    Assert.That(generated, Does.Contain("int? __whenError0DispatchLine = null;"))
    Assert.That(generated, Does.Contain("__whenError0DispatchLine = 210;"))
    Assert.That(generated, Does.Contain("case 200: goto line_200;"))
    Assert.That(generated, Does.Contain("case 210: goto line_210;"))
    Assert.That(generated, Does.Not.Contain("The generated C# backend cannot emit numbered line targets inside WHEN ERROR"))

[<Test>]
let ``generateCSharpFromHir emits routine end line dispatch as routine exit`` () =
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
          Main = [ ProcCall(routineSymbol, None, [], pos) ] }

    let generated = generateCSharpFromHir "RoutineEndDispatchProgram" program

    Assert.That(generated, Does.Contain("case 1970: return null;"))
    Assert.That(generated, Does.Contain("__dispatchLine = 1970;"))

[<Test>]
let ``generateCSharpFromHir emits dynamic line control flow without not supported fallbacks`` () =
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
            [ LineNumber(10, pos)
              Assign(WriteVar(targetSymbol, HirType.Int, pos), literalInt 20, pos)
              Assign(WriteVar(selectorSymbol, HirType.Int, pos), literalInt 1, pos)
              Goto(ReadVar(targetSymbol, HirType.Int, pos), pos)
              Gosub(ReadVar(targetSymbol, HirType.Int, pos), pos)
              OnGoto(ReadVar(selectorSymbol, HirType.Int, pos), [ ReadVar(targetSymbol, HirType.Int, pos) ], pos)
              OnGosub(ReadVar(selectorSymbol, HirType.Int, pos), [ ReadVar(targetSymbol, HirType.Int, pos) ], pos)
              LineNumber(20, pos)
              Return(None, pos) ] }

    let generated = generateCSharpFromHir "DynamicLineProgram" program

    Assert.That(generated, Does.Contain("__dispatchLine = FindLine(__lines, AsInteger(v0_TARGET.Value));"))
    Assert.That(generated, Does.Contain("__gosubStack.Push(0);"))
    Assert.That(generated, Does.Contain("__gosubStack.Push(1);"))
    Assert.That(generated, Does.Contain("var __chosen = AsInteger(v1_SEL.Value);"))
    Assert.That(generated, Does.Contain("case 1:"))
    Assert.That(generated, Does.Not.Contain("Dynamic GOTO is not supported by the generated backend yet."))
    Assert.That(generated, Does.Not.Contain("Dynamic GOSUB is not supported by the generated backend yet."))
    Assert.That(generated, Does.Not.Contain("GOTO is not supported by the generated backend yet."))

[<Test>]
let ``generateCSharpFromHir treats string character by reference actuals as invalid parameters`` () =
    let textSymbol = SymbolId 0
    let routineSymbol = SymbolId 1
    let parameterSymbol = SymbolId 2
    let leftBuiltin = SymbolId 3

    let program =
        { SymbolNames =
            [ textSymbol, "TEXT$"
              routineSymbol, "PROC"
              parameterSymbol, "P$"
              leftBuiltin, "LEFT$" ]
            |> Map.ofList
          Globals = [ storage textSymbol "TEXT$" HirType.String GlobalStorage ]
          Routines =
            [ { Name = "PROC"
                Symbol = routineSymbol
                Parameters = [ parameter parameterSymbol "P$" HirType.String (RoutineParameterStorage "PROC") FlexibleBinding ]
                Locals = []
                Body = [ Return(None, pos) ]
                ReturnType = None
                EndLineNumber = None
                Position = pos } ]
          DataEntries = []
          RestorePoints = []
          Main =
            [ ProcCall(routineSymbol, None, [ RefArg(WriteStringChar(textSymbol, literalInt 1, HirType.String, pos)) ], pos)
              BuiltInCall(NamedBuiltIn "PRINT", None, [ CallFunc(leftBuiltin, [ RefArg(WriteStringChar(textSymbol, literalInt 1, HirType.String, pos)); ValueArg(literalInt 1) ], HirType.String, pos) ], pos) ] }

    let generated = generateCSharpFromHir "InvalidRefProgram" program

    Assert.That(generated, Does.Contain("InvalidReferenceActualCell(\"String character targets cannot be used as by-reference storage locations.\")"))
    Assert.That(generated, Does.Contain("InvalidReferenceActualValue(\"String character targets cannot be used as by-reference storage locations.\")"))
    Assert.That(generated, Does.Not.Contain("String character targets cannot be passed by reference in the generated C# backend yet."))
    Assert.That(generated, Does.Not.Contain("String character reference arguments are not supported by built-in calls in the generated C# backend yet."))

[<Test>]
let ``generateCSharpFromHir emits nested numbered lines in main when line control flow is present`` () =
    let targetSymbol = SymbolId 0

    let program =
        { SymbolNames = [ targetSymbol, "TARGET" ] |> Map.ofList
          Globals = [ storage targetSymbol "TARGET" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(targetSymbol, HirType.Int, pos), literalInt 100, pos)
              Goto(ReadVar(targetSymbol, HirType.Int, pos), pos)
              If(literalInt 1, [ LineNumber(100, pos) ], None, pos) ] }

    let generated = generateCSharpFromHir "NestedMainLineProgram" program

    Assert.That(generated, Does.Not.Contain("#warning Main contains numbered line targets inside structured scopes."))
    Assert.That(generated, Does.Contain("if (!IsTrue(1)) goto __if_end_"))
    Assert.That(generated, Does.Contain("line_100: ;"))

[<Test>]
let ``generateCSharpFromHir emits nested numbered lines in routines when line control flow is present`` () =
    let routineSymbol = SymbolId 0

    let program =
        { SymbolNames = [ routineSymbol, "PROC" ] |> Map.ofList
          Globals = []
          Routines =
            [ { Name = "PROC"
                Symbol = routineSymbol
                Parameters = []
                Locals = []
                Body =
                    [ Goto(literalInt 200, pos)
                      Repeat(LoopId 0, AnonymousLoop, [ LineNumber(200, pos) ], pos) ]
                ReturnType = None
                EndLineNumber = None
                Position = pos } ]
          DataEntries = []
          RestorePoints = []
          Main = [] }

    let generated = generateCSharpFromHir "NestedRoutineLineProgram" program

    Assert.That(generated, Does.Not.Contain("#warning Routine 'PROC' contains numbered line targets inside structured scopes."))
    Assert.That(generated, Does.Contain("case 200: goto line_200;"))
    // Its end goes round the loop again, however the body was reached.
    Assert.That(generated, Does.Contain("goto __loop0Next;"))
    Assert.That(generated, Does.Contain("__loop0Next: ;"))
    Assert.That(generated, Does.Contain("__loop0Exit: ;"))

[<Test>]
let ``generateCSharpFromHir still avoids extra jump state for programs without line control flow`` () =
    let valueSymbol = SymbolId 0

    let program =
        { SymbolNames = [ valueSymbol, "VALUE" ] |> Map.ofList
          Globals = [ storage valueSymbol "VALUE" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(valueSymbol, HirType.Int, pos), literalInt 1, pos)
              Repeat(LoopId 0, AnonymousLoop, [ Exit(LoopId 0, pos) ], pos) ] }

    let generated = generateCSharpFromHir "NoJumpProgram" program

    Assert.That(generated, Does.Not.Contain("#warning Main contains numbered line targets inside structured scopes."))
    Assert.That(generated, Does.Not.Contain("__loop0Initialized"))
    Assert.That(generated, Does.Not.Contain("__dispatchLine"))
