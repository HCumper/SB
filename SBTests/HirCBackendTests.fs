module SBTests.HirCBackendTests

open NUnit.Framework

open Types
open HIR
open HirCBackend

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
let ``generateCFromHir coerces string assignment into real target`` () =
    let valueSymbol = SymbolId 0

    let program: HirProgram =
        { SymbolNames = [ valueSymbol, "VALUE" ] |> Map.ofList
          Globals = [ storage valueSymbol "VALUE" HirType.Float GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main = [ Assign(WriteVar(valueSymbol, HirType.Float, pos), literalString "3.25", pos) ] }

    let generated = generateCFromHir "coercion_program" program

    Assert.That(generated, Does.Contain("(&v0_VALUE)->value = coerce_assignment_value(TYPE_FLOAT, make_string(\"3.25\"));"))

[<Test>]
let ``generateCFromHir coerces numeric assignment into string target`` () =
    let valueSymbol = SymbolId 0

    let program: HirProgram =
        { SymbolNames = [ valueSymbol, "VALUE$" ] |> Map.ofList
          Globals = [ storage valueSymbol "VALUE$" HirType.String GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main = [ Assign(WriteVar(valueSymbol, HirType.String, pos), literalInt 3, pos) ] }

    let generated = generateCFromHir "string_coercion_program" program

    Assert.That(generated, Does.Contain("store_string(&v0_VALUE_, make_int(3));"))

[<Test>]
let ``generateCFromHir emits globals routines labels and loop jumps`` () =
    let globalSymbol = SymbolId 0
    let routineSymbol = SymbolId 1
    let parameterSymbol = SymbolId 2

    let program =
        { SymbolNames = [ globalSymbol, "X"; routineSymbol, "PROC"; parameterSymbol, "P" ] |> Map.ofList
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
            [ { Slot = DataSlotId 0; Value = literalInt 2; Position = pos; LineNumber = Some 20 }
              { Slot = DataSlotId 1; Value = literalString "HELLO"; Position = pos; LineNumber = Some 20 } ]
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

    let generated = generateCFromHir "sample_program" program

    Assert.That(generated, Does.Contain("#include \"sbruntime_c.h\""))
    Assert.That(generated, Does.Contain("static Cell v0_X;"))
    Assert.That(generated, Does.Contain("static Value r1_PROC(ParamBinding v2_P_arg);"))
    Assert.That(generated, Does.Contain("DataValue sb_data[] = { { TYPE_INT, 2, 2, NULL, NULL, 0 }, { TYPE_STRING, 0, 0.0, \"HELLO\", NULL, 5 } };"))
    Assert.That(generated, Does.Contain("int main(void);"))
    Assert.That(generated, Does.Contain("line_10: ;"))
    Assert.That(generated, Does.Contain("goto loop_0_next;"))
    Assert.That(generated, Does.Contain("loop_1_exit: ;"))
    Assert.That(generated, Does.Contain("execute_input(make_null(), 1, 1, make_string(\"How many?\"));"))
    Assert.That(generated, Does.Contain("v0_X = make_cell(make_int(0));"))
    Assert.That(generated, Does.Contain("register_global(\"X\", &v0_X);"))
    Assert.That(generated, Does.Contain("(v2_P)->value"))
    Assert.That(generated, Does.Contain("(&v0_X)->value = read_data_value(TYPE_INT);"))
    Assert.That(generated, Does.Contain("restore_to_line(as_integer(make_int(20)));"))
    Assert.That(generated, Does.Match("case 1:\\s+goto line_10;"))
    // There is no line 20 or later here, so the program ends.
    Assert.That(generated, Does.Match("case 2:\\s+exit\\(0\\);"))
    Assert.That(generated, Does.Contain("sb_runtime_init();"))
    Assert.That(generated, Does.Contain("static GosubStack __gosub;"))
    Assert.That(generated, Does.Contain("sb_push_gosub(&__gosub, 0); goto line_10;"))
    Assert.That(generated, Does.Contain("__gosub_return_0: ;"))
    Assert.That(generated, Does.Not.Contain("_P_(("))
    Assert.That(generated, Does.Not.Contain("for (int "))

[<Test>]
let ``generateCFromHir emits arrays routine calls and builtin function calls`` () =
    let globalSymbol = SymbolId 0
    let arraySymbol = SymbolId 1
    let routineSymbol = SymbolId 2
    let builtInSymbol = SymbolId 3

    let program =
        { SymbolNames = [ globalSymbol, "TOTAL"; arraySymbol, "A"; routineSymbol, "DOUBLEIT"; builtInSymbol, "ABS" ] |> Map.ofList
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
              Assign(WriteVar(globalSymbol, HirType.Int, pos), ReadArrayElem(arraySymbol, [ literalInt 1 ], HirType.Int, pos), pos) ] }

    let generated = generateCFromHir "expr_program" program

    Assert.That(generated, Does.Contain("v1_A = make_cell(make_array(TYPE_INT));"))
    Assert.That(generated, Does.Contain("set_array_value(&v1_A, r2_DOUBLEIT(), 1, make_int(1));"))
    Assert.That(generated, Does.Contain("(&v0_TOTAL)->value = coerce_assignment_value(TYPE_INT, invoke_builtin_function(\"ABS\", 1, negate_value(make_int(4))));"))
    Assert.That(generated, Does.Contain("get_array_value(&v1_A, 1, make_int(1))"))
    Assert.That(generated, Does.Not.Match("line_[0-9]"))
    Assert.That(generated, Does.Not.Contain("goto line_"))
    Assert.That(generated, Does.Not.Contain("_P_(("))

[<Test>]
let ``generateCFromHir expands ranged rnd into two builtin arguments`` () =
    let rndSymbol = SymbolId 0
    let valueSymbol = SymbolId 1

    let program =
        { SymbolNames = [ rndSymbol, "RND"; valueSymbol, "VALUE" ] |> Map.ofList
          Globals = [ storage valueSymbol "VALUE" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(
                WriteVar(valueSymbol, HirType.Int, pos),
                CallFunc(
                    rndSymbol,
                    [ ValueArg(Binary(SliceRange, literalInt 2, literalInt 4, HirType.Int, pos)) ],
                    HirType.Int,
                    pos),
                pos) ] }

    let generated = generateCFromHir "rnd_range_program" program

    Assert.That(generated, Does.Contain("invoke_builtin_function(\"RND\", 2, make_int(2), make_int(4))"))

[<Test>]
let ``generateCFromHir registers declared array dimensions for dimn support`` () =
    let arraySymbol = SymbolId 0
    let dimnSymbol = SymbolId 1
    let resultSymbol = SymbolId 2

    let program =
        { SymbolNames = [ arraySymbol, "A"; dimnSymbol, "DIMN"; resultSymbol, "RESULT" ] |> Map.ofList
          Globals =
            [ { storage arraySymbol "A" (HirType.Array HirType.Int) GlobalStorage with Dimensions = Some [ 10; 17 ] }
              storage resultSymbol "RESULT" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(
                WriteVar(resultSymbol, HirType.Int, pos),
                CallFunc(
                    dimnSymbol,
                    [ ValueArg(ReadVar(arraySymbol, HirType.Array HirType.Int, pos))
                      ValueArg(literalInt 2) ],
                    HirType.Int,
                    pos),
                pos) ] }

    let generated = generateCFromHir "dimn_program" program

    Assert.That(generated, Does.Contain("register_array_dimensions(&v0_A, TYPE_INT, 2, 10, 17);"))
    Assert.That(generated, Does.Contain("get_dimension(&v0_A, as_int(make_int(2)))"))

[<Test>]
let ``generateCFromHir includes expanded runtime support for memory channels and built-ins`` () =
    let memorySymbol = SymbolId 0

    let program =
        { SymbolNames = [ memorySymbol, "PEEK_W" ] |> Map.ofList
          Globals = [ storage memorySymbol "PEEK_W" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ BuiltInCall(NamedBuiltIn "POKE_W", None, [ literalInt 200; literalInt 4660 ], pos)
              BuiltInCall(NamedBuiltIn "RANDOMISE", None, [ literalInt 1234 ], pos)
              BuiltInCall(NamedBuiltIn "OPEN_NEW", Some(ExplicitChannel(literalInt 9)), [ literalString "out.dat" ], pos)
              BuiltInCall(NamedBuiltIn "LINE", None, [ literalInt 0; literalInt 0; literalInt 10; literalInt 10 ], pos)
              Assign(WriteVar(memorySymbol, HirType.Int, pos), CallFunc(memorySymbol, [ ValueArg(literalInt 200) ], HirType.Int, pos), pos) ] }

    let generated = generateCFromHir "runtime_support_program" program

    Assert.That(generated, Does.Contain("#include \"sbruntime_c.h\""))
    Assert.That(generated, Does.Contain("execute_builtin_statement(\"LINE\", make_null(), 4, make_int(0), make_int(0), make_int(10), make_int(10));"))

[<Test>]
let ``generateCFromHir emits string character reads and writes`` () =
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

    let generated = generateCFromHir "string_char_program" program

    Assert.That(generated, Does.Contain("set_string_char_value(&v0_TEXT_, as_int(make_int(2)), make_string(\"Z\"));"))
    Assert.That(generated, Does.Contain("store_string(&v1_CH_, get_string_char_value(&v0_TEXT_, as_int(make_int(2))));"))
    Assert.That(generated, Does.Contain("set_string_char_value(&v0_TEXT_, as_int(make_int(1)), read_input_value(TYPE_STRING));"))
    Assert.That(generated, Does.Contain("set_string_char_value(&v0_TEXT_, as_int(make_int(1)), read_data_value(TYPE_NULL));"))

[<Test>]
let ``generateCFromHir emits dynamic scope lookups and by reference parameter bindings`` () =
    let globalSymbol = SymbolId 0
    let routineSymbol = SymbolId 1
    let parameterSymbol = SymbolId 2

    let program =
        { SymbolNames = [ globalSymbol, "TOTAL"; routineSymbol, "BUMP"; parameterSymbol, "P" ] |> Map.ofList
          Globals = [ storage globalSymbol "TOTAL" HirType.Int GlobalStorage ]
          Routines =
            [ { Name = "BUMP"
                Symbol = routineSymbol
                Parameters = [ parameter parameterSymbol "P" HirType.Int (RoutineParameterStorage "BUMP") FlexibleBinding ]
                Locals = []
                Body =
                  [ Assign(DynamicWriteVar("TOTAL", HirType.Int, pos), Binary(Add, DynamicReadVar("TOTAL", HirType.Int, pos), literalInt 1, HirType.Int, pos), pos)
                    Assign(WriteVar(parameterSymbol, HirType.Int, pos), Binary(Add, ReadVar(parameterSymbol, HirType.Int, pos), literalInt 2, HirType.Int, pos), pos)
                    Return(Some(ReadVar(parameterSymbol, HirType.Int, pos)), pos) ]
                ReturnType = Some HirType.Int
                EndLineNumber = None
                Position = pos } ]
          DataEntries = []
          RestorePoints = []
          Main =
            [ Assign(WriteVar(globalSymbol, HirType.Int, pos), literalInt 1, pos)
              ProcCall(routineSymbol, None, [ RefArg(WriteVar(globalSymbol, HirType.Int, pos)) ], pos)
              Assign(WriteVar(globalSymbol, HirType.Int, pos), CallFunc(routineSymbol, [ ValueArg(literalInt 5) ], HirType.Int, pos), pos) ] }

    let generated = generateCFromHir "dynamic_param_program" program

    Assert.That(generated, Does.Contain("register_global(\"TOTAL\", &v0_TOTAL);"))
    Assert.That(generated, Does.Contain("push_dynamic_frame(__frame_bindings, 1);"))
    Assert.That(generated, Does.Contain("__frame_bindings[0].cell = v2_P;"))
    Assert.That(generated, Does.Contain("store_value(lookup_dynamic_cell(\"TOTAL\"), add_value((lookup_dynamic_cell(\"TOTAL\"))->value, make_int(1)));"))
    Assert.That(generated, Does.Contain("r1_BUMP(make_ref_arg(&v0_TOTAL));"))
    Assert.That(generated, Does.Contain("r1_BUMP(make_value_arg(make_float(5)))"))

[<Test>]
let ``generateCFromHir emits sequence for dispatch`` () =
    let counterSymbol = SymbolId 0

    let program =
        { SymbolNames = [ counterSymbol, "COUNTER" ] |> Map.ofList
          Globals = [ storage counterSymbol "COUNTER" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ ForSequence(LoopId 0, counterSymbol, [ ForValue(literalInt 1); ForValue(literalInt 2); ForRange(literalInt 5, literalInt 6, literalInt 1); ForValue(literalInt 9) ], [ Next(LoopId 0, pos) ], pos) ] }

    let generated = generateCFromHir "sequence_loop_program" program

    // The loop's state is outside its block, which GO SUB and GO TO can leave and come back to.
    Assert.That(generated, Does.Contain("static ForLoop loop_0;"))
    Assert.That(generated, Does.Contain("loop_0 = new_for_loop(&v0_COUNTER, 0, 0, 4, 0);"))
    Assert.That(generated, Does.Contain("if (!next_in_for_range(&loop_0)) switch (loop_0.item)"))
    // Each value is worked out when the loop comes to it.
    Assert.That(generated, Does.Contain("case 1: take_for_value(&loop_0, make_int(2)); break;"))
    Assert.That(generated, Does.Contain("case 2: start_for_range(&loop_0, make_int(5));"))
    // After the last pass the program goes on behind the NEXT that ended it.
    Assert.That(generated, Does.Contain("loop_0.ended_by = 1;"))
    Assert.That(generated, Does.Contain("default: switch (take_for_next(&loop_0))"))
    Assert.That(generated, Does.Contain("case 1: goto loop_0_after_1;"))
    Assert.That(generated, Does.Contain("goto loop_0_exit;"))
    Assert.That(generated, Does.Not.Contain("Sequence FOR loops are not supported by the generated C backend yet."))

[<Test>]
let ``generateCFromHir emits when error handler dispatch when needed`` () =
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
              Return(None, pos) ] }

    let generated = generateCFromHir "when_error_program" program

    Assert.That(generated, Does.Contain("sb_set_when_error(0, 0, NULL);"))
    Assert.That(generated, Does.Contain("static int run_main(int __clause)"))
    Assert.That(generated, Does.Contain("sb_push_error_frame(&__err_jmp, 1);"))
    Assert.That(generated, Does.Contain("__action = sb_handle_error(run_clause, __stmt, sb_statements[__stmt].line, NULL);"))
    Assert.That(generated, Does.Contain("case 0: return run_main(clause);"))
    Assert.That(generated, Does.Contain("__when_error_0: ;"))
    Assert.That(generated, Does.Contain("__action = 2;"))
    Assert.That(generated, Does.Contain("goto __clause_done;"))

[<Test>]
let ``generateCFromHir emits dynamic goto and gosub line dispatch`` () =
    let targetSymbol = SymbolId 0

    let program =
        { SymbolNames = [ targetSymbol, "TARGET" ] |> Map.ofList
          Globals = [ storage targetSymbol "TARGET" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ LineNumber(10, pos)
              Assign(WriteVar(targetSymbol, HirType.Int, pos), literalInt 20, pos)
              Goto(ReadVar(targetSymbol, HirType.Int, pos), pos)
              LineNumber(20, pos)
              Gosub(ReadVar(targetSymbol, HirType.Int, pos), pos)
              Return(None, pos) ] }

    let generated = generateCFromHir "dynamic_line_program" program

    Assert.That(generated, Does.Contain("int line = sb_find_line(as_integer((&v0_TARGET)->value));"))
    Assert.That(generated, Does.Contain("case 10: goto line_10;"))
    Assert.That(generated, Does.Contain("case 20: goto line_20;"))
    Assert.That(generated, Does.Contain("sb_raise_error(-21, \"ERR_BL\", \"Bad line of Basic\");"))
    Assert.That(generated, Does.Not.Contain("Dynamic GOTO is not supported by the generated C backend yet."))
    Assert.That(generated, Does.Not.Contain("Dynamic GOSUB is not supported by the generated C backend yet."))

[<Test>]
let ``generateCFromHir emits dynamic on goto and on gosub target dispatch`` () =
    let selectorSymbol = SymbolId 0
    let targetSymbol = SymbolId 1

    let program =
        { SymbolNames = [ selectorSymbol, "SEL"; targetSymbol, "TARGET" ] |> Map.ofList
          Globals =
            [ storage selectorSymbol "SEL" HirType.Int GlobalStorage
              storage targetSymbol "TARGET" HirType.Int GlobalStorage ]
          Routines = []
          DataEntries = []
          RestorePoints = []
          Main =
            [ LineNumber(10, pos)
              OnGoto(ReadVar(selectorSymbol, HirType.Int, pos), [ ReadVar(targetSymbol, HirType.Int, pos); literalInt 10 ], pos)
              OnGosub(ReadVar(selectorSymbol, HirType.Int, pos), [ ReadVar(targetSymbol, HirType.Int, pos); literalInt 10 ], pos)
              Return(None, pos) ] }

    let generated = generateCFromHir "dynamic_on_line_program" program

    Assert.That(generated, Does.Contain("case 1:"))
    Assert.That(generated, Does.Contain("int line = sb_find_line(as_integer((&v1_TARGET)->value));"))
    Assert.That(generated, Does.Not.Contain("Dynamic GOSUB is not supported by the generated C backend yet."))
