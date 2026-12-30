module SBTests.SemanticAnalyzerTests

open Antlr4.Runtime
open NUnit.Framework

open Types
open ProcessingTypes
open SyntaxAst
open ScopeNames
open ParseTreeVisitor
open SemanticAnalyzer
open SymbolTableManager
open FSharpPlus.Data

let private parseProgram (input: string) =
    let inputStream = AntlrInputStream(input)
    let lexer = CompilerPipeline.createLexer inputStream
    let tokenStream = CommonTokenStream(lexer)
    let parser = SBParser(tokenStream)
    parser.program()

let private analyzeProgram (input: string) =
    let ast =
        parseProgram input
        |> convertTreeToAst
        |> List.head

    let initialState =
        { Ast = ast
          SymTab = emptySymbolTable
          CurrentScope = globalScope
          InParameterList = false
          ImplicitTyping = Map.empty
          Facts = []
          ExpressionFacts = []
          Diagnostics = []
          Errors = []
          ExprTypes = Map.empty
          TargetTypes = Map.empty
          ResolvedSymbols = Map.empty
          RoutineSymbols = Map.empty
          ParameterSymbols = Map.empty
          ActiveLoops = []
          InClause = false
          WholeArrayArguments = Set.empty }

    let seededState = prePopulateSymbolTable initialState
    let (_, analyzedState) = State.run (addToTable Overwrite ast seededState) seededState
    analyzedState

let private warnings (state: ProcessingState) =
    state.Diagnostics
    |> List.filter (fun diagnostic -> diagnostic.Severity = DiagnosticSeverity.Warning)
    |> List.map (fun diagnostic -> diagnostic.Message)

[<Test>]
let ``assignment declares writable target but unresolved read stays an error`` () =
    let analyzed = analyzeProgram "10 y = x + 1\n"

    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "y"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "x"), Is.False)
    Assert.That(analyzed.Errors, Has.Some.Contains("Unresolved reference 'x'"))

    let declarationFacts =
        analyzed.Facts
        |> List.filter (fun fact -> fact.Name = "y" && fact.Kind = DeclarationSite)
    Assert.That(declarationFacts, Has.Length.EqualTo(1))

[<Test>]
let ``unknown procedure calls are tracked as call sites instead of declarations`` () =
    let analyzed = analyzeProgram "10 DoThing 1\n"

    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey("DoThing"), Is.False)
    Assert.That(analyzed.Errors, Has.Some.Contains("Unresolved call 'DoThing'"))

    let callFacts =
        analyzed.Facts
        |> List.filter (fun fact -> fact.Name = "DoThing" && fact.Kind = CallSite)
    Assert.That(callFacts, Has.Length.EqualTo(1))

[<Test>]
let ``semantic diagnostics expose structured code scope and position`` () =
    let analyzed = analyzeProgram "10 PRINT missing\n"

    let unresolvedReference =
        analyzed.Diagnostics
        |> List.tryFind (fun diagnostic -> diagnostic.Code = SemanticDiagnosticCode.UnresolvedReference)

    match unresolvedReference with
    | Some diagnostic ->
        Assert.That(diagnostic.Message, Does.Contain("Unresolved reference 'missing'"))
        Assert.That(diagnostic.Scope, Is.EqualTo(globalScope))
        Assert.That(diagnostic.SymbolName, Is.EqualTo(Some "missing"))
        Assert.That(diagnostic.Position |> Option.map (fun p -> p.EditorLineNo), Is.EqualTo(Some 1))
    | None -> Assert.Fail("Expected unresolved reference diagnostic")

[<Test>]
let ``parameter references resolve within procedure scope`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure main(paramtype)\n20 PRINT paramtype\n30 END DEFine\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.SymTab["main"].Symbols.ContainsKey(normalizeIdentifier "paramtype"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "paramtype"), Is.False)

    let paramReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "paramtype"
            && fact.Kind = ReferenceSite
            && fact.Scope = "main"
            && fact.Category = Some SymbolCategory.Parameter)

    let printCall =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "PRINT"
            && fact.Kind = CallSite
            && fact.Category = Some SymbolCategory.BuiltIn)

    Assert.That(paramReference.IsSome, Is.True)
    Assert.That(printCall.IsSome, Is.True)

[<Test>]
let ``reference statement marks referenced parameter as by reference`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure main(value,total)\n20 REFERENCE total\n30 END DEFine\n"

    match analyzed.SymTab["main"].Symbols[normalizeIdentifier "value"] with
    | ParameterSym sym -> Assert.That(sym.Passing, Is.EqualTo(Flexible))
    | other -> Assert.Fail($"Expected parameter symbol for value, got %A{other}")

    match analyzed.SymTab["main"].Symbols[normalizeIdentifier "total"] with
    | ParameterSym sym -> Assert.That(sym.Passing, Is.EqualTo(ByReference))
    | other -> Assert.Fail($"Expected parameter symbol for total, got %A{other}")

[<Test>]
let ``printed diagnostics name the BASIC line`` () =
    let analyzed = analyzeProgram "10 x=y+1\n20 DEFine PROCedure p(a)\n30 END DEFine q\n40 p\n"
    let printed = analyzed.Diagnostics |> List.map SemanticAnalysisFacts.formatDiagnostic

    Assert.That(printed, Has.Member("Error UnresolvedReference [y] line 10 (1:5): Unresolved reference 'y'"))
    Assert.That(printed, Has.Member("Warning Generic [q] line 20 (2:3): END DEFine at line 30 names 'q', but closes routine 'p'"))
    Assert.That(printed, Has.Member("Warning InvalidCallArity [p] line 40 (4:3): Call to 'p' gives 0 of its 1 argument(s): the rest are empty"))

[<Test>]
let ``END DEFine naming another routine is a warning`` () =
    // Turbo ignores END DEFine's name (P 22886).
    let analyzed =
        analyzeProgram "10 DEFine PROCedure main\n20 END DEFine other\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(warnings analyzed, Has.Some.Contains("END DEFine at line 20 names 'other', but closes routine 'main'"))

[<Test>]
let ``for closing name mismatch reports semantic error`` () =
    let analyzed =
        analyzeProgram "10 FOR i = 1 TO 2\n20 END FOR j\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Closing name 'j' does not match FOR loop 'i'"))

[<Test>]
let ``repeat closing name mismatch reports semantic error`` () =
    let analyzed =
        analyzeProgram "10 REPeat outer\n20 END REPeat inner\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Closing name 'inner' does not match REPEAT loop 'outer'"))

[<Test>]
let ``not accepts real operands via integer coercion`` () =
    let analyzed =
        analyzeProgram "10 value = 1.5\n20 result = NOT value\n"

    Assert.That(analyzed.Errors, Is.Empty)

    let invalidOperandTypes =
        analyzed.Diagnostics
        |> List.filter (fun diagnostic -> diagnostic.Code = SemanticDiagnosticCode.InvalidOperandTypes)

    Assert.That(invalidOperandTypes, Is.Empty)

[<Test>]
let ``not accepts forward assigned unknown operands without premature type error`` () =
    let analyzed =
        analyzeProgram "10 IF NOT qualify THEN LET flag = 1\n20 qualify = 0\n"

    let invalidOperandTypes =
        analyzed.Diagnostics
        |> List.filter (fun diagnostic -> diagnostic.Code = SemanticDiagnosticCode.InvalidOperandTypes)

    Assert.That(invalidOperandTypes, Is.Empty)

// An untyped parameter has no type until a caller supplies one, nor has a
// local assigned from it; unary +/- accepts them as binary arithmetic does.
[<TestCase("10 p 2\n20 STOP\n100 DEFine PROCedure p(v)\n110 PRINT -v\n120 END DEFine\n")>]
[<TestCase("10 p 2\n20 STOP\n100 DEFine PROCedure p(v)\n110 LOCal t\n120 t=v:PRINT -t;+t\n130 END DEFine\n")>]
let ``unary minus accepts untyped procedure parameters and locals`` (source: string) =
    let analyzed = analyzeProgram source
    Assert.That(analyzed.Errors, Is.Empty)
    let invalidOperandTypes =
        analyzed.Diagnostics
        |> List.filter (fun diagnostic -> diagnostic.Code = SemanticDiagnosticCode.InvalidOperandTypes)
    Assert.That(invalidOperandTypes, Is.Empty)

// SuperBASIC's LOCal arrays are visible to the routines a routine calls.
[<Test>]
let ``a callee may index its caller's LOCal array`` () =
    let analyzed =
        analyzeProgram "10 a\n20 STOP\n100 DEFine PROCedure a\n110 LOCal x%(3)\n120 b\n130 END DEFine\n200 DEFine PROCedure b\n210 x%(1)=5\n220 PRINT x%(1)\n230 END DEFine\n"
    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``a routine's own scalar still cannot be indexed`` () =
    let analyzed =
        analyzeProgram "10 a\n20 STOP\n100 DEFine PROCedure a\n110 LOCal x%(3)\n120 b\n130 END DEFine\n200 DEFine PROCedure b\n205 LOCal x%\n210 PRINT x%(1)\n230 END DEFine\n"
    Assert.That(analyzed.Errors, Has.Some.Contains("Scalar 'x%' cannot be indexed"))

[<Test>]
let ``Turbo Toolkit keywords resolve`` () =
    let analyzed =
        analyzeProgram "10 CURSOR_ON : RETRY_HERE : x=BASIC_L(4) : p$=PEEK$(x,2)\n20 IF COMPILED : SET_PRIORITY 0,0,0\n30 STOP\n"
    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``toolkit keywords repeat no built-in name`` () =
    // A built-in name is reserved in every program, a toolkit's only where the program leaves it free.
    Assert.That(Set.intersect ExtensionNames.toolkitNames BuiltIns.callableBuiltInNames, Is.Empty)

[<Test>]
let ``a program may use SMSQ/E keywords as its own names`` () =
    let analyzed =
        analyzeProgram "10 machine=2 : DIM language$(3) : quit machine\n20 STOP\n100 DEFine PROCedure quit(reset)\n110 PRINT reset;language$\n120 END DEFine\n"
    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``LEN takes a number and a string function may return one`` () =
    let analyzed = analyzeProgram "10 PRINT LEN(123);f$(1)\n20 STOP\n100 DEFine FuNction f$(v)\n110 RETurn v+1\n120 END DEFine\n"
    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``unary minus still rejects a procedure name`` () =
    let analyzed = analyzeProgram "10 x=-p\n20 STOP\n100 DEFine PROCedure p\n110 END DEFine\n"
    Assert.That(analyzed.Errors, Has.Some.Contains("Operator '-' expects a numeric-compatible expression"))

[<Test>]
let ``dim inside procedure without local remains globally resolvable`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure initialise\n20 DIM score(100)\n30 END DEFine\n40 PRINT score(1)\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "score"), Is.True)
    Assert.That(analyzed.SymTab["initialise"].Symbols.ContainsKey(normalizeIdentifier "score"), Is.False)

    let scoreReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "score"
            && fact.Kind = ReferenceSite
            && fact.Scope = globalScope
            && fact.Category = Some SymbolCategory.Array)

    Assert.That(scoreReference.IsSome, Is.True)

[<Test>]
let ``local statement with dimensions declares local array`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure main\n20 LOCal work(10)\n30 PRINT work(1)\n40 END DEFine\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.SymTab["main"].Symbols.ContainsKey(normalizeIdentifier "work"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "work"), Is.False)

    let workReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "work"
            && fact.Kind = ReferenceSite
            && fact.Scope = "main"
            && fact.Category = Some SymbolCategory.Array)

    Assert.That(workReference.IsSome, Is.True)

[<Test>]
let ``assignment inside procedure without local declares global variable`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure initialise\n20 score = 1\n30 END DEFine\n40 PRINT score\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "score"), Is.True)
    Assert.That(analyzed.SymTab["initialise"].Symbols.ContainsKey(normalizeIdentifier "score"), Is.False)

    let scoreReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "score"
            && fact.Kind = ReferenceSite
            && fact.Scope = globalScope
            && fact.Category = Some SymbolCategory.Variable)

    Assert.That(scoreReference.IsSome, Is.True)

[<Test>]
let ``assignment inside procedure respects explicit local declaration`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure main\n20 LOCal score\n30 score = 1\n40 PRINT score\n50 END DEFine\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.SymTab["main"].Symbols.ContainsKey(normalizeIdentifier "score"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "score"), Is.False)

    let scoreReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "score"
            && fact.Kind = ReferenceSite
            && fact.Scope = "main"
            && fact.Category = Some SymbolCategory.Variable)

    Assert.That(scoreReference.IsSome, Is.True)

[<Test>]
let ``input inside procedure without local declares global variable`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure main\n20 INPUT score\n30 PRINT score\n40 END DEFine\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "score"), Is.True)
    Assert.That(analyzed.SymTab["main"].Symbols.ContainsKey(normalizeIdentifier "score"), Is.False)

    let scoreReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "score"
            && fact.Kind = ReferenceSite
            && fact.Scope = globalScope
            && fact.Category = Some SymbolCategory.Variable)

    Assert.That(scoreReference.IsSome, Is.True)

[<Test>]
let ``channel input respects explicit local declaration`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure main\n20 LOCal score\n30 INPUT#0,score\n40 PRINT score\n50 END DEFine\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.SymTab["main"].Symbols.ContainsKey(normalizeIdentifier "score"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "score"), Is.False)

    let scoreReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "score"
            && fact.Kind = ReferenceSite
            && fact.Scope = "main"
            && fact.Category = Some SymbolCategory.Variable)

    Assert.That(scoreReference.IsSome, Is.True)

[<Test>]
let ``inkey resolves as built in expression source`` () =
    let analyzed =
        analyzeProgram "10 x$=INKEY$(-1)\n20 PRINT x$\n"

    Assert.That(analyzed.Errors, Is.Empty)

    let inkeyReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "INKEY$"
            && fact.Kind = ReferenceSite
            && fact.Scope = globalScope
            && fact.Category = Some SymbolCategory.BuiltIn)

    Assert.That(inkeyReference.IsSome, Is.True)

[<Test>]
let ``goto is handled as control flow not a built in call`` () =
    let analyzed =
        analyzeProgram "10 GO TO 100\n100 PRINT \"done\"\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.Facts |> List.exists (fun fact -> fact.Name = "GOTO" && fact.Kind = CallSite), Is.False)

[<Test>]
let ``symbol positions preserve basic line numbers while keeping editor line numbers`` () =
    let analyzed =
        analyzeProgram "100 score = 1\n200 DEFine PROCedure main\n210 LOCal work\n220 END DEFine\n"

    let scoreSymbol = analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "score"]
    let mainSymbol = analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "main"]
    let workSymbol = analyzed.SymTab["main"].Symbols[normalizeIdentifier "work"]

    Assert.That((Symbol.position scoreSymbol).BasicLineNo, Is.EqualTo(Some 100))
    Assert.That((Symbol.position scoreSymbol).EditorLineNo, Is.EqualTo(1))
    Assert.That((Symbol.position mainSymbol).BasicLineNo, Is.EqualTo(Some 200))
    Assert.That((Symbol.position mainSymbol).EditorLineNo, Is.EqualTo(2))
    Assert.That((Symbol.position workSymbol).BasicLineNo, Is.EqualTo(Some 210))
    Assert.That((Symbol.position workSymbol).EditorLineNo, Is.EqualTo(3))

[<Test>]
let ``implicit updates typing rules without declaring symbols`` () =
    let analyzed =
        analyzeProgram "10 IMPLICIT% a,b\n20 PRINT a\n"

    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "a"), Is.False)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "b"), Is.False)
    Assert.That(analyzed.Errors, Has.Some.Contains("Unresolved reference 'a'"))
    Assert.That(analyzed.ImplicitTyping[globalScope].Integers.Contains(normalizeIdentifier "a"), Is.True)
    Assert.That(analyzed.ImplicitTyping[globalScope].Integers.Contains(normalizeIdentifier "b"), Is.True)

[<Test>]
let ``procedure implicit typing applies globally to later declarations`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure main\n20 IMPLICIT% score\n30 END DEFine\n40 score = 1\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "score"), Is.True)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "score"] with
    | VariableSym sym -> Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Integer))
    | other -> Assert.Fail($"Expected variable symbol for score, got %A{other}")

[<Test>]
let ``implicitb and implicitl apply integer-compatible typing and implicitd applies real typing`` () =
    let analyzed =
        analyzeProgram "10 IMPLICITB flag\n20 IMPLICITD ratio\n30 IMPLICITL count\n40 flag = 1\n50 ratio = 1.5\n60 count = 2\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "flag"] with
    | VariableSym sym -> Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Integer))
    | other -> Assert.Fail($"Expected variable symbol for flag, got %A{other}")

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "ratio"] with
    | VariableSym sym -> Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Real))
    | other -> Assert.Fail($"Expected variable symbol for ratio, got %A{other}")

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "count"] with
    | VariableSym sym -> Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Integer))
    | other -> Assert.Fail($"Expected variable symbol for count, got %A{other}")

[<Test>]
let ``manifest declares constants with folded values`` () =
    let analyzed =
        analyzeProgram "10 MANIFEST : TRUE = 1 : FALSE = 0\n20 total = TRUE + 2\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "TRUE"] with
    | ConstantSym sym ->
        Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Integer))
        Assert.That(sym.ValueText, Is.EqualTo(Some "1"))
    | other -> Assert.Fail($"Expected constant symbol for TRUE, got %A{other}")

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "FALSE"] with
    | ConstantSym sym ->
        Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Integer))
        Assert.That(sym.ValueText, Is.EqualTo(Some "0"))
    | other -> Assert.Fail($"Expected constant symbol for FALSE, got %A{other}")

[<Test>]
let ``manifest rejects expressions and requires numeric literals`` () =
    let analyzed =
        analyzeProgram "10 MANIFEST : A = 1 + 2\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("MANIFEST 'A' must be assigned a numeric literal"))

[<Test>]
let ``assignment infers symbol types from expression results`` () =
    let analyzed =
        analyzeProgram "10 total = 1 + 2.5\n20 name$ = \"a\" & \"b\"\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "total"] with
    | VariableSym sym -> Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Real))
    | other -> Assert.Fail($"Expected variable symbol for total, got %A{other}")

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "name$"] with
    | VariableSym sym -> Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.String))
    | other -> Assert.Fail($"Expected variable symbol for name$, got %A{other}")

    let additionResult =
        analyzed.ExpressionFacts
        |> List.tryFind (fun fact ->
            fact.Kind = ExpressionResult
            && fact.Name = "+"
            && fact.Position.EditorLineNo = 1
            && fact.EvaluatedType = Some SBType.Real
            && fact.ValueText = Some "3.5")

    let concatResult =
        analyzed.ExpressionFacts
        |> List.tryFind (fun fact ->
            fact.Kind = ExpressionResult
            && fact.Name = "&"
            && fact.Position.EditorLineNo = 2
            && fact.EvaluatedType = Some SBType.String
            && fact.ValueText = Some "\"ab\"")

    Assert.That(additionResult.IsSome, Is.True)
    Assert.That(concatResult.IsSome, Is.True)

[<Test>]
let ``an assigned constant is not kept as the variable's value`` () =
    let analyzed =
        analyzeProgram "10 base = 1 + 2\n20 total = base + 4\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "base"] with
    | VariableSym sym ->
        Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Real))
        Assert.That(sym.ValueText, Is.EqualTo(None))
    | other -> Assert.Fail($"Expected variable symbol for base, got %A{other}")

[<TestCase("10 a$=\"abc\"\n20 READ a$\n30 PRINT a$+1\n40 DATA \"5\"\n")>]
[<TestCase("10 a$=\"\"\n20 INPUT a$\n30 PRINT 2*a$\n")>]
[<TestCase("10 a$=\"x\"\n20 fill\n30 PRINT SQRT(a$)\n40 DEFine PROCedure fill\n50 a$=\"16\"\n60 END DEFine\n")>]
[<TestCase("10 PRINT \"7.5x\"+1\n")>]
let ``text that may be a number when the program runs is accepted`` source =
    Assert.That((analyzeProgram source).Errors, Is.Empty)

[<Test>]
let ``reassignment clears constant valued symbol state`` () =
    let analyzed =
        analyzeProgram "10 base = 3\n20 base = RND(1)\n30 total = base + 4\n"

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "base"] with
    | VariableSym sym -> Assert.That(sym.ValueText, Is.EqualTo(None))
    | other -> Assert.Fail($"Expected variable symbol for base, got %A{other}")

    let laterUse =
        analyzed.ExpressionFacts
        |> List.tryFind (fun fact ->
            fact.Kind = ExpressionResult
            && fact.Name = "+"
            && fact.Position.EditorLineNo = 3)

    match laterUse with
    | Some fact -> Assert.That(fact.ValueText, Is.EqualTo(None))
    | None -> Assert.Fail("Expected expression result fact for later non-folded addition")

[<Test>]
let ``dim uses folded constant expressions for array bounds`` () =
    let analyzed =
        analyzeProgram "10 DIM score(1+2)\n20 PRINT score(3)\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "score"] with
    | ArraySym sym ->
        Assert.That(sym.Dimensions.Length, Is.EqualTo(1))
        Assert.That(sym.Dimensions[0], Is.EqualTo(3))
    | other -> Assert.Fail($"Expected array symbol for score, got %A{other}")

[<Test>]
let ``single dimension string dim declares a string variable`` () =
    let analyzed =
        analyzeProgram "10 DIM out_file$(100)\n20 out_file$ = \"abc\"\n30 PRINT out_file$\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "out_file$"] with
    | VariableSym sym ->
        Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.String))
    | other -> Assert.Fail($"Expected string variable symbol for out_file$, got %A{other}")

[<Test>]
let ``multi dimension string dim remains an array`` () =
    let analyzed =
        analyzeProgram "10 DIM name$(100,16)\n20 PRINT name$(1,1 TO 10)\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "name$"] with
    | ArraySym sym ->
        Assert.That(sym.Dimensions.Length, Is.EqualTo(2))
        Assert.That(sym.Dimensions[0], Is.EqualTo(100))
        Assert.That(sym.Dimensions[1], Is.EqualTo(16))
    | other -> Assert.Fail($"Expected array symbol for name$, got %A{other}")

[<Test>]
let ``slice bounds accept numeric expressions that coerce to integer`` () =
    let analyzed =
        analyzeProgram "10 c=10/2\n20 x=RND(0 TO c)-c/2\n"

    Assert.That(analyzed.Diagnostics |> List.exists (fun d -> d.Code = SemanticDiagnosticCode.InvalidSliceBounds), Is.False)
    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``assignment rejects function call result as non writable target`` () =
    let analyzed =
        analyzeProgram "10 DEFine FuNction twice(x)\n20 RETurn x*2\n30 END DEFine\n40 twice(2)=10\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Function 'twice' is not a writable assignment target"))

[<Test>]
let ``assignment rejects built in call result as non writable target`` () =
    let analyzed =
        analyzeProgram "10 LEN(\"abc\")=1\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Built-in 'LEN' is not a writable assignment target"))

[<Test>]
let ``assignment rejects built in constant like target`` () =
    let analyzed =
        analyzeProgram "10 PI=3\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Built-in 'PI' is not a writable assignment target"))

[<Test>]
let ``assignment target may shadow built in function name`` () =
    let analyzed =
        analyzeProgram "10 round=1\n20 round=round+1\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "round"] with
    | VariableSym sym -> Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Real))
    | other -> Assert.Fail($"Expected variable symbol for round, got %A{other}")

[<Test>]
let ``assignment target may shadow extension built in name`` () =
    let analyzed =
        analyzeProgram "10 time=1\n20 time=time+1\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "time"] with
    | VariableSym sym -> Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Real))
    | other -> Assert.Fail($"Expected variable symbol for time, got %A{other}")

[<Test>]
let ``procedure cannot be used in expression context`` () =
    let analyzed =
        analyzeProgram "10 DEFine PROCedure show(x)\n20 END DEFine\n30 total = show(1)\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Procedure 'show' cannot be used in expression context"))

[<Test>]
let ``function cannot be used as a statement call`` () =
    let analyzed =
        analyzeProgram "10 DEFine FuNction add(a,b)\n20 RETurn a+b\n30 END DEFine\n40 add 1,2\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Function 'add' cannot be used as a statement call"))

[<Test>]
let ``assignment accepts numeric expression for string target`` () =
    let analyzed =
        analyzeProgram "10 name$ = 1 + 2\n"

    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``assignment accepts coercible string for real target`` () =
    let analyzed =
        analyzeProgram "10 total = 0.5\n20 total = \"3.25\"\n"

    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``assignment rejects non coercible constant string for real target`` () =
    let analyzed =
        analyzeProgram "10 total = 0.5\n20 total = \"abc\"\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Cannot assign String expression to Real target"))

[<Test>]
let ``superbasic arithmetic coerces numeric strings for plus`` () =
    let analyzed =
        analyzeProgram "10 total = \"3\" + \"4\"\n"

    Assert.That(analyzed.Errors, Is.Empty)

    let additionResult =
        analyzed.ExpressionFacts
        |> List.tryFind (fun fact ->
            fact.Kind = ExpressionResult
            && fact.Name = "+"
            && fact.Position.EditorLineNo = 1)

    match additionResult with
    | Some fact ->
        Assert.That(fact.EvaluatedType, Is.EqualTo(Some SBType.Real))
        Assert.That(fact.ValueText, Is.EqualTo(Some "7"))
    | None -> Assert.Fail("Expected expression result fact for numeric string addition")

[<Test>]
let ``superbasic arithmetic reports non coercible string operands`` () =
    let analyzed =
        analyzeProgram "10 total = \"A\" + 1\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Operator '+' cannot coerce operand"))

[<Test>]
let ``if condition rejects string expressions`` () =
    let analyzed =
        analyzeProgram "10 IF \"abc\" THEN PRINT 1\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Condition expression must be numeric"))

[<Test>]
let ``scalar indexed use is rejected`` () =
    let analyzed =
        analyzeProgram "10 score = 1\n20 PRINT score(1)\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Scalar 'score' cannot be indexed"))

[<Test>]
let ``string indexed use is accepted as single char access`` () =
    let analyzed =
        analyzeProgram "10 text$ = \"abc\"\n20 PRINT text$(LEN(text$))\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(analyzed.Diagnostics |> List.exists (fun d -> d.Code = SemanticDiagnosticCode.InvalidIndexing), Is.False)

[<Test>]
let ``array scalar use is rejected`` () =
    let analyzed =
        analyzeProgram "10 DIM score(10)\n20 PRINT score\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Array 'score' used without index"))

[<Test>]
let ``whole arrays can be passed to routines and indexed through a formal`` () =
    let analyzed =
        analyzeProgram "10 DIM a(3)\n20 fill a\n30 PRINT DIMN(a), total(a)\n40 DEFine PROCedure fill(x)\n50 x(1) = 7\n60 END DEFine\n70 DEFine FuNction total(y)\n80 RETurn y(1)\n90 END DEFine\n"

    Assert.That(analyzed.Errors, Is.Empty)

[<TestCase("k(pick(m,1))=1")>]
[<TestCase("k(pick(m,pick(m,2))+1)=1")>]
[<TestCase("n$(pick(m,1))=\"x\"")>]
[<TestCase("n$(1,pick(m,1) TO 3)=\"x\"")>]
[<TestCase("READ k(pick(m,1))")>]
[<TestCase("INPUT k(pick(m,1))")>]
let ``a whole array can be passed inside the index of a target`` (statement: string) =
    let analyzed =
        analyzeProgram $"10 DIM k(3),m(3),n$(3,5)\n20 {statement}\n30 DATA 1\n40 DEFine FuNction pick(q,i)\n50 RETurn q(i)\n60 END DEFine\n"

    Assert.That(analyzed.Errors, Is.Empty)

[<TestCase("k(m)=1")>]
[<TestCase("k(m+1)=1")>]
[<TestCase("k(k(m))=1")>]
[<TestCase("READ k(m)")>]
let ``an array is still no index by itself`` (statement: string) =
    let analyzed = analyzeProgram $"10 DIM k(3),m(3)\n20 {statement}\n30 DATA 1\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Array 'm' used without index"))

[<Test>]
let ``an omitted argument between separators still counts towards the arity`` () =
    let analyzed =
        analyzeProgram "10 test 1,,3\n20 DEFine PROCedure test(p,q,r)\n30 END DEFine\n"

    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``procedure call arity is checked against declared parameters`` () =
    // Missing arguments are empty and extra ones ignored, with Turbo's warnings (P 21254-21318).
    let analyzed =
        analyzeProgram "10 DEFine PROCedure show(x,y)\n20 END DEFine\n30 show 1\n40 show 1,2,3\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(warnings analyzed, Has.Some.Contains("Call to 'show' gives 1 of its 2 argument(s): the rest are empty"))
    Assert.That(warnings analyzed, Has.Some.Contains("Call to 'show' gives 3 argument(s) but it takes 2: the rest are ignored"))

[<Test>]
let ``function call arity is checked in expression context`` () =
    let analyzed =
        analyzeProgram "10 DEFine FuNction add(a,b)\n20 RETURN a+b\n30 END DEFine\n40 total = add(1)\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(warnings analyzed, Has.Some.Contains("Call to 'add' gives 1 of its 2 argument(s): the rest are empty"))

[<Test>]
let ``fixed arity built in calls are validated where modeled`` () =
    let analyzed =
        analyzeProgram "10 value = LEN(\"abc\",1)\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Call to 'LEN' expects 1 argument(s) but received 2"))

[<Test>]
let ``built in string arguments are validated where modeled`` () =
    let analyzed =
        analyzeProgram "10 value = CODE(1)\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Built-in 'CODE' argument 1 must be string-compatible"))

[<Test>]
let ``built in numeric arguments reject non coercible constant strings`` () =
    let analyzed =
        analyzeProgram "10 value = ABS(\"A\")\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Built-in 'ABS' argument 1 must be numeric-compatible"))

[<Test>]
let ``input reads only into variables and prints other values`` () =
    // Turbo prints any value that is not a variable as a prompt (Eval string_mask%, P 21862).
    let prompt = analyzeProgram "10 INPUT 1;(2+3)\n"
    Assert.That(prompt.Errors, Is.Empty)

    let functionName = analyzeProgram "10 DEFine FuNction f\n20 RETurn 1\n30 END DEFine\n40 INPUT f\n"
    Assert.That(functionName.Errors, Is.Not.Empty)

[<Test>]
let ``function return and call expressions propagate inferred string type`` () =
    let analyzed =
        analyzeProgram "10 DEFine FuNction twice$(value$)\n20 RETURN value$ & value$\n30 END DEFine\n40 result$ = twice$(\"a\")\n"

    Assert.That(analyzed.Errors, Is.Empty)

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "twice$"] with
    | FunctionSym sym -> Assert.That(sym.ReturnType, Is.EqualTo(SBType.String))
    | other -> Assert.Fail($"Expected function symbol for twice$, got %A{other}")

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "result$"] with
    | VariableSym sym -> Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.String))
    | other -> Assert.Fail($"Expected variable symbol for result$, got %A{other}")

    let returnConcat =
        analyzed.ExpressionFacts
        |> List.tryFind (fun fact ->
            fact.Kind = ExpressionResult
            && fact.Name = "&"
            && fact.Position.EditorLineNo = 2
            && fact.EvaluatedType = Some SBType.String)

    let functionCallResult =
        analyzed.ExpressionFacts
        |> List.tryFind (fun fact ->
            fact.Kind = ExpressionResult
            && fact.Name = "twice$(...)"
            && fact.Position.EditorLineNo = 4
            && fact.EvaluatedType = Some SBType.String)

    Assert.That(returnConcat.IsSome, Is.True)
    Assert.That(functionCallResult.IsSome, Is.True)

[<Test>]
let ``function return without value is rejected`` () =
    let analyzed =
        analyzeProgram "10 DEFine FuNction missing(x)\n20 RETurn\n30 END DEFine\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Function 'missing' must return a value"))

[<Test>]
let ``exit outside active loop is rejected`` () =
    let analyzed =
        analyzeProgram "10 EXIT outer\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Loop control target 'outer' is not active"))

[<Test>]
let ``next outside active loop is rejected`` () =
    let analyzed =
        analyzeProgram "10 NEXT i\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Loop control target 'i' is not active"))

// As on the QL, the loop has ended with its line, and NEXT finds it finished.
[<Test>]
let ``next after a for loop on one line only gives a warning`` () =
    let analyzed = analyzeProgram "10 FOR i=1 TO 3:PRINT i\n20 IF i=3 THEN NEXT i\n30 PRINT 1\n40 NEXT i\n"

    Assert.That(analyzed.Errors, Is.Empty)
    Assert.That(warnings analyzed |> List.filter _.StartsWith("NEXT i does nothing"), Has.Length.EqualTo 2)

[<TestCase("10 FOR i=1 TO 3:PRINT i\n20 p\n30 DEFine PROCedure p\n40 NEXT i\n50 END DEFine\n")>]
[<TestCase("10 REPeat i:n=n+1:IF n=3 THEN EXIT i\n20 NEXT i\n")>]
let ``next after another loop is rejected`` source =
    Assert.That((analyzeProgram source).Errors, Has.Some.Contains("Loop control target 'i' is not active"))

[<Test>]
let ``next matching active for loop is accepted`` () =
    let analyzed =
        analyzeProgram "10 FOR i=1 TO 3\n20 NEXT i\n"

    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``exit matching active repeat loop is accepted`` () =
    let analyzed =
        analyzeProgram "10 REPeat outer\n20 EXIT outer\n30 END REPeat outer\n"

    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
let ``left and right built in signatures are validated`` () =
    let analyzed =
        analyzeProgram "10 a$ = LEFT$(1,2)\n20 b$ = RIGHT$(\"abc\",\"A\")\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Built-in 'LEFT$' argument 1 must be string-compatible"))
    Assert.That(analyzed.Errors, Has.Some.Contains("Built-in 'RIGHT$' argument 2 must be numeric-compatible"))

[<Test>]
let ``round built in numeric signature is validated`` () =
    let analyzed =
        analyzeProgram "10 value = ROUND(\"A\")\n"

    Assert.That(analyzed.Errors, Has.Some.Contains("Built-in 'ROUND' argument 1 must be numeric-compatible"))

[<TestCase("a(1;2)")>]
[<TestCase("a(\\1,2)")>]
let ``subscripts accept no separator but a comma`` (element: string) =
    for statement in [ $"PRINT {element}"; $"{element}=1" ] do
        let state = analyzeProgram $"10 DIM a(3,3)\n20 {statement}\n"
        Assert.That(state.Errors |> List.exists (fun error -> error.Contains "separated by commas"), Is.True, statement)

[<Test>]
let ``REFERENCE may give an array parameter its rank`` () =
    let state = analyzeProgram "10 DEFine PROCedure main(value$,total)\n20 REFERENCE value$(0,0)\n30 END DEFine\n"
    let scope = state.SymTab["main"]
    match scope.Symbols[normalizeIdentifier "value$"], scope.Symbols[normalizeIdentifier "total"] with
    | ParameterSym value, ParameterSym total ->
        Assert.That(value.Passing, Is.EqualTo ByReference)
        Assert.That(total.Passing, Is.EqualTo Flexible)
    | symbols -> Assert.Fail $"Unexpected symbols: {symbols}"

[<TestCase("PROCedure")>]
[<TestCase("FuNction")>]
let ``REFERENCE must name a formal and agree with earlier array rank declarations`` (kind: string) =
    let source =
        $"10 REFERENCE values$(0,0),outside%%\n20 DEFine {kind} main(values$)\n30 REFERENCE values$(0,0)\n40 REFERENCE values$(0)\n50 END DEFine\n"
    let state =
        parseProgram source |> convertTreeToAst |> List.head |> CompilerPipeline.runSemanticAnalysis
    let messages =
        state.Diagnostics
        |> List.filter (fun diagnostic -> diagnostic.Code = SemanticDiagnosticCode.InvalidReferenceDeclaration)
        |> List.map (fun diagnostic -> diagnostic.Message)
    Assert.That(messages.Length, Is.EqualTo 2)
    Assert.That(messages, Has.Some.Contains "not a formal parameter")
    Assert.That(messages, Has.Some.Contains "rank 1, conflicting with rank 2")

[<Test>]
let ``REFERENCE without a routine is diagnosed`` () =
    let state = analyzeProgram "10 n%=0\n20 REFERENCE n%\n"
    Assert.That(state.Errors, Has.Some.Contains "REFERENCE needs a following DEFine or an enclosing routine")
