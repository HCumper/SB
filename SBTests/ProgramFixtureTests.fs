module SBTests.ProgramFixtureTests

open System
open System.IO
open Antlr4.Runtime
open NUnit.Framework
open Serilog

open Types
open ProcessingTypes
open SyntaxAst
open ScopeNames
open ParseTreeVisitor
open CompilerPipeline
open SemanticAnalyzer
open SymbolTableManager
open FSharpPlus.Data

let private fixturePath fileName =
    let candidates =
        [ Path.Combine(__SOURCE_DIRECTORY__, "..", fileName)
          Path.Combine(__SOURCE_DIRECTORY__, "..", "SB", fileName)
          Path.Combine(__SOURCE_DIRECTORY__, "..", "SB", Path.GetFileName(fileName)) ]
        |> List.map Path.GetFullPath

    match candidates |> List.tryFind File.Exists with
    | Some path -> path
    | None -> failwith $"Fixture file not found: {fileName}"

let private parseProgramFile fileName =
    let input = File.ReadAllText(fixturePath fileName)
    let inputStream = AntlrInputStream(input)
    let lexer = CompilerPipeline.createLexer inputStream
    let tokenStream = CommonTokenStream(lexer)
    let parser = SBParser(tokenStream)
    parser.program()

let private parseAstFromFile fileName =
    parseProgramFile fileName
    |> convertTreeToAst
    |> List.head

let private analyzeAst ast =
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

let private analyzeAstFull ast =
    runSemanticAnalysis ast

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

let private withTempDirectory action =
    let path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}")
    Directory.CreateDirectory(path) |> ignore
    try
        action path
    finally
        if Directory.Exists(path) then
            Directory.Delete(path, true)

let private loadFixtureAstThroughPipeline (fileName: string) =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, Path.GetFileName(fileName))
        File.Copy(fixturePath fileName, sourcePath)

        for includeName in [ "ram1_ssblang_ssb"; "ram1_ssbpass1_ssb"; "ram1_ssbpass2_ssb" ] do
            File.WriteAllText(Path.Combine(dir, includeName), "")

        let originalCurrentDirectory = Directory.GetCurrentDirectory()
        Directory.SetCurrentDirectory(dir)
        try
            let ast =
                match loadAstFromInput (testSettings sourcePath) with
                | Result.Error err -> failwith $"Expected fixture pipeline load to succeed, got %A{err}"
                | Ok(_, _, ast) -> ast
            ast
        finally
            Directory.SetCurrentDirectory(originalCurrentDirectory))

let private topLevelStatements ast =
    match ast with
    | Program(_, lines) ->
        lines
        |> List.collect (fun (Line(_, _, stmts)) -> stmts)

let private tryFindProcedure name ast =
    topLevelStatements ast
    |> List.tryPick (function
        | ProcedureDef(_, procName, parameters, body, _, _) when procName = name -> Some(parameters, body)
        | _ -> None)

let private tryFindLine lineNumber lines =
    lines
    |> List.tryPick (fun line ->
        match line with
        | Line(_, Some n, stmts) when n = lineNumber -> Some stmts
        | _ -> None)

[<Test>]
[<Category("ProgramFixture")>]
let ``q3 fixture preserves selected AST subtrees`` () =
    let ast = parseAstFromFile "q3.SB"

    match tryFindProcedure "quicksort" ast with
    | Some(parameters, body) ->
        Assert.That(parameters, Has.Length.EqualTo(2))
        Assert.That(parameters[0], Is.EqualTo("l"))
        Assert.That(parameters[1], Is.EqualTo("r"))

        let hasInitialBoundsAssignments =
            body
            |> List.exists (function
                | Line(_, _, [ Assignment(_, Identifier(_, _, "i"), Identifier(_, _, "l")); Assignment(_, Identifier(_, _, "j"), Identifier(_, _, "r")) ]) -> true
                | _ -> false)

        Assert.That(hasInitialBoundsAssignments, Is.True)
    | None -> Assert.Fail("Expected top-level procedure 'quicksort'")

    match tryFindProcedure "QUICKSORT1" ast with
    | Some(_, body) ->
        let hasPartitionSetupAssignments =
            body
            |> List.exists (function
                | Line(_, _, [ Assignment(_, Identifier(_, _, "low"), Identifier(_, _, "bottom")); Assignment(_, Identifier(_, _, "high"), Identifier(_, _, "top")); Assignment(_, Identifier(_, _, "ptr"), Identifier(_, _, "bottom")) ]) -> true
                | _ -> false)

        Assert.That(hasPartitionSetupAssignments, Is.True)
    | None -> Assert.Fail("Expected top-level procedure 'QUICKSORT1'")

[<Test>]
[<Category("ProgramFixture")>]
let ``q3 fixture semantic analysis records declarations references and calls`` () =
    let ast = parseAstFromFile "q3.SB"
    let analyzed = analyzeAst ast

    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "check"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "quicksort"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "QS2_PARTITION"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "QUICKSORT2"), Is.True)

    Assert.That(analyzed.SymTab["quicksort"].Symbols.ContainsKey(normalizeIdentifier "l"), Is.True)
    Assert.That(analyzed.SymTab["quicksort"].Symbols.ContainsKey(normalizeIdentifier "r"), Is.True)
    Assert.That(analyzed.SymTab["quicksort"].Symbols.ContainsKey(normalizeIdentifier "i"), Is.True)
    Assert.That(analyzed.SymTab["quicksort"].Symbols.ContainsKey(normalizeIdentifier "j"), Is.True)

    let quicksortParameterDeclaration =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "l"
            && fact.Scope = "quicksort"
            && fact.Kind = DeclarationSite
            && fact.Category = Some SymbolCategory.Parameter)

    let printCall =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "PRINT"
            && fact.Kind = CallSite
            && fact.Category = Some SymbolCategory.BuiltIn)

    let quicksortDecl =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "quicksort"
            && fact.Scope = globalScope
            && fact.Kind = DeclarationSite
            && fact.Category = Some SymbolCategory.Procedure)

    let partitionCall =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "QS2_PARTITION"
            && fact.Scope = globalScope
            && fact.Kind = CallSite
            && fact.Category = Some SymbolCategory.Procedure)

    let checkCall =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "check"
            && fact.Scope = globalScope
            && fact.Kind = CallSite
            && fact.Category = Some SymbolCategory.Procedure)

    Assert.That(quicksortParameterDeclaration.IsSome, Is.True)
    Assert.That(printCall.IsSome, Is.True)
    Assert.That(quicksortDecl.IsSome, Is.True)
    Assert.That(partitionCall.IsSome, Is.True)
    Assert.That(checkCall.IsSome, Is.True)
    Assert.That(analyzed.Errors, Is.Empty)

[<Test>]
[<Category("ProgramFixture")>]
let ``golfer fixture preserves selected AST subtrees`` () =
    let ast = parseAstFromFile "Golfer.sb"

    match tryFindProcedure "pow" ast with
    | Some(_, body) ->
        match tryFindLine 860 body with
        | Some [ ForStmt(_, "p", [], NumberLiteral(_, _, "0"), NumberLiteral(_, _, "200"), [], None, LineBlock _, _) ] -> ()
        | other -> Assert.Fail($"Unexpected pow line 860: %A{other}")
    | None -> Assert.Fail("Expected top-level procedure 'pow'")

    match tryFindProcedure "ang" ast with
    | Some(_, body) ->
        match tryFindLine 980 body with
        | Some stmts
            when List.length stmts = 3
                 && (match stmts[0] with ChannelProcedureCall(_, "AT", _, _) -> true | _ -> false)
                 && (match stmts[1] with ChannelProcedureCall(_, "INPUT", _, _) -> true | _ -> false)
                 && (match stmts[2] with Assignment(_, Identifier(_, _, "angle"), _) -> true | _ -> false) -> ()
        | other -> Assert.Fail($"Unexpected ang line 980: %A{other}")
    | None -> Assert.Fail("Expected top-level procedure 'ang'")

[<Test>]
[<Category("ProgramFixture")>]
let ``golfer fixture semantic analysis records declarations references and calls`` () =
    let ast = parseAstFromFile "Golfer.sb"
    let analyzed = analyzeAst ast

    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "pow"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "ang"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "score"), Is.True)

    Assert.That(analyzed.SymTab["pow"].Symbols.ContainsKey(normalizeIdentifier "p"), Is.False)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "p"), Is.True)

    let atCall =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "AT"
            && fact.Kind = CallSite)

    let inputCall =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "INPUT"
            && fact.Kind = CallSite)

    // pow loops on p without LOCal, so that on the QL p is the global variable.
    let pDeclaration =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "p"
            && fact.Scope = globalScope
            && fact.Kind = DeclarationSite
            && fact.Category = Some SymbolCategory.Variable)

    let powCall =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "pow"
            && fact.Scope = globalScope
            && fact.Kind = CallSite
            && fact.Category = Some SymbolCategory.Procedure)

    let scoreReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "score"
            && fact.Scope = globalScope
            && fact.Kind = ReferenceSite
            && fact.Category = Some SymbolCategory.Array)

    Assert.That(atCall.IsSome, Is.True)
    Assert.That(inputCall.IsSome, Is.True)
    Assert.That(pDeclaration.IsSome, Is.True)
    Assert.That(powCall.IsSome, Is.True)
    Assert.That(scoreReference.IsSome, Is.True)
    Assert.That(analyzed.Errors |> List.exists (fun error -> error.Contains("score")), Is.False)

[<Test>]
[<Category("ProgramFixture")>]
let ``project planner fixture semantic analysis resolves mixed-case globals and channel references`` () =
    let ast = parseAstFromFile "Project Planner.sb"
    let analyzed = analyzeAst ast

    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "fieldWidth3"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "fieldwidth3"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "fieldWidth4"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "fieldWidth9"), Is.True)
    Assert.That(analyzed.SymTab[globalScope].Symbols.ContainsKey(normalizeIdentifier "fieldWidth10"), Is.True)

    let fieldWidth3Declaration =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "fieldWidth3"
            && fact.Scope = globalScope
            && fact.Kind = DeclarationSite
            && fact.Category = Some SymbolCategory.Variable)

    let drawMenuCaseReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "fieldWidth3"
            && fact.Scope = globalScope
            && fact.Position.EditorLineNo = 306)

    let inkeyChannelReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "fieldWidth3"
            && fact.Scope = globalScope
            && fact.Position.EditorLineNo = 323
            && fact.Kind = ReferenceSite)

    let createWindowReference =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "fieldWidth4"
            && fact.Scope = globalScope
            && fact.Position.EditorLineNo = 210
            && fact.Kind = ReferenceSite)

    Assert.That(fieldWidth3Declaration.IsSome, Is.True)
    Assert.That(drawMenuCaseReference.IsSome, Is.True)
    Assert.That(inkeyChannelReference.IsSome, Is.True)
    Assert.That(createWindowReference.IsSome, Is.True)
    Assert.That(analyzed.Errors |> List.exists (fun error -> error.Contains("Unresolved reference 'fieldWidth3'") || error.Contains("Unresolved reference 'fieldwidth3'")), Is.False)
    Assert.That(analyzed.Errors |> List.exists (fun error -> error.Contains("Unresolved call 'fieldWidth3'") || error.Contains("Unresolved call 'fieldwidth3'")), Is.False)
    Assert.That(analyzed.Errors |> List.exists (fun error -> error.Contains("Unresolved reference 'fieldWidth4'") || error.Contains("Unresolved reference 'fieldWidth9'") || error.Contains("Unresolved reference 'fieldWidth10'")), Is.False)

[<Test>]
[<Category("ProgramFixture")>]
let ``q3 fixture semantic output types shortlist and keeps structured call diagnostics clean`` () =
    let ast = parseAstFromFile "q3.SB"
    let analyzed = analyzeAstFull ast

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "shortlist"] with
    | VariableSym sym ->
        // A name with no suffix is floating point.
        Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Real))
        // An assigned value is not kept: the variable may have another when the program gets there.
        Assert.That(sym.ValueText.IsNone, Is.True)
    | other -> Assert.Fail($"Expected variable symbol for shortlist, got %A{other}")

    let quicksortCall =
        analyzed.Facts
        |> List.tryFind (fun fact ->
            fact.Name = "quicksort"
            && fact.Kind = CallSite
            && fact.Category = Some SymbolCategory.Procedure)

    Assert.That(quicksortCall.IsSome, Is.True)
    Assert.That(analyzed.Diagnostics |> List.exists (fun d -> d.Code = SemanticDiagnosticCode.InvalidCallArity), Is.False)

[<Test>]
[<Category("ProgramFixture")>]
let ``golfer fixture semantic output records string inkey result and select diagnostics stay clean`` () =
    let ast = parseAstFromFile "Golfer.sb"
    let analyzed = analyzeAstFull ast

    let inkeyResult =
        analyzed.ExpressionFacts
        |> List.tryFind (fun fact ->
            fact.Kind = ExpressionResult
            && fact.Name = "INKEY$(...)"
            && fact.Position.EditorLineNo = 12
            && fact.EvaluatedType = Some SBType.String)

    let scoreSymbol = analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "score"]

    Assert.That(inkeyResult.IsSome, Is.True)
    Assert.That(Symbol.category scoreSymbol, Is.EqualTo(SymbolCategory.Array))
    Assert.That(analyzed.Diagnostics |> List.exists (fun d -> d.Code = SemanticDiagnosticCode.InvalidSelectClause), Is.False)

[<Test>]
[<Category("ProgramFixture")>]
let ``project planner fixture semantic output types field widths`` () =
    let ast = parseAstFromFile "Project Planner.sb"
    let analyzed = analyzeAstFull ast

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "fieldWidth3"] with
    | VariableSym sym ->
        // A name with no suffix is floating point.
        Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Real))
        // An assigned value is not kept: the variable may have another when the program gets there.
        Assert.That(sym.ValueText.IsNone, Is.True)
    | other -> Assert.Fail($"Expected variable symbol for fieldWidth3, got %A{other}")

    let unresolvedFieldWidthDiagnostic =
        analyzed.Diagnostics
        |> List.tryFind (fun diagnostic ->
            diagnostic.Code = SemanticDiagnosticCode.UnresolvedReference
            && (diagnostic.SymbolName = Some "fieldWidth3" || diagnostic.SymbolName = Some "fieldwidth3"))

    Assert.That(unresolvedFieldWidthDiagnostic.IsNone, Is.True)

[<Test>]
[<Category("ProgramFixture")>]
let ``ssb272 fixture semantic output preserves implicit integer defaults and getenv string usage`` () =
    let ast = loadFixtureAstThroughPipeline "ssb272.ssb"
    let analyzed = analyzeAstFull ast

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "d_labels"] with
    | VariableSym sym ->
        Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.Integer))
        // An assigned value is not kept: the variable may have another when the program gets there.
        Assert.That(sym.ValueText.IsNone, Is.True)
    | other -> Assert.Fail($"Expected variable symbol for d_labels, got %A{other}")

    match analyzed.SymTab[globalScope].Symbols[normalizeIdentifier "d_in$"] with
    | VariableSym sym ->
        Assert.That(sym.Common.EvaluatedType, Is.EqualTo(SBType.String))
        Assert.That(sym.ValueText, Is.EqualTo(None))
    | other -> Assert.Fail($"Expected variable symbol for d_in$, got %A{other}")

    let getenvResult =
        analyzed.ExpressionFacts
        |> List.tryFind (fun fact ->
            fact.Kind = ExpressionResult
            && fact.Name = "GETENV$(...)"
            && fact.EvaluatedType = Some SBType.String)

    Assert.That(getenvResult.IsSome, Is.True)

[<Test>]
let ``c backend copies checked in runtime beside generated output`` () =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, "simple.sb")
        let outputPath = Path.Combine(dir, "simple.c")
        File.WriteAllText(sourcePath, "10 PRINT 1" + Environment.NewLine)

        let exitCode = Program.main [| sourcePath; outputPath; "false"; "c" |]

        let copiedHeaderPath = Path.Combine(dir, HirCBackend.cRuntimeHeaderFileName)
        let copiedSourcePath = Path.Combine(dir, HirCBackend.cRuntimeSourceFileName)
        let bundledRuntimeDirectory = Path.Combine(AppContext.BaseDirectory, "CRuntime")
        let bundledHeaderPath = Path.Combine(bundledRuntimeDirectory, HirCBackend.cRuntimeHeaderFileName)
        let bundledSourcePath = Path.Combine(bundledRuntimeDirectory, HirCBackend.cRuntimeSourceFileName)

        Assert.That(exitCode, Is.EqualTo(0))
        Assert.That(File.Exists(outputPath), Is.True)
        Assert.That(File.Exists(copiedHeaderPath), Is.True)
        Assert.That(File.Exists(copiedSourcePath), Is.True)
        Assert.That(File.ReadAllText(copiedHeaderPath), Is.EqualTo(File.ReadAllText(bundledHeaderPath)))
        Assert.That(File.ReadAllText(copiedSourcePath), Is.EqualTo(File.ReadAllText(bundledSourcePath))))

[<Test>]
let ``csharp backend copies checked in runtime beside generated output`` () =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, "simple.sb")
        let outputPath = Path.Combine(dir, "simple.cs")
        File.WriteAllText(sourcePath, "10 PRINT 1" + Environment.NewLine)

        let exitCode = Program.main [| sourcePath; outputPath; "false"; "csharp" |]

        let copiedRuntimePath = Path.Combine(dir, HirCSharpBackend.cSharpRuntimeFileName)
        let bundledRuntimePath = Path.Combine(AppContext.BaseDirectory, "CSharpRuntime", HirCSharpBackend.cSharpRuntimeFileName)

        Assert.That(exitCode, Is.EqualTo(0))
        Assert.That(File.Exists(outputPath), Is.True)
        Assert.That(File.Exists(copiedRuntimePath), Is.True)
        Assert.That(File.ReadAllText(copiedRuntimePath), Is.EqualTo(File.ReadAllText(bundledRuntimePath))))


