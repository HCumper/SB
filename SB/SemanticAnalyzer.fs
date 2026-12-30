module SemanticAnalyzer

open Types
open ProcessingTypes
open ScopeNames
open SymbolTableManager
open System.Collections.Generic
open FSharpPlus
open FSharpPlus.Data
open SyntaxAst
open SemanticAnalysisFacts
open SemanticAnalysisSymbols
open SemanticAnalysisExpressions

// SemanticAnalyzer is the top-level semantic pass coordinator.
//
// It does not own the detailed rules for symbol resolution, expression typing,
// constant folding, or fact/diagnostic recording. Those live in the
// SemanticAnalysis.* helper modules. This file is responsible for walking the
// AST in semantic order and sequencing the major phases:
// 1. collect declarations so scopes and symbols exist before use sites
// 2. resolve references, calls, and writable targets
// 3. apply statement-level semantic checks and update inferred symbol facts
//
// In practice, this module is the bridge between the parsed AST and the richer
// semantic model that later stages such as IR lowering will consume.
let prePopulateSymbolTable = SemanticAnalysisSymbols.prePopulateSymbolTable

let private isInputStatement name =
    normalizeIdentifier name = "INPUT"

let private validateStatementCallShape name pos (state: ProcessingState) =
    match tryResolveSymbol state.CurrentScope name state.SymTab with
    | Some(_, FunctionSym _) ->
        appendDiagnostic SemanticDiagnosticCode.InvalidStatementCall (Some name) (Some pos) $"Function '{name}' cannot be used as a statement call at {pos.EditorLineNo}:{pos.Column}" state
    | _ -> state

let private normalizeLoopName name =
    if System.String.IsNullOrWhiteSpace name then ""
    else normalizeIdentifier name

let private pushLoop name (state: ProcessingState) =
    { state with ActiveLoops = normalizeLoopName name :: state.ActiveLoops }

let private popLoop (state: ProcessingState) =
    match state.ActiveLoops with
    | _ :: rest -> { state with ActiveLoops = rest }
    | [] -> state

let private validateLoopControl isNext name pos (state: ProcessingState) =
    let normalized = normalizeLoopName name
    let loopExists =
        if normalized = "" then not state.ActiveLoops.IsEmpty
        else state.ActiveLoops |> List.exists ((=) normalized)

    if loopExists then
        state
    else
    match (if isNext then tryFindOneLineLoop state.CurrentScope name state.Ast else None) with
    | Some loop ->
        appendWarning SemanticDiagnosticCode.InvalidLoopControl (Some name) (Some pos) $"NEXT {name} does nothing, because the loop FOR {name} at {describeSourcePosition loop} is on one line and ends there. (If EXIT or GO TO left that loop early, the QL would go on with it.)" state
    | None ->
        appendDiagnostic SemanticDiagnosticCode.InvalidLoopControl (if normalized = "" then None else Some name) (Some pos) $"Loop control target '{name}' is not active at {pos.EditorLineNo}:{pos.Column}" state

let private validateClosingName construct openingName closingName (closingLine: int option) pos (state: ProcessingState) =
    match closingName with
    // Turbo ignores the name after END DEFine (P 22886), so a different one is only a warning. Its
    // position is the DEFine's, so the message names the END DEFine's line.
    | Some specified when construct = "routine" && normalizeIdentifier specified <> normalizeIdentifier openingName ->
        let endDefine = closingLine |> Option.map (fun line -> $"END DEFine at line {line}") |> Option.defaultValue "END DEFine"
        appendWarning SemanticDiagnosticCode.Generic (Some specified) (Some pos) $"{endDefine} names '{specified}', but closes routine '{openingName}' at {pos.EditorLineNo}:{pos.Column}" state
    | Some specified when normalizeIdentifier specified <> normalizeIdentifier openingName ->
        appendDiagnostic SemanticDiagnosticCode.Generic (Some specified) (Some pos) $"Closing name '{specified}' does not match {construct} '{openingName}' at {pos.EditorLineNo}:{pos.Column}" state
    | _ -> state

let private recordExprType scope expr exprType (state: ProcessingState) =
    { state with ExprTypes = Map.add (nodeIdOfExpr expr) exprType state.ExprTypes }

let private recordTargetType scope expr targetType (state: ProcessingState) =
    { state with TargetTypes = Map.add (nodeIdOfExpr expr) targetType state.TargetTypes }

let private recordResolvedSymbol scope expr resolvedScope resolvedName (state: ProcessingState) =
    let resolved =
        { Scope = resolvedScope
          Name = normalizeIdentifier resolvedName }
    { state with ResolvedSymbols = Map.add (nodeIdOfExpr expr) resolved state.ResolvedSymbols }

let private recordRoutineSymbol name resolvedName (state: ProcessingState) =
    let resolved =
        { Scope = globalScope
          Name = normalizeIdentifier resolvedName }
    { state with RoutineSymbols = Map.add (normalizeIdentifier name) resolved state.RoutineSymbols }

let private recordParameterSymbol routineName parameterName resolvedName (state: ProcessingState) =
    let resolved =
        { Scope = routineName
          Name = normalizeIdentifier resolvedName }
    { state with ParameterSymbols = Map.add (normalizeIdentifier routineName, normalizeIdentifier parameterName) resolved state.ParameterSymbols }

/// Whether a name that is not declared here can be a variable of the routine that called this one.
/// A clause of the main program can use any routine's names: it runs where the error happens.
let private canUseDynamicScopeFallback name (state: ProcessingState) =
    state.CurrentScope <> globalScope
    || state.InClause && state.SymTab |> Map.exists (fun scope table -> scope <> globalScope && table.Symbols.ContainsKey(normalizeIdentifier name))

let private isStaticallyResolved state name =
    tryResolveSymbol state.CurrentScope name state.SymTab |> Option.isSome

/// Marks the bare array names among a call's arguments as passed whole (by reference), as
/// SuperBASIC passes them. PRINT and INPUT take values, so an array name there stays an error,
/// as it is in Turbo (Decode_Print_Input, P 21862).
let private markWholeArrayArguments callName (args: Expr list) (state: ProcessingState) =
    let isRoutineCall =
        match normalizeIdentifier callName with
        | "PRINT"
        | "INPUT" -> false
        | _ ->
            match tryResolveSymbol state.CurrentScope callName state.SymTab with
            | Some(_, (ArraySym _ | VariableSym _ | ConstantSym _ | ParameterSym _)) -> false
            | _ -> true
    if not isRoutineCall then
        state
    else
        let wholeArrays =
            args
            |> List.map withoutArgumentSeparator
            |> List.choose (fun arg ->
                match arg with
                | Identifier(_, _, name)
                | PostfixName(_, _, name, None) ->
                    match tryResolveSymbol state.CurrentScope name state.SymTab with
                    | Some(_, ArraySym _) -> Some(nodeIdOfExpr arg)
                    | _ -> None
                | _ -> None)
        { state with WholeArrayArguments = Set.union state.WholeArrayArguments (Set.ofList wholeArrays) }

let private inferArgumentTypes args state =
    (([], state), args)
    ||> List.fold (fun (collectedTypes, currentState) arg ->
        let argType, nextState = inferExprType currentState arg
        collectedTypes @ [ argType ], nextState)

let private inferExprList exprs state =
    inferArgumentTypes exprs state |> snd

let private validateImplicitChannelExpr pos exprType (state: ProcessingState) =
    if exprType = SBType.String || exprType = SBType.Unknown then
        state
    else
        appendDiagnostic SemanticDiagnosticCode.InvalidChannel None (Some pos) $"Implicit channel expression must be string-compatible at {pos.EditorLineNo}:{pos.Column}" state

let private isSizedStringDeclaration name (dims: Expr list) =
    suffixDeclaredType name = SBType.String && dims.Length = 1

let rec private isManifestNumericLiteral expr =
    match expr with
    | NumberLiteral _ -> true
    | GroupedExpr(_, _, inner) -> isManifestNumericLiteral inner
    | UnaryExpr(_, _, op, inner) when op = "+" || op = "-" -> isManifestNumericLiteral inner
    | _ -> false

let private referenceParameter expr =
    match expr with
    | Identifier(_, _, name)
    | PostfixName(_, _, name, None) -> Some(name, None)
    // Turbo takes the number of subscripts in a shaped declaration as the rank.
    | PostfixName(_, _, name, Some subscripts) -> Some(name, Some subscripts.Length)
    | _ -> None

let rec private collectReferenceArgumentsFromStmt stmt =
    match stmt with
    | ReferenceStmt(_, exprs) -> exprs
    | IfStmt(_, _, thenBlock, elseBlock) ->
        collectReferenceArgumentsFromBlock thenBlock
        @ (elseBlock |> Option.map collectReferenceArgumentsFromBlock |> Option.defaultValue [])
    | ForStmt(_, _, _, _, _, _, _, body, _)
    | RepeatStmt(_, _, body, _) ->
        collectReferenceArgumentsFromBlock body
    | SelectStmt(_, _, clauses) ->
        clauses
        |> List.collect (fun (SelectClause(_, _, _, body)) ->
            body |> Option.map collectReferenceArgumentsFromBlock |> Option.defaultValue [])
    | WhenStmt(_, _, lines, _) ->
        collectReferenceArgumentsFromLines lines
    | _ -> []

and private collectReferenceArgumentsFromLines lines =
    lines |> List.collect (fun (Line(_, _, stmts)) -> List.collect collectReferenceArgumentsFromStmt stmts)

and private collectReferenceArgumentsFromBlock block =
    match block with
    | StatementBlock stmts -> stmts |> List.collect collectReferenceArgumentsFromStmt
    | LineBlock lines -> collectReferenceArgumentsFromLines lines

let private validateReferenceArguments routine parameters body initialState =
    let formals = parameters |> List.map normalizeIdentifier |> Set.ofList
    let validate (ranks, state) argument =
        let report name message =
            appendDiagnostic SemanticDiagnosticCode.InvalidReferenceDeclaration name (Some(posOfExpr argument)) message state
        match referenceParameter argument with
        | Some(name, rank) ->
            let key = normalizeIdentifier name
            if not (formals.Contains key) then
                ranks, report (Some name) $"REFERENCE names '{name}', which is not a formal parameter of '{routine}'."
            else
                match Map.tryFind key ranks, rank with
                | Some(Some earlier), Some current when earlier <> current ->
                    ranks, report (Some name) $"REFERENCE for '{name}' in '{routine}' gives array rank {current}, conflicting with rank {earlier}."
                | Some(Some _), None -> ranks, state
                | _ -> Map.add key rank ranks, state
        | None -> ranks, report None $"REFERENCE in '{routine}' requires a formal parameter name."
    collectReferenceArgumentsFromLines body |> List.fold validate (Map.empty, initialState)

let rec private stateIter (action: 'T -> State<'S, unit>) (items: 'T list) : State<'S, unit> =
    monad {
        match items with
        | [] -> return ()
        | head :: tail ->
            do! action head
            do! stateIter action tail
    }

/// A DIM's bounds as constants, or none when any bound is not yet a constant (a MANIFEST
/// name or a variable): a partial list would give the array a wrong number of dimensions.
let private constantDimensionSizes state (bounds: Expr list) =
    let sizes = bounds |> List.map (tryEvaluateConstantIntegerExpr state)
    if sizes |> List.forall Option.isSome then sizes |> List.choose id else []

let rec private collectRoutineDeclaration mode declareRoutine pos name parameters body =
    monad {
        let! currentState = State.get
        let referenceParameters, validatedState = validateReferenceArguments name parameters body currentState
        let stateWithRoutine =
            validatedState
            |> declareRoutine mode name pos
            |> fun s -> { s with SymTab = ensureScope name (Some globalScope) s.SymTab; CurrentScope = name }
        do! State.put stateWithRoutine
        let parameterSymbols : ParameterSymbol list =
            parameters
            |> List.map (fun parameter ->
                let parameterSymbol =
                    match createParameterSymbol parameter pos (inferredVariableType currentState name parameter) with
                    | ParameterSym symbol -> symbol
                    | _ -> failwith "unreachable"
                if referenceParameters.ContainsKey(normalizeIdentifier parameter) then
                    { parameterSymbol with Passing = ByReference }
                else
                    parameterSymbol)
        let stateWithParameters =
            parameterSymbols
            |> List.fold (fun state parameter -> declareSymbol mode name (ParameterSym parameter) state) stateWithRoutine
        let scopedState =
            List.foldBack
                (fun (parameter: ParameterSymbol) state ->
                    recordFact DeclarationSite (Some SymbolCategory.Parameter) parameter.Common.Name name pos (Some parameter.Common.EvaluatedType) None state)
                parameterSymbols
                { stateWithParameters with SymTab = updateRoutineParameters name parameterSymbols stateWithParameters.SymTab }
        let recordedState =
            parameterSymbols
            |> List.fold (fun state parameter -> recordParameterSymbol name parameter.Common.Name parameter.Common.Name state) scopedState
            |> recordRoutineSymbol name name
        do! State.put recordedState
        do! collectDeclarationLineList mode body
        let! stateAfterBody = State.get
        do! State.put { stateAfterBody with CurrentScope = currentState.CurrentScope }
    }

and private collectDeclarationStmtList mode stmts =
    stateIter (collectDeclarations mode) stmts

and private collectDeclarationLineList mode lines =
    stateIter (collectDeclarationLine mode) lines

and private collectDeclarationBlock mode block =
    monad {
        match block with
        | StatementBlock stmts -> do! collectDeclarationStmtList mode stmts
        | LineBlock lines -> do! collectDeclarationLineList mode lines
    }

and private collectWritableDeclarations mode expr =
    monad {
        let! currentState = State.get
        match expr with
        | Identifier(_, pos, name)
        | PostfixName(_, pos, name, None) ->
            do! State.put (ensureWritableDeclared mode currentState.CurrentScope name pos currentState)
        // Inside a routine this may be an array of a routine that calls it, and in a clause one of the
        // routine that had the error: see declareSharedVariables.
        | PostfixName(_, pos, name, Some _) when currentState.CurrentScope = globalScope && not currentState.InClause ->
            if not (BuiltIns.isCallableBuiltIn name) then
                do! State.put (ensureWritableDeclared mode currentState.CurrentScope name pos currentState)
        | _ -> ()
    }

and private collectDeclarationWritableList mode exprs =
    stateIter (collectWritableDeclarations mode) exprs

and private collectDeclarationLine mode (line: Line) : State<ProcessingState, unit> =
    monad {
        let (Line(_, _, children)) = line
        do! collectDeclarationStmtList mode children
    }

and collectDeclarations (mode: SymbolAddMode) (node: Stmt) : State<ProcessingState, unit> =
    monad {
        let! currentState = State.get
        match node with
        // Routine declarations are handled in declaration-pass order:
        // create the routine symbol in the global scope, create or enter the
        // routine scope, seed parameter symbols, and only then walk the body.
        //
        // That ordering matters because later statements in the same routine may
        // refer to parameters or locals introduced earlier in the body, and the
        // resolution pass expects the enclosing scope structure to already exist.
        | ProcedureDef(pos, name, parameters, body, _, _) ->
            do! collectRoutineDeclaration mode declareProcedure pos name parameters body

        | FunctionDef(pos, name, parameters, body, _, _) ->
            do! collectRoutineDeclaration mode declareFunction pos name parameters body

        // Declaration-like statements only shape the symbol table in this pass.
        // They do not validate expression semantics yet; that is deferred until
        // the resolution pass so all declarations are available first.
        //
        // Array bounds are folded here where possible because dimensions belong
        // to the declaration itself and later passes benefit from concrete sizes.
        | DimStmt(pos, items) ->
            let nextState =
                items
                |> List.fold (fun state (name, dims) ->
                    let sizes = constantDimensionSizes state dims
                    let targetScope = declarationScopeForDim state.CurrentScope name state.SymTab
                    if isSizedStringDeclaration name dims then
                        declareVariable mode targetScope name pos state
                    else
                        declareArray mode targetScope name pos sizes state) currentState
            do! State.put nextState

        | LocalStmt(pos, items) ->
            // LOCal x for a parameter x keeps the parameter: Turbo's LOCal saves a simple name's
            // value to restore on return (template 110, P 24250), as it does for a parameter,
            // so x keeps the value it was passed.
            let isParameter (state: ProcessingState) name =
                match Map.tryFind state.CurrentScope state.SymTab with
                | Some scope ->
                    match Map.tryFind (normalizeIdentifier name) scope.Symbols with
                    | Some(ParameterSym _) -> true
                    | _ -> false
                | None -> false
            let nextState =
                items
                |> List.fold (fun state (name, dims) ->
                    match dims with
                    | None when isParameter state name -> state
                    | Some dimExprs ->
                        let sizes = constantDimensionSizes state dimExprs
                        if isSizedStringDeclaration name dimExprs then
                            declareVariable mode state.CurrentScope name pos state
                        else
                            declareArray mode state.CurrentScope name pos sizes state
                    | None -> declareVariable mode state.CurrentScope name pos state) currentState
            do! State.put nextState

        | ImplicitStmt(_, decorator, names) ->
            do! State.put (updateImplicitTyping decorator (Set.ofList names) currentState)

        // A MANIFEST is a program-wide constant wherever it is written, as in Turbo, whose
        // name table is global: Turbo's parser declares its constants inside a procedure.
        | ManifestStmt(pos, items) ->
            let nextState =
                items
                |> List.fold (fun state (name, _) ->
                    declareConstant mode globalScope name pos (inferredVariableType state globalScope name) None state) currentState
            do! State.put nextState

        | ReferenceStmt _
        | DataStmt _ -> ()

        | ReadStmt(_, children) ->
            do! collectDeclarationWritableList mode children

        | Assignment(_, lhs, _) ->
            do! collectWritableDeclarations mode lhs

        | GotoStmt _
        | GosubStmt _
        | OnGotoStmt _
        | OnGosubStmt _ -> ()

        | ProcedureCall(_, name, args)
        | ChannelProcedureCall(_, name, _, args)
        | ImplicitChannelProcedureCall(_, name, _, args) ->
            if isInputStatement name then
                do! collectDeclarationWritableList mode (args |> List.map withoutArgumentSeparator)

        | ForStmt(pos, name, _, _, _, _, _, body, _) ->
            // As with an assignment, a routine's FOR uses the variable that the name means on the QL, its caller's or
            // the global one, unless the routine has made it its own.
            let nextState = ensureWritableDeclared mode currentState.CurrentScope name pos currentState
            do! State.put nextState
            do! collectDeclarationBlock mode body

        | RepeatStmt(_, _, body, _) ->
            do! collectDeclarationBlock mode body

        | IfStmt(_, _, thenBody, elseBody) ->
            do! collectDeclarationBlock mode thenBody
            match elseBody with
            | Some block -> do! collectDeclarationBlock mode block
            | None -> ()

        | SelectStmt(_, _, clauses) ->
            let rec collectClauses remaining =
                monad {
                    match remaining with
                    | [] -> return ()
                    | SelectClause(_, _, _, body) :: tail ->
                        match body with
                        | Some block -> do! collectDeclarationBlock mode block
                        | None -> ()
                        do! collectClauses tail
                }
            do! collectClauses clauses

        | WhenStmt(_, condition, body, _) ->
            do! State.put { currentState with InClause = condition.IsNone }
            do! collectDeclarationLineList mode body
            let! afterBody = State.get
            do! State.put { afterBody with InClause = false }

        | ReturnStmt _
        | RestoreStmt _
        | ExitStmt _
        | NextStmt _
        | Remark _ -> ()
    }

let rec private resolveRoutineBody mode name body =
    monad {
        let! currentState = State.get
        do! State.put { currentState with CurrentScope = name }
        do! resolveLineList mode body
        let! stateAfterBody = State.get
        do! State.put { stateAfterBody with CurrentScope = currentState.CurrentScope }
    }

and private resolveExpr mode expr : State<ProcessingState, unit> =
    monad {
        let! currentState = State.get
        match expr with
        // Expression resolution is intentionally lighter-weight than expression
        // typing. This pass records reference and call facts, checks basic shape
        // constraints such as scalar-vs-array usage, and ensures nested
        // expressions are traversed in source order.
        //
        // Type inference, coercion, constant folding, and most operator rules are
        // deferred to inferExprType so those concerns stay centralized.
        | PostfixName(_, pos, name, None) ->
            let nextState =
                if canUseDynamicScopeFallback name currentState && not (isStaticallyResolved currentState name) then
                    currentState
                else
                    referenceSymbol None name pos currentState
            let validatedState =
                match tryResolveSymbol nextState.CurrentScope name nextState.SymTab with
                | Some(_, symbol) when not (nextState.WholeArrayArguments.Contains(nodeIdOfExpr expr)) ->
                    validateScalarVsArrayUsage name pos false symbol nextState
                | _ -> nextState
            let recordedState =
                match tryResolveSymbol validatedState.CurrentScope name validatedState.SymTab with
                | Some(resolvedScope, symbol) ->
                    recordResolvedSymbol currentState.CurrentScope expr resolvedScope (Symbol.normalizedName symbol) validatedState
                | None -> validatedState
            do! State.put recordedState
        | PostfixName(_, pos, name, Some args) ->
            let nextState =
                if canUseDynamicScopeFallback name currentState && not (isStaticallyResolved currentState name) then
                    currentState
                else
                    referenceSymbol None name pos currentState
            let validatedState =
                match tryResolveSymbol nextState.CurrentScope name nextState.SymTab with
                | Some(_, symbol) ->
                    match symbol with
                    | ArraySym _
                    | VariableSym _
                    | ConstantSym _
                    | ParameterSym _ -> validateIndexedUsage name pos args symbol nextState |> validateSubscriptSeparators name pos args
                    | _ -> nextState
                | None -> nextState
            let recordedState =
                match tryResolveSymbol validatedState.CurrentScope name validatedState.SymTab with
                | Some(resolvedScope, symbol) ->
                    recordResolvedSymbol currentState.CurrentScope expr resolvedScope (Symbol.normalizedName symbol) validatedState
                | None -> validatedState
            do! State.put (markWholeArrayArguments name args recordedState)
            do! resolveExprList mode args
        | SliceRange(_, _, lhs, rhs) ->
            if not (isOmittedSliceBound lhs) then
                do! resolveExpr mode lhs
            if not (isOmittedSliceBound rhs) then
                do! resolveExpr mode rhs
        | BinaryExpr(_, _, _, lhs, rhs) ->
            do! resolveExpr mode lhs
            do! resolveExpr mode rhs
        | GroupedExpr(_, _, inner)
        | UnaryExpr(_, _, _, inner) ->
            do! resolveExpr mode inner
        // An omitted argument (PROC a,,b) names nothing.
        | Identifier(_, _, "") -> ()
        | Identifier(_, pos, name) ->
            let nextState =
                if canUseDynamicScopeFallback name currentState && not (isStaticallyResolved currentState name) then
                    currentState
                else
                    referenceSymbol None name pos currentState
            let validatedState =
                match tryResolveSymbol nextState.CurrentScope name nextState.SymTab with
                | Some(_, symbol) when not (nextState.WholeArrayArguments.Contains(nodeIdOfExpr expr)) ->
                    validateScalarVsArrayUsage name pos false symbol nextState
                | _ -> nextState
            let recordedState =
                match tryResolveSymbol validatedState.CurrentScope name validatedState.SymTab with
                | Some(resolvedScope, symbol) ->
                    recordResolvedSymbol currentState.CurrentScope expr resolvedScope (Symbol.normalizedName symbol) validatedState
                | None -> validatedState
            do! State.put recordedState
        | NumberLiteral _
        | StringLiteral _ -> ()
    }

and private resolveExprList mode exprs =
    stateIter (resolveExpr mode) exprs

and private resolveLineList mode lines =
    stateIter (resolveLine mode) lines

and private resolveStmtList mode stmts =
    stateIter (resolveStmt mode) stmts

and private resolveLine mode (line: Line) : State<ProcessingState, unit> =
    monad {
        let (Line(_, _, children)) = line
        do! resolveStmtList mode children
    }

and private resolveBlock mode block : State<ProcessingState, unit> =
    monad {
        match block with
        | StatementBlock stmts -> do! resolveStmtList mode stmts
        | LineBlock lines -> do! resolveLineList mode lines
    }

and private resolveWritableExpr mode expr : State<ProcessingState, unit> =
    monad {
        let! currentState = State.get
        let nextState, args =
            match expr with
            | Identifier(_, _, name)
            | PostfixName(_, _, name, _) when canUseDynamicScopeFallback name currentState && not (isStaticallyResolved currentState name) ->
                currentState,
                match expr with
                | PostfixName(_, _, _, Some args) -> args
                | _ -> []
            | _ -> resolveWritableTarget expr currentState
        let targetType = inferWritableTargetType nextState expr
        let recordedState =
            let withTargetType = recordTargetType currentState.CurrentScope expr targetType nextState
            match expr with
            | Identifier(_, _, name)
            | PostfixName(_, _, name, _) ->
                match tryResolveSymbol withTargetType.CurrentScope name withTargetType.SymTab with
                | Some(resolvedScope, symbol) ->
                    recordResolvedSymbol currentState.CurrentScope expr resolvedScope (Symbol.normalizedName symbol) withTargetType
                | None -> withTargetType
            | _ -> withTargetType
        // The indexes are resolved before they are typed, as in any other expression: resolving
        // marks the arrays they pass whole, as in k(find(n$,3))=1.
        do! State.put recordedState
        do! resolveExprList mode args
        let! stateAfterArgs = State.get
        do! State.put (inferExprList args stateAfterArgs)
    }

and private resolveStmt (mode: SymbolAddMode) (node: Stmt) : State<ProcessingState, unit> =
    monad {
        let! currentState = State.get
        match node with
        | ProcedureDef(pos, name, _, body, closingName, closingLine)
        | FunctionDef(pos, name, _, body, closingName, closingLine) ->
            do! State.put (validateClosingName "routine" name closingName closingLine pos currentState)
            do! resolveRoutineBody mode name body

        // Bounds are typed as well as resolved, so HIR can keep them as Dim statements.
        | DimStmt(_, items) ->
            let bounds = items |> List.collect snd
            do! resolveExprList mode bounds
            let! stateAfterBounds = State.get
            do! State.put (inferExprList bounds stateAfterBounds)

        | LocalStmt(_, items) ->
            let bounds = items |> List.collect (snd >> Option.defaultValue [])
            do! resolveExprList mode bounds
            let! stateAfterBounds = State.get
            do! State.put (inferExprList bounds stateAfterBounds)

        | ImplicitStmt _ -> ()

        | ManifestStmt(_, items) ->
            let resolveManifestItem (name, expr) =
                monad {
                    let! beforeExpr = State.get
                    if not (isManifestNumericLiteral expr || (match expr with StringLiteral _ -> true | _ -> false)) then
                        let pos = posOfExpr expr
                        do! State.put (appendDiagnostic SemanticDiagnosticCode.Generic (Some name) (Some pos) $"MANIFEST '{name}' must be assigned a numeric literal at {pos.EditorLineNo}:{pos.Column}" beforeExpr)
                    else
                        do! resolveExpr mode expr
                        let! stateAfterExpr = State.get
                        let exprType, typedState = inferExprType stateAfterExpr expr
                        let valueText = tryEvaluateConstantExprText typedState expr
                        let updatedTable =
                            tryUpdateResolvedSymbolTypeAndValue exprType valueText typedState.CurrentScope name typedState.SymTab
                        do! State.put { typedState with SymTab = updatedTable }
                }
            do! stateIter resolveManifestItem items

        | ReferenceStmt(pos, children)
        | DataStmt(pos, children) ->
            let! state = State.get
            match node with
            | ReferenceStmt _ when state.CurrentScope = globalScope ->
                do! State.put (appendDiagnostic SemanticDiagnosticCode.InvalidReferenceDeclaration None (Some pos) "REFERENCE needs a following DEFine or an enclosing routine." state)
            | _ ->
                do! resolveExprList mode children
                let! stateAfterChildren = State.get
                do! State.put (inferExprList children stateAfterChildren)

        | ReadStmt(_, children) ->
            do! stateIter (resolveWritableExpr mode) children

        // Assignment is the densest statement-level semantic path:
        // resolve the writable target, resolve the RHS, infer the RHS type,
        // note it for the target symbol, then
        // finally validate assignment compatibility using the target's pre- and
        // post-update types.
        //
        // The pre/post comparison lets the analyzer support inference-driven
        // declarations without losing mismatch diagnostics for already-typed
        // targets.
        | Assignment(_, lhs, rhs) ->
            do! resolveWritableExpr mode lhs
            do! resolveExpr mode rhs
            let! stateAfterResolution = State.get
            let rhsType, stateAfterRhs = inferExprType stateAfterResolution rhs
            let rhsValue = tryEvaluateConstantExpr stateAfterRhs rhs
            let lhsType = inferWritableTargetType stateAfterRhs lhs
            let stateAfterUpdate = updateWritableTargetType lhs rhsType stateAfterRhs
            let stateWithRecordedTypes =
                stateAfterUpdate
                |> recordExprType stateAfterResolution.CurrentScope rhs rhsType
                |> recordTargetType stateAfterResolution.CurrentScope lhs lhsType
            let updatedLhsType = inferWritableTargetType stateAfterUpdate lhs
            let finalState =
                let compatibilityCheckedState =
                    if areAssignmentTypesCompatible lhsType rhsType rhsValue || areAssignmentTypesCompatible updatedLhsType rhsType rhsValue then
                        stateWithRecordedTypes
                    else
                        let pos = posOfExpr lhs
                        appendDiagnostic SemanticDiagnosticCode.InvalidAssignment None (Some pos) $"Cannot assign {rhsType} expression to {lhsType} target at {pos.EditorLineNo}:{pos.Column}" stateWithRecordedTypes
                compatibilityCheckedState
            do! State.put finalState

        | GotoStmt(_, target)
        | GosubStmt(_, target) ->
            do! resolveExpr mode target
            let! stateAfterTarget = State.get
            let targetType, nextState = inferExprType stateAfterTarget target
            let typedState = recordExprType stateAfterTarget.CurrentScope target targetType nextState
            let finalState =
                if targetType = SBType.String then
                    let pos = posOfExpr target
                    appendDiagnostic SemanticDiagnosticCode.InvalidControlFlowTarget None (Some pos) $"Control-flow target must be numeric at {pos.EditorLineNo}:{pos.Column}" typedState
                else
                    typedState
            do! State.put finalState

        | OnGotoStmt(_, selector, targets)
        | OnGosubStmt(_, selector, targets) ->
            do! resolveExpr mode selector
            do! resolveExprList mode targets
            let! stateAfterSelector = State.get
            let selectorType, stateAfterTypeCheck = inferExprType stateAfterSelector selector
            let selectorTypedState = recordExprType stateAfterSelector.CurrentScope selector selectorType stateAfterTypeCheck
            let stateAfterTargetTypes =
                (selectorTypedState, targets)
                ||> List.fold (fun acc target ->
                    let targetType, nextState = inferExprType acc target
                    recordExprType stateAfterSelector.CurrentScope target targetType nextState)
            let finalState =
                if selectorType = SBType.String then
                    let pos = posOfExpr selector
                    appendDiagnostic SemanticDiagnosticCode.InvalidSelector None (Some pos) $"Selector expression must be numeric at {pos.EditorLineNo}:{pos.Column}" stateAfterTargetTypes
                else
                    stateAfterTargetTypes
            do! State.put finalState

        // Statement-call handling is separate from expression-call handling so
        // the analyzer can distinguish:
        // - procedures used correctly as statements
        // - functions incorrectly used as statements
        // - built-ins that have statement-specific argument rules such as INPUT
        //
        // This keeps call-shape diagnostics aligned with the surface syntax the
        // user actually wrote.
        | ProcedureCall(pos, name, args) ->
            let stateAfterCall = recordCall name pos currentState
            let stateAfterArity =
                match tryResolveSymbol stateAfterCall.CurrentScope name stateAfterCall.SymTab with
                | Some(_, symbol) -> validateCallArity name pos (statementArgumentCount args) symbol stateAfterCall
                | None -> stateAfterCall
            do! State.put (validateStatementCallShape name pos stateAfterArity)
            if isInputStatement name then
                // INPUT's arguments keep their separators (see AstToHir.lowerInputArgs).
                let resolveInputArg expr =
                    match withoutArgumentSeparator expr with
                    | Identifier _
                    | PostfixName _ as plain -> resolveWritableExpr mode plain
                    | plain -> resolveExpr mode plain
                do! stateIter resolveInputArg args
            else
                let! stateBeforeArgs = State.get
                do! State.put (markWholeArrayArguments name args stateBeforeArgs)
                do! resolveExprList mode args
            let! stateAfterArgs = State.get
            let stateAfterBuiltInValidation =
                match tryResolveSymbol stateAfterArgs.CurrentScope name stateAfterArgs.SymTab with
                | Some(_, BuiltInSym _) ->
                    let argTypes, typedState = inferArgumentTypes args stateAfterArgs
                    validateBuiltInArguments name pos (List.zip args argTypes) typedState
                | _ -> inferExprList args stateAfterArgs
            do! State.put stateAfterBuiltInValidation

        | ChannelProcedureCall(pos, name, channel, args) ->
            let stateAfterCall = recordCall name pos currentState
            let stateAfterArity =
                match tryResolveSymbol stateAfterCall.CurrentScope name stateAfterCall.SymTab with
                | Some(_, symbol) -> validateCallArity name pos (statementArgumentCount args) symbol stateAfterCall
                | None -> stateAfterCall
            do! State.put (validateStatementCallShape name pos stateAfterArity)
            do! resolveExpr mode channel
            let! stateAfterChannel = State.get
            let channelType, stateAfterChannelType = inferExprType stateAfterChannel channel
            let typedChannelState = recordExprType stateAfterChannel.CurrentScope channel channelType stateAfterChannelType
            let stateAfterValidatedChannel =
                if channelType = SBType.String then
                    appendDiagnostic SemanticDiagnosticCode.InvalidChannel None (Some pos) $"Channel expression must be numeric at {pos.EditorLineNo}:{pos.Column}" typedChannelState
                else
                    typedChannelState
            do! State.put stateAfterValidatedChannel
            if isInputStatement name then
                // INPUT's arguments keep their separators (see AstToHir.lowerInputArgs).
                let resolveInputArg expr =
                    match withoutArgumentSeparator expr with
                    | Identifier _
                    | PostfixName _ as plain -> resolveWritableExpr mode plain
                    | plain -> resolveExpr mode plain
                do! stateIter resolveInputArg args
            else
                let! stateBeforeArgs = State.get
                do! State.put (markWholeArrayArguments name args stateBeforeArgs)
                do! resolveExprList mode args
            let! stateAfterArgs = State.get
            let stateAfterBuiltInValidation =
                match tryResolveSymbol stateAfterArgs.CurrentScope name stateAfterArgs.SymTab with
                | Some(_, BuiltInSym _) ->
                    let argTypes, typedState = inferArgumentTypes args stateAfterArgs
                    validateBuiltInArguments name pos (List.zip args argTypes) typedState
                | _ -> inferExprList args stateAfterArgs
            do! State.put stateAfterBuiltInValidation

        | ImplicitChannelProcedureCall(pos, name, channel, args) ->
            let stateAfterCall = recordCall name pos currentState
            let stateAfterArity =
                match tryResolveSymbol stateAfterCall.CurrentScope name stateAfterCall.SymTab with
                | Some(_, symbol) -> validateCallArity name pos (statementArgumentCount args) symbol stateAfterCall
                | None -> stateAfterCall
            do! State.put (validateStatementCallShape name pos stateAfterArity)
            do! resolveExpr mode channel
            let! stateAfterChannel = State.get
            let channelType, stateAfterChannelType = inferExprType stateAfterChannel channel
            let typedChannelState = recordExprType stateAfterChannel.CurrentScope channel channelType stateAfterChannelType
            let stateAfterValidatedChannel = validateImplicitChannelExpr pos channelType typedChannelState
            do! State.put stateAfterValidatedChannel
            if isInputStatement name then
                // INPUT's arguments keep their separators (see AstToHir.lowerInputArgs).
                let resolveInputArg expr =
                    match withoutArgumentSeparator expr with
                    | Identifier _
                    | PostfixName _ as plain -> resolveWritableExpr mode plain
                    | plain -> resolveExpr mode plain
                do! stateIter resolveInputArg args
            else
                let! stateBeforeArgs = State.get
                do! State.put (markWholeArrayArguments name args stateBeforeArgs)
                do! resolveExprList mode args
            let! stateAfterArgs = State.get
            let stateAfterBuiltInValidation =
                match tryResolveSymbol stateAfterArgs.CurrentScope name stateAfterArgs.SymTab with
                | Some(_, BuiltInSym _) ->
                    let argTypes, typedState = inferArgumentTypes args stateAfterArgs
                    validateBuiltInArguments name pos (List.zip args argTypes) typedState
                | _ -> inferExprList args stateAfterArgs
            do! State.put stateAfterBuiltInValidation

        | ForStmt(pos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, body, closingName) ->
            do! State.put (validateClosingName "FOR loop" name closingName None pos currentState)
            let! currentState = State.get
            do! State.put (referenceSymbol None name pos currentState)
            let items = forListItems prefixExprs startExpr endExpr suffixExprs stepExpr
            let boundExprs =
                items |> List.collect (function
                    | ForListValue value -> [ value ]
                    | ForListRange(start, finish, step) -> [ start; finish ] @ Option.toList step)
            do! resolveExprList mode boundExprs
            let! stateAfterBounds = State.get
            let boundTypes, afterBounds = inferArgumentTypes boundExprs stateAfterBounds
            let typedBoundsState =
                (afterBounds, List.zip boundExprs boundTypes)
                ||> List.fold (fun acc (expr, inferredType) -> recordExprType stateAfterBounds.CurrentScope expr inferredType acc)
            // The counter is a float when a value or a range's start or end is.
            let valueTypes =
                items |> List.collect (function
                    | ForListValue value -> [ value ]
                    | ForListRange(start, finish, _) -> [ start; finish ])
                |> List.map (fun expr -> boundTypes[List.findIndex (fun bound -> obj.ReferenceEquals(bound, expr)) boundExprs])
                // A string bound is converted to a floating-point number.
                |> List.map (fun boundType -> if boundType = SBType.String then SBType.Real else boundType)
            let counterType =
                match valueTypes with
                | [] -> SBType.Integer
                | first :: rest -> List.fold classifyNumericResultType first rest
            let counterExpr = mkIdentifier pos name
            let stateAfterCounter = updateWritableTargetType counterExpr counterType typedBoundsState
            let finalState =
                if List.zip boundExprs boundTypes |> List.exists (fun (expr, t) -> not (isConvertibleToNumber stateAfterBounds expr t)) then
                    appendDiagnostic SemanticDiagnosticCode.InvalidForBounds None (Some pos) $"FOR bounds and step must be numeric at {pos.EditorLineNo}:{pos.Column}" (recordTargetType stateAfterBounds.CurrentScope counterExpr counterType stateAfterCounter)
                else
                    recordTargetType stateAfterBounds.CurrentScope counterExpr counterType stateAfterCounter
            do! State.put finalState
            do! State.put (pushLoop name finalState)
            do! resolveBlock mode body
            let! stateAfterBody = State.get
            do! State.put (popLoop stateAfterBody)

        | RepeatStmt(pos, name, body, closingName) ->
            do! State.put (validateClosingName "REPEAT loop" name closingName None pos currentState)
            let! currentState = State.get
            do! State.put (pushLoop name currentState)
            do! resolveBlock mode body
            let! stateAfterBody = State.get
            do! State.put (popLoop stateAfterBody)

        | IfStmt(_, cond, thenBody, elseBody) ->
            do! resolveExpr mode cond
            let! stateAfterCondition = State.get
            let condType, stateAfterTypeCheck = inferExprType stateAfterCondition cond
            let typedConditionState = recordExprType stateAfterCondition.CurrentScope cond condType stateAfterTypeCheck
            let stateWithCondition =
                if condType = SBType.String || condType = SBType.Void then
                    let pos = posOfExpr cond
                    appendDiagnostic SemanticDiagnosticCode.InvalidCondition None (Some pos) $"Condition expression must be numeric at {pos.EditorLineNo}:{pos.Column}" typedConditionState
                else
                    typedConditionState
            do! State.put stateWithCondition
            do! resolveBlock mode thenBody
            match elseBody with
            | Some block -> do! resolveBlock mode block
            | None -> ()

        | SelectStmt(_, selector, clauses) ->
            do! resolveExpr mode selector
            let! stateAfterSelector = State.get
            let selectorType, stateAfterSelectorType = inferExprType stateAfterSelector selector
            let selectorTypedState = recordExprType stateAfterSelector.CurrentScope selector selectorType stateAfterSelectorType
            let stateWithSelector =
                if selectorType = SBType.Void then
                    let pos = posOfExpr selector
                    appendDiagnostic SemanticDiagnosticCode.InvalidSelector None (Some pos) $"Selector expression cannot be void at {pos.EditorLineNo}:{pos.Column}" selectorTypedState
                else
                    selectorTypedState
            do! State.put stateWithSelector
            let rec resolveClauses remaining =
                monad {
                    match remaining with
                    | [] -> return ()
                    | SelectClause(_, _, Identifier(_, _, name), body) :: tail when normalizeIdentifier name = "REMAINDER" ->
                        match body with
                        | Some block -> do! resolveBlock mode block
                        | None -> ()
                        do! resolveClauses tail
                    | SelectClause(_, clauseSelector, rangeExpr, body) :: tail ->
                        do! resolveExpr mode clauseSelector
                        do! resolveExpr mode rangeExpr
                        let! stateAfterClauseExprs = State.get
                        let clauseType, afterClauseType = inferExprType stateAfterClauseExprs clauseSelector
                        let rangeType, afterRangeType = inferExprType afterClauseType rangeExpr
                        let typedClauseState =
                            afterRangeType
                            |> recordExprType stateAfterClauseExprs.CurrentScope clauseSelector clauseType
                            |> recordExprType stateAfterClauseExprs.CurrentScope rangeExpr rangeType
                        let validatedState =
                            if selectorType <> SBType.Unknown && clauseType <> SBType.Unknown && not (areTypesCompatible selectorType clauseType) then
                                let pos = posOfExpr clauseSelector
                                appendDiagnostic SemanticDiagnosticCode.InvalidSelectClause None (Some pos) $"SELECT clause type does not match selector at {pos.EditorLineNo}:{pos.Column}" typedClauseState
                            elif rangeType = SBType.Void then
                                let pos = posOfExpr rangeExpr
                                appendDiagnostic SemanticDiagnosticCode.InvalidSelectClause None (Some pos) $"SELECT range expression cannot be void at {pos.EditorLineNo}:{pos.Column}" typedClauseState
                            else
                                typedClauseState
                        do! State.put validatedState
                        match body with
                        | Some block -> do! resolveBlock mode block
                        | None -> ()
                        do! resolveClauses tail
                }
            do! resolveClauses clauses

        | WhenStmt(_, condition, body, _) ->
            match condition with
            | Some expr ->
                do! resolveExpr mode expr
                let! stateAfterCondition = State.get
                let conditionType, nextState = inferExprType stateAfterCondition expr
                let typedConditionState = recordExprType stateAfterCondition.CurrentScope expr conditionType nextState
                let finalState =
                    if conditionType = SBType.String || conditionType = SBType.Void then
                        let pos = posOfExpr expr
                        appendDiagnostic SemanticDiagnosticCode.InvalidCondition None (Some pos) $"WHEN condition must be numeric at {pos.EditorLineNo}:{pos.Column}" typedConditionState
                    else
                        typedConditionState
                do! State.put finalState
            | None -> ()
            let! beforeBody = State.get
            do! State.put { beforeBody with InClause = condition.IsNone }
            do! resolveLineList mode body
            let! afterBody = State.get
            do! State.put { afterBody with InClause = false }

        | ReturnStmt(_, value)
        | RestoreStmt(_, value) ->
            match value with
            | Some expr ->
                do! resolveExpr mode expr
                let! stateAfterValue = State.get
                let valueType, nextState = inferExprType stateAfterValue expr
                let typedValueState = recordExprType stateAfterValue.CurrentScope expr valueType nextState
                let finalState =
                    match node with
                    | ReturnStmt(pos, _) ->
                        match tryResolveSymbol typedValueState.CurrentScope typedValueState.CurrentScope typedValueState.SymTab with
                        | Some(_, FunctionSym symbol) ->
                            let withReturnType =
                                { typedValueState with SymTab = tryUpdateResolvedSymbolTypeAndValue valueType None typedValueState.CurrentScope typedValueState.CurrentScope typedValueState.SymTab }
                            // The value converts to the function's type, as an assignment's does.
                            if areAssignmentTypesCompatible symbol.ReturnType valueType None then withReturnType
                            else appendDiagnostic SemanticDiagnosticCode.InvalidReturn (Some typedValueState.CurrentScope) (Some pos) $"Return expression type does not match function '{typedValueState.CurrentScope}' at {pos.EditorLineNo}:{pos.Column}" withReturnType
                        | Some(_, ProcedureSym _) ->
                            appendDiagnostic SemanticDiagnosticCode.InvalidReturn (Some typedValueState.CurrentScope) (Some pos) $"Procedure '{typedValueState.CurrentScope}' cannot return a value at {pos.EditorLineNo}:{pos.Column}" typedValueState
                        | _ -> typedValueState
                    | RestoreStmt _ ->
                        if valueType = SBType.String then
                            let pos = posOfExpr expr
                            appendDiagnostic SemanticDiagnosticCode.InvalidRestoreTarget None (Some pos) $"RESTORE target must be numeric at {pos.EditorLineNo}:{pos.Column}" typedValueState
                        else
                            typedValueState
                    | _ -> typedValueState
                do! State.put finalState
            | None ->
                match node with
                | ReturnStmt(pos, _) ->
                    match tryResolveSymbol currentState.CurrentScope currentState.CurrentScope currentState.SymTab with
                    | Some(_, FunctionSym _) ->
                        do! State.put (appendDiagnostic SemanticDiagnosticCode.InvalidReturn (Some currentState.CurrentScope) (Some pos) $"Function '{currentState.CurrentScope}' must return a value at {pos.EditorLineNo}:{pos.Column}" currentState)
                    | _ -> ()
                | _ -> ()

        | ExitStmt(pos, name) -> do! State.put (validateLoopControl false name pos currentState)
        | NextStmt(pos, name) -> do! State.put (validateLoopControl true name pos currentState)

        | Remark _ -> ()
    }

/// SuperBASIC passes a bare name to a procedure or function by reference, creating the variable
/// when it does not exist, so a routine can return values through it: GET#3\0,x%, BGET#3,b, a
/// toolkit's PFPAGEBBOXGET x,y, or a DEFine PROCedure that assigns its parameter. Turbo, which
/// knows every name as a variable, compiles these too. Such a name is declared here, after the
/// routines and the toolkit names are known. A ROM keyword takes values, so an undeclared name
/// passed to one (INK GREEN%) is still reported. A name that a routine assigns with a subscript is
/// declared here too. But either may be an array that is a LOCal or a parameter of a routine that
/// calls this one, directly or through others. No call or assignment creates an array, so that name
/// is left to be found when the program runs. A clause of the main program can use the names of the
/// routine that had the error, and finds a variable without a value if that has no such name.
let private declareSharedVariables mode (Program(_, lines)) (initialState: ProcessingState) =
    let passedNames = ResizeArray<string * string * SourcePosition>()
    let subscriptedTargets = ResizeArray<string * string * SourcePosition>()
    let routinesNamesInClauses = ResizeArray<string * string * SourcePosition>()
    let mutable inClause = false
    // The routines that use each name, so those that call a routine, and the routines' own arrays.
    let users = Dictionary<string, HashSet<string>>()
    let routineArrays = HashSet<string * string>()
    for KeyValue(scopeName, table) in initialState.SymTab do
        for KeyValue(name, symbol) in table.Symbols do
            if scopeName <> globalScope && symbol.IsArraySym then
                routineArrays.Add(normalizeIdentifier scopeName, name) |> ignore
    let noteUse scope name =
        let key = normalizeIdentifier name
        if not (users.ContainsKey key) then users[key] <- HashSet<string>()
        users[key].Add(normalizeIdentifier scope) |> ignore
    // A parameter is an array if its routine or a REFERENCE subscripts it, but s$(2) may be a character.
    let noteSubscripts scope name (args: Expr list) =
        let key = normalizeIdentifier name
        match Map.tryFind scope initialState.SymTab |> Option.bind (fun table -> Map.tryFind key table.Symbols) with
        | Some(ParameterSym _) when args.Length > 1 || not (key.EndsWith '$') ->
            routineArrays.Add(normalizeIdentifier scope, key) |> ignore
        | _ -> ()
    let isCallersArray scope name =
        let visited = HashSet<string>()
        let rec isSeenFrom routine =
            match users.TryGetValue routine with
            | true, callers ->
                callers
                |> Seq.exists (fun caller ->
                    visited.Add caller
                    && (routineArrays.Contains(caller, normalizeIdentifier name) || isSeenFrom caller))
            | _ -> false
        isSeenFrom (normalizeIdentifier scope)
    let takesReferences scope name =
        not (BuiltIns.isCallableBuiltIn name || BuiltIns.isCoreKeyword name || isInputStatement name)
        && match tryResolveSymbol scope name initialState.SymTab with
           | Some(_, (ProcedureSym _ | FunctionSym _ | BuiltInSym _)) -> true
           | _ -> false
    let noteInClause scope name pos =
        if inClause && scope = globalScope then
            let declared =
                initialState.SymTab
                |> Map.toList
                |> List.choose (fun (scopeName, table) -> if scopeName = globalScope then None else Map.tryFind (normalizeIdentifier name) table.Symbols)
            if not declared.IsEmpty && not (declared |> List.exists _.IsArraySym) then
                routinesNamesInClauses.Add(scope, name, pos)
    let rec expr scope node =
        match node with
        | PostfixName(_, pos, name, _)
        | Identifier(_, pos, name) -> noteInClause scope name pos
        | _ -> ()
        match node with
        | GroupedExpr(_, _, inner)
        | UnaryExpr(_, _, _, inner) -> expr scope inner
        | SliceRange(_, _, lhs, rhs)
        | BinaryExpr(_, _, _, lhs, rhs) ->
            expr scope lhs
            expr scope rhs
        | PostfixName(_, _, name, Some args) ->
            noteSubscripts scope name args
            call scope name args
        | PostfixName(_, _, name, None)
        | Identifier(_, _, name) -> noteUse scope name
        | NumberLiteral _
        | StringLiteral _ -> ()
    and call scope name args =
        noteUse scope name
        let byReference = takesReferences scope name
        for arg in args do
            match withoutArgumentSeparator arg with
            | Identifier(_, pos, argName)
            | PostfixName(_, pos, argName, None) when byReference && argName <> "" ->
                noteUse scope argName
                passedNames.Add(scope, argName, pos)
            | other -> expr scope other
    let target scope node =
        match node with
        | PostfixName(_, pos, name, Some _) when (scope <> globalScope || inClause) && not (BuiltIns.isCallableBuiltIn name) ->
            subscriptedTargets.Add(scope, name, pos)
        | _ -> ()
        expr scope node
    let rec line scope (Line(_, _, stmts)) = stmts |> List.iter (stmt scope)
    and block scope body =
        match body with
        | StatementBlock stmts -> stmts |> List.iter (stmt scope)
        | LineBlock lines -> lines |> List.iter (line scope)
    and stmt scope node =
        match node with
        | ProcedureDef(_, name, _, body, _, _)
        | FunctionDef(_, name, _, body, _, _) -> body |> List.iter (line name)
        | ProcedureCall(_, name, args) when isInputStatement name ->
            args |> List.iter (withoutArgumentSeparator >> target scope)
        | ProcedureCall(_, name, args) -> call scope name args
        | ChannelProcedureCall(_, name, channel, args)
        | ImplicitChannelProcedureCall(_, name, channel, args) ->
            expr scope channel
            if isInputStatement name then args |> List.iter (withoutArgumentSeparator >> target scope)
            else call scope name args
        | DimStmt(_, items) -> items |> List.iter (snd >> List.iter (expr scope))
        | LocalStmt(_, items) -> items |> List.iter (snd >> Option.iter (List.iter (expr scope)))
        | ManifestStmt(_, items) -> items |> List.iter (snd >> expr scope)
        | Assignment(_, lhs, rhs) ->
            target scope lhs
            expr scope rhs
        | ReadStmt(_, items) -> items |> List.iter (target scope)
        | ReferenceStmt(_, items)
        | DataStmt(_, items) -> items |> List.iter (expr scope)
        | ForStmt(_, _, prefix, start, finish, suffix, step, body, _) ->
            prefix @ [ start; finish ] @ suffix @ Option.toList step |> List.iter (expr scope)
            block scope body
        | RepeatStmt(_, _, body, _) -> block scope body
        | IfStmt(_, condition, thenBlock, elseBlock) ->
            expr scope condition
            block scope thenBlock
            elseBlock |> Option.iter (block scope)
        | SelectStmt(_, selector, clauses) ->
            expr scope selector
            for SelectClause(_, _, range, body) in clauses do
                expr scope range
                body |> Option.iter (block scope)
        | WhenStmt(_, condition, body, _) ->
            condition |> Option.iter (expr scope)
            inClause <- condition.IsNone
            body |> List.iter (line scope)
            inClause <- false
        | GotoStmt(_, target)
        | GosubStmt(_, target) -> expr scope target
        | OnGotoStmt(_, selector, targets)
        | OnGosubStmt(_, selector, targets) -> selector :: targets |> List.iter (expr scope)
        | ReturnStmt(_, value)
        | RestoreStmt(_, value) -> value |> Option.iter (expr scope)
        | ImplicitStmt _
        | ExitStmt _
        | NextStmt _
        | Remark _ -> ()
    lines |> List.iter (line globalScope)
    let declareUnlessArray state (scope, name, pos) =
        if isCallersArray scope name then state else ensureWritableDeclared mode scope name pos state
    let isRoutinesArray name = routineArrays |> Seq.exists (fun (_, array) -> array = normalizeIdentifier name)
    let stateWithTargets =
        (initialState, subscriptedTargets)
        ||> Seq.fold (fun state (scope, name, pos) ->
            if scope = globalScope && isRoutinesArray name then state else declareUnlessArray state (scope, name, pos))
    (stateWithTargets, Seq.append routinesNamesInClauses passedNames)
    ||> Seq.fold (fun state (scope, name, pos) ->
        if (tryResolveSymbol scope name state.SymTab).IsSome then state else declareUnlessArray state (scope, name, pos))

let addToTable (mode: SymbolAddMode) (node: Ast) (_incomingState: ProcessingState) : State<ProcessingState, unit> =
    monad {
        let (Program(_, children)) = node
        // The semantic walk is intentionally split into two full-tree passes over
        // the same AST:
        // 1. declaration collection builds scopes and symbols conservatively
        // 2. resolution/type validation consumes that symbol table to record
        //    semantic facts, diagnostics, inferred types, and constant values
        //
        // Keeping the passes explicit avoids many order-dependent bugs that come
        // from trying to resolve uses while declarations are still incomplete.
        do! collectDeclarationLineList mode children
        let! declared = State.get
        do! State.put (declareSharedVariables mode node declared)
        do! resolveLineList mode children
    }
