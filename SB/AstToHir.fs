module AstToHir

open System.Globalization
open Types
open HIR
open SyntaxAst
open ProcessingTypes
open ScopeNames
open BuiltIns
open SemanticAnalysisSymbols

type LoweringError = {
    Message: string
    Position: SourcePosition option
    Scope: string
}

type private LoweringContext = {
    State: ProcessingState
    SymbolIds: Map<string * string, SymbolId>
    CurrentScope: string
    /// Whether the statement is in a WHEN ERRor clause.
    InClause: bool
    LoopStack: (LoopName * LoopId) list
    NextLoopId: int ref
    NextGeneratedId: int ref
    GeneratedStorage: ResizeArray<HirStorage>
}

let private ok value = Result.Ok value

let private fail scope position message =
    Result.Error [ { Message = message; Position = position; Scope = scope } ]

let private bind binder result =
    Result.bind binder result

let private map mapper result =
    Result.map mapper result

let private collectResults (results: Result<'a, LoweringError list> list) : Result<'a list, LoweringError list> =
    let folder state next =
        match state, next with
        | Result.Ok items, Result.Ok item -> Result.Ok(items @ [ item ])
        | Result.Error errs, Result.Ok _ -> Result.Error errs
        | Result.Ok _, Result.Error errs -> Result.Error errs
        | Result.Error left, Result.Error right -> Result.Error(left @ right)

    List.fold folder (Result.Ok []) results

let private zip left right =
    match left, right with
    | Result.Ok l, Result.Ok r -> Result.Ok(l, r)
    | Result.Error l, Result.Ok _ -> Result.Error l
    | Result.Ok _, Result.Error r -> Result.Error r
    | Result.Error l, Result.Error r -> Result.Error(l @ r)

let private lowerSBType = function
    | SBType.Integer -> HirType.Int
    | SBType.Real -> HirType.Float
    | SBType.String -> HirType.String
    | SBType.Void -> HirType.Void
    | SBType.Unknown -> HirType.Void

let private lowerUnaryOp op =
    match normalizeIdentifier op with
    | "+" -> HirUnaryOp.Identity
    | "-" -> HirUnaryOp.Negate
    | "NOT" -> HirUnaryOp.BitwiseNot
    | "~~" -> HirUnaryOp.IntegerNot
    | "#" -> HirUnaryOp.Hash
    | "," -> HirUnaryOp.FollowedBy ArgumentSeparator.Comma
    | ";" -> HirUnaryOp.FollowedBy ArgumentSeparator.Semicolon
    | "\\" -> HirUnaryOp.FollowedBy ArgumentSeparator.Backslash
    | "!" -> HirUnaryOp.FollowedBy ArgumentSeparator.Exclamation
    | _ -> HirUnaryOp.UnaryUnknown op

let private lowerBinaryOp op =
    match normalizeIdentifier op with
    | "+" -> HirBinaryOp.Add
    | "-" -> HirBinaryOp.Subtract
    | "*" -> HirBinaryOp.Multiply
    | "/" -> HirBinaryOp.Divide
    | "^" -> HirBinaryOp.Power
    | "&" -> HirBinaryOp.Concat
    | "DIV" -> HirBinaryOp.IntegerDivide
    | "MOD" -> HirBinaryOp.Modulo
    | "AND" -> HirBinaryOp.BitwiseAnd
    | "OR" -> HirBinaryOp.BitwiseOr
    | "XOR" -> HirBinaryOp.BitwiseXor
    | "&&" -> HirBinaryOp.IntegerAnd
    | "||" -> HirBinaryOp.IntegerOr
    | "^^" -> HirBinaryOp.IntegerXor
    | "=" -> HirBinaryOp.Equal
    | "==" -> HirBinaryOp.AlmostEqual
    | "<>" -> HirBinaryOp.NotEqual
    | "<" -> HirBinaryOp.LessThan
    | "<=" -> HirBinaryOp.LessThanOrEqual
    | ">" -> HirBinaryOp.GreaterThan
    | ">=" -> HirBinaryOp.GreaterThanOrEqual
    | "INSTR" -> HirBinaryOp.Instr
    | "TO" -> HirBinaryOp.SliceRange
    | _ -> HirBinaryOp.BinaryUnknown op

let private lowerBuiltInKind name =
    match normalizeIdentifier name with
    | "REFERENCE" -> BuiltInKind.Reference
    | "INPUT" -> BuiltInKind.Input
    | "PRINT" -> BuiltInKind.Print
    | "GOTO" -> BuiltInKind.GotoBuiltIn
    | "GOSUB" -> BuiltInKind.GosubBuiltIn
    | "ON-GOTO" -> BuiltInKind.OnGotoBuiltIn
    | "ON-GOSUB" -> BuiltInKind.OnGosubBuiltIn
    | normalized -> BuiltInKind.NamedBuiltIn normalized

let private lowerLoopName = function
    | null
    | "" -> LoopName.AnonymousLoop
    | name -> LoopName.NamedLoop name

let private nextLoopId ctx =
    let current = !(ctx.NextLoopId)
    ctx.NextLoopId := current + 1
    LoopId current

let private withLoop ctx loopName loopId =
    { ctx with LoopStack = (loopName, loopId) :: ctx.LoopStack }

let rec private bindLoopCounterExpr (counterName: string) (symbolId: SymbolId) expr =
    let sameName name = normalizeIdentifier name = normalizeIdentifier counterName
    match expr with
    | DynamicReadVar(name, hirType, pos) when sameName name ->
        ReadVar(symbolId, hirType, pos)
    | DynamicReadArrayElem(name, args, hirType, pos) ->
        DynamicReadArrayElem(name, args |> List.map (bindLoopCounterExpr counterName symbolId), hirType, pos)
    | DynamicReadStringChar(name, index, hirType, pos) ->
        DynamicReadStringChar(name, bindLoopCounterExpr counterName symbolId index, hirType, pos)
    | Unary(op, inner, hirType, pos) ->
        Unary(op, bindLoopCounterExpr counterName symbolId inner, hirType, pos)
    | Binary(op, lhs, rhs, hirType, pos) ->
        Binary(op, bindLoopCounterExpr counterName symbolId lhs, bindLoopCounterExpr counterName symbolId rhs, hirType, pos)
    | CallFunc(callee, args, hirType, pos) ->
        let loweredArgs =
            args
            |> List.map (function
                | ValueArg valueExpr -> ValueArg(bindLoopCounterExpr counterName symbolId valueExpr)
                | RefArg target -> RefArg(bindLoopCounterTarget counterName symbolId target))
        CallFunc(callee, loweredArgs, hirType, pos)
    | ReadArrayElem(arraySymbol, args, hirType, pos) ->
        ReadArrayElem(arraySymbol, args |> List.map (bindLoopCounterExpr counterName symbolId), hirType, pos)
    | ReadStringChar(arraySymbol, index, hirType, pos) ->
        ReadStringChar(arraySymbol, bindLoopCounterExpr counterName symbolId index, hirType, pos)
    | other -> other

and private bindLoopCounterTarget (counterName: string) (symbolId: SymbolId) target =
    let sameName name = normalizeIdentifier name = normalizeIdentifier counterName
    match target with
    | DynamicWriteVar(name, hirType, pos) when sameName name ->
        WriteVar(symbolId, hirType, pos)
    | WriteArrayElem(arraySymbol, args, hirType, pos) ->
        WriteArrayElem(arraySymbol, args |> List.map (bindLoopCounterExpr counterName symbolId), hirType, pos)
    | WriteStringChar(arraySymbol, index, hirType, pos) ->
        WriteStringChar(arraySymbol, bindLoopCounterExpr counterName symbolId index, hirType, pos)
    | DynamicWriteArrayElem(name, args, hirType, pos) ->
        DynamicWriteArrayElem(name, args |> List.map (bindLoopCounterExpr counterName symbolId), hirType, pos)
    | DynamicWriteStringChar(name, index, hirType, pos) ->
        DynamicWriteStringChar(name, bindLoopCounterExpr counterName symbolId index, hirType, pos)
    | other -> other

and private bindLoopCounterStmt (counterName: string) (symbolId: SymbolId) stmt =
    match stmt with
    | Assign(target, expr, pos) ->
        Assign(bindLoopCounterTarget counterName symbolId target, bindLoopCounterExpr counterName symbolId expr, pos)
    | ProcCall(callee, channel, args, pos) ->
        let loweredChannel =
            channel
            |> Option.map (function
                | ExplicitChannel channelExpr -> ExplicitChannel(bindLoopCounterExpr counterName symbolId channelExpr)
                | ImplicitChannel channelExpr -> ImplicitChannel(bindLoopCounterExpr counterName symbolId channelExpr))
        let loweredArgs =
            args
            |> List.map (function
                | ValueArg valueExpr -> ValueArg(bindLoopCounterExpr counterName symbolId valueExpr)
                | RefArg target -> RefArg(bindLoopCounterTarget counterName symbolId target))
        ProcCall(callee, loweredChannel, loweredArgs, pos)
    | BuiltInCall(kind, channel, args, pos) ->
        let loweredChannel =
            channel
            |> Option.map (function
                | ExplicitChannel channelExpr -> ExplicitChannel(bindLoopCounterExpr counterName symbolId channelExpr)
                | ImplicitChannel channelExpr -> ImplicitChannel(bindLoopCounterExpr counterName symbolId channelExpr))
        BuiltInCall(kind, loweredChannel, args |> List.map (bindLoopCounterExpr counterName symbolId), pos)
    | Input(channel, prompts, targets, pos) ->
        let loweredChannel =
            channel
            |> Option.map (function
                | ExplicitChannel channelExpr -> ExplicitChannel(bindLoopCounterExpr counterName symbolId channelExpr)
                | ImplicitChannel channelExpr -> ImplicitChannel(bindLoopCounterExpr counterName symbolId channelExpr))
        Input(loweredChannel, prompts |> List.map (bindLoopCounterExpr counterName symbolId), targets |> List.map (bindLoopCounterTarget counterName symbolId), pos)
    | If(condition, thenBlock, elseBlock, pos) ->
        If(bindLoopCounterExpr counterName symbolId condition, bindLoopCounterBlock counterName symbolId thenBlock, elseBlock |> Option.map (bindLoopCounterBlock counterName symbolId), pos)
    | For(loopId, innerSymbolId, startExpr, endExpr, stepExpr, body, pos) ->
        For(loopId, innerSymbolId, bindLoopCounterExpr counterName symbolId startExpr, bindLoopCounterExpr counterName symbolId endExpr, bindLoopCounterExpr counterName symbolId stepExpr, body, pos)
    | ForSequence(loopId, innerSymbolId, items, body, pos) ->
        ForSequence(loopId, innerSymbolId, items |> List.map (mapForItem (bindLoopCounterExpr counterName symbolId)), body, pos)
    | Repeat(loopId, loopName, body, pos) ->
        Repeat(loopId, loopName, bindLoopCounterBlock counterName symbolId body, pos)
    | WhenError(trapLevel, body, pos) ->
        WhenError(trapLevel, bindLoopCounterBlock counterName symbolId body, pos)
    | Goto(target, pos) ->
        Goto(bindLoopCounterExpr counterName symbolId target, pos)
    | OnGoto(selector, targets, pos) ->
        OnGoto(bindLoopCounterExpr counterName symbolId selector, targets |> List.map (bindLoopCounterExpr counterName symbolId), pos)
    | Gosub(target, pos) ->
        Gosub(bindLoopCounterExpr counterName symbolId target, pos)
    | OnGosub(selector, targets, pos) ->
        OnGosub(bindLoopCounterExpr counterName symbolId selector, targets |> List.map (bindLoopCounterExpr counterName symbolId), pos)
    | Return(Some valueExpr, pos) ->
        Return(Some(bindLoopCounterExpr counterName symbolId valueExpr), pos)
    | Restore(Some valueExpr, pos) ->
        Restore(Some(bindLoopCounterExpr counterName symbolId valueExpr), pos)
    | Read(targets, pos) ->
        Read(targets |> List.map (bindLoopCounterTarget counterName symbolId), pos)
    | other -> other

and private bindLoopCounterBlock (counterName: string) (symbolId: SymbolId) block =
    block |> List.map (bindLoopCounterStmt counterName symbolId)

let private normalizeKey scopeName symbolName =
    scopeName, normalizeIdentifier symbolName

let private exprKey ctx expr =
    nodeIdOfExpr expr

let private getRecordedExprType ctx expr =
    match Map.tryFind (exprKey ctx expr) ctx.State.ExprTypes with
    | Some exprType -> ok (lowerSBType exprType)
    | None -> fail ctx.CurrentScope (Some(exprPosition expr)) "Missing recorded expression type."

let private getRecordedTargetType ctx expr =
    match Map.tryFind (exprKey ctx expr) ctx.State.TargetTypes with
    | Some exprType -> ok (lowerSBType exprType)
    | None -> fail ctx.CurrentScope (Some(exprPosition expr)) "Missing recorded target type."

let private getRecordedResolvedSymbol ctx expr =
    Map.tryFind (exprKey ctx expr) ctx.State.ResolvedSymbols

let private buildSymbolIdMap (symTab: SymbolTable) =
    let scopedSymbols =
        symTab
        |> Map.toList
        |> List.collect (fun (scopeName, scope) ->
            scope.Symbols
            |> Map.toList
            |> List.map (fun (symbolName, _symbol) -> normalizeKey scopeName symbolName))

    let builtInSymbols =
        callableBuiltInNames
        |> Set.toList
        |> List.map (fun name -> normalizeKey globalScope name)

    scopedSymbols @ builtInSymbols
    |> List.distinct
    |> List.mapi (fun index key -> key, SymbolId index)
    |> Map.ofList

let private buildSymbolNameMap (symbolIds: Map<string * string, SymbolId>) =
    symbolIds
    |> Map.toList
    |> List.map (fun ((_, symbolName), symbolId) -> symbolId, symbolName)
    |> Map.ofList

let private requireSymbolIdForExpr ctx expr name pos =
    match getRecordedResolvedSymbol ctx expr with
    | Some resolved ->
        match Map.tryFind (normalizeKey resolved.Scope resolved.Name) ctx.SymbolIds with
        | Some symbolId -> Result.Ok symbolId
        | None -> fail ctx.CurrentScope (Some pos) $"Unable to resolve symbol id for '{name}'."
    | None when isCallableBuiltIn name ->
        match Map.tryFind (normalizeKey globalScope name) ctx.SymbolIds with
        | Some symbolId -> Result.Ok symbolId
        | None -> fail ctx.CurrentScope (Some pos) $"Unable to resolve built-in symbol id for '{name}'."
    | None -> fail ctx.CurrentScope (Some pos) $"Unable to resolve symbol id for '{name}'."

let private requireSymbolIdForName ctx scopeHint name pos =
    match tryResolveSymbol scopeHint name ctx.State.SymTab with
    | Some(resolvedScope, symbol) ->
        match Map.tryFind (normalizeKey resolvedScope (Symbol.normalizedName symbol)) ctx.SymbolIds with
        | Some symbolId -> Result.Ok symbolId
        | None -> fail ctx.CurrentScope (Some pos) $"Unable to resolve symbol id for '{name}'."
    | None when isCallableBuiltIn name ->
        match Map.tryFind (normalizeKey globalScope name) ctx.SymbolIds with
        | Some symbolId -> Result.Ok symbolId
        | None -> fail ctx.CurrentScope (Some pos) $"Unable to resolve built-in symbol id for '{name}'."
    | None -> fail ctx.CurrentScope (Some pos) $"Unable to resolve symbol id for '{name}'."

let private resolveLoopTarget ctx label pos =
    let desired =
        match lowerLoopName label with
        | AnonymousLoop -> None
        | NamedLoop name -> Some(normalizeIdentifier name)

    let matchesLoop (loopName, _) =
        match desired, loopName with
        | None, _ -> true
        | Some expected, NamedLoop actual -> normalizeIdentifier actual = expected
        | Some _, AnonymousLoop -> false

    match ctx.LoopStack |> List.tryFind matchesLoop with
    | Some(_, loopId) -> ok loopId
    | None -> fail ctx.CurrentScope (Some pos) $"Unable to resolve loop target '{label}'."

let private lowerStorageClass scopeName (symbol: Symbol) =
    match scopeName, symbol with
    | scope, ParameterSym _ -> RoutineParameterStorage scope
    | scope, _ when scope <> globalScope -> RoutineLocalStorage scope
    | _ -> GlobalStorage

let private lowerStorageType (symbol: Symbol) =
    match symbol with
    | ArraySym arr -> Array(lowerSBType arr.ElementType)
    | _ -> lowerSBType (Symbol.typ symbol)

let private lowerParameterBinding = function
    | ByReference -> ReferenceBinding
    | Flexible -> FlexibleBinding

/// The symbols that routines declare under a name, as parameters or LOCals.
let private routineVariables ctx name =
    ctx.State.SymTab
    |> Map.toList
    |> List.choose (fun (scopeName, scope) ->
        if scopeName = globalScope then None
        else
            match Map.tryFind (normalizeIdentifier name) scope.Symbols with
            | Some(VariableSym _ | ArraySym _ | ParameterSym _ as symbol) -> Some symbol
            | _ -> None)

let private canLowerDynamically ctx name =
    ctx.CurrentScope <> globalScope
    && not (isCallableBuiltIn name)

/// Whether a name with no symbol here is one that only routines declare, used in a clause of the main program.
let private isRoutinesNameInClause ctx name =
    ctx.InClause && ctx.CurrentScope = globalScope && not (routineVariables ctx name).IsEmpty

let private lowersToBuiltInCall ctx name =
    match tryResolveSymbol ctx.CurrentScope name ctx.State.SymTab with
    | Some(_, BuiltInSym _) -> true
    | _ -> false

let private isEmptyIdentifier = function
    | Identifier(_, _, "")
    | PostfixName(_, _, "", None) -> true
    | _ -> false

/// Subscripts ending in a TO range: an element of a string array, then a slice of it.
let private endsWithSlice (args: Expr list) =
    args.Length >= 2
    && (match List.last args with
        | SliceRange _ -> true
        | _ -> false)

let private sliceIndexes (args: Expr list) = List.take (args.Length - 1) args

/// The arguments of a call to one of the program's own routines, one for each parameter: a missing
/// one is left out, as in PROC a,,b, and extra ones are dropped unevaluated (see validateCallArity).
let private fitRoutineArgs ctx name pos (args: Expr list) =
    let parameterCount =
        match tryResolveSymbol ctx.CurrentScope name ctx.State.SymTab with
        | Some(_, ProcedureSym symbol) -> Some symbol.Parameters.Length
        | Some(_, FunctionSym symbol) -> Some symbol.Parameters.Length
        | _ -> None
    match parameterCount with
    | Some count when args.Length > count -> List.take count args
    | Some count when args.Length < count -> args @ List.replicate (count - args.Length) (mkIdentifier pos "")
    | _ -> args

let private makeBuiltInFunctionCall ctx pos name hirType args =
    requireSymbolIdForName ctx ctx.CurrentScope name pos
    |> map (fun symbolId -> CallFunc(symbolId, args |> List.map ValueArg, hirType, pos))

let private shouldLowerDynamicStorage ctx expr name =
    match getRecordedResolvedSymbol ctx expr with
    | None -> canLowerDynamically ctx name || isRoutinesNameInClause ctx name
    | Some resolved when canLowerDynamically ctx name && resolved.Scope = globalScope ->
        match Map.tryFind resolved.Scope ctx.State.SymTab with
        | Some scope ->
            match Map.tryFind resolved.Name scope.Symbols with
            | Some(VariableSym _)
            | Some(ArraySym _)
            | Some(ConstantSym _) -> true
            | _ -> false
        | None -> false
    | _ -> false

/// Whether an argument may be a variable of the routine that called this one, which only its name
/// can find when the program runs. Any other argument has storage known here.
let private mayBeCallersVariable ctx expr name =
    shouldLowerDynamicStorage ctx expr name && not (routineVariables ctx name).IsEmpty

/// Whether a name is an array: the one it resolves to here, or else one that a caller declares.
let private namesArray ctx name (symbol: Symbol option) =
    match symbol with
    | Some symbol -> symbol.IsArraySym
    | None -> routineVariables ctx name |> List.exists _.IsArraySym

let private lowerStorageSlotMap (symTab: SymbolTable) (symbolIds: Map<string * string, SymbolId>) =
    symTab
    |> Map.toList
    |> List.collect (fun (scopeName, scope) ->
        scope.Symbols
        |> Map.toList
        |> List.choose (fun (symbolName, symbol) ->
            match symbol with
            | VariableSym _
            | ParameterSym _
            | ArraySym _
            | ConstantSym _ ->
                match Map.tryFind (normalizeKey scopeName symbolName) symbolIds with
                | Some symbolId -> Some(scopeName, symbolName, symbolId, symbol)
                | None -> None
            | _ -> None))
    |> List.mapi (fun index (scopeName, symbolName, symbolId, symbol) ->
        symbolId,
        { Symbol = symbolId
          Slot = StorageSlotId index
          Name = symbolName
          Type = lowerStorageType symbol
          Dimensions =
              match symbol with
              // A size below 0 is for the DIM to find fault with, when it runs.
              | ArraySym arr -> Some(if List.exists (fun bound -> bound < 0) arr.Dimensions then [] else arr.Dimensions)
              | _ -> None
          Class = lowerStorageClass scopeName symbol
          Position = Symbol.position symbol })
    |> Map.ofList

/// A SELECT clause after lowering: its ranges (REMAINDER is Missing), body and position.
type private LoweredSelectClause = { Ranges: HirExpr list; Body: HirBlock option; Position: SourcePosition }

let private hirExprType expr =
    match expr with
    | Literal(_, t, _) | ReadVar(_, t, _) | DynamicReadVar(_, t, _) | CallFunc(_, _, t, _)
    | ReadArrayElem(_, _, t, _) | ReadStringChar(_, _, t, _)
    | DynamicReadArrayElem(_, _, t, _) | DynamicReadStringChar(_, _, t, _)
    | Unary(_, _, t, _) | Binary(_, _, _, t, _) -> t
    | Missing _ -> HirType.Void

let private isParameter ctx symbol =
    match Map.tryFind ctx.CurrentScope ctx.State.SymTab with
    | Some scope ->
        scope.Symbols
        |> Map.exists (fun name declared ->
            match declared with
            | ParameterSym _ -> Map.tryFind (ctx.CurrentScope, name) ctx.SymbolIds = Some symbol
            | _ -> false)
    | None -> false

/// Whether a SELect clause's value is a plain one, which has no effects and can't cause an error.
let rec private isPlainSelectValue selector value =
    let isString expr = hirExprType expr = HirType.String
    match value with
    | Literal _ | ReadVar _ | DynamicReadVar _ -> isString value = isString selector
    | Unary((HirUnaryOp.Negate | HirUnaryOp.Identity), Literal((ConstInt _ | ConstFloat _), _, _), _, _) -> not (isString selector)
    | Binary(HirBinaryOp.SliceRange, low, high, _, _) -> isPlainSelectValue selector low && isPlainSelectValue selector high
    | _ -> false

/// Whether it is a sum of numbers. Its variables hold numbers, unless one is a parameter, which can be text.
let rec private isNumberSum ctx value =
    match value with
    | Literal((ConstInt _ | ConstFloat _), _, _) -> true
    | ReadVar(symbol, (HirType.Int | HirType.Float), _) -> not (isParameter ctx symbol)
    | Unary((HirUnaryOp.Negate | HirUnaryOp.Identity), inner, _, _) -> isNumberSum ctx inner
    | Binary((HirBinaryOp.Add | HirBinaryOp.Subtract | HirBinaryOp.SliceRange), left, right, _, _) -> isNumberSum ctx left && isNumberSum ctx right
    | _ -> false

let private lowerSelectRangeCondition pos selector rangeExpr =
    match rangeExpr with
    | Binary(HirBinaryOp.SliceRange, low, high, _, _) ->
        let lowerBound = Binary(HirBinaryOp.GreaterThanOrEqual, selector, low, HirType.Int, pos)
        let upperBound = Binary(HirBinaryOp.LessThanOrEqual, selector, high, HirType.Int, pos)
        let both = if isPlainSelectValue selector high then HirBinaryOp.BitwiseAnd else HirBinaryOp.AndAlso
        Binary(both, lowerBound, upperBound, HirType.Int, pos)
    // SELect ON compares a single value as == does, though a range exactly.
    | value ->
        let isInteger expr = hirExprType expr = HirType.Int
        let equality = if isInteger selector && isInteger value then HirBinaryOp.Equal else HirBinaryOp.AlmostEqual
        Binary(equality, selector, value, HirType.Int, pos)

/// ON x = 1, 3 TO 5 matches when any of its ranges does. As on the QL, they are worked out in order as far
/// as the one that matches, and an error on the way is no error: the clause doesn't match. Plain values need
/// neither, and a sum of numbers must only not be worked out in vain, since in QL code it can be too large.
let private lowerSelectClauseCondition ctx pos selector ranges =
    let anyOf op =
        ranges
        |> List.map (lowerSelectRangeCondition pos selector)
        |> List.reduce (fun left right -> Binary(op, left, right, HirType.Int, pos))
    let isPlain = isPlainSelectValue selector
    if ranges |> List.forall isPlain then anyOf HirBinaryOp.BitwiseOr
    elif hirExprType selector <> HirType.String && ranges |> List.forall (fun range -> isPlain range || isNumberSum ctx range) then
        anyOf HirBinaryOp.OrElse
    else Unary(HirUnaryOp.FalseOnError, anyOf HirBinaryOp.OrElse, HirType.Int, pos)

let rec private lowerSelectClauses ctx selector (clauses: LoweredSelectClause list) =
    match clauses with
    | [] -> ok []
    | clause :: tail ->
        match clause.Ranges with
        | [ Missing _ ] when not tail.IsEmpty -> fail "SELECT" (Some clause.Position) "REMAINDER must be the last SELECT clause."
        | [ Missing _ ] -> ok (clause.Body |> Option.defaultValue [])
        | ranges when ranges |> List.exists (function Missing _ -> true | _ -> false) ->
            fail "SELECT" (Some clause.Position) "REMAINDER cannot share a clause with other ranges."
        | ranges ->
            // A clause without statements still matches: its values do nothing rather than
            // reach a later clause or REMAINDER. Turbo's parser relies on this (P 27406-27438).
            let body = clause.Body |> Option.defaultValue []
            lowerSelectClauses ctx selector tail
            |> map (fun rest -> [If(lowerSelectClauseCondition ctx clause.Position selector ranges, body, (if rest.IsEmpty then None else Some rest), clause.Position)])

/// True when evaluating the expression may call a function, which can assign a variable.
let rec private mayCall expr =
    match expr with
    | CallFunc _ -> true
    | ReadArrayElem(_, indexes, _, _) | DynamicReadArrayElem(_, indexes, _, _) -> List.exists mayCall indexes
    | ReadStringChar(_, inner, _, _) | DynamicReadStringChar(_, inner, _, _) | Unary(_, inner, _, _) -> mayCall inner
    | Binary(_, left, right, _, _) -> mayCall left || mayCall right
    | Literal _ | ReadVar _ | DynamicReadVar _ | Missing _ -> false

/// The statement that works out a value and keeps it in storage of its own, and the expression that reads it there.
let private saveValue ctx pos value =
    let index = ctx.NextGeneratedId.Value
    ctx.NextGeneratedId.Value <- index + 1
    let symbol = SymbolId index
    let typ = match value with Missing _ -> HirType.Float | _ -> hirExprType value
    // The suffix keeps the name's type for backends that type by name (Turbo IR).
    let suffix =
        match typ with
        | HirType.String -> "$"
        | HirType.Int -> "%"
        | _ -> ""
    let storage =
        { Symbol = symbol; Slot = StorageSlotId index; Name = $"__sb_select_{index}{suffix}"; Type = typ
          Dimensions = None; Class = if ctx.CurrentScope = globalScope then GlobalStorage else RoutineLocalStorage ctx.CurrentScope
          Position = pos }
    ctx.GeneratedStorage.Add storage
    Assign(WriteVar(symbol, typ, pos), value, pos), ReadVar(symbol, typ, pos)

/// The selector each clause tests, and the statements that save it first. A plain variable is
/// read again by each clause, as SuperBASIC's SELect ON and Turbo read it: only clause values run
/// between two reads, and without a function call none of them can assign it. A copy would cost
/// a LOCal declaration on every call of the routine and its unwinding at RETurn.
let private captureSelector ctx pos selector ranges =
    match selector with
    | Literal _ -> [], selector
    | ReadVar _ | DynamicReadVar _ when not (List.exists mayCall ranges) -> [], selector
    | _ ->
        let save, saved = saveValue ctx pos selector
        [ save ], saved

/// READ, INPUT, GET and BGET work out the subscripts of all their variables before they read anything, so that
/// READ n,a(n) uses the old n. Subscripts that would come to something else later, or that call a function, are
/// therefore kept: the result is the statements that do so, and the variables, each as the expression that reads it.
let private saveSubscripts ctx pos (variables: HirExpr list) =
    let isParameter = isParameter ctx
    // A parameter can be another name for any variable, and so can one that is found by its name.
    let mayBeOne left right =
        match left, right with
        | ReadVar(left, _, _), ReadVar(right, _, _) -> left = right || isParameter left || isParameter right
        | ReadVar _, (ReadArrayElem _ | DynamicReadArrayElem _)
        | (ReadArrayElem _ | DynamicReadArrayElem _), ReadVar _ -> false
        | _ -> true
    let rec reads expr =
        match expr with
        | Literal _ | Missing _ | CallFunc _ -> []
        | ReadVar _ | DynamicReadVar _ -> [ expr ]
        | ReadArrayElem(_, indexes, _, _) | DynamicReadArrayElem(_, indexes, _, _) -> expr :: List.collect reads indexes
        | ReadStringChar(_, inner, _, _) | DynamicReadStringChar(_, inner, _, _) -> expr :: reads inner
        | Unary(_, inner, _, _) -> reads inner
        | Binary(_, left, right, _, _) -> reads left @ reads right
    let saves = ResizeArray()
    let save earlier expr =
        match expr with
        // A range is not a value, but its ends are.
        | Binary(HirBinaryOp.SliceRange, _, _, _, _) -> expr
        | _ when mayCall expr || reads expr |> List.exists (fun read -> earlier |> List.exists (mayBeOne read)) ->
            let statement, saved = saveValue ctx pos expr
            saves.Add statement
            saved
        | _ -> expr
    let rec keep earlier expr =
        match expr with
        | Unary(FollowedBy separator, inner, typ, itemPos) -> Unary(FollowedBy separator, keep earlier inner, typ, itemPos)
        | ReadArrayElem(symbol, indexes, typ, itemPos) -> ReadArrayElem(symbol, List.map (save earlier) indexes, typ, itemPos)
        | DynamicReadArrayElem(name, indexes, typ, itemPos) -> DynamicReadArrayElem(name, List.map (save earlier) indexes, typ, itemPos)
        | ReadStringChar(symbol, index, typ, itemPos) -> ReadStringChar(symbol, save earlier index, typ, itemPos)
        | DynamicReadStringChar(name, index, typ, itemPos) -> DynamicReadStringChar(name, save earlier index, typ, itemPos)
        | _ -> expr
    let kept, _ =
        (([], []), variables)
        ||> List.fold (fun (kept, earlier) variable ->
            let variable = keep earlier variable
            kept @ [ variable ], (match variable with Unary(FollowedBy _, inner, _, _) -> inner | _ -> variable) :: earlier)
    List.ofSeq saves, kept

/// The same for the variables of READ and INPUT.
let private saveTargetSubscripts ctx pos targets =
    let asRead target =
        match target with
        | WriteVar(symbol, typ, pos) -> ReadVar(symbol, typ, pos)
        | WriteArrayElem(symbol, indexes, typ, pos) -> ReadArrayElem(symbol, indexes, typ, pos)
        | WriteStringChar(symbol, index, typ, pos) -> ReadStringChar(symbol, index, typ, pos)
        | DynamicWriteVar(name, typ, pos) -> DynamicReadVar(name, typ, pos)
        | DynamicWriteArrayElem(name, indexes, typ, pos) -> DynamicReadArrayElem(name, indexes, typ, pos)
        | DynamicWriteStringChar(name, index, typ, pos) -> DynamicReadStringChar(name, index, typ, pos)
    let withSubscripts target kept =
        match target, kept with
        | WriteArrayElem(symbol, _, typ, pos), ReadArrayElem(_, indexes, _, _) -> WriteArrayElem(symbol, indexes, typ, pos)
        | WriteStringChar(symbol, _, typ, pos), ReadStringChar(_, index, _, _) -> WriteStringChar(symbol, index, typ, pos)
        | DynamicWriteArrayElem(name, _, typ, pos), DynamicReadArrayElem(_, indexes, _, _) -> DynamicWriteArrayElem(name, indexes, typ, pos)
        | DynamicWriteStringChar(name, _, typ, pos), DynamicReadStringChar(_, index, _, _) -> DynamicWriteStringChar(name, index, typ, pos)
        | _ -> target
    let saves, kept = saveSubscripts ctx pos (List.map asRead targets)
    saves, List.map2 withSubscripts targets kept

/// The statements of a call to a built-in procedure.
let private builtInStatements ctx kind channel args pos =
    match kind with
    | NamedBuiltIn("GET" | "BGET") ->
        // The place to start from, as in GET #7\0,x, is not a variable to read.
        let placeCount =
            match channel with
            | Some(ExplicitChannel(Unary(FollowedBy ArgumentSeparator.Backslash, _, _, _))) -> min 1 (List.length args)
            | _ -> 0
        let place, variables = List.splitAt placeCount args
        let saves, kept = variables |> List.map withoutBrackets |> saveSubscripts ctx pos
        saves @ [ BuiltInCall(kind, channel, place @ kept, pos) ]
    | _ -> [ BuiltInCall(kind, channel, args, pos) ]

let private tryParseHexInt (value: string) =
    if value.StartsWith("$") && value.Length > 1 then
        match System.UInt32.TryParse(value[1..], NumberStyles.AllowHexSpecifier, CultureInfo.InvariantCulture) with
        | true, parsed -> Some(int (int32 parsed))
        | _ -> None
    else
        None


let private unquoteString (value: string) =
    if value.Length >= 2 && value.StartsWith("\"") && value.EndsWith("\"") then
        value.Substring(1, value.Length - 2).Replace("\"\"", "\"")
    elif value.Length >= 2 && value.StartsWith("'") && value.EndsWith("'") then
        value.Substring(1, value.Length - 2).Replace("''", "'")
    else
        value

let private lowerLiteral ctx (pos: SourcePosition) (value: string) =
    match tryParseHexInt value with
    | Some n -> ok (Literal(HirConst.ConstInt n, HirType.Int, pos))
    | None ->
        match System.Int32.TryParse(value, NumberStyles.Integer, CultureInfo.InvariantCulture) with
        | true, n -> ok (Literal(HirConst.ConstInt n, HirType.Int, pos))
        | _ when (value.StartsWith("\"") && value.EndsWith("\"")) || (value.StartsWith("'") && value.EndsWith("'")) ->
            ok (Literal(HirConst.ConstString (unquoteString value), HirType.String, pos))
        | _ when not (fst (System.Double.TryParse(value, NumberStyles.Float, CultureInfo.InvariantCulture))) ->
            ok (Literal(HirConst.ConstString value, HirType.String, pos))
        | _ ->
            // The QL's float for these digits, which is not always the nearest.
            match SBRuntime.RuntimeValues.tryParseNumber value with
            | Some n -> ok (Literal(HirConst.ConstFloat n, HirType.Float, pos))
            | None -> fail ctx.CurrentScope (Some pos) $"The number {value} is out of range."

let private unsupported ctx pos construct =
    fail ctx.CurrentScope (Some pos) $"HIR lowering does not support {construct} yet."

let private tryLookupResolvedSymbol ctx expr =
    match getRecordedResolvedSymbol ctx expr with
    | Some resolved ->
        Map.tryFind resolved.Scope ctx.State.SymTab
        |> Option.bind (fun scope -> Map.tryFind resolved.Name scope.Symbols)
    | None -> None

let private isResolvedBuiltIn ctx expr =
    match tryLookupResolvedSymbol ctx expr with
    | Some(BuiltInSym _) -> true
    // Built-ins resolved from BuiltIns are not inserted into the user symbol
    // table. A declared parameter/variable still takes precedence over them.
    | None ->
        getRecordedResolvedSymbol ctx expr
        |> Option.exists (fun resolved -> BuiltIns.tryFind resolved.Name |> Option.isSome)
    | _ -> false

let private isSingleStringIndexAccess ctx expr (args: Expr list) =
    args.Length = 1
    &&
    match tryLookupResolvedSymbol ctx expr with
    | Some(VariableSym _ | ConstantSym _ | ParameterSym _) ->
        match getRecordedExprType ctx expr with
        | Result.Ok HirType.String -> true
        | _ -> false
    | _ -> false

let rec private lowerExpr ctx expr =
    match expr with
    | GroupedExpr(_, _, inner) -> lowerExpr ctx inner
    | NumberLiteral(_, pos, value) -> lowerLiteral ctx pos value
    | StringLiteral(_, pos, value) -> lowerLiteral ctx pos value
    | Identifier(_, pos, "")
    | PostfixName(_, pos, "", None) -> ok (Missing pos)
    | Identifier(_, pos, _)
    | PostfixName(_, pos, _, None)
        when (match tryLookupResolvedSymbol ctx expr with Some(ConstantSym { ValueText = Some _ }) -> true | _ -> false) ->
        match tryLookupResolvedSymbol ctx expr with
        | Some(ConstantSym { Common = { EvaluatedType = SBType.String }; ValueText = Some value }) ->
            ok (Literal(ConstString(unquoteString value), HirType.String, pos))
        | Some(ConstantSym { ValueText = Some value }) -> lowerLiteral ctx pos value
        | _ -> fail ctx.CurrentScope (Some pos) "Missing MANIFEST value."
    | Identifier(_, pos, name) ->
        match getRecordedResolvedSymbol ctx expr with
        | _ when shouldLowerDynamicStorage ctx expr name ->
            getRecordedExprType ctx expr |> map (fun hirType -> DynamicReadVar(normalizeIdentifier name, hirType, pos))
        | _ ->
            zip (getRecordedExprType ctx expr) (requireSymbolIdForExpr ctx expr name pos)
            |> bind (fun (hirType, symbolId) ->
                match getRecordedResolvedSymbol ctx expr with
                | Some resolved when isCallableBuiltIn resolved.Name && isResolvedBuiltIn ctx expr -> ok (CallFunc(symbolId, [], hirType, pos))
                | Some resolved ->
                    match Map.tryFind resolved.Scope ctx.State.SymTab with
                    | Some scope ->
                        match Map.tryFind resolved.Name scope.Symbols with
                        | Some(FunctionSym _)
                        | Some(BuiltInSym _) -> ok (CallFunc(symbolId, [], hirType, pos))
                        // A whole array (an argument such as DIMN(a)) reads as the array itself.
                        | Some(ArraySym _) -> ok (ReadVar(symbolId, HirType.Array hirType, pos))
                        | _ -> ok (ReadVar(symbolId, hirType, pos))
                    | None -> ok (ReadVar(symbolId, hirType, pos))
                | _ when normalizeIdentifier name = "DATE" ->
                    fail ctx.CurrentScope (Some pos) "DATE is about to lower as ReadVar."
                | _ -> ok (ReadVar(symbolId, hirType, pos)))
    | PostfixName(_, pos, name, None) ->
        match getRecordedResolvedSymbol ctx expr with
        | _ when shouldLowerDynamicStorage ctx expr name ->
            getRecordedExprType ctx expr |> map (fun hirType -> DynamicReadVar(normalizeIdentifier name, hirType, pos))
        | _ ->
            zip (getRecordedExprType ctx expr) (requireSymbolIdForExpr ctx expr name pos)
            |> bind (fun (hirType, symbolId) ->
                match getRecordedResolvedSymbol ctx expr with
                | Some resolved when isCallableBuiltIn resolved.Name && isResolvedBuiltIn ctx expr -> ok (CallFunc(symbolId, [], hirType, pos))
                | Some resolved ->
                    match Map.tryFind resolved.Scope ctx.State.SymTab with
                    | Some scope ->
                        match Map.tryFind resolved.Name scope.Symbols with
                        | Some(FunctionSym _)
                        | Some(BuiltInSym _) -> ok (CallFunc(symbolId, [], hirType, pos))
                        // A whole array (an argument such as DIMN(a)) reads as the array itself.
                        | Some(ArraySym _) -> ok (ReadVar(symbolId, HirType.Array hirType, pos))
                        | _ -> ok (ReadVar(symbolId, hirType, pos))
                    | None -> ok (ReadVar(symbolId, hirType, pos))
                | _ when normalizeIdentifier name = "DATE" ->
                    fail ctx.CurrentScope (Some pos) "DATE is about to lower as ReadVar."
                | _ -> ok (ReadVar(symbolId, hirType, pos)))
    | PostfixName(_, pos, name, Some args) ->
        // Only a resident function is told which separators its arguments had.
        let args =
            match tryLookupResolvedSymbol ctx expr with
            | Some(FunctionSym _) -> routineArguments args |> fitRoutineArgs ctx name pos
            | _ -> args
        match getRecordedResolvedSymbol ctx expr with
        | _ when shouldLowerDynamicStorage ctx expr name ->
            match args with
            | [ SliceRange(_, _, lhs, rhs) ] ->
                getRecordedExprType ctx expr
                |> bind (fun hirType ->
                    if hirType = HirType.String then
                        let baseExpr = DynamicReadVar(normalizeIdentifier name, hirType, pos)
                        lowerStringSliceFromBase ctx pos baseExpr lhs (if isEmptyIdentifier rhs then None else Some rhs)
                    else
                        lowerExpr ctx args.Head
                        |> map (fun loweredIndex -> DynamicReadArrayElem(normalizeIdentifier name, [ loweredIndex ], hirType, pos)))
            | [ singleArg ] ->
                zip (getRecordedExprType ctx expr) (lowerExpr ctx singleArg)
                |> map (fun (hirType, loweredIndex) ->
                    if hirType = HirType.String then
                        DynamicReadStringChar(normalizeIdentifier name, loweredIndex, hirType, pos)
                    else
                        DynamicReadArrayElem(normalizeIdentifier name, [ loweredIndex ], hirType, pos))
            | _ when endsWithSlice args ->
                // a$(i, s TO e), also written a$(i)(s TO e): a slice of one element.
                zip (getRecordedExprType ctx expr) (sliceIndexes args |> List.map (lowerExpr ctx) |> collectResults)
                |> bind (fun (hirType, loweredIndexes) ->
                    lowerElementSlice ctx pos (DynamicReadArrayElem(normalizeIdentifier name, loweredIndexes, hirType, pos)) args)
            | _ ->
                zip (getRecordedExprType ctx expr) (args |> List.map (lowerExpr ctx) |> collectResults)
                |> map (fun (hirType, loweredIndexes) -> DynamicReadArrayElem(normalizeIdentifier name, loweredIndexes, hirType, pos))
        | _ ->
            match args with
            | _ when endsWithSlice args
                     && (match tryLookupResolvedSymbol ctx expr with
                         // A formal that takes a whole string array is sliced like the array.
                         | Some(ArraySym _ | ParameterSym _) -> true
                         | _ -> false) ->
                zip (getRecordedExprType ctx expr) (zip (requireSymbolIdForExpr ctx expr name pos) (sliceIndexes args |> List.map (lowerExpr ctx) |> collectResults))
                |> bind (fun (hirType, (symbolId, loweredIndexes)) ->
                    lowerElementSlice ctx pos (ReadArrayElem(symbolId, loweredIndexes, hirType, pos)) args)
            | [ SliceRange(_, _, lhs, rhs) ] ->
                zip (getRecordedExprType ctx expr) (requireSymbolIdForExpr ctx expr name pos)
                |> bind (fun (hirType, symbolId) ->
                    match getRecordedResolvedSymbol ctx expr with
                    | Some resolved when isCallableBuiltIn resolved.Name && isResolvedBuiltIn ctx expr ->
                        args |> List.map (lowerExpr ctx) |> collectResults
                        |> map (fun loweredArgs -> CallFunc(symbolId, loweredArgs |> List.map ValueArg, hirType, pos))
                    | Some resolved ->
                        match Map.tryFind resolved.Scope ctx.State.SymTab with
                        | Some scope ->
                            match Map.tryFind resolved.Name scope.Symbols with
                            | Some(VariableSym _)
                            | Some(ConstantSym _)
                            | Some(ParameterSym _) when hirType = HirType.String ->
                                let baseExpr = ReadVar(symbolId, hirType, pos)
                                lowerStringSliceFromBase ctx pos baseExpr lhs (if isEmptyIdentifier rhs then None else Some rhs)
                            | Some(ArraySym _) ->
                                lowerExpr ctx args.Head
                                |> map (fun loweredIndex -> ReadArrayElem(symbolId, [ loweredIndex ], hirType, pos))
                            | Some(FunctionSym _)
                            | Some(BuiltInSym _) ->
                                args |> List.map (lowerExpr ctx) |> collectResults
                                |> map (fun loweredArgs -> CallFunc(symbolId, loweredArgs |> List.map ValueArg, hirType, pos))
                            | _ ->
                                lowerExpr ctx args.Head
                                |> map (fun loweredIndex -> ReadArrayElem(symbolId, [ loweredIndex ], hirType, pos))
                        | None ->
                            lowerExpr ctx args.Head
                            |> map (fun loweredIndex -> ReadArrayElem(symbolId, [ loweredIndex ], hirType, pos))
                    | _ ->
                        lowerExpr ctx args.Head
                        |> map (fun loweredIndex -> ReadArrayElem(symbolId, [ loweredIndex ], hirType, pos)))
            | _ ->
                // User functions accept writable arguments just like procedures.
                // Built-ins and array subscripts still consume values.
                let lowerArgument =
                    match tryLookupResolvedSymbol ctx expr with
                    | Some(FunctionSym _) -> lowerFunctionCallArg ctx
                    | _ -> fun arg -> lowerExpr ctx arg |> map ValueArg
                zip (getRecordedExprType ctx expr) (zip (requireSymbolIdForExpr ctx expr name pos) (args |> List.map lowerArgument |> collectResults))
                |> map (fun (hirType, (symbolId, loweredArgs)) ->
                    match getRecordedResolvedSymbol ctx expr with
                    | Some resolved when isCallableBuiltIn resolved.Name && isResolvedBuiltIn ctx expr -> CallFunc(symbolId, loweredArgs, hirType, pos)
                    | Some resolved ->
                        match Map.tryFind resolved.Scope ctx.State.SymTab with
                        | Some scope ->
                            match Map.tryFind resolved.Name scope.Symbols with
                            | Some(ArraySym _) ->
                                let loweredIndexes =
                                    loweredArgs
                                    |> List.choose (function | ValueArg arg -> Some arg | RefArg _ -> None)
                                ReadArrayElem(symbolId, loweredIndexes, hirType, pos)
                            | Some(VariableSym _)
                            | Some(ConstantSym _)
                            | Some(ParameterSym _) when isSingleStringIndexAccess ctx expr args ->
                                let loweredIndex =
                                    loweredArgs
                                    |> List.choose (function | ValueArg arg -> Some arg | RefArg _ -> None)
                                    |> List.head
                                ReadStringChar(symbolId, loweredIndex, hirType, pos)
                            | Some(FunctionSym _)
                            | Some(BuiltInSym _) -> CallFunc(symbolId, loweredArgs, hirType, pos)
                            | _ ->
                                let loweredIndexes =
                                    loweredArgs
                                    |> List.choose (function | ValueArg arg -> Some arg | RefArg _ -> None)
                                ReadArrayElem(symbolId, loweredIndexes, hirType, pos)
                        | None ->
                            let loweredIndexes =
                                loweredArgs
                                |> List.choose (function | ValueArg arg -> Some arg | RefArg _ -> None)
                            ReadArrayElem(symbolId, loweredIndexes, hirType, pos)
                    | _ ->
                        let loweredIndexes =
                            loweredArgs
                            |> List.choose (function | ValueArg arg -> Some arg | RefArg _ -> None)
                        ReadArrayElem(symbolId, loweredIndexes, hirType, pos))
    | SliceRange(_, pos, lhs, rhs) ->
        zip (getRecordedExprType ctx expr) (zip (lowerExpr ctx lhs) (lowerExpr ctx rhs))
        |> map (fun (hirType, (left, right)) -> Binary(HirBinaryOp.SliceRange, left, right, hirType, pos))
    | BinaryExpr(_, pos, op, text, index) when op = literalSliceOperator ->
        lowerExpr ctx text
        |> bind (fun baseExpr ->
            match index with
            | SliceRange(_, _, startExpr, endExpr) ->
                lowerStringSliceFromBase ctx pos baseExpr startExpr (if isEmptyIdentifier endExpr then None else Some endExpr)
            | position -> lowerStringSliceFromBase ctx pos baseExpr position (Some position))
    | BinaryExpr(_, pos, op, lhs, rhs) ->
        zip (getRecordedExprType ctx expr) (zip (lowerExpr ctx lhs) (lowerExpr ctx rhs))
        |> map (fun (hirType, (left, right)) -> Binary(lowerBinaryOp op, left, right, hirType, pos))
    | UnaryExpr(_, pos, op, inner) ->
        zip (getRecordedExprType ctx expr) (lowerExpr ctx inner)
        |> map (fun (hirType, lowered) -> Unary(lowerUnaryOp op, lowered, hirType, pos))

/// The slice of an array element whose subscripts end in a TO range (see endsWithSlice).
and private lowerElementSlice ctx pos baseExpr (args: Expr list) =
    match List.last args with
    | SliceRange(_, _, startExpr, endExpr) ->
        lowerStringSliceFromBase ctx pos baseExpr startExpr (if isEmptyIdentifier endExpr then None else Some endExpr)
    | _ -> unsupported ctx pos "an array slice without a TO range"

and private lowerStringSliceFromBase ctx pos baseExpr startExpr endExprOpt =
    // A slice without a start, a$( TO 3), starts at the first character.
    (if isEmptyIdentifier startExpr then ok (Literal(ConstInt 1, HirType.Int, pos)) else lowerExpr ctx startExpr)
    |> bind (fun loweredStart ->
        let one = Literal(ConstInt 1, HirType.Int, pos)
        match endExprOpt with
        | Some endExpr ->
            lowerExpr ctx endExpr
            |> bind (fun loweredEnd ->
                let count =
                    Binary(
                        HirBinaryOp.Add,
                        Binary(HirBinaryOp.Subtract, loweredEnd, loweredStart, HirType.Int, pos),
                        one,
                        HirType.Int,
                        pos)
                makeBuiltInFunctionCall ctx pos "MID$" HirType.String [ baseExpr; loweredStart; count ])
        | None ->
            makeBuiltInFunctionCall ctx pos "LEN" HirType.Int [ baseExpr ]
            |> bind (fun lenExpr ->
                let count =
                    Binary(
                        HirBinaryOp.Add,
                        Binary(HirBinaryOp.Subtract, lenExpr, loweredStart, HirType.Int, pos),
                        one,
                        HirType.Int,
                        pos)
                makeBuiltInFunctionCall ctx pos "RIGHT$" HirType.String [ baseExpr; count ]))

and private lowerTarget ctx expr =
    match expr with
    | Identifier(_, pos, name)
    | PostfixName(_, pos, name, None) ->
        match getRecordedResolvedSymbol ctx expr with
        | _ when shouldLowerDynamicStorage ctx expr name ->
            getRecordedTargetType ctx expr |> map (fun hirType -> DynamicWriteVar(normalizeIdentifier name, hirType, pos))
        | _ ->
            zip (getRecordedTargetType ctx expr) (requireSymbolIdForExpr ctx expr name pos)
            |> map (fun (hirType, symbolId) -> WriteVar(symbolId, hirType, pos))
    | PostfixName(_, pos, name, Some args) ->
        match getRecordedResolvedSymbol ctx expr with
        | _ when shouldLowerDynamicStorage ctx expr name ->
            if args.Length = 1 then
                zip (getRecordedTargetType ctx expr) (lowerExpr ctx args.Head)
                |> map (fun (hirType, loweredIndex) ->
                    if hirType = HirType.String then
                        DynamicWriteStringChar(normalizeIdentifier name, loweredIndex, hirType, pos)
                    else
                        DynamicWriteArrayElem(normalizeIdentifier name, [ loweredIndex ], hirType, pos))
            else
                zip (getRecordedTargetType ctx expr) (args |> List.map (lowerExpr ctx) |> collectResults)
                |> map (fun (hirType, loweredArgs) -> DynamicWriteArrayElem(normalizeIdentifier name, loweredArgs, hirType, pos))
        | _ ->
            if isSingleStringIndexAccess ctx expr args then
                zip (getRecordedTargetType ctx expr) (zip (requireSymbolIdForExpr ctx expr name pos) (lowerExpr ctx args.Head))
                |> map (fun (hirType, (symbolId, loweredIndex)) -> WriteStringChar(symbolId, loweredIndex, hirType, pos))
            else
                zip (getRecordedTargetType ctx expr) (zip (requireSymbolIdForExpr ctx expr name pos) (args |> List.map (lowerExpr ctx) |> collectResults))
                |> map (fun (hirType, (symbolId, loweredArgs)) -> WriteArrayElem(symbolId, loweredArgs, hirType, pos))
    | _ ->
        fail ctx.CurrentScope (Some(exprPosition expr)) "Expression is not a writable target."

and private lowerExprList ctx exprs =
    exprs |> List.map (lowerExpr ctx) |> collectResults

/// The arguments of a built-in statement. The brackets of (n) are kept, as they make a value of a name.
and private lowerArguments ctx exprs =
    let rec markBrackets expr lowered =
        match expr, lowered with
        | GroupedExpr _, (ReadVar _ | ReadArrayElem _ | ReadStringChar _ | DynamicReadVar _ | DynamicReadArrayElem _ | DynamicReadStringChar _)
        | GroupedExpr _, CallFunc(_, _, HirType.String, _) -> Unary(Brackets, lowered, hirExprType lowered, hirExprPosition lowered)
        | FollowedBySeparator(inner, _), Unary(FollowedBy separator, lowered, hirType, pos) ->
            Unary(FollowedBy separator, markBrackets inner lowered, hirType, pos)
        | SliceRange(_, _, start, finish), Binary(HirBinaryOp.SliceRange, loweredStart, loweredFinish, hirType, pos) ->
            Binary(HirBinaryOp.SliceRange, markBrackets start loweredStart, markBrackets finish loweredFinish, hirType, pos)
        | _ -> lowered
    lowerExprList ctx exprs |> map (List.map2 markBrackets exprs)

and private lowerTargetList ctx exprs =
    exprs |> List.map (lowerTarget ctx) |> collectResults

and private canLowerAsTarget ctx expr =
    Map.containsKey (nodeIdOfExpr expr) ctx.State.TargetTypes

and private lowerCallArg ctx expr =
    match expr, tryLookupResolvedSymbol ctx expr with
    // A slice, such as dt$(1 TO 4) or a$(2, 3 TO), is a value: it has no storage of its own to
    // pass by reference, and SuperBASIC passes it as an expression.
    | PostfixName(_, _, _, Some args), _ when args |> List.exists (function SliceRange _ -> true | _ -> false) ->
        lowerExpr ctx expr |> map ValueArg
    // A variable of the caller's, or one that a caller's may hide, is found by name, as it is when
    // it is read or assigned.
    | (Identifier(_, pos, name) | PostfixName(_, pos, name, None)), symbol when mayBeCallersVariable ctx expr name ->
        getRecordedExprType ctx expr
        |> map (fun hirType ->
            let argType = if namesArray ctx name symbol then HirType.Array hirType else hirType
            RefArg(DynamicWriteVar(normalizeIdentifier name, argType, pos)))
    // A number with a subscript is always an element; a string's may be one of its characters.
    | PostfixName(_, pos, name, Some args), symbol
        when mayBeCallersVariable ctx expr name
             && (namesArray ctx name symbol || getRecordedExprType ctx expr <> ok HirType.String) ->
        zip (getRecordedExprType ctx expr) (args |> List.map (lowerExpr ctx) |> collectResults)
        |> map (fun (hirType, loweredArgs) -> RefArg(DynamicWriteArrayElem(normalizeIdentifier name, loweredArgs, hirType, pos)))
    | (Identifier(_, pos, name) | PostfixName(_, pos, name, None)), Some(VariableSym _ | ParameterSym _) ->
        zip (getRecordedExprType ctx expr) (requireSymbolIdForExpr ctx expr name pos)
        |> map (fun (hirType, symbolId) -> RefArg(WriteVar(symbolId, hirType, pos)))
    | PostfixName(_, pos, name, Some args), Some(VariableSym _ | ParameterSym _) when isSingleStringIndexAccess ctx expr args ->
        zip (getRecordedExprType ctx expr) (zip (requireSymbolIdForExpr ctx expr name pos) (lowerExpr ctx args.Head))
        |> map (fun (hirType, (symbolId, loweredIndex)) -> RefArg(WriteStringChar(symbolId, loweredIndex, hirType, pos)))
    | PostfixName(_, pos, name, Some args), Some(ArraySym _) ->
        zip (getRecordedExprType ctx expr) (zip (requireSymbolIdForExpr ctx expr name pos) (args |> List.map (lowerExpr ctx) |> collectResults))
        |> map (fun (hirType, (symbolId, loweredArgs)) -> RefArg(WriteArrayElem(symbolId, loweredArgs, hirType, pos)))
    // A whole array goes by reference, as SuperBASIC passes it.
    | (Identifier(_, pos, name) | PostfixName(_, pos, name, None)), Some(ArraySym _) ->
        zip (getRecordedExprType ctx expr) (requireSymbolIdForExpr ctx expr name pos)
        |> map (fun (elementType, symbolId) -> RefArg(WriteVar(symbolId, HirType.Array elementType, pos)))
    | _ ->
        lowerExpr ctx expr |> map ValueArg

and private lowerFunctionCallArg ctx expr =
    match expr with
    | PostfixName(_, _, _, Some args) when isSingleStringIndexAccess ctx expr args ->
        // Function expressions historically consume a string character's value.
        // It has no reference cell; keep procedure reference semantics intact.
        lowerExpr ctx expr |> map ValueArg
    | _ -> lowerCallArg ctx expr

let private lowerCallArgList ctx exprs =
    exprs |> List.map (lowerCallArg ctx) |> collectResults

/// INPUT lays out its prompts as PRINT does (Decode_Print_Input, P 21746-21874): after a prompt,
/// ',' moves to the next zone, '!' gives a space, '\' a new line and ';' nothing. A prompt may also
/// follow a variable, as in INPUT "Name";n$,"Age";a. Each run of prompts and the variables after
/// them is one Input statement, with the PRINT markers among its prompts; a run that is not the
/// last, or that ends with a separator, ends with PRINT_CONTINUE, which keeps the cursor on the
/// line. Variables separated by ',' or ';' stay in one run, as before. Prompts after the last
/// variable are printed. The result is each run's prompts and variables, and whether it only prints.
let private lowerInputArgs ctx pos (args: Expr list) =
    let marker text = Literal(ConstString $"\uE000{text}\uE000", HirType.String, pos)
    let layout separator =
        match separator with
        | Some "," -> [ marker "PRINT_COMMA" ]
        | Some "!" -> [ marker "PRINT_PLING" ]
        | Some "\\" -> [ marker "PRINT_NEWLINE" ]
        | _ -> []
    // Each argument with the separator after it. A comma between two arguments has no mark.
    let items =
        args
        |> List.mapi (fun index arg ->
            match arg with
            | FollowedBySeparator(inner, separator) -> inner, Some separator
            | other -> other, (if index < args.Length - 1 then Some "," else None))
    let finishRun (prompts, targets) = List.rev prompts, List.rev targets
    // afterTarget is the separator after the run's last variable, which lays out a prompt after it.
    let rec loop runs prompts targets afterTarget remaining =
        match remaining with
        | [] -> ok (List.rev ((prompts, targets) :: runs) |> List.map finishRun)
        | (expr, separator) :: tail when isOmittedArgument expr ->
            loop runs (List.rev (layout separator) @ prompts) targets afterTarget tail
        | (expr, separator) :: tail when canLowerAsTarget ctx expr ->
            lowerTarget ctx expr
            |> bind (fun loweredTarget ->
                match separator with
                // '\' or '!' after a variable lays out what follows it, so a new run starts.
                | Some("\\" | "!") ->
                    loop ((prompts, loweredTarget :: targets) :: runs) (List.rev (layout separator)) [] None tail
                | _ -> loop runs prompts (loweredTarget :: targets) separator tail)
        | (expr, separator) :: tail ->
            // A prompt, or TO n, which moves to column n as in PRINT: INPUT #5,TO 8;"Name";n$.
            let promptItems =
                match expr with
                | SliceRange(_, _, start, column) ->
                    lowerExpr ctx column
                    |> bind (fun loweredColumn ->
                        let toColumn = [ marker "PRINT_TO"; loweredColumn ]
                        if isOmittedArgument start then ok toColumn
                        else lowerExpr ctx start |> map (fun loweredStart -> loweredStart :: toColumn))
                | _ -> lowerExpr ctx expr |> map List.singleton
            promptItems
            |> bind (fun loweredPrompt ->
                let promptAndLayout = List.rev (loweredPrompt @ layout separator)
                if targets.IsEmpty then loop runs (promptAndLayout @ prompts) targets None tail
                else loop ((prompts, targets) :: runs) (promptAndLayout @ List.rev (layout afterTarget)) [] None tail)
    let endsWithSeparator =
        match List.tryLast items with
        | Some(_, Some _) -> true
        | _ -> false
    loop [] [] [] None items
    |> map (fun runs ->
        let runs = runs |> List.filter (fun (prompts, targets) -> not (prompts.IsEmpty && targets.IsEmpty))
        let runs = if runs.IsEmpty then [ [], [] ] else runs
        runs
        |> List.mapi (fun index (prompts, targets) ->
            let isLast = index = runs.Length - 1
            let prompts = if not isLast || endsWithSeparator then prompts @ [ marker "PRINT_CONTINUE" ] else prompts
            prompts, targets, (targets.IsEmpty && runs.Length > 1)))

/// The statements of an INPUT (see lowerInputArgs).
let private inputStatements ctx channel pos runs =
    let saves, kept = runs |> List.collect (fun (_, targets, _) -> targets) |> saveTargetSubscripts ctx pos
    let inputs, _ =
        (kept, runs)
        ||> List.mapFold (fun left (prompts, targets, printOnly) ->
            let own, others = List.splitAt (List.length targets) left
            // The prompts behind the last variable: INPUT a;"x".
            (if printOnly then BuiltInCall(NamedBuiltIn "INPUT", channel, prompts, pos) else Input(channel, prompts, own, pos)), others)
    saves @ inputs

let rec private lowerStmt ctx stmt =
    // DIM and LOCal bounds become Dim statements where they stand (see HIR.Dim). A name with no
    // symbol, or a bound that does not lower, leaves its Dim out, as HIR did before it kept DIMs.
    let lowerDimItems pos (items: (string * Expr list) list) =
        items
        |> List.choose (fun (name, dims) ->
            match requireSymbolIdForName ctx ctx.CurrentScope name pos, lowerExprList ctx dims with
            | Result.Ok symbolId, Result.Ok bounds when not bounds.IsEmpty -> Some(Dim(symbolId, bounds, pos))
            | _ -> None)
    match stmt with
    | DimStmt(pos, items) -> ok (lowerDimItems pos items)
    | LocalStmt(pos, items) ->
        ok (lowerDimItems pos (items |> List.choose (fun (name, dims) -> dims |> Option.map (fun bounds -> name, bounds))))
    | ProcedureDef _
    | FunctionDef _
    | ImplicitStmt _
    | ManifestStmt _ -> ok []
    | ReferenceStmt(pos, exprs) ->
        lowerExprList ctx exprs
        |> map (fun lowered -> [ BuiltInCall(BuiltInKind.Reference, None, lowered, pos) ])
    | Assignment(pos, lhs, rhs) ->
        zip (lowerTarget ctx lhs) (lowerExpr ctx rhs)
        |> map (fun (target, value) -> [ Assign(target, value, pos) ])
    | GotoStmt(pos, target) ->
        lowerExpr ctx target
        |> map (fun lowered -> [ Goto(lowered, pos) ])
    | GosubStmt(pos, target) ->
        lowerExpr ctx target
        |> map (fun lowered -> [ Gosub(lowered, pos) ])
    | OnGotoStmt(pos, selector, targets) ->
        zip (lowerExpr ctx selector) (lowerExprList ctx targets)
        |> map (fun (loweredSelector, loweredTargets) -> [ OnGoto(loweredSelector, loweredTargets, pos) ])
    | OnGosubStmt(pos, selector, targets) ->
        zip (lowerExpr ctx selector) (lowerExprList ctx targets)
        |> map (fun (loweredSelector, loweredTargets) -> [ OnGosub(loweredSelector, loweredTargets, pos) ])
    | ProcedureCall(pos, name, args) ->
        if normalizeIdentifier name = "INPUT" then
            lowerInputArgs ctx pos args |> map (inputStatements ctx None pos)
        else
            if lowersToBuiltInCall ctx name then
                lowerArguments ctx args
                |> map (fun loweredArgs -> builtInStatements ctx (lowerBuiltInKind name) None loweredArgs pos)
            else
                lowerCallArgList ctx (fitRoutineArgs ctx name pos args)
                |> bind (fun loweredArgs ->
                    requireSymbolIdForName ctx ctx.CurrentScope name pos
                    |> map (fun symbolId -> [ ProcCall(symbolId, None, loweredArgs, pos) ]))
    | ChannelProcedureCall(pos, name, channel, args) ->
        lowerExpr ctx channel
        |> bind (fun loweredChannel ->
            if normalizeIdentifier name = "INPUT" then
                lowerInputArgs ctx pos args |> map (inputStatements ctx (Some(ExplicitChannel loweredChannel)) pos)
            elif lowersToBuiltInCall ctx name then
                lowerArguments ctx args
                |> map (fun loweredArgs -> builtInStatements ctx (lowerBuiltInKind name) (Some(ExplicitChannel loweredChannel)) loweredArgs pos)
            else
                lowerCallArgList ctx args
                |> bind (fun loweredArgs ->
                    requireSymbolIdForName ctx ctx.CurrentScope name pos
                    |> map (fun symbolId -> [ ProcCall(symbolId, Some(ExplicitChannel loweredChannel), loweredArgs, pos) ])))
    | ImplicitChannelProcedureCall(pos, name, channel, args) ->
        lowerExpr ctx channel
        |> bind (fun loweredChannel ->
            if normalizeIdentifier name = "INPUT" then
                lowerInputArgs ctx pos args |> map (inputStatements ctx (Some(ImplicitChannel loweredChannel)) pos)
            elif lowersToBuiltInCall ctx name then
                lowerArguments ctx args
                |> map (fun loweredArgs -> builtInStatements ctx (lowerBuiltInKind name) (Some(ImplicitChannel loweredChannel)) loweredArgs pos)
            else
                lowerCallArgList ctx args
                |> bind (fun loweredArgs ->
                    requireSymbolIdForName ctx ctx.CurrentScope name pos
                    |> map (fun symbolId -> [ ProcCall(symbolId, Some(ImplicitChannel loweredChannel), loweredArgs, pos) ])))
    | ForStmt(pos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, body, _) ->
        let loopId = nextLoopId ctx
        let loopCtx = withLoop ctx (NamedLoop name) loopId
        let lowerItem item =
            match item with
            | ForListValue value -> lowerExpr ctx value |> map ForValue
            | ForListRange(start, finish, step) ->
                let loweredStep =
                    match step with
                    | Some expr -> lowerExpr ctx expr
                    | None -> ok (Literal(HirConst.ConstInt 1, HirType.Int, pos))
                zip (zip (lowerExpr ctx start) (lowerExpr ctx finish)) loweredStep |> map (fun ((a, b), c) -> ForRange(a, b, c))

        forListItems prefixExprs startExpr endExpr suffixExprs stepExpr
        |> List.map lowerItem
        |> collectResults
        |> bind (fun loweredItems ->
            lowerBlock loopCtx body
            |> bind (fun loweredBody ->
                requireSymbolIdForName ctx ctx.CurrentScope name pos
                |> map (fun symbolId ->
                    let boundItems = loweredItems |> List.map (mapForItem (bindLoopCounterExpr name symbolId))
                    let boundBody = bindLoopCounterBlock name symbolId loweredBody
                    match boundItems with
                    | [ ForRange(start, finish, step) ] -> [ For(loopId, symbolId, start, finish, step, boundBody, pos) ]
                    | _ -> [ ForSequence(loopId, symbolId, boundItems, boundBody, pos) ])))
    | RepeatStmt(pos, label, body, _) ->
        let loopName = lowerLoopName label
        let loopId = nextLoopId ctx
        let loopCtx = withLoop ctx loopName loopId
        lowerBlock loopCtx body
        |> map (fun loweredBody -> [ Repeat(loopId, loopName, loweredBody, pos) ])
    | IfStmt(pos, cond, thenBody, elseBody) ->
        let loweredElse =
            match elseBody with
            | Some block -> lowerBlock ctx block |> map Some
            | None -> ok None

        zip (lowerExpr ctx cond) loweredElse
        |> bind (fun (loweredCond, loweredElseBlock) ->
            lowerBlock ctx thenBody
            |> map (fun loweredThen -> [ If(loweredCond, loweredThen, loweredElseBlock, pos) ]))
    | SelectStmt(pos, selector, clauses) ->
        // A comma list (ON x = 1, 3 TO 5) arrives as one clause per range sharing one body.
        // Lower that body once and test its ranges together, so its lines are not duplicated.
        // A clause the visitor could not read is a placeholder with no range and no body.
        let clauses = clauses |> List.filter (function SelectClause(_, _, Identifier(_, _, ""), None) -> false | _ -> true)
        let groups =
            (([]: (SourcePosition * Expr list * Block option) list), clauses)
            ||> List.fold (fun acc (SelectClause(clausePos, _, rangeExpr, body)) ->
                match acc with
                | (groupPos, ranges, groupBody) :: rest when groupPos = clausePos && groupBody = body ->
                    (groupPos, ranges @ [ rangeExpr ], groupBody) :: rest
                | _ -> (clausePos, [ rangeExpr ], body) :: acc)
            |> List.rev
        let lowerRange clausePos rangeExpr =
            match rangeExpr with
            | Identifier(_, _, name) when normalizeIdentifier name = "REMAINDER" -> ok (Missing clausePos)
            | _ -> lowerExpr ctx rangeExpr
        let lowerClause (clausePos, ranges, body) =
            let body =
                match body with
                | Some(StatementBlock stmts) when clausePos.BasicLineNo <> pos.BasicLineNo -> Some(LineBlock [ Line(clausePos, None, stmts) ])
                | _ -> body
            zip (ranges |> List.map (lowerRange clausePos) |> collectResults) (lowerOptionalBlock ctx body)
            |> map (fun (loweredRanges, loweredBody) -> { Ranges = loweredRanges; Body = loweredBody; Position = clausePos })
        zip (lowerExpr ctx selector) (groups |> List.map lowerClause |> collectResults)
        |> bind (fun (loweredSelector, loweredClauses) ->
            let ranges = loweredClauses |> List.collect (fun clause -> clause.Ranges)
            let prefix, saved = captureSelector ctx pos loweredSelector ranges
            lowerSelectClauses ctx saved loweredClauses |> map (fun body -> prefix @ body))
    | WhenStmt(pos, condition, body, trapLevel) ->
        let loweredCondition =
            match condition with
            | Some expr -> lowerExpr ctx expr |> map Some
            | None -> ok None

        zip loweredCondition (lowerLineList { ctx with InClause = condition.IsNone } body)
        |> map (fun (loweredConditionExpr, loweredBody) ->
            match loweredConditionExpr with
            | Some cond -> [ If(cond, loweredBody, None, pos) ]
            | None -> [ WhenError(trapLevel, loweredBody, pos) ])
    | ReturnStmt(pos, value) ->
        match value with
        | Some expr -> lowerExpr ctx expr |> map (fun lowered -> [ Return(Some lowered, pos) ])
        | None -> ok [ Return(None, pos) ]
    | DataStmt(pos, exprs) ->
        ok []
    | ReadStmt(pos, exprs) ->
        lowerTargetList ctx exprs
        |> map (fun lowered ->
            let saves, kept = saveTargetSubscripts ctx pos lowered
            saves @ [ Read(kept, pos) ])
    | RestoreStmt(pos, value) ->
        match value with
        | Some expr -> lowerExpr ctx expr |> map (fun lowered -> [ Restore(Some lowered, pos) ])
        | None -> ok [ Restore(None, pos) ]
    | ExitStmt(pos, label) -> resolveLoopTarget ctx label pos |> map (fun loopId -> [ Exit(loopId, pos) ])
    | NextStmt(pos, label) ->
        match resolveLoopTarget ctx label pos with
        | Result.Error _ when (tryFindOneLineLoop ctx.CurrentScope label ctx.State.Ast).IsSome -> ok []
        | target -> target |> map (fun loopId -> [ Next(loopId, pos) ])
    | SyntaxAst.Remark(pos, text) -> ok [ HIR.Remark(text, pos) ]

and private lowerStmtList ctx stmts =
    // SSB guard comments annotate only the generated STOP. Ordinary STOP keeps
    // its original diagnostic and never borrows unrelated console output.
    let rec lower remaining =
        match remaining with
        | ProcedureCall(pos, name, []) :: Remark(_, comment) :: tail
            when normalizeIdentifier name = "STOP" && comment.Contains("rec_guard_error ") ->
            let marker = comment.IndexOf("rec_guard_error ", System.StringComparison.Ordinal)
            let message = comment.Substring(marker + "rec_guard_error ".Length).Trim()
            lower tail |> map (fun rest -> BuiltInCall(NamedBuiltIn "STOP", None, [Literal(ConstString message, HirType.String, pos)], pos) :: rest)
        | first :: tail -> zip (lowerStmt ctx first) (lower tail) |> map (fun (head, rest) -> head @ rest)
        | [] -> ok []
    lower stmts

/// A line without a number of its own still says which line its statements are on, if the last one did not.
and private lowerLineList ctx lines =
    (None, lines)
    ||> List.mapFold (fun lastNumber (Line(pos, lineNumber, stmts)) ->
        let start =
            match lineNumber, pos.BasicLineNo with
            | Some n, _ -> [ LineNumber(n, pos) ]
            | None, Some n when not stmts.IsEmpty && lastNumber <> Some n -> [ SourceLine(n, pos) ]
            | _ -> []
        (lowerStmtList ctx stmts |> map (fun lowered -> start @ lowered)), (lineNumber |> Option.orElse pos.BasicLineNo))
    |> fst
    |> collectResults
    |> map List.concat

and private lowerBlock ctx block =
    match block with
    | StatementBlock stmts -> lowerStmtList ctx stmts
    | LineBlock lines -> lowerLineList ctx lines

and private lowerOptionalBlock ctx block =
    match block with
    | Some body -> lowerBlock ctx body |> map Some
    | None -> ok None

let private lowerRoutine symbolIds nextLoopId nextGeneratedId state routine =
    let slotMap = lowerStorageSlotMap state.SymTab symbolIds
    let buildRoutine pos name parameters body returnType endLineNumber =
        let ctx =
            { State = state
              SymbolIds = symbolIds
              CurrentScope = name
              InClause = false
              LoopStack = []
              NextLoopId = nextLoopId
              NextGeneratedId = nextGeneratedId
              GeneratedStorage = ResizeArray() }

        let lowerParameter parameter =
            match Map.tryFind (normalizeIdentifier name, normalizeIdentifier parameter) state.ParameterSymbols with
            | Some resolved ->
                match Map.tryFind (normalizeKey resolved.Scope resolved.Name) symbolIds with
                | Some symbolId ->
                    match Map.tryFind symbolId slotMap with
                    | Some storage ->
                        match Map.tryFind resolved.Scope state.SymTab with
                        | Some scope ->
                            match Map.tryFind resolved.Name scope.Symbols with
                            | Some(ParameterSym symbol) ->
                                Result.Ok { Storage = storage; Binding = lowerParameterBinding symbol.Passing }
                            | Some _ -> fail name (Some pos) $"Resolved parameter '{parameter}' was not a parameter symbol in routine '{name}'."
                            | None -> fail name (Some pos) $"Missing parameter symbol '{parameter}' in routine '{name}'."
                        | None -> fail name (Some pos) $"Missing parameter scope '{resolved.Scope}' while lowering routine '{name}'."
                    | None -> fail name (Some pos) $"Missing storage slot for parameter '{parameter}' in routine '{name}'."
                | None -> fail name (Some pos) $"Unable to resolve parameter '{parameter}' in routine '{name}'."
            | None -> fail name (Some pos) $"Unable to resolve parameter '{parameter}' in routine '{name}'."

        match Map.tryFind (normalizeIdentifier name) state.RoutineSymbols with
        | Some resolved ->
            match Map.tryFind (normalizeKey resolved.Scope resolved.Name) symbolIds with
            | Some routineId ->
                zip (ok routineId) (parameters |> List.map lowerParameter |> collectResults)
                |> bind (fun (symbolId, parameterIds) ->
                    lowerLineList ctx body
                    |> map (fun loweredBody ->
                        let locals =
                            match Map.tryFind name state.SymTab with
                            | Some scope ->
                                scope.Symbols
                                |> Map.toList
                                |> List.choose (fun (_, symbol) ->
                                    match symbol with
                                    | VariableSym _
                                    | ArraySym _ ->
                                        Map.tryFind (normalizeKey name (Symbol.normalizedName symbol)) symbolIds
                                        |> Option.bind (fun symbolId -> Map.tryFind symbolId slotMap)
                                    | _ -> None)
                            | None -> []
                        { Name = name
                          Symbol = symbolId
                          Parameters = parameterIds
                          Locals = locals @ List.ofSeq ctx.GeneratedStorage
                          Body = loweredBody
                          ReturnType = returnType
                          // Statements before the END DEFine on its line have the number.
                          EndLineNumber = endLineNumber |> Option.filter (fun line -> not (List.contains line (lineNumbersIn loweredBody)))
                          Position = pos }))
            | None -> fail name (Some pos) $"Unable to resolve routine symbol id for '{name}'."
        | None -> fail name (Some pos) $"Unable to resolve routine '{name}'."

    match routine with
    | ProcedureDef(pos, name, parameters, body, _, endLineNumber) ->
        buildRoutine pos name parameters body None endLineNumber
    | FunctionDef(pos, name, parameters, body, _, endLineNumber) ->
        let returnType =
            match tryResolveSymbol globalScope name state.SymTab with
            | Some(_, FunctionSym symbol) -> Some(lowerSBType symbol.ReturnType)
            | _ -> Some HirType.Void

        buildRoutine pos name parameters body returnType endLineNumber
    | _ ->
        fail globalScope None "Expected a routine definition."

let private lowerMainLines ctx lines =
    let stripRoutineDecls (Line(pos, lineNumber, stmts)) =
        let filtered =
            stmts
            |> List.filter (function
                | ProcedureDef _
                | FunctionDef _ -> false
                | _ -> true)

        Line(pos, lineNumber, filtered)

    lines
    |> List.map stripRoutineDecls
    |> List.filter (fun (Line(_, lineNumber, stmts)) -> lineNumber.IsSome || not stmts.IsEmpty)
    |> lowerLineList ctx

let private collectDataItems ctx lines =
    let rec collectLines ((slotIndex, entries, restorePoints): int * HirDataEntry list * HirRestorePoint list) currentLines =
        currentLines
        |> List.fold (fun acc line ->
            acc |> bind (fun state -> collectLine state line))
            (ok (slotIndex, entries, restorePoints))

    and collectBlock (state: int * HirDataEntry list * HirRestorePoint list) block =
        match block with
        | StatementBlock stmts -> collectStmts state (None: int option) stmts
        | LineBlock blockLines -> collectLines state blockLines

    and collectStmt ((slotIndex, entries, restorePoints): int * HirDataEntry list * HirRestorePoint list) (currentLineNumber: int option) stmt =
        match stmt with
        | DataStmt(pos, exprs) ->
            let restorePoints =
                match currentLineNumber with
                | Some n when not (restorePoints |> List.exists (fun point -> point.LineNumber = n)) ->
                    restorePoints @ [ { LineNumber = n; Slot = DataSlotId slotIndex } ]
                | _ -> restorePoints

            lowerExprList ctx exprs
            |> map (fun lowered ->
                let newEntries =
                    lowered
                    |> List.mapi (fun offset value ->
                        { Slot = DataSlotId(slotIndex + offset)
                          Value = value
                          Position = pos
                          LineNumber = currentLineNumber })

                slotIndex + lowered.Length, entries @ newEntries, restorePoints)
        | ProcedureDef(_, _, _, body, _, _)
        | FunctionDef(_, _, _, body, _, _) ->
            collectLines (slotIndex, entries, restorePoints) body
        | ForStmt(_, _, _, _, _, _, _, body, _)
        | RepeatStmt(_, _, body, _) ->
            collectBlock (slotIndex, entries, restorePoints) body
        | IfStmt(_, _, thenBlock, elseBlock) ->
            collectBlock (slotIndex, entries, restorePoints) thenBlock
            |> bind (fun nextState ->
                match elseBlock with
                | Some block -> collectBlock nextState block
                | None -> ok nextState)
        | SelectStmt(_, _, clauses) ->
            clauses
            |> List.fold (fun acc (SelectClause(_, _, _, body)) ->
                acc
                |> bind (fun nextState ->
                    match body with
                    | Some block -> collectBlock nextState block
                    | None -> ok nextState))
                (ok (slotIndex, entries, restorePoints))
        | WhenStmt(_, _, body, _) ->
            collectLines (slotIndex, entries, restorePoints) body
        | _ -> ok (slotIndex, entries, restorePoints)

    and collectStmts (state: int * HirDataEntry list * HirRestorePoint list) (currentLineNumber: int option) stmts =
        stmts
        |> List.fold (fun acc stmt ->
            acc |> bind (fun nextState -> collectStmt nextState currentLineNumber stmt))
            (ok state)

    and collectLine (state: int * HirDataEntry list * HirRestorePoint list) (Line(_, lineNumber, stmts)) =
        collectStmts state lineNumber stmts

    collectLines (0, [], []) lines
    |> map (fun (_, entries, restorePoints) -> entries, restorePoints)

let lowerToHir (state: ProcessingState) : Result<HirProgram, LoweringError list> =
    let symbolIds = buildSymbolIdMap state.SymTab
    // Every loop of the program has a number of its own: a FOR variable tells which loop has it.
    let nextLoopId = ref 0
    let nextGeneratedId = ref symbolIds.Count
    let rootCtx =
        { State = state
          SymbolIds = symbolIds
          CurrentScope = globalScope
          InClause = false
          LoopStack = []
          NextLoopId = nextLoopId
          NextGeneratedId = nextGeneratedId
          GeneratedStorage = ResizeArray() }

    let (Program(_, lines)) = state.Ast

    // A routine may be defined among a block's lines, as in REPeat ... DEFine ... END DEFine ...
    // END REPeat: SuperBASIC skips over the definition when it runs the block, so it is a
    // routine of the program like any other. Statement lowering leaves it out of the block.
    let rec routineDefinitions (stmts: Stmt list) =
        stmts
        |> List.collect (function
            | ProcedureDef _
            | FunctionDef _ as stmt -> [ stmt ]
            | ForStmt(_, _, _, _, _, _, _, body, _)
            | RepeatStmt(_, _, body, _) -> blockRoutineDefinitions body
            | IfStmt(_, _, thenBlock, elseBlock) ->
                blockRoutineDefinitions thenBlock @ (elseBlock |> Option.map blockRoutineDefinitions |> Option.defaultValue [])
            | SelectStmt(_, _, clauses) ->
                clauses |> List.collect (fun (SelectClause(_, _, _, body)) -> body |> Option.map blockRoutineDefinitions |> Option.defaultValue [])
            | WhenStmt(_, _, body, _) -> lineRoutineDefinitions body
            | _ -> [])
    and blockRoutineDefinitions block =
        match block with
        | StatementBlock stmts -> routineDefinitions stmts
        | LineBlock body -> lineRoutineDefinitions body
    and lineRoutineDefinitions body = body |> List.collect (fun (Line(_, _, stmts)) -> routineDefinitions stmts)

    let routines =
        lineRoutineDefinitions lines
        |> List.map (lowerRoutine symbolIds nextLoopId nextGeneratedId state)
        |> collectResults

    let slotMap = lowerStorageSlotMap state.SymTab symbolIds

    let globals =
        match Map.tryFind globalScope state.SymTab with
        | Some scope ->
            scope.Symbols
            |> Map.toList
            |> List.choose (fun (symbolName, symbol) ->
                match symbol with
                | VariableSym _
                | ConstantSym _
                | ArraySym _ ->
                    Map.tryFind (normalizeKey globalScope symbolName) symbolIds
                    |> Option.bind (fun symbolId -> Map.tryFind symbolId slotMap)
                | _ -> None)
        | None -> []

    zip (zip routines (collectDataItems rootCtx lines)) (lowerMainLines rootCtx lines)
    |> map (fun ((loweredRoutines, (dataEntries, restorePoints)), loweredMain) ->
        let generated = List.ofSeq rootCtx.GeneratedStorage @ (loweredRoutines |> List.collect (fun r -> r.Locals |> List.filter (fun storage -> storage.Name.StartsWith("__sb_select_"))))
        let names = generated |> List.fold (fun acc storage -> Map.add storage.Symbol storage.Name acc) (buildSymbolNameMap symbolIds)
        { SymbolNames = names
          Globals = globals @ List.ofSeq rootCtx.GeneratedStorage
          Routines = loweredRoutines
          DataEntries = dataEntries
          RestorePoints = restorePoints
          Main = loweredMain })
