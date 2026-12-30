module HirCSharpBackend

open System
open System.Globalization
open System.Text

open Types
open HIR

type private EmitterContext = {
    ClassName: string
    SymbolNames: Map<SymbolId, string>
    StorageNames: Map<SymbolId, string>
    Storages: Map<SymbolId, HirStorage>
    RoutineNames: Map<SymbolId, string>
    Routines: Map<SymbolId, HirRoutine>
    RoutineSymbols: Set<SymbolId>
    NextStatementId: int ref
    NextGosubReturnId: int ref
    NextWhenErrorId: int ref
    ProgramHasLineControlFlow: bool
    ProgramHasWhenError: bool
    /// Whether the expression is one of a SELect clause's values, whose own errors are none.
    InRange: bool
    FlatLoopIds: Set<LoopId>
    ForLoopIds: Set<LoopId>
    DispatchLineName: string
    DispatchTargetName: string
    DispatchLabelName: string
    // GOSUB return ids allocated in the current scope (a routine, the main program or a WHEN ERROR
    // handler), and the label of the switch that RETURN jumps to in order to reach them.
    GosubReturnIds: ResizeArray<int>
    GosubReturnDispatchLabel: string
    // Whether the program has a WHEN_ERROR 1 clause, which is tried first.
    ProgramHasLevelOneWhenError: bool
    // The lines of the program, and of its main program.
    Lines: int array
    MainLines: Set<int>
    // Whether a routine or a clause can go to a line of the main program: with a WHEN ERROR clause or a
    // jump. The main program then is a function that can be run from any of its lines.
    MainIsReentered: bool
    // Whether a WHEN ERROR clause can leave the scope that failed.
    ClausesReturn: bool
    // The global variables whose names routines declare too, and those of them, and of the routine's own
    // variables, that the code being emitted finds by name when it runs.
    SharedGlobals: Set<SymbolId>
    FoundByName: Set<SymbolId>
    // The scope being emitted: its lines, and for a routine that of its END DEFine and its variables.
    IsMain: bool
    ScopeLines: Set<int>
    EndLine: int option
    ReturnType: HirType option
    OwnVariables: Set<SymbolId>
    ScopeHasGosubs: bool
    // The statements that an error can happen in, where CONTINUE and RETRY after a clause left by GO TO go
    // on: each with its number, its label, and what CONTINUE does.
    FailedStatements: ResizeArray<int * string * string> option
    // The number and the lines of the WHEN ERROR clause being emitted.
    Clause: (int * Set<int>) option
}

let cSharpRuntimeFileName = "GeneratedRuntime.cs"

let private indent level = String.replicate (level * 4) " "

let private appendLine (builder: StringBuilder) level (text: string) =
    builder.Append(indent level).Append(text).AppendLine() |> ignore

let private appendLines builder level (lines: string list) =
    lines |> List.iter (appendLine builder level)

// Writes "{", the body one level deeper, then "}".
let private appendBraced builder level emitBody =
    appendLine builder level "{"
    emitBody (level + 1)
    appendLine builder level "}"

// Writes a header such as "if (...)", "try" or a method signature, then a braced body.
let private appendBlock builder level (header: string) emitBody =
    appendLine builder level header
    appendBraced builder level emitBody

// Writes a fixed C# fragment, usually a $$"""...""" string so that single braces are literal C# and
// {{...}} interpolates. The fragment's common indentation is removed, so it can sit at the F# code's
// indentation, and its own nesting is kept. Blank lines are dropped: those that the fragment opens and
// closes with, and those of parts that are left out.
let private appendTemplate builder level (template: string) =
    let lines =
        template.Replace("\r", "").Split('\n')
        |> Array.toList
        |> List.filter (String.IsNullOrWhiteSpace >> not)
    let margin =
        lines
        |> List.map (fun line -> line.Length - line.TrimStart(' ').Length)
        |> List.fold min Int32.MaxValue
    lines
    |> List.iter (fun line -> appendLine builder level (line.Substring margin))

let private sanitizeIdentifier (value: string) =
    let normalized =
        value
        |> Seq.map (fun ch -> if Char.IsLetterOrDigit ch || ch = '_' then ch else '_')
        |> Seq.toArray
        |> System.String

    if String.IsNullOrWhiteSpace normalized then
        "_"
    elif Char.IsDigit normalized[0] then
        "_" + normalized
    else
        normalized

let private symbolBaseName (symbolNames: Map<SymbolId, string>) symbolId =
    Map.tryFind symbolId symbolNames
    |> Option.defaultValue "symbol"
    |> sanitizeIdentifier
    |> fun value -> if String.IsNullOrWhiteSpace value then "symbol" else value

let private storageFieldName (symbolNames: Map<SymbolId, string>) (storage: HirStorage) =
    let (SymbolId id) = storage.Symbol
    $"v{id}_{symbolBaseName symbolNames storage.Symbol}"

let private routineMethodName (symbolNames: Map<SymbolId, string>) (routine: HirRoutine) =
    let (SymbolId id) = routine.Symbol
    let safeName =
        routine.Name
        |> sanitizeIdentifier
        |> fun value -> if String.IsNullOrWhiteSpace value then symbolBaseName symbolNames routine.Symbol else value
    $"r{id}_{safeName}"

let private hirTypeToken = function
    | HirType.Int -> "\"int\""
    | HirType.Float -> "\"float\""
    | HirType.String -> "\"string\""
    | HirType.Void -> "\"void\""
    | HirType.Array _ -> "\"array\""

let private targetType = function
    | WriteVar(_, hirType, _)
    | WriteArrayElem(_, _, hirType, _)
    | WriteStringChar(_, _, hirType, _)
    | DynamicWriteVar(_, hirType, _)
    | DynamicWriteArrayElem(_, _, hirType, _)
    | DynamicWriteStringChar(_, _, hirType, _) -> hirType

let private exprType = function
    | Literal(_, hirType, _)
    | ReadVar(_, hirType, _)
    | ReadArrayElem(_, _, hirType, _)
    | ReadStringChar(_, _, hirType, _)
    | DynamicReadVar(_, hirType, _)
    | DynamicReadArrayElem(_, _, hirType, _)
    | DynamicReadStringChar(_, _, hirType, _)
    | Unary(_, _, hirType, _)
    | Binary(_, _, _, hirType, _)
    | CallFunc(_, _, hirType, _) -> hirType
    | Missing _ -> HirType.Void

let private lineNumberOf = function
    | LineNumber(value, _) -> Some value
    | _ -> None

let private isGosubSite = function
    | Gosub _
    | OnGosub _ -> true
    | _ -> false

let private blockHasLineControlFlow block =
    statementsIn true block
    |> Seq.exists (function
        | Goto _
        | Gosub _
        | OnGoto _
        | OnGosub _ -> true
        | _ -> false)

let private blockHasWhenError block =
    statementsIn true block
    |> Seq.exists (function
        | WhenError _ -> true
        | _ -> false)

let private blockHasLevelOneWhenError block =
    statementsIn true block
    |> Seq.exists (function
        | WhenError(level, _, _) -> level <> 0
        | _ -> false)

// A jump target is a label that code outside the block jumps to: a numbered line (reached from the
// line dispatcher) or a GOSUB return point (reached from RETURN). C# cannot jump into a nested block
// or a try block, so a construct whose body holds one is emitted flat and is not wrapped in a try.
let private blockContainsJumpTargets block =
    statementsIn true block
    |> Seq.exists (fun stmt -> isGosubSite stmt || (lineNumberOf stmt).IsSome)

// Counts the GOSUBs in WHEN ERROR handlers too: a handler shares its method's GOSUB stack.
let private countGosubSitesInBlock block =
    statementsIn true block |> Seq.filter isGosubSite |> Seq.length

// The numbered lines reachable from the block's own dispatcher.
let private collectLineNumbersInBlock block =
    statementsIn false block |> Seq.choose lineNumberOf |> Seq.distinct |> List.ofSeq

// The numbered lines for a WHEN ERROR handler's dispatcher, including those of handlers nested in it.
let private collectLineNumbersInBlockIncludingHandlers block =
    statementsIn true block |> Seq.choose lineNumberOf |> Seq.distinct |> List.ofSeq

/// Whether a FOR loop's body has a NEXT of the loop. After the last pass that goes on with the statement behind it,
/// so the loop needs a label to jump to for the others.
let private hasNext loopId body =
    statementsIn true body |> Seq.exists (function Next(id, _) -> id = loopId | _ -> false)

// Whether a statement's blocks are emitted flat: as labels and gotos in the enclosing method. In a program
// that traps errors all are, because CONTINUE goes on in the block after an error in the line that starts it.
let private isEmittedFlat trapsErrors stmt =
    match stmt with
    | For(loopId, _, _, _, _, body, _)
    | ForSequence(loopId, _, _, body, _) when hasNext loopId body -> true
    | If _
    | For _
    | ForSequence _
    | Repeat _ -> trapsErrors || childBlocks stmt |> List.exists blockContainsJumpTargets
    | _ -> false

let private collectFlatLoopIds trapsErrors block =
    statementsIn true block
    |> Seq.choose (fun stmt ->
        match stmt with
        | For(loopId, _, _, _, _, _, _)
        | ForSequence(loopId, _, _, _, _)
        | Repeat(loopId, _, _, _) when isEmittedFlat trapsErrors stmt -> Some loopId
        | _ -> None)
    |> Set.ofSeq

let private isResumption = function
    | BuiltInCall(NamedBuiltIn name, _, _, _) ->
        let name = normalizeIdentifier name
        name = "CONTINUE" || name = "RETRY"
    | _ -> false

let private clausesIn block =
    statementsIn true block |> Seq.choose (function WhenError(_, body, _) -> Some body | _ -> None)

let private isReturn = function
    | Return _ -> true
    | _ -> false

/// Whether a clause of this routine has a GO SUB to another line of the routine, which has to run by itself.
let private clauseRunsRoutine lines (routine: HirRoutine) =
    let routineLines = Set.ofList (collectLineNumbersInBlock routine.Body)
    clausesIn routine.Body
    |> Seq.exists (fun clause ->
        let clauseLines = Set.ofList (collectLineNumbersInBlockIncludingHandlers clause)
        statementsIn true clause
        |> Seq.collect (function
            | Gosub(target, _) -> [ target ]
            | OnGosub(_, targets, _) -> targets
            | _ -> [])
        |> Seq.exists (fun target ->
            match tryGetLineNumber target with
            | None -> true
            | Some line ->
                match jumpTarget lines Set.empty (Set.difference routineLines clauseLines) routine.EndLineNumber line with
                | ScopeLine _
                | EndOfRoutine _ -> true
                | _ -> false))

let private buildContext className (program: HirProgram) =
    let lines = programLines program
    let mainLines = Set.ofList (collectLineNumbersInBlock program.Main)
    let programHasWhenError =
        blockHasWhenError program.Main
        || (program.Routines |> List.exists (fun routine -> blockHasWhenError routine.Body))
    let mainIsReentered = programHasWhenError || program.Routines |> List.exists (routineCanLeave lines mainLines)
    let programHasLineControlFlow =
        blockHasLineControlFlow program.Main
        || (program.Routines |> List.exists (fun routine -> blockHasLineControlFlow routine.Body))
        || programHasWhenError

    let globals =
        program.Globals
        |> List.map (fun storage -> storage.Symbol, storageFieldName program.SymbolNames storage)

    let routineStorage =
        program.Routines
        |> List.collect (fun routine ->
            ((routine.Parameters |> List.map _.Storage) @ routine.Locals)
            |> List.map (fun storage -> storage.Symbol, storageFieldName program.SymbolNames storage))

    let routines =
        program.Routines
        |> List.map (fun routine -> routine.Symbol, routineMethodName program.SymbolNames routine)

    let storages =
        (program.Globals @ (program.Routines |> List.collect (fun routine -> (routine.Parameters |> List.map _.Storage) @ routine.Locals)))
        |> List.map (fun storage -> storage.Symbol, storage)
        |> Map.ofList

    { ClassName = if String.IsNullOrWhiteSpace className then "GeneratedProgram" else sanitizeIdentifier className
      SymbolNames = program.SymbolNames
      StorageNames = Map.ofList (globals @ routineStorage)
      Storages = storages
      RoutineNames = Map.ofList routines
      Routines = program.Routines |> List.map (fun routine -> routine.Symbol, routine) |> Map.ofList
      RoutineSymbols = routines |> List.map fst |> Set.ofList
      NextStatementId = ref 0
      NextGosubReturnId = ref 0
      NextWhenErrorId = ref 0
      ProgramHasLineControlFlow = programHasLineControlFlow
      ProgramHasWhenError = programHasWhenError
      InRange = false
      FlatLoopIds = Set.empty
      ForLoopIds = Set.empty
      DispatchLineName = "__dispatchLine"
      DispatchTargetName = "__targetLine"
      DispatchLabelName = "__dispatch"
      GosubReturnIds = ResizeArray()
      GosubReturnDispatchLabel = "__gosubReturnDispatch"
      ProgramHasLevelOneWhenError =
        blockHasLevelOneWhenError program.Main
        || (program.Routines |> List.exists (fun routine -> blockHasLevelOneWhenError routine.Body))
      Lines = lines
      MainLines = mainLines
      MainIsReentered = mainIsReentered
      ClausesReturn =
        program.Main :: (program.Routines |> List.map _.Body)
        |> Seq.collect clausesIn
        |> Seq.exists (statementsIn true >> Seq.exists isReturn)
        || program.Routines |> List.exists (clauseRunsRoutine lines)
      SharedGlobals =
        program.Globals
        |> List.filter (fun storage -> Set.contains (normalizeIdentifier storage.Name) (routineVariableNames program))
        |> List.map _.Symbol
        |> Set.ofList
      FoundByName = Set.empty
      IsMain = true
      ScopeLines = Set.empty
      EndLine = None
      ReturnType = None
      OwnVariables = Set.empty
      ScopeHasGosubs = false
      FailedStatements = None
      Clause = None }

let private storageName ctx symbolId =
    Map.tryFind symbolId ctx.StorageNames
    |> Option.defaultValue (let (SymbolId id) = symbolId in $"v{id}_{symbolBaseName ctx.SymbolNames symbolId}")

let private routineName ctx symbolId =
    Map.tryFind symbolId ctx.RoutineNames
    |> Option.defaultValue (let (SymbolId id) = symbolId in $"r{id}_{symbolBaseName ctx.SymbolNames symbolId}")

let private builtInName ctx symbolId =
    Map.tryFind symbolId ctx.SymbolNames
    |> Option.defaultValue "BUILTIN"

let private storageInfo ctx symbolId =
    Map.find symbolId ctx.Storages

let private storageSourceName ctx symbolId =
    (storageInfo ctx symbolId).Name

/// A variable's cell. While a routine runs, a name means its variable everywhere, so where that can matter
/// the name finds the cell. The routine that declares it may have returned, when its WHEN ERRor clause runs.
let private storageCell ctx symbolId =
    let cell = storageName ctx symbolId
    if Set.contains symbolId ctx.FoundByName then
        let storage = storageInfo ctx symbolId
        let otherwise = if storage.Class = GlobalStorage then cell else "null"
        $"VisibleCell(\"{storage.Name}\", {otherwise})"
    else
        cell

// A float must stay a double in C#. "G17" prints whole numbers without a decimal point, and C# reads
// those as int or long literals: 1E10 would become a long, which the runtime treats as 0.
let private emitFloatLiteral (value: float) =
    if Double.IsNaN value then "double.NaN"
    elif Double.IsPositiveInfinity value then "double.PositiveInfinity"
    elif Double.IsNegativeInfinity value then "double.NegativeInfinity"
    else
        let text = value.ToString("G17", CultureInfo.InvariantCulture)
        if text.IndexOfAny([| '.'; 'E' |]) >= 0 then text else text + ".0"

// The runtime computes + - * and unary minus in doubles. Like the interpreter, the result is rounded
// to an integer only when the expression is typed Int: a parameter's type is not known.
let private emitNumericResult hirType expr =
    match hirType with
    | HirType.Int -> $"IntegerResult({expr})"
    | _ -> expr

let private escapeStringLiteral (value: string) =
    value.Replace("\\", "\\\\").Replace("\"", "\\\"")

let private emitInvocation targetName args =
    match args with
    | [] -> $"{targetName}()"
    | _ ->
        let argsText = String.concat ", " args
        $"{targetName}({argsText})"

/// A target a$(2 TO 4), or b$(1, 2 TO 4): the element's subscripts, and the slice's start and finish.
let private (|SliceSubscripts|_|) indexes =
    match List.tryLast indexes with
    | Some(Binary(SliceRange, start, finish, _, _)) -> Some(List.take (List.length indexes - 1) indexes, start, finish)
    | _ -> None

let private cellType = function
    | HirType.Int -> "CellType.Integer"
    | HirType.Float -> "CellType.Float"
    | HirType.String -> "CellType.String"
    | _ -> "CellType.Any"

let private isParameterSymbol ctx symbolId =
    match Map.tryFind symbolId ctx.Storages with
    | Some { Class = RoutineParameterStorage _ } -> true
    | _ -> false

/// Whether a target is a parameter or an element of one, which can stand for a variable of another type than its
/// name says. The variable gives what is assigned its type.
let private isParameter ctx = function
    | WriteVar(symbolId, _, _)
    | WriteArrayElem(symbolId, _, _, _)
    | WriteStringChar(symbolId, _, _, _) -> isParameterSymbol ctx symbolId
    | DynamicWriteVar _
    | DynamicWriteArrayElem _
    | DynamicWriteStringChar _ -> true

/// A slice that is read: as the subscripts of a variable, or as a value's text and range.
let private (|ReadsSlice|_|) ctx expr =
    match expr with
    | CallFunc(symbolId, args, _, _) when not (Set.contains symbolId ctx.RoutineSymbols) ->
        tryReadSlice (builtInName ctx) symbolId args
        |> Option.map (fun (text, start, finish) ->
            match trySliceSubscripts text start finish with
            | Some slice -> Choice1Of2 slice
            | None -> Choice2Of2(text, start, finish))
    | _ -> None

let rec private emitTargetRead ctx = function
    | WriteVar(symbolId, _, _) -> storageCell ctx symbolId
    | WriteArrayElem(symbolId, indexes, _, _) ->
        emitInvocation "GetArrayCell" (storageCell ctx symbolId :: (indexes |> List.map (emitIndex ctx)))
    | WriteStringChar(_, _, _, _) ->
        "InvalidReferenceActualCell(\"String character targets cannot be used as by-reference storage locations.\")"
    | DynamicWriteVar(name, _, _) -> emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]
    | DynamicWriteArrayElem(name, indexes, _, _) ->
        emitInvocation "GetArrayCell" (emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ] :: (indexes |> List.map (emitIndex ctx)))
    | DynamicWriteStringChar(_, _, _, _) ->
        "InvalidReferenceActualCell(\"String character targets cannot be used as by-reference storage locations.\")"

/// A subscript, which can be a range: a(2 TO 4).
and private emitIndex ctx = function
    | Binary(SliceRange, start, finish, _, _) -> $"Range({emitExpr ctx start}, {emitExpr ctx finish})"
    | index -> emitExpr ctx index

and private emitRoutineCallArgs ctx symbolId args =
    let parameterTypes = (Map.find symbolId ctx.Routines).Parameters |> List.map _.Storage.Type
    args
    |> List.mapi (fun index arg ->
        match arg with
        | ValueArg expr ->
            let parameterType =
                match List.tryItem index parameterTypes |> Option.map cellType with
                | None
                | Some "CellType.Any" -> ""
                | Some parameterType -> ", " + parameterType
            let expr = asQlArgument expr
            $"new Cell({emitExpr ctx expr}{parameterType})"
        | RefArg target -> emitTargetRead ctx target)

and private emitBuiltInCallArg ctx = function
    | ValueArg expr -> emitExpr ctx expr
    | RefArg(WriteStringChar(_, _, _, _))
    | RefArg(DynamicWriteStringChar(_, _, _, _)) ->
        "InvalidReferenceActualValue(\"String character targets cannot be used as by-reference storage locations.\")"
    | RefArg target -> $"{emitTargetRead ctx target}.Value"

/// An argument that the run-time reads when all of them have been worked out. An element's subscripts are worked out
/// in their turn.
and private emitPlace ctx target =
    let element cell indexes = emitInvocation "GetArrayPlace" (cell :: (indexes |> List.map (emitIndex ctx)))
    let character cell index = emitInvocation "GetCharacterPlace" [ cell; emitIndex ctx index ]
    match target with
    | WriteArrayElem(symbolId, indexes, _, _) -> element (storageCell ctx symbolId) indexes
    | DynamicWriteArrayElem(name, indexes, _, _) -> element (emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]) indexes
    | WriteStringChar(symbolId, index, _, _) -> character (storageCell ctx symbolId) index
    | DynamicWriteStringChar(name, index, _, _) -> character (emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]) index
    | _ -> $"new Place({emitTargetRead ctx target})"

/// The arguments of a built-in, which reads those that are names last.
and private emitArguments ctx exprs =
    let isLast = readsNamesLast (fun symbolId -> Set.contains symbolId ctx.RoutineSymbols) exprs
    exprs
    |> List.map (fun expr ->
        match tryTarget (withoutSeparator expr) with
        | Some target when isLast -> emitPlace ctx target
        | _ -> emitExpr ctx expr)

and private emitBuiltInFunctionArgs ctx symbolId args =
    let normalizedName = (builtInName ctx symbolId).Trim().ToUpperInvariant()
    let args = withoutArgSeparators args
    match normalizedName, args with
    // DIMN needs the array's cell, which has its bounds. The array may be one that a parameter
    // stands for, or a calling routine's, or a part of an array.
    | "DIMN", ValueArg array :: dimension ->
        let cell =
            match tryTarget array with
            | Some target -> emitTargetRead ctx target
            | None -> emitExpr ctx array
        cell :: (dimension |> List.map (emitBuiltInCallArg ctx))
    // RND(10 TO 20) is RND(10,20) here.
    | "RND", [ ValueArg(Binary(SliceRange, first, last, _, _)) ] -> emitArguments ctx [ first; last ]
    | ("INKEY$" | "INKEY"), ValueArg(Unary(Hash, channel, _, _)) :: others ->
        $"new ChannelNumber(AsInt({emitExpr ctx channel}))" :: emitArguments ctx (argumentValues others)
    | _ when args |> List.forall _.IsValueArg -> emitArguments ctx (argumentValues args)
    | _ -> args |> List.map (emitBuiltInCallArg ctx)

and private emitExpr ctx = function
    | Missing _ -> "null"
    | Literal(ConstInt value, _, _) -> string value
    | Literal(ConstFloat value, _, _) -> emitFloatLiteral value
    | Literal(ConstString value, _, _) -> $"\"{escapeStringLiteral value}\""
    | ReadVar(symbolId, _, _) -> $"{storageCell ctx symbolId}.Value"
    | ReadArrayElem(symbolId, indexes, _, _) ->
        emitInvocation "GetArrayValue" (storageCell ctx symbolId :: (indexes |> List.map (emitIndex ctx)))
    | ReadStringChar(symbolId, index, _, _) ->
        emitInvocation "GetStringCharValue" [ storageCell ctx symbolId; emitIndex ctx index ]
    | DynamicReadVar(name, _, _) ->
        let cellExpr = emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]
        $"{cellExpr}.Value"
    | DynamicReadArrayElem(name, indexes, _, _) ->
        let cellExpr = emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]
        emitInvocation "GetArrayValue" (cellExpr :: (indexes |> List.map (emitIndex ctx)))
    | DynamicReadStringChar(name, index, _, _) ->
        let cellExpr = emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]
        emitInvocation "GetStringCharValue" [ cellExpr; emitIndex ctx index ]
    | Unary(op, inner, hirType, _) ->
        match op with
        | Identity
        | Hash -> $"Identity({emitExpr ctx inner})"
        | FollowedBy _
        | Brackets -> emitExpr ctx inner
        | FalseOnError -> $"FalseOnError(() => {emitExpr { ctx with InRange = true } inner})"
        | Negate -> emitNumericResult hirType $"Negate({emitExpr ctx inner})"
        // HIR's Bitwise operators are SuperBASIC's NOT, AND, OR and XOR, which are logical.
        | BitwiseNot -> $"LogicalNot({emitExpr ctx inner})"
        | IntegerNot -> $"BitwiseNot({emitExpr ctx inner})"
        | UnaryUnknown name -> $"ApplyUnary(\"{name}\", {emitExpr ctx inner})"
    | Binary(op, lhs, rhs, hirType, _) ->
        let left = emitExpr ctx lhs
        let right = emitExpr ctx rhs
        match op with
        | Add -> emitNumericResult hirType $"Add({left}, {right})"
        | Subtract -> emitNumericResult hirType $"Subtract({left}, {right})"
        | Multiply -> emitNumericResult hirType $"Multiply({left}, {right})"
        | Divide -> $"Divide({left}, {right})"
        | Power -> $"Power({left}, {right})"
        | Concat -> $"Concat({left}, {right})"
        | IntegerDivide -> $"IntegerDivide({left}, {right})"
        | Modulo -> $"Modulo({left}, {right})"
        | BitwiseAnd -> $"LogicalAnd({left}, {right})"
        | IntegerAnd -> $"BitwiseAnd({left}, {right})"
        | BitwiseOr -> $"LogicalOr({left}, {right})"
        | OrElse -> $"(IsTrue({left}) || IsTrue({right}) ? 1 : 0)"
        | AndAlso -> $"(IsTrue({left}) && IsTrue({right}) ? 1 : 0)"
        | IntegerOr -> $"BitwiseOr({left}, {right})"
        | BitwiseXor -> $"LogicalXor({left}, {right})"
        | IntegerXor -> $"BitwiseXor({left}, {right})"
        | Equal -> $"CompareEqual({left}, {right})"
        | AlmostEqual -> $"CompareAlmostEqual({left}, {right})"
        | NotEqual -> $"CompareNotEqual({left}, {right})"
        | LessThan -> $"CompareLessThan({left}, {right})"
        | LessThanOrEqual -> $"CompareLessThanOrEqual({left}, {right})"
        | GreaterThan -> $"CompareGreaterThan({left}, {right})"
        | GreaterThanOrEqual -> $"CompareGreaterThanOrEqual({left}, {right})"
        | Instr -> $"Instr({left}, {right})"
        | SliceRange -> $"SliceRange({left}, {right})"
        | BinaryUnknown name -> $"ApplyBinary(\"{name}\", {left}, {right})"
    | ReadsSlice ctx (Choice1Of2 slice) -> emitExpr ctx slice
    | ReadsSlice ctx (Choice2Of2(text, start, finish)) ->
        emitInvocation "GetSlice" [ emitExpr ctx text; "null"; $"Range({emitExpr ctx start}, {emitExpr ctx finish})" ]
    | CallFunc(symbolId, args, _, _) ->
        let argsText =
            if Set.contains symbolId ctx.RoutineSymbols then
                emitRoutineCallArgs ctx symbolId args
            else
                emitBuiltInFunctionArgs ctx symbolId args
        if Set.contains symbolId ctx.RoutineSymbols && ctx.InRange then
            let cells = argsText |> String.concat ", "
            let places = argsText |> List.mapi (fun index _ -> $"args[{index}]")
            $"CallInRange(new Cell[] {{ {cells} }}, args => {emitInvocation (routineName ctx symbolId) places})"
        elif Set.contains symbolId ctx.RoutineSymbols then
            emitInvocation (routineName ctx symbolId) argsText
        else
            emitInvocation "InvokeBuiltInFunction" ($"\"{builtInName ctx symbolId}\"" :: argsText)

let private emitTargetWriteValue ctx target sourceType valueExpr =
    let coercedValueExpr =
        if targetType target = sourceType || isParameter ctx target then
            valueExpr
        else
            emitInvocation "CoerceAssignmentValue" [ hirTypeToken (targetType target); valueExpr ]
    let sliceWrite cell elementIndexes start finish =
        let element =
            if List.isEmpty elementIndexes then cell
            else emitInvocation "GetArrayCell" (cell :: (elementIndexes |> List.map (emitExpr ctx)))
        emitInvocation "SetStringSlice" [ element; emitExpr ctx start; emitExpr ctx finish; coercedValueExpr ] + ";"
    match target with
    | WriteArrayElem(symbolId, SliceSubscripts(elementIndexes, start, finish), _, _) ->
        sliceWrite (storageCell ctx symbolId) elementIndexes start finish
    | WriteStringChar(symbolId, Binary(SliceRange, start, finish, _, _), _, _) ->
        sliceWrite (storageCell ctx symbolId) [] start finish
    | DynamicWriteArrayElem(name, SliceSubscripts(elementIndexes, start, finish), _, _) ->
        sliceWrite (emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]) elementIndexes start finish
    | DynamicWriteStringChar(name, Binary(SliceRange, start, finish, _, _), _, _) ->
        sliceWrite (emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]) [] start finish
    | WriteVar(symbolId, _, _) -> $"{storageCell ctx symbolId}.Value = {coercedValueExpr};"
    | WriteArrayElem(symbolId, indexes, _, _) ->
        let invocation = emitInvocation "SetArrayValue" ([ storageCell ctx symbolId; coercedValueExpr ] @ (indexes |> List.map (emitExpr ctx)))
        invocation + ";"
    | WriteStringChar(symbolId, index, _, _) ->
        emitInvocation "SetStringCharValue" [ storageCell ctx symbolId; emitExpr ctx index; coercedValueExpr ] + ";"
    | DynamicWriteVar(name, _, _) ->
        let cellExpr = emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]
        $"{cellExpr}.Value = {coercedValueExpr};"
    | DynamicWriteArrayElem(name, indexes, _, _) ->
        let cellExpr = emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]
        emitInvocation "SetArrayValue" ([ cellExpr; coercedValueExpr ] @ (indexes |> List.map (emitExpr ctx))) + ";"
    | DynamicWriteStringChar(name, index, _, _) ->
        let cellExpr = emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]
        emitInvocation "SetStringCharValue" [ cellExpr; emitExpr ctx index; coercedValueExpr ] + ";"

/// Where a GET, BGET, PUT or BPUT starts, which is its channel and its place in the file, and the values to write.
let private fileTransferArguments ctx (transfer: FileTransfer) values =
    let position = transfer.Start |> Option.defaultValue (Missing(hirExprPosition transfer.Channel))
    match emitArguments ctx (transfer.Channel :: position :: values), transfer.Place with
    | channel :: _ :: values, Some place -> channel :: emitPlace ctx place :: values
    | arguments, _ -> arguments

/// A built-in statement's channel, if it has one, and its other arguments.
let private channelArguments ctx channel args =
    match channel with
    | Some(ExplicitChannel(expr: HirExpr))
    | Some(ImplicitChannel(expr: HirExpr)) -> emitArguments ctx (expr :: args)
    | None -> "null" :: emitArguments ctx args

let private emitTargetWrite ctx target value =
    // An integer expression such as a% + b% can be too large for an integer variable, so it is
    // converted like a float, which checks its range.
    let sourceType =
        match targetType target, value with
        | HirType.Int, Literal(ConstInt value, _, _) when value >= -32768 && value <= 32767 -> HirType.Int
        | HirType.Int, _ -> HirType.Float
        | _ -> exprType value
    emitTargetWriteValue ctx target sourceType (emitExpr ctx value)

let private emitLoopTransfer loopId isNext =
    let (LoopId id) = loopId
    if isNext then
        $"throw new LoopControlException({id}, true);"
    else
        $"throw new LoopControlException({id}, false);"

let private nextStatementLabel ctx =
    let id = !ctx.NextStatementId
    ctx.NextStatementId := id + 1
    $"__stmt{id}"

let private nextGosubReturnId ctx =
    let id = !ctx.NextGosubReturnId
    ctx.NextGosubReturnId := id + 1
    ctx.GosubReturnIds.Add id
    id

let private nextWhenErrorId ctx =
    let id = !ctx.NextWhenErrorId
    ctx.NextWhenErrorId := id + 1
    id

let private nextSyntheticLabel ctx prefix =
    let id = !ctx.NextStatementId
    ctx.NextStatementId := id + 1
    $"{prefix}{id}"

let private findNextLineNumber (statements: HirBlock list) index inheritedNextLine =
    statements
    |> List.skip (index + 1)
    |> List.tryPick (function
        | [ LineNumber(value, _) | SourceLine(value, _) ] -> Some value
        | _ -> None)
    |> Option.orElse inheritedNextLine

let private emitLineLiteral = function
    | Some value -> string value
    | None -> "null"

let private emitDispatchToLine ctx builder level lineExpr =
    appendLine builder level $"{ctx.DispatchLineName} = {lineExpr};"
    appendLine builder level $"goto {ctx.DispatchLabelName};"

// Goes to the line that the dispatch variable holds. In a routine, a line that it does not have is one of the main
// program; in a clause, one of the scope that failed, or that the scope then goes to.
let private emitDispatcher ctx builder level startLine lineNumbers exitLineNumber =
    appendLine builder level $"int? {ctx.DispatchLineName} = {startLine};"
    appendLine builder level $"{ctx.DispatchLabelName}: ;"
    appendBlock builder level $"if ({ctx.DispatchLineName}.HasValue)" (fun level ->
        appendLine builder level $"var {ctx.DispatchTargetName} = {ctx.DispatchLineName}.Value;"
        appendLine builder level $"{ctx.DispatchLineName} = null;"
        appendBlock builder level $"switch ({ctx.DispatchTargetName})" (fun level ->
            for lineNumber in lineNumbers do
                appendLine builder level $"case {lineNumber}: goto line_{lineNumber};"
            match exitLineNumber with
            | Some lineNumber ->
                appendLine builder level $"case {lineNumber}: return null;"
            | None -> ()
            let otherLine =
                if ctx.Clause.IsSome then $"return ErrorAction.Retry({ctx.DispatchTargetName});"
                elif not ctx.IsMain && ctx.MainIsReentered then $"throw new LineJumpException({ctx.DispatchTargetName});"
                else "throw BadLine();"
            appendLine builder level $"default: {otherLine}"))

// On the GO SUB stack, a subroutine that runs by itself for a routine or a clause.
let private subroutineRunId = -1

let private emitBareReturnDispatch ctx builder level returnText gosubReturnCount =
    if gosubReturnCount > 0 then
        // A clause's RETurn ends its own GO SUBs only.
        let start = match ctx.Clause with Some(id, _) -> $"__whenError{id}Gosubs" | None -> "0"
        appendLine builder level $"if (__gosubStack.Count > {start}) goto {ctx.GosubReturnDispatchLabel};"
    if ctx.IsMain && ctx.Clause.IsNone then appendLine builder level "throw ReturnOutsideRoutine();"
    else appendLine builder level returnText

// Emitted once at the end of a scope, after its body, when every GOSUB in it has its return id.
// Each RETURN jumps here rather than carrying its own switch, because a RETURN can come before
// the GOSUBs it serves.
let private emitGosubReturnDispatch ctx builder level gosubReturnCount =
    if gosubReturnCount > 0 then
        appendLine builder level $"{ctx.GosubReturnDispatchLabel}: ;"
        appendBlock builder level "switch (__gosubStack.Pop())" (fun level ->
            for id in ctx.GosubReturnIds do
                let place = if id = subroutineRunId then "return SubroutineReturned;" else $"goto __gosub_return_{id};"
                appendLine builder level $"case {id}: {place}"
            appendLine builder level "default: throw new InvalidOperationException(\"RETURN without an active GOSUB target.\");")

let private computedLine ctx target = $"FindLine(__lines, AsInteger({emitExpr ctx target}))"

let private isInClause ctx line = ctx.Clause |> Option.exists (fun (_, lines) -> Set.contains line lines)

let private scopeJumpTarget ctx line = jumpTarget ctx.Lines ctx.MainLines ctx.ScopeLines ctx.EndLine line

let private emitGoto ctx builder level target =
    match tryGetLineNumber target with
    | None -> emitDispatchToLine ctx builder level (computedLine ctx target)
    | Some line ->
        match scopeJumpTarget ctx line with
        | EndOfProgram -> appendLine builder level "throw EndOfProgram();"
        | OtherLine line when ctx.Clause.IsNone -> appendLine builder level "throw BadLine();"
        | ScopeLine line
        | EndOfRoutine line
        | MainLine line
        | OtherLine line -> emitDispatchToLine ctx builder level (string line)

// Calls a subroutine. One in the lines that the code being emitted can jump to is a jump, which its RETurn
// comes back from to the label that emitGosubReturnLabel emits. That must stay outside any try block that
// guards the call. Others, such as a routine's in the main program, run by themselves.
let private emitGosubTo ctx builder level returnId target =
    let jump level lineExpr =
        appendLine builder level $"__gosubStack.Push({returnId});"
        emitDispatchToLine ctx builder level lineExpr
    let runMain level lineExpr = appendLine builder level $"__runSubroutine!({lineExpr});"
    let runRoutine level lineExpr =
        appendBraced builder level (fun level ->
            appendLines builder level [
                $"__gosubStack.Push({subroutineRunId});"
                $"var __left = __run({lineExpr});"
                "if (!ReferenceEquals(__left, SubroutineReturned)) return ErrorAction.Return(__left);" ])
    match tryGetLineNumber target with
    | Some line ->
        match scopeJumpTarget ctx line with
        | EndOfProgram -> appendLine builder level "throw EndOfProgram();"
        | OtherLine line when isInClause ctx line -> jump level (string line)
        | ScopeLine line
        | EndOfRoutine line when ctx.Clause.IsNone -> jump level (string line)
        | ScopeLine line
        | EndOfRoutine line when not ctx.IsMain -> runRoutine level (string line)
        | ScopeLine line
        | EndOfRoutine line
        | MainLine line -> runMain level (string line)
        | OtherLine _ -> appendLine builder level "throw BadLine();"
    | None when ctx.IsMain && ctx.Clause.IsNone -> jump level (computedLine ctx target)
    | None ->
        appendBraced builder level (fun level ->
            appendLine builder level $"var __line = {computedLine ctx target};"
            appendBlock builder level "switch (__line)" (fun level ->
                let cases lines emit =
                    if not (Seq.isEmpty lines) then
                        for line in lines do
                            appendLine builder level $"case {line}:"
                        emit (level + 1) "__line"
                        appendLine builder (level + 1) "break;"
                let ownLines = Seq.append ctx.ScopeLines (Option.toList ctx.EndLine)
                match ctx.Clause with
                | None -> cases ownLines jump
                | Some(_, clauseLines) ->
                    cases clauseLines jump
                    if not ctx.IsMain then cases ownLines runRoutine
                appendLine builder level "default:"
                runMain (level + 1) "__line"
                appendLine builder (level + 1) "break;"))

// ON GO TO and ON GO SUB. As on the QL, the lines of the list are worked out in order, and only as far as the
// one chosen.
let private emitOnJump ctx builder level emitJump selector targets =
    appendBraced builder level (fun level ->
        appendLine builder level $"var __chosen = AsInteger({emitExpr ctx selector});"
        targets
        |> List.iteri (fun index target ->
            if (tryGetLineNumber target).IsNone then
                appendLine builder level $"if (__chosen > {index + 1}) AsInteger({emitExpr ctx target});")
        appendBlock builder level "switch (__chosen)" (fun level ->
            targets
            |> List.iteri (fun index target ->
                appendLine builder level $"case {index + 1}:"
                emitJump (level + 1) target
                appendLine builder (level + 1) "break;")
            appendLine builder level "default: throw OutsideList(__chosen);"))

let private emitGosubCall ctx builder level returnId stmt =
    match stmt with
    | Gosub(target, _) -> emitGosubTo ctx builder level returnId target
    | OnGosub(selector, targets, _) ->
        emitOnJump ctx builder level (fun level target -> emitGosubTo ctx builder level returnId target) selector targets
    | _ -> invalidArg (nameof stmt) "Expected a GOSUB or ON GOSUB statement."

let private emitGosubReturnLabel builder level returnId =
    appendLine builder level $"__gosub_return_{returnId}: ;"

// Wraps one statement so that an error raised by it is passed to the active WHEN ERROR handler.
let private emitWithErrorHandler ctx builder level currentLine nextLine continueLabelOpt returnText stmtLabel emitBody =
    let continueText =
        match continueLabelOpt with
        | Some label -> $"goto {label};"
        | None -> returnText
    // A WHEN_ERROR 1 handler is tried before the WHEN ERROR one.
    let noHandler, handler =
        if ctx.ProgramHasLevelOneWhenError then
            "(__activeErrorHandler is null && __activeLevelOneHandler is null)", "(__activeLevelOneHandler ?? __activeErrorHandler)!"
        else
            "__activeErrorHandler is null", "__activeErrorHandler"
    let noteStatement =
        match ctx.FailedStatements with
        | Some statements ->
            statements.Add(statements.Count, stmtLabel, continueText)
            $"__failedStatement = {statements.Count - 1};"
        | None -> ""
    // RETurn in a clause leaves the subroutine or the routine that failed.
    let returnCase =
        if ctx.ClausesReturn then
            let returnFromGosub =
                if ctx.ScopeHasGosubs then
                    $"if (__errorAction.Value is null && __gosubStack.Count > 0) goto {ctx.GosubReturnDispatchLabel};"
                else
                    ""
            $"case ErrorActionKind.Return: {returnFromGosub} return __errorAction.Value;"
        else
            ""
    appendBlock builder level "try" emitBody
    appendTemplate builder level $$"""
        catch (Exception __sbError)
        {
            if (__inErrorHandler || {{noHandler}} || IsControlFlowException(__sbError))
            {
                throw;
            }
            RecordLastError(__sbError, {{emitLineLiteral currentLine}}, {{emitLineLiteral nextLine}});
            {{noteStatement}}
            var __errorAction = {{handler}}(__sbError);
            switch (__errorAction.Kind)
            {
                case ErrorActionKind.Retry:
                {
                    if (__errorAction.LineNumber.HasValue)
                    {
                        {{ctx.DispatchLineName}} = __errorAction.LineNumber.Value;
                        goto {{ctx.DispatchLabelName}};
                    }
                    goto {{stmtLabel}};
                }
                case ErrorActionKind.Continue:
                {
                    if (__errorAction.LineNumber.HasValue)
                    {
                        {{ctx.DispatchLineName}} = __errorAction.LineNumber.Value;
                        goto {{ctx.DispatchLabelName}};
                    }
                    {{continueText}}
                }
                case ErrorActionKind.Stop:
                    throw new OperationCanceledException("STOP encountered.");
                {{returnCase}}
                default:
                    throw;
            }
        }
        """

// EXIT and NEXT in a structured loop throw LoopControlException. The loop whose id it carries stops,
// or goes on to its next iteration; any other loop passes it on.
let private emitLoopControlCatch builder level id =
    appendTemplate builder level $$"""
        catch (LoopControlException ex)
        {
            if (ex.LoopId != {{id}})
            {
                throw;
            }
            if (!ex.IsNext)
            {
                break;
            }
        }
        """

let rec private emitBlock ctx builder level currentLine inheritedNextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling (block: HirBlock) =
    let statements = statementParts block
    let stmtLabels = statements |> List.map (fun _ -> nextStatementLabel ctx)

    let rec emitStatements index runningCurrentLine =
        if index < statements.Length then
            let parts = statements[index]
            let stmtCurrentLine =
                match parts with
                | [ LineNumber(value, _) | SourceLine(value, _) ] -> Some value
                | _ -> runningCurrentLine
            let stmtNextLine = findNextLineNumber statements index inheritedNextLine
            let nextLabelOpt =
                if index + 1 < stmtLabels.Length then Some stmtLabels[index + 1] else continueLabelOpt
            emitStmt ctx builder level stmtCurrentLine stmtNextLine nextLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling stmtLabels[index] parts
            emitStatements (index + 1) stmtCurrentLine

    emitStatements 0 currentLine

// CONTINUE after an error in the last statement of a loop body resumes at the end of the body, so
// the loop runs its next iteration instead of leaving the routine.
and private emitLoopBody ctx builder level currentLine inheritedNextLine returnText gosubReturnCount lineNumbers enableErrorHandling (LoopId id) body =
    let continueLabelOpt = if enableErrorHandling then Some $"__loop{id}Continue" else None
    emitBlock ctx builder level currentLine inheritedNextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling body
    continueLabelOpt |> Option.iter (fun label -> appendLine builder level $"{label}: ;")

// The line that starts a block emitted flat, whose errors are trapped. CONTINUE goes on in the block, as on the QL.
and private emitHeader ctx builder level currentLine nextLine nextLabel returnText enableErrorHandling emit =
    if enableErrorHandling then
        let startLabel = nextSyntheticLabel ctx "__header_"
        appendLine builder level $"{startLabel}: ;"
        emitWithErrorHandler ctx builder level currentLine nextLine (Some nextLabel) returnText startLabel emit
        appendLine builder level $"{nextLabel}: ;"
    else
        emit level

and private emitIf ctx builder level currentLine inheritedNextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling isFlat condition thenBlock elseBlock =
    if isFlat then
        let elseLabel = nextSyntheticLabel ctx "__if_else_"
        let endLabel = nextSyntheticLabel ctx "__if_end_"
        emitHeader ctx builder level currentLine inheritedNextLine (nextSyntheticLabel ctx "__if_then_") returnText enableErrorHandling (fun level ->
            appendLine builder level $"if (!IsTrue({emitExpr ctx condition})) goto {(match elseBlock with | Some _ -> elseLabel | None -> endLabel)};")
        emitBlock ctx builder level currentLine inheritedNextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling thenBlock
        match elseBlock with
        | Some branch ->
            appendLine builder level $"goto {endLabel};"
            appendLine builder level $"{elseLabel}: ;"
            emitBlock ctx builder level currentLine inheritedNextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling branch
            appendLine builder level $"{endLabel}: ;"
        | None ->
            appendLine builder level $"{endLabel}: ;"
    else
        appendBlock builder level $"if (IsTrue({emitExpr ctx condition}))" (fun level ->
            emitBlock ctx builder level currentLine inheritedNextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling thenBlock)
        elseBlock
        |> Option.iter (fun branch ->
            appendBlock builder level "else" (fun level ->
                emitBlock ctx builder level currentLine inheritedNextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling branch))

// Goes on to the loop's next pass. As on the QL, a loop's values are worked out when it comes to them, and a
// range's start is in the variable before its end and step are. After an error the loop's end works out the
// same item again.
and private emitNextPass ctx builder level loop hasPass items leave =
    appendBlock builder level $"if (!{hasPass}) switch ({loop}.Item)" (fun level ->
        items
        |> List.iteri (fun index item ->
            match item with
            | ForValue value -> appendLine builder level $"case {index}: {loop}.Take({emitExpr ctx value}); break;"
            | ForRange(start, finish, step) ->
                let next = if index + 1 < List.length items then $"goto case {index + 1};" else "goto default;"
                appendLine builder level $"case {index}: {loop}.Start({emitExpr ctx start}); {loop}.End({emitExpr ctx finish}); if ({loop}.Step({emitExpr ctx step})) break; {next}")
        appendLine builder level $"default: {leave}")

// The runtime's ForLoop takes the loop variable through the values.
and private emitFor ctx builder level currentLine inheritedNextLine returnText gosubReturnCount lineNumbers enableErrorHandling loopId symbolId (items: HirForItem list) body =
    let (LoopId id) = loopId
    let emitBody level =
        emitLoopBody ctx builder level currentLine inheritedNextLine returnText gosubReturnCount lineNumbers enableErrorHandling loopId body
    let isInteger = if (storageSourceName ctx symbolId).EndsWith '%' then "true" else "false"
    let onParameter = if isParameterSymbol ctx symbolId then "true" else "false"
    let newLoop = $"new ForLoop({storageCell ctx symbolId}, {isInteger}, {id}, {items.Length}, {onParameter});"
    if Set.contains loopId ctx.FlatLoopIds then
        // Reaching the FOR statement always starts the loop afresh, even when a GOTO or an outer loop's
        // NEXT brings control back before the previous run finished. NEXT re-enters at the test instead.
        let nextPass level leave = emitNextPass ctx builder level $"__loop{id}!" $"ForLoop.HasPass(__loop{id})" items leave
        let bodyLabel = $"__loop{id}Body"
        if enableErrorHandling || hasNext loopId body then
            appendBlock builder level $"bool __loop{id}Advance()" (fun level ->
                nextPass level "return false;"
                appendLine builder level "return true;")
        if enableErrorHandling then
            let advance level = appendLine builder level $"if (!__loop{id}Advance()) goto __loop{id}Exit;"
            emitHeader ctx builder level currentLine inheritedNextLine $"__loop{id}Started" returnText true (fun level ->
                appendLine builder level $"__loop{id} = {newLoop}"
                advance level)
            // CONTINUE goes on after the loop when it was the loop's end that failed.
            appendLines builder level [
                $"goto {bodyLabel};"
                $"__loop{id}Next: ;" ]
            let endLine = Some(endLineOf (Option.defaultValue 0 currentLine) body) |> Option.filter ((<>) 0)
            emitHeader ctx builder level endLine inheritedNextLine $"__loop{id}EndFailed" returnText true (fun level ->
                advance level
                appendLine builder level $"goto {bodyLabel};")
            appendLines builder level [
                $"goto __loop{id}Exit;"
                $"{bodyLabel}: ;" ]
        else
            appendLine builder level $"__loop{id} = {newLoop}"
            appendLine builder level $"__loop{id}Next: ;"
            if hasNext loopId body then
                appendLine builder level $"if (!__loop{id}Advance()) goto __loop{id}Exit;"
                appendLine builder level $"{bodyLabel}: ;"
            else
                nextPass level $"goto __loop{id}Exit;"
        emitBody level
        appendLines builder level [
            $"goto __loop{id}Next;"
            $"__loop{id}Exit: ;" ]
    else
        appendBraced builder level (fun level ->
            appendLine builder level $"var __loop{id} = {newLoop}"
            appendBlock builder level "while (true)" (fun level ->
                emitNextPass ctx builder level $"__loop{id}" $"__loop{id}.HasPass()" items $"goto __loop{id}Exit;"
                appendBlock builder level "try" emitBody
                emitLoopControlCatch builder level id)
            appendLine builder level $"__loop{id}Exit: ;")

and private emitRepeat ctx builder level currentLine inheritedNextLine returnText gosubReturnCount lineNumbers enableErrorHandling loopId body =
    let (LoopId id) = loopId
    let emitBody level =
        emitLoopBody ctx builder level currentLine inheritedNextLine returnText gosubReturnCount lineNumbers enableErrorHandling loopId body
    if Set.contains loopId ctx.FlatLoopIds then
        appendLine builder level $"__loop{id}Next: ;"
        emitBody level
        appendLines builder level [
            $"goto __loop{id}Next;"
            $"__loop{id}Exit: ;" ]
    else
        appendBlock builder level "while (true)" (fun level ->
            appendBlock builder level "try" emitBody
            emitLoopControlCatch builder level id)

and private emitWhenError ctx builder level currentLine nextLine returnText gosubReturnCount lineNumbers trapLevel handlerBody =
    let handlerId = nextWhenErrorId ctx
    let handlerLineNumbers = collectLineNumbersInBlockIncludingHandlers handlerBody
    let handlerHasLineControlFlow = blockHasLineControlFlow handlerBody
    let handlerCtx =
        { ctx with
            DispatchLineName = $"__whenError{handlerId}DispatchLine"
            DispatchTargetName = $"__whenError{handlerId}TargetLine"
            DispatchLabelName = $"__whenError{handlerId}Dispatch"
            GosubReturnIds = ResizeArray()
            GosubReturnDispatchLabel = $"__whenError{handlerId}GosubReturnDispatch"
            FoundByName = Set.union ctx.FoundByName ctx.OwnVariables
            Clause = Some(handlerId, Set.ofList handlerLineNumbers) }
    let handlerGosubCount = countGosubSitesInBlock handlerBody
    // An error in the clause itself leaves __inErrorHandler set, so no clause is run for it on its way out.
    let catches =
        if trapLevel <> 0 then
            // Turbo's WHEN_ERROR 1: unless it RETRYs or STOPs, the error passes to the WHEN ERROR
            // handler, at END WHEN, at CONTINUE, or when the handler fails, with that error.
            $$"""
                catch (RetryControlException ex)
                {
                    __inErrorHandler = false;
                    return ErrorAction.Retry(ex.LineNumber);
                }
                catch (ContinueControlException)
                {
                }
                catch (OperationCanceledException)
                {
                    __inErrorHandler = false;
                    return ErrorAction.Stop();
                }
                catch (Exception __handlerError) when (!IsControlFlowException(__handlerError))
                {
                    __sbError = __handlerError;
                    RecordLastError(__sbError);
                }
                __whenError{{handlerId}}PassOn:
                __inErrorHandler = false;
                if (__activeErrorHandler is null)
                {
                    throw __sbError;
                }
                return __activeErrorHandler(__sbError);
            """
        else
            """
                catch (RetryControlException ex)
                {
                    __inErrorHandler = false;
                    return ErrorAction.Retry(ex.LineNumber);
                }
                catch (ContinueControlException ex)
                {
                    __inErrorHandler = false;
                    return ErrorAction.Continue(ex.LineNumber);
                }
                catch (OperationCanceledException)
                {
                    __inErrorHandler = false;
                    return ErrorAction.Stop();
                }
            """
    appendBlock builder level $"ErrorAction __whenError{handlerId}(Exception __sbError)" (fun level ->
        appendLine builder level "__inErrorHandler = true;"
        appendBlock builder level "try" (fun level ->
            if handlerGosubCount > 0 then
                appendLine builder level $"var __whenError{handlerId}Gosubs = __gosubStack.Count;"
            if handlerHasLineControlFlow then
                emitDispatcher handlerCtx builder level "null" handlerLineNumbers None
            emitBlock handlerCtx builder level currentLine nextLine None "return ErrorAction.Return(null);" handlerGosubCount handlerLineNumbers false handlerBody
            if trapLevel = 0 then
                // END WHEN does what CONTINUE does.
                appendLine builder level "throw new ContinueControlException(null);"
            else
                appendLine builder level $"goto __whenError{handlerId}PassOn;"
            emitGosubReturnDispatch handlerCtx builder level handlerGosubCount)
        appendTemplate builder level catches)
    let activeHandler = if trapLevel = 0 then "__activeErrorHandler" else "__activeLevelOneHandler"
    appendLine builder level $"{activeHandler} = __whenError{handlerId};"

and private emitStmtCore ctx builder level currentLine nextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling stmt =
    match stmt with
    | Assign(target, value, _) ->
        appendLine builder level (emitTargetWrite ctx target value)
    | ProcCall(symbolId, _, args, _) ->
        let argsText = emitRoutineCallArgs ctx symbolId args
        appendLine builder level $"{emitInvocation (routineName ctx symbolId) argsText};"
    | ReadsFile(transfer, targets) ->
        appendLine builder level "{"
        let returnsPosition = transfer.Place.IsSome
        let arguments =
            match fileTransferArguments ctx transfer [] with
            | [ channel; position ] when returnsPosition ->
                appendLine builder (level + 1) "object? transferPosition;"
                [ channel; $"transferPosition = {position}" ]
            | arguments -> arguments
        appendLine builder (level + 1) $"""var transferFile = {emitInvocation "StartFileTransfer" arguments};"""
        for target in targets do
            let getCharacter cell index =
                emitInvocation "GetCharacterFromFile" [ "transferFile"; cell; emitIndex ctx index; (if transfer.IsBytes then "true" else "false") ] + ";"
            let text =
                match target with
                | WriteStringChar(symbolId, index, _, _) -> getCharacter (storageCell ctx symbolId) index
                | DynamicWriteStringChar(name, index, _, _) -> getCharacter (emitInvocation "LookupDynamicCell" [ $"\"{name}\"" ]) index
                // A parameter is what its argument is, so the value there tells the type.
                | _ ->
                    let reader = if transfer.IsBytes then "GetByteFromFile" else "GetFromFile"
                    emitTargetWriteValue ctx target HirType.Void $"{reader}(transferFile, {emitTargetRead ctx target}.Value)"
            appendLine builder (level + 1) text
        if returnsPosition then appendLine builder (level + 1) "ReturnFilePosition(transferFile, transferPosition);"
        appendLine builder level "}"
    | WritesFile(transfer, values) ->
        let writer = if transfer.IsBytes then "PutBytesToFile" else "PutToFile"
        appendLine builder level (emitInvocation writer (fileTransferArguments ctx transfer values) + ";")
    // REFERENCE has done its work in the routine's parameters.
    | BuiltInCall(Reference, _, _, _) -> ()
    | BuiltInCall(kind, channel, args, _) ->
        let args = withoutSeparators args
        let args =
            match kind with
            | NamedBuiltIn name when flattensRangeArguments name -> flattenRangeArguments args
            | _ -> args
        let resumes = isResumption stmt
        let channelText, argsText =
            match channelArguments ctx channel args with
            | channel :: _ when resumes -> channel, List.map (computedLine ctx) args
            | arguments -> arguments.Head, arguments.Tail
        if resumes && ctx.Clause.IsNone && ctx.FailedStatements.IsSome then
            // A clause left by GO TO goes on running until here.
            appendBlock builder level "if (__inErrorHandler && __failedStatement >= 0)" (fun level ->
                appendLine builder level "__inErrorHandler = false;"
                match argsText, kind with
                | line :: _, _ -> emitDispatchToLine ctx builder level line
                | [], NamedBuiltIn name when normalizeIdentifier name = "RETRY" -> appendLine builder level "goto __retryFailed;"
                | [], _ -> appendLine builder level "goto __continueFailed;")
        let kindName =
            match kind with
            | Reference -> "REFERENCE"
            | BuiltInKind.Input -> "INPUT"
            | Print -> "PRINT"
            | GotoBuiltIn -> "GOTO"
            | GosubBuiltIn -> "GOSUB"
            | OnGotoBuiltIn -> "ON-GOTO"
            | OnGosubBuiltIn -> "ON-GOSUB"
            | NamedBuiltIn name -> name
        let invocation = emitInvocation "ExecuteBuiltInStatement" ([ $"\"{kindName}\""; channelText ] @ argsText)
        appendLine builder level (invocation + ";")
    | Input(channel, prompts, targets, _) ->
        let hasVariables = if targets.IsEmpty then "false" else "true"
        let arguments = channelArguments ctx channel prompts
        let promptText = String.concat ", " arguments.Tail
        appendLine builder level $"ExecuteInput({arguments.Head}, new object?[] {{ {promptText} }}, {hasVariables});"
        targets
        |> List.iter (fun target ->
            let currentValue = if targetType target = HirType.Void then $", {emitTargetRead ctx target}.Value" else ""
            let reader = $"ReadInputValue({hirTypeToken (targetType target)}{currentValue})"
            appendLine builder level (emitTargetWriteValue ctx target (targetType target) reader))
    | WhenError(trapLevel, body, _) ->
        emitWhenError ctx builder level currentLine nextLine returnText gosubReturnCount lineNumbers trapLevel body
    | If(condition, thenBlock, elseBlock, _) ->
        emitIf ctx builder level currentLine nextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling (isEmittedFlat ctx.ProgramHasWhenError stmt) condition thenBlock elseBlock
    | For(loopId, symbolId, startExpr, endExpr, stepExpr, body, _) ->
        emitFor ctx builder level currentLine nextLine returnText gosubReturnCount lineNumbers enableErrorHandling loopId symbolId [ ForRange(startExpr, endExpr, stepExpr) ] body
    | ForSequence(loopId, symbolId, items, body, _) ->
        emitFor ctx builder level currentLine nextLine returnText gosubReturnCount lineNumbers enableErrorHandling loopId symbolId items body
    | Repeat(loopId, _, body, _) ->
        emitRepeat ctx builder level currentLine nextLine returnText gosubReturnCount lineNumbers enableErrorHandling loopId body
    | Exit(loopId, _) ->
        if Set.contains loopId ctx.FlatLoopIds then
            let (LoopId id) = loopId
            appendLine builder level $"goto __loop{id}Exit;"
        else
            appendLine builder level (emitLoopTransfer loopId false)
    | Next(loopId, _) ->
        if Set.contains loopId ctx.FlatLoopIds then
            let (LoopId id) = loopId
            if Set.contains loopId ctx.ForLoopIds then
                appendLine builder level $"if (__loop{id}Advance()) goto __loop{id}Body;"
            else
                appendLine builder level $"goto __loop{id}Next;"
        else
            appendLine builder level (emitLoopTransfer loopId true)
    | Goto(target, _) ->
        emitGoto ctx builder level target
    | OnGoto(selector, targets, _) ->
        emitOnJump ctx builder level (emitGoto ctx builder) selector targets
    | Gosub _
    | OnGosub _ ->
        let returnId = nextGosubReturnId ctx
        emitGosubCall ctx builder level returnId stmt
        emitGosubReturnLabel builder level returnId
    | Return(value, _) ->
        match value with
        | Some expr ->
            // f% gives an integer, and f$ text.
            let result =
                match ctx.ReturnType with
                | Some(HirType.Int | HirType.Float | HirType.String as returnType) when exprType expr <> returnType || returnType = HirType.Int ->
                    emitInvocation "CoerceAssignmentValue" [ hirTypeToken returnType; emitExpr ctx expr ]
                | _ -> emitExpr ctx expr
            appendLine builder level (if ctx.Clause.IsSome then $"return ErrorAction.Return({result});" else $"return {result};")
        | None -> emitBareReturnDispatch ctx builder level returnText gosubReturnCount
    | LineNumber _
    | SourceLine _ -> ()
    | Restore(value, _) ->
        match value with
        | Some expr -> appendLine builder level $"RestoreToLine(AsInteger({emitExpr ctx expr}));"
        | None -> appendLine builder level "RestoreData();"
    | Read(targets, _) ->
        targets
        |> List.iter (fun target ->
            let valueExpr =
                match target with
                | WriteVar(_, targetType, _)
                | WriteArrayElem(_, _, targetType, _)
                | WriteStringChar(_, _, targetType, _)
                | DynamicWriteVar(_, targetType, _)
                | DynamicWriteArrayElem(_, _, targetType, _)
                | DynamicWriteStringChar(_, _, targetType, _) -> $"ReadDataValue({hirTypeToken targetType})"
            appendLine builder level (emitTargetWriteValue ctx target (targetType target) valueExpr))
    | Remark(text, _) ->
        appendLine builder level $"// {text}"
    | Dim(symbolId, bounds, _) ->
        let bounds = bounds |> List.map (emitExpr ctx)
        match Map.tryFind symbolId ctx.Storages |> Option.map _.Type with
        | Some(Array elementType) ->
            appendLine builder level (emitInvocation "DimensionArray" (storageCell ctx symbolId :: cellType elementType :: bounds) + ";")
        | Some HirType.String ->
            appendLine builder level (emitInvocation "DimensionString" [ storageCell ctx symbolId; List.last bounds ] + ";")
        | _ -> ()

and private emitStmt ctx builder level currentLine nextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling stmtLabel parts =
    let emitParts level =
        for stmt in parts do
            emitStmtCore ctx builder level currentLine nextLine continueLabelOpt returnText gosubReturnCount lineNumbers enableErrorHandling stmt
    let stmt = List.head parts
    // A structured statement whose body holds jump targets is emitted flat, and C# cannot jump into a
    // try block, so it is not wrapped. A WHEN ERROR handler is a separate local function: safe to wrap.
    let isFlat = isEmittedFlat ctx.ProgramHasWhenError stmt
    appendLine builder level $"{stmtLabel}: ;"
    match stmt with
    | SourceLine _ -> ()
    | LineNumber(value, _) ->
        if ctx.ProgramHasLineControlFlow then
            appendLine builder level $"line_{value}: ;"
    | Gosub _
    | OnGosub _ when enableErrorHandling ->
        // Guard the call, but keep the return label outside the try so RETURN can reach it.
        let returnId = nextGosubReturnId ctx
        emitWithErrorHandler ctx builder level currentLine nextLine continueLabelOpt returnText stmtLabel (fun bodyLevel ->
            emitGosubCall ctx builder bodyLevel returnId stmt)
        emitGosubReturnLabel builder level returnId
    | _ when enableErrorHandling && not isFlat ->
        emitWithErrorHandler ctx builder level currentLine nextLine continueLabelOpt returnText stmtLabel emitParts
    | _ -> emitParts level

/// What a variable holds until it is set, as in the interpreter.
let private initialValue = function
    | HirType.String -> "string.Empty"
    | HirType.Float -> "0.0"
    | _ -> "0"

let private initialCell (storage: HirStorage) =
    match storage.Type with
    | Array _ -> ""
    | hirType -> $"{initialValue hirType}, {cellType hirType}"

let private emitStorageDeclarations (ctx: EmitterContext) (builder: StringBuilder) level (storages: HirStorage list) =
    storages
    |> List.iter (fun storage ->
        appendLine builder level $"private static readonly Cell {storageName ctx storage.Symbol} = new Cell({initialCell storage});")

let private emitGlobalRegistration (ctx: EmitterContext) (builder: StringBuilder) level (storages: HirStorage list) =
    storages
    |> List.iter (fun storage ->
        appendLine builder level $"RegisterGlobal(\"{escapeStringLiteral (storageSourceName ctx storage.Symbol)}\", {storageName ctx storage.Symbol});")

// A flat FOR loop keeps its state in a local of the enclosing method; a REPeat loop needs none.
let private emitFlatLoopDeclarations ctx builder level (block: HirBlock) =
    for stmt in statementsIn true block do
        match stmt with
        | For(LoopId id, _, _, _, _, _, _)
        | ForSequence(LoopId id, _, _, _, _) when Set.contains (LoopId id) ctx.FlatLoopIds ->
            appendLine builder level $"ForLoop? __loop{id} = null;"
        | _ -> ()

let private withScope ctx isMain isReentered (block: HirBlock) =
    let hasResumption = ctx.ProgramHasWhenError && (statementsIn false block |> Seq.exists isResumption)
    { ctx with
        IsMain = isMain
        FlatLoopIds = collectFlatLoopIds ctx.ProgramHasWhenError block
        ForLoopIds =
            statementsIn true block
            |> Seq.choose (function For(loopId, _, _, _, _, _, _) | ForSequence(loopId, _, _, _, _) -> Some loopId | _ -> None)
            |> Set.ofSeq
        GosubReturnIds = ResizeArray(if isReentered then [ subroutineRunId ] else [])
        ScopeHasGosubs = isReentered || countGosubSitesInBlock block > 0
        ScopeLines = Set.ofList (collectLineNumbersInBlock block)
        // The main program runs with a routine's variables in force only after an error or a GO TO in the routine.
        FoundByName = (if isMain && not ctx.MainIsReentered then Set.empty else ctx.SharedGlobals)
        FailedStatements = if hasResumption then Some(ResizeArray()) else None }

/// The body of a routine or of the main program. One that is run again for a subroutine is a function of its
/// own, __run, which starts at a line, and what its GO SUBs and FOR loops keep is outside.
let private emitScopeBody ctx builder level isReentered returnText emitReset (block: HirBlock) =
    let gosubReturnCount = countGosubSitesInBlock block + (if isReentered then 1 else 0)
    let lineNumbers = collectLineNumbersInBlock block
    let emitState level =
        if gosubReturnCount > 0 then
            appendLine builder level "var __gosubStack = new Stack<int>();"
        if not ctx.FlatLoopIds.IsEmpty then
            emitFlatLoopDeclarations ctx builder level block
    let emitCode level =
        if ctx.FailedStatements.IsSome then
            appendLine builder level "var __failedStatement = -1;"
        // WHEN ERROR anywhere traps this scope's errors, and goes on in it.
        if isReentered || blockHasLineControlFlow block || ctx.ProgramHasWhenError then
            emitDispatcher ctx builder level (if isReentered then "__startLine" else "null") lineNumbers ctx.EndLine
        if not isReentered then emitReset level
        emitBlock ctx builder level None None None returnText gosubReturnCount lineNumbers ctx.ProgramHasWhenError block
        if gosubReturnCount > 0 || not ctx.IsMain || isReentered then
            appendLine builder level returnText
        emitGosubReturnDispatch ctx builder level gosubReturnCount
        ctx.FailedStatements
        |> Option.iter (fun statements ->
            let emitResume label place =
                appendLine builder level $"{label}: ;"
                appendBlock builder level "switch (__failedStatement)" (fun level ->
                    for statement in statements do
                        let (id, _, _) = statement
                        appendLine builder level $"case {id}: {place statement}"
                    appendLine builder level "default: throw BadLine();")
            emitResume "__continueFailed" (fun (_, _, continueText) -> continueText)
            emitResume "__retryFailed" (fun (_, label, _) -> $"goto {label};"))
    emitState level
    if isReentered then
        emitReset level
        appendBlock builder level "object? __run(int? __startLine)" emitCode
    else
        emitCode level

let private emitStorageReset ctx builder level (storage: HirStorage) =
    match storage.Type with
    | Array elementType ->
        let bounds = storage.Dimensions |> Option.defaultValue [] |> List.map string
        appendLine builder level (emitInvocation "DimensionArray" (storageName ctx storage.Symbol :: cellType elementType :: bounds) + ";")
    | hirType -> appendLine builder level $"{storageName ctx storage.Symbol}.Value = {initialValue hirType};"

let private emitRoutine ctx builder level (routine: HirRoutine) =
    let isReentered = clauseRunsRoutine ctx.Lines routine
    let scope = withScope ctx false isReentered routine.Body
    let ctx =
        { scope with
            EndLine = routine.EndLineNumber
            ReturnType = routine.ReturnType
            OwnVariables = (routine.Parameters |> List.map _.Storage) @ routine.Locals |> List.map _.Symbol |> Set.ofList }
    let parameterText =
        routine.Parameters
        |> List.map (fun parameter -> $"Cell {storageName ctx parameter.Storage.Symbol}")
        |> String.concat ", "

    appendBlock builder level $"private static object? {routineName ctx routine.Symbol}({parameterText})" (fun level ->
        for storage in routine.Locals do
            appendLine builder level $"var {storageName ctx storage.Symbol} = new Cell({initialCell storage});"
        appendLines builder level [
            "using var __frame = PushDynamicFrame(new Dictionary<string, Cell>(StringComparer.OrdinalIgnoreCase)"
            "{" ]
        for storage in (routine.Parameters |> List.map _.Storage) @ routine.Locals do
            appendLine builder (level + 1) $"[\"{escapeStringLiteral storage.Name}\"] = {storageName ctx storage.Symbol},"
        appendLine builder level "});"
        let emitReset level =
            for storage in routine.Locals do
                emitStorageReset ctx builder level storage
        emitScopeBody ctx builder level isReentered "return null;" emitReset routine.Body
        if isReentered then appendLine builder level "return __run(null);")

let private emitDataLayout ctx builder level (program: HirProgram) =
    let ctx = { ctx with FoundByName = ctx.SharedGlobals }
    let renderDataEntry entry =
        match entry.Value with
        | Literal(ConstInt value, _, _) -> string value
        | Literal(ConstFloat value, _, _) -> emitFloatLiteral value
        | Literal(ConstString value, _, _) -> $"\"{escapeStringLiteral value}\""
        // READ works out any other expression, even -3, when it comes to it.
        | expression -> $"(Func<object?>)(() => {emitExpr ctx expression})"

    let dataItems = program.DataEntries |> List.map renderDataEntry |> String.concat ", "
    let restorePoints =
        program.RestorePoints
        |> List.map (fun point ->
            let (DataSlotId slot) = point.Slot
            $"{{ {point.LineNumber}, {slot} }}")
        |> String.concat ", "

    let lines = ctx.Lines |> Array.map string |> String.concat ", "

    appendLines builder level [
        $"private static readonly object?[] __data = new object?[] {{ {dataItems} }};"
        $"private static readonly Dictionary<int, int> __restorePoints = new Dictionary<int, int> {{ {restorePoints} }};"
        $"private static readonly int[] __lines = new int[] {{ {lines} }};" ]

let generateCSharpFromHir className (program: HirProgram) =
    let ctx = buildContext className program
    let mainCtx = withScope ctx true ctx.MainIsReentered program.Main
    let builder = StringBuilder()

    appendLines builder 0 [
        "using System;"
        "using System.Collections.Generic;"
        "using SBGeneratedRuntime;"
        "using static SBGeneratedRuntime.GeneratedRuntime;"
        "" ]
    appendBlock builder 0 $"public static class {ctx.ClassName}" (fun level ->
        if ctx.ProgramHasWhenError then
            appendLines builder level [
                "private static Func<Exception, ErrorAction>? __activeErrorHandler;"
                "private static Func<Exception, ErrorAction>? __activeLevelOneHandler;"
                "private static bool __inErrorHandler;" ]
        if ctx.MainIsReentered then
            appendLine builder level "private static Action<int>? __runSubroutine;"
        emitStorageDeclarations ctx builder level program.Globals
        if not program.Globals.IsEmpty then
            appendLine builder 0 ""
        emitDataLayout ctx builder level program
        appendLine builder 0 ""
        for routine in program.Routines do
            emitRoutine ctx builder level routine
        if not program.Routines.IsEmpty then
            appendLine builder 0 ""
        appendBlock builder level "public static void Main()" (fun level ->
            appendLine builder level "InitializeProgramState(__data, __restorePoints);"
            emitGlobalRegistration ctx builder level program.Globals
            for storage in program.Globals do
                emitStorageReset ctx builder level storage
            let start =
                if ctx.MainIsReentered then
                    emitScopeBody mainCtx builder level true "return null;" ignore program.Main
                    appendLine builder level $"__runSubroutine = line => {{ __gosubStack.Push({subroutineRunId}); if (!ReferenceEquals(RunMain(__run, line), SubroutineReturned)) throw EndOfProgram(); }};"
                    "RunMain(__run, null);"
                else
                    appendBlock builder level "void __run()" (fun level ->
                        emitScopeBody mainCtx builder level false "return;" ignore program.Main)
                    "__run();"
            appendLine builder level $"RunProgram(() => {start.TrimEnd ';'});"))

    builder.ToString()
