module HirCBackend

open System
open System.Globalization
open System.Text

open Types
open HIR

// Temporaries of one C type in the function being emitted: the next one free in this statement, and
// the most that a statement has needed.
type private Temporaries = { Array: string; mutable Next: int; mutable Most: int }

type private EmitterContext = {
    ProgramName: string
    SymbolNames: Map<SymbolId, string>
    StorageNames: Map<SymbolId, string>
    Storages: Map<SymbolId, HirStorage>
    RoutineNames: Map<SymbolId, string>
    RoutineSymbols: Set<SymbolId>
    ReferencedLineNumbers: Set<int>
    ProgramHasLineControlFlow: bool
    // Whether the program has a WHEN ERROR, or a routine that can jump to the main program. Every routine
    // then traps its own errors, so that CONTINUE goes on inside it, and keeps its variables in a frame,
    // which a clause it holds can use, and which lasts when GO TO leaves the routine.
    TrapsErrors: bool
    /// Whether the values of a SELect clause call a function of the program, whose errors are not theirs.
    RangesCallRoutines: bool
    // The lines of the program, and of its main program.
    Lines: int array
    MainLines: Set<int>
    // The global variables whose names routines declare too, and those of them, and of the routine's own
    // variables, that the code being emitted finds by name when it runs.
    SharedGlobals: Set<SymbolId>
    FoundByName: Set<SymbolId>
    NextGosubReturnId: int ref
    NextStatementId: int ref
    NextWhenErrorId: int ref
    // Each statement's line, and the statement that CONTINUE goes on with after an error in it.
    StatementPlaces: System.Collections.Generic.Dictionary<int, int * int>
    // The routine that holds each WHEN ERROR clause, or None for the main program.
    ClauseOwners: System.Collections.Generic.Dictionary<int, SymbolId option>
    ValueTemporaries: Temporaries
    ArgumentTemporaries: Temporaries
    /// Whether the statement being emitted makes strings or holds arrays, which the next one that does frees
    /// before it starts, and whether any statement of the function does.
    MakesTexts: bool ref
    /// For each FOR loop with NEXTs in it, the number of each that is still to be emitted.
    NextPlaces: System.Collections.Generic.Dictionary<LoopId, int list>
    UsesMark: bool ref
    // The scope being emitted: its routine, its lines, and the ids of its GOSUBs' return points.
    Scope: SymbolId option
    ScopeLines: Set<int>
    // For a routine, the line of its END DEFine, and its parameters and LOCals.
    EndLine: int option
    ReturnType: HirType option
    OwnVariables: Set<SymbolId>
    GosubReturnIds: int list
    // The lines of the WHEN ERROR clause being emitted.
    ClauseLines: Set<int> option
}

let private indent level = String.replicate (level * 4) " "

let private appendLine (builder: StringBuilder) level (text: string) =
    builder.Append(indent level).Append(text).AppendLine() |> ignore

let private appendBlankLine (builder: StringBuilder) =
    builder.AppendLine() |> ignore

let private sanitizeIdentifier (value: string) =
    let normalized =
        value
        |> Seq.map (fun ch -> if Char.IsLetterOrDigit ch || ch = '_' then ch else '_')
        |> Seq.toArray
        |> System.String

    if String.IsNullOrWhiteSpace normalized then "_"
    elif Char.IsDigit normalized[0] then "_" + normalized
    else normalized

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

/// The bytes of a string's characters: one for each that a QL has, and UTF-8 for any other.
let private characterBytes (value: string) =
    [| for rune in value.EnumerateRunes() do
           if rune.Value <= 255 then byte rune.Value else yield! Encoding.UTF8.GetBytes(rune.ToString()) |]

let private escapeCString (value: string) =
    let escaped = StringBuilder()
    for value in characterBytes value do
        match char value with
        | '\\' -> escaped.Append "\\\\"
        | '"' -> escaped.Append "\\\""
        | '\r' -> escaped.Append "\\r"
        | '\n' -> escaped.Append "\\n"
        // Two question marks can start a trigraph.
        | '?' when escaped.Length > 0 && escaped[escaped.Length - 1] = '?' -> escaped.Append "\\?"
        | character when character < ' ' || character > '~' -> escaped.Append('\\').Append(Convert.ToString(int value, 8).PadLeft(3, '0'))
        | character -> escaped.Append character
        |> ignore
    escaped.ToString()

/// A string as a Value. A character that is a zero does not end it.
let private stringValue (value: string) =
    if value.Contains '\000' then $"make_text(\"{escapeCString value}\", {(characterBytes value).Length})"
    else $"make_string(\"{escapeCString value}\")"

let rec private collectReferencedLineNumbers lines (block: HirBlock) =
    let targetLines targets =
        targets |> List.choose (tryGetLineNumber >> Option.bind (tryFindLine lines)) |> Set.ofList
    let collectFromStmt = function
        | If(_, thenBlock, elseBlock, _) ->
            let elseLines =
                elseBlock
                |> Option.map (collectReferencedLineNumbers lines)
                |> Option.defaultValue Set.empty
            Set.union (collectReferencedLineNumbers lines thenBlock) elseLines
        | For(_, _, _, _, _, body, _)
        | ForSequence(_, _, _, body, _)
        | Repeat(_, _, body, _) ->
            collectReferencedLineNumbers lines body
        | Goto(target, _)
        | Gosub(target, _) -> targetLines [ target ]
        | OnGoto(_, targets, _)
        | OnGosub(_, targets, _) ->
            targetLines targets
        | Restore(Some target, _) -> targetLines [ target ]
        | _ ->
            Set.empty

    block |> List.fold (fun acc stmt -> Set.union acc (collectFromStmt stmt)) Set.empty

let private collectDeclaredLineNumbers block = Set.ofList (lineNumbersIn block)

let rec private countGosubSitesInBlock (block: HirBlock) =
    block
    |> List.sumBy (function
        | Gosub _ -> 1
        | OnGosub _ -> 1
        | If(_, thenBlock, elseBlock, _) ->
            countGosubSitesInBlock thenBlock
            + (elseBlock |> Option.map countGosubSitesInBlock |> Option.defaultValue 0)
        | WhenError(_, body, _)
        | For(_, _, _, _, _, body, _)
        | ForSequence(_, _, _, body, _)
        | Repeat(_, _, body, _) -> countGosubSitesInBlock body
        | _ -> 0)

let rec private blockHasLineControlFlow (block: HirBlock) =
    block
    |> List.exists (function
        | Goto _
        | Gosub _
        | OnGoto _
        | OnGosub _ -> true
        | If(_, thenBlock, elseBlock, _) ->
            blockHasLineControlFlow thenBlock
            || (elseBlock |> Option.exists blockHasLineControlFlow)
        | For(_, _, _, _, _, body, _)
        | ForSequence(_, _, _, body, _)
        | Repeat(_, _, body, _) -> blockHasLineControlFlow body
        | _ -> false)

let rec private blockHasDynamicLineControlFlow (block: HirBlock) =
    block
    |> List.exists (function
        | Goto(target, _) -> tryGetLineNumber target |> Option.isNone
        | Gosub(target, _) -> tryGetLineNumber target |> Option.isNone
        | OnGoto(_, targets, _)
        | OnGosub(_, targets, _) -> targets |> List.exists (tryGetLineNumber >> Option.isNone)
        | If(_, thenBlock, elseBlock, _) ->
            blockHasDynamicLineControlFlow thenBlock
            || (elseBlock |> Option.exists blockHasDynamicLineControlFlow)
        | For(_, _, _, _, _, body, _)
        | ForSequence(_, _, _, body, _)
        | Repeat(_, _, body, _) -> blockHasDynamicLineControlFlow body
        | _ -> false)

let rec private blockHasWhenError (block: HirBlock) =
    block
    |> List.exists (function
        | WhenError _ -> true
        | If(_, thenBlock, elseBlock, _) ->
            blockHasWhenError thenBlock
            || (elseBlock |> Option.exists blockHasWhenError)
        | For(_, _, _, _, _, body, _)
        | ForSequence(_, _, _, body, _)
        | Repeat(_, _, body, _) -> blockHasWhenError body
        | _ -> false)

/// Whether the values of a SELect clause in the block call a function of the program.
let rec private blockCallsInRange routines (block: HirBlock) =
    let rec calls = function
        | CallFunc(symbol, args, _, _) ->
            Set.contains symbol routines || args |> List.exists (function ValueArg value -> calls value | RefArg _ -> false)
        | ReadArrayElem(_, indexes, _, _) | DynamicReadArrayElem(_, indexes, _, _) -> List.exists calls indexes
        | ReadStringChar(_, inner, _, _) | DynamicReadStringChar(_, inner, _, _) | Unary(_, inner, _, _) -> calls inner
        | Binary(_, left, right, _, _) -> calls left || calls right
        | Literal _ | ReadVar _ | DynamicReadVar _ | Missing _ -> false
    block
    |> List.exists (function
        | If(condition, thenBlock, elseBlock, _) ->
            (match condition with Unary(FalseOnError, values, _, _) -> calls values | _ -> false)
            || blockCallsInRange routines thenBlock
            || (elseBlock |> Option.exists (blockCallsInRange routines))
        | For(_, _, _, _, _, body, _)
        | ForSequence(_, _, _, body, _)
        | Repeat(_, _, body, _) -> blockCallsInRange routines body
        | _ -> false)

let private buildContext programName (program: HirProgram) =
    let lines = programLines program
    let mainLines = collectDeclaredLineNumbers program.Main
    let programHasWhenError =
        blockHasWhenError program.Main
        || (program.Routines |> List.exists (fun routine -> blockHasWhenError routine.Body))
        || (program.Routines |> List.exists (routineCanLeave lines mainLines))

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

    let referencedLineNumbers =
        let restoreLines =
            program.RestorePoints
            |> List.map _.LineNumber
            |> Set.ofList

        let routineLines =
            program.Routines
            |> List.map (fun routine -> collectReferencedLineNumbers lines routine.Body)
            |> List.fold Set.union Set.empty

        let declaredLines =
            collectDeclaredLineNumbers program.Main
            |> Set.union (program.Routines |> List.map (fun routine -> collectDeclaredLineNumbers routine.Body) |> List.fold Set.union Set.empty)

        let dynamicLineTargetsPresent =
            blockHasDynamicLineControlFlow program.Main
            || (program.Routines |> List.exists (fun routine -> blockHasDynamicLineControlFlow routine.Body))

        let whenErrorLines =
            if programHasWhenError then
                declaredLines
            else
                Set.empty

        let dynamicDispatchLines =
            if dynamicLineTargetsPresent then declaredLines
            else Set.empty

        restoreLines
        |> Set.union (collectReferencedLineNumbers lines program.Main)
        |> Set.union routineLines
        |> Set.union whenErrorLines
        |> Set.union dynamicDispatchLines

    { ProgramName = if String.IsNullOrWhiteSpace programName then "generated_program" else sanitizeIdentifier programName
      SymbolNames = program.SymbolNames
      StorageNames = Map.ofList (globals @ routineStorage)
      Storages =
        (program.Globals @ (program.Routines |> List.collect (fun routine -> (routine.Parameters |> List.map _.Storage) @ routine.Locals)))
        |> List.map (fun storage -> storage.Symbol, storage)
        |> Map.ofList
      RoutineNames = Map.ofList routines
      RoutineSymbols = routines |> List.map fst |> Set.ofList
      ReferencedLineNumbers = referencedLineNumbers
      ProgramHasLineControlFlow = programHasLineControlFlow
      NextGosubReturnId = ref 0
      NextStatementId = ref 0
      NextWhenErrorId = ref 0
      TrapsErrors = programHasWhenError
      RangesCallRoutines = not programHasWhenError && program.Main :: (program.Routines |> List.map _.Body) |> List.exists (blockCallsInRange (Set.ofList (List.map fst routines)))
      Lines = lines
      MainLines = mainLines
      SharedGlobals =
        program.Globals
        |> List.filter (fun storage -> Set.contains (normalizeIdentifier storage.Name) (routineVariableNames program))
        |> List.map _.Symbol
        |> Set.ofList
      FoundByName = Set.empty
      StatementPlaces = System.Collections.Generic.Dictionary()
      ClauseOwners = System.Collections.Generic.Dictionary()
      ValueTemporaries = { Array = "__values"; Next = 0; Most = 0 }
      ArgumentTemporaries = { Array = "__arguments"; Next = 0; Most = 0 }
      MakesTexts = ref false
      NextPlaces = System.Collections.Generic.Dictionary()
      UsesMark = ref false
      Scope = None
      ScopeLines = Set.empty
      EndLine = None
      ReturnType = None
      OwnVariables = Set.empty
      GosubReturnIds = []
      ClauseLines = None }

let private nextGosubReturnId ctx =
    let id = !ctx.NextGosubReturnId
    ctx.NextGosubReturnId := id + 1
    id

let private nextStatementId ctx =
    let id = !ctx.NextStatementId
    ctx.NextStatementId := id + 1
    id

let private nextWhenErrorId ctx =
    let id = !ctx.NextWhenErrorId
    ctx.NextWhenErrorId := id + 1
    id

let private storageFieldNameOf ctx symbolId =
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

/// Where the emitted routine keeps its variables: in its frame, when errors are trapped.
let private framePrefix ctx = if ctx.TrapsErrors && ctx.Scope.IsSome then "__f->" else ""

let private storageName ctx symbolId =
    let prefix =
        match Map.tryFind symbolId ctx.Storages with
        | Some { Class = GlobalStorage }
        | None -> ""
        | _ -> framePrefix ctx
    prefix + storageFieldNameOf ctx symbolId

/// A variable's cell. While a routine runs, a name means its variable everywhere, so where that can matter
/// the name finds the cell.
let private storageCellRef ctx symbolId =
    let storage = storageInfo ctx symbolId
    let cell =
        match storage.Class with
        | GlobalStorage -> "&" + storageName ctx symbolId
        | RoutineParameterStorage _ -> storageName ctx symbolId
        | _ -> "&" + storageName ctx symbolId
    if Set.contains symbolId ctx.FoundByName then
        // The routine that declares it may have returned, when its WHEN ERRor clause runs.
        let otherwise = if storage.Class = GlobalStorage then cell else "NULL"
        $"visible_cell(\"{escapeCString storage.Name}\", {otherwise})"
    else
        cell

let private cellValueExpr cellExpr =
    $"({cellExpr})->value"

let private typeTag = function
    | HirType.Int -> "TYPE_INT"
    | HirType.Float -> "TYPE_FLOAT"
    | HirType.String -> "TYPE_STRING"
    | HirType.Void -> "TYPE_NULL"
    | HirType.Array _ -> "TYPE_ARRAY"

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

let private emitCall targetName args =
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

// Functions whose result is their arguments' and that change nothing.
let private isPureFunction name =
    match name with
    | "ABS" | "ACOS" | "ACOT" | "ASIN" | "ATAN" | "CHR$" | "CODE" | "COS" | "COT" | "DEG" | "DIMN" | "EXP" | "FILL$"
    | "INT" | "LEN" | "LN" | "LOG10" | "PI" | "RAD" | "SIN" | "SQRT" | "TAN" -> true
    | _ -> false

let private targetIndexes = function
    | WriteArrayElem(_, indexes, _, _)
    | DynamicWriteArrayElem(_, indexes, _, _) -> indexes
    | WriteStringChar(_, index, _, _)
    | DynamicWriteStringChar(_, index, _, _) -> [ index ]
    | WriteVar _
    | DynamicWriteVar _ -> []

/// Whether an expression calls something that can change a variable, or that gives another result each time.
let rec private hasCall ctx expr =
    match expr with
    | CallFunc(symbolId, args, _, _) ->
        Set.contains symbolId ctx.RoutineSymbols
        || not (isPureFunction ((builtInName ctx symbolId).Trim().ToUpperInvariant()))
        || args |> List.exists (argHasCall ctx)
    | ReadArrayElem(_, indexes, _, _)
    | DynamicReadArrayElem(_, indexes, _, _) -> indexes |> List.exists (hasCall ctx)
    | ReadStringChar(_, inner, _, _)
    | DynamicReadStringChar(_, inner, _, _)
    | Unary(_, inner, _, _) -> hasCall ctx inner
    | Binary(_, lhs, rhs, _, _) -> hasCall ctx lhs || hasCall ctx rhs
    | Literal _
    | ReadVar _
    | DynamicReadVar _
    | Missing _ -> false

and private argHasCall ctx = function
    | ValueArg expr -> hasCall ctx expr
    | RefArg target -> targetIndexes target |> List.exists (hasCall ctx)

// An argument of a C call: its text, whether it is always the same, whether it calls something, and the
// temporaries that can hold it.
type private Operand = {
    Text: string
    /// The same for a temporary, for which a string that is a variable's is copied: the call can change the variable.
    KeptText: unit -> string
    IsFixed: bool
    HasCall: bool
    Temporaries: Temporaries
}

/// Emits a C call of these operands, given in the order in which SuperBASIC works them out. C may take
/// a call's arguments in any order, so where one of them calls something, those up to it are first
/// stored in temporaries, one by one.
let private emitOrdered operands (emit: string list -> string) =
    let isVarying operand = not operand.IsFixed
    let plain () = operands |> List.map _.Text |> emit
    match List.tryFindIndexBack _.HasCall operands, List.tryFindIndexBack isVarying operands with
    | Some lastCall, Some lastVarying when (operands |> List.filter isVarying |> List.length) > 1 ->
        // The last that varies can stay in place, as those before it have been worked out by then.
        let storedCount = if lastCall = lastVarying then lastCall else lastCall + 1
        let stores = ResizeArray()
        let texts =
            operands
            |> List.mapi (fun index operand ->
                if index >= storedCount || operand.IsFixed then
                    operand.Text
                else
                    let pool = operand.Temporaries
                    let temporary = $"{pool.Array}[{pool.Next}]"
                    pool.Next <- pool.Next + 1
                    pool.Most <- max pool.Most pool.Next
                    stores.Add $"{temporary} = {operand.KeptText ()}"
                    temporary)
        let storesText = String.concat ", " stores
        $"({storesText}, {emit texts})"
    | _ -> plain ()

/// Notes that the statement being emitted makes strings, or holds an array.
let private makesTexts ctx text =
    ctx.MakesTexts.Value <- true
    text

let private keptValue ctx expr text =
    match exprType expr, expr with
    | (HirType.Int | HirType.Float), _
    | _, Literal _ -> text
    | _ -> makesTexts ctx $"keep_value({text})"

let private dynamicCell name = emitCall "lookup_dynamic_cell" [ $"\"{escapeCString name}\"" ]

/// A slice that is read: as the subscripts of a variable, or as a value's text and range.
let private (|ReadsSlice|_|) ctx expr =
    match expr with
    | CallFunc(symbolId, args, _, _) when not (Set.contains symbolId ctx.RoutineSymbols) ->
        tryReadSlice (builtInName ctx) symbolId args
        |> Option.map (fun (text, start, finish) ->
            match trySliceSubscripts text start finish with
            | Some slice -> Choice1Of2 slice
            | None -> Choice2Of2(text, Binary(SliceRange, start, finish, HirType.String, hirExprPosition start)))
    | _ -> None

let rec private emitTargetCellRef ctx target =
    let element cell indexes =
        emitOrdered (operands ctx indexes) (fun texts -> makesTexts ctx (emitCall "get_array_cell" (cell :: string (List.length indexes) :: texts)))
    match target with
    | WriteVar(symbolId, _, _) -> storageCellRef ctx symbolId
    | WriteArrayElem(symbolId, indexes, _, _) -> element (storageCellRef ctx symbolId) indexes
    | WriteStringChar(_, _, _, _) ->
        failwith "String character targets cannot be lowered to Cell* references in the C backend."
    | DynamicWriteVar(name, _, _) -> dynamicCell name
    | DynamicWriteArrayElem(name, indexes, _, _) -> element (dynamicCell name) indexes
    | DynamicWriteStringChar(_, _, _, _) ->
        failwith "Dynamic string character targets cannot be lowered to Cell* references in the C backend."

and private operand ctx expr =
    let text = emitExpr ctx expr
    { Text = text
      KeptText = fun () -> keptValue ctx expr text
      IsFixed = (match expr with Literal _ | Missing _ -> true | _ -> false)
      HasCall = hasCall ctx expr
      Temporaries = ctx.ValueTemporaries }

and private operands ctx exprs = exprs |> List.map (operand ctx)

/// An argument that the run-time reads when all of them have been worked out. An element's subscripts are worked out
/// in their turn.
and private placeOperand ctx target =
    let place text isVarying indexes =
        { Text = text
          KeptText = fun () -> makesTexts ctx $"keep_value({text})"
          IsFixed = not isVarying
          HasCall = List.exists (hasCall ctx) indexes
          Temporaries = ctx.ValueTemporaries }
    let element cell indexes =
        let text = emitOrdered (operands ctx indexes) (fun texts -> makesTexts ctx (emitCall "get_array_place" (cell :: string (List.length indexes) :: texts)))
        place text true indexes
    let character cell index =
        match index with
        | Binary(SliceRange, _, _, _, _) -> element cell [ index ]
        | _ -> place (makesTexts ctx (emitCall "get_character_place" [ cell; emitExpr ctx index ])) true [ index ]
    match target with
    | WriteArrayElem(symbolId, indexes, _, _) -> element (storageCellRef ctx symbolId) indexes
    | DynamicWriteArrayElem(name, indexes, _, _) -> element (dynamicCell name) indexes
    | WriteStringChar(symbolId, index, _, _) -> character (storageCellRef ctx symbolId) index
    | DynamicWriteStringChar(name, index, _, _) -> character (dynamicCell name) index
    | _ -> place (emitCall "make_place" [ emitTargetCellRef ctx target ]) false []

/// The arguments of a built-in, which reads those that are names last.
and private argumentOperands ctx exprs =
    let isLast = readsNamesLast (fun symbolId -> Set.contains symbolId ctx.RoutineSymbols) exprs
    exprs
    |> List.map (fun expr ->
        match tryTarget (withoutSeparator expr) with
        | Some target when isLast -> placeOperand ctx target
        | _ -> operand ctx expr)

and private routineCallOperand ctx arg =
    let text, keptText =
        match arg with
        | ValueArg expr ->
            let expr = asQlArgument expr
            let value = emitExpr ctx expr
            emitCall "make_value_arg" [ value ], fun () -> emitCall "make_value_arg" [ keptValue ctx expr value ]
        | RefArg(WriteStringChar(_, _, _, _))
        | RefArg(DynamicWriteStringChar(_, _, _, _)) ->
            let invalid = "make_invalid_ref_arg(\"String character targets cannot be used as by-reference storage locations.\")"
            invalid, fun () -> invalid
        | RefArg target ->
            let reference = emitCall "make_ref_arg" [ emitTargetCellRef ctx target ]
            reference, fun () -> reference
    { Text = text
      KeptText = keptText
      IsFixed = (match arg with ValueArg(Literal _ | Missing _) -> true | ValueArg _ -> false | RefArg target -> targetIndexes target |> List.isEmpty)
      HasCall = argHasCall ctx arg
      Temporaries = ctx.ArgumentTemporaries }

and private builtInFunctionOperands ctx symbolId args =
    let normalizedName = (builtInName ctx symbolId).Trim().ToUpperInvariant()
    match normalizedName, args |> withoutArgSeparators |> argumentValues with
    | "RND", [ Binary(SliceRange, lhs, rhs, _, _) ] -> argumentOperands ctx [ lhs; rhs ]
    | ("INKEY$" | "INKEY"), Unary(Hash, channel, _, _) :: others ->
        let channel = operand ctx channel
        { channel with Text = $"make_channel({channel.Text})"; KeptText = fun () -> $"make_channel({channel.Text})" }
        :: argumentOperands ctx others
    | _, args -> argumentOperands ctx args

/// DIMN, which is given the cell of the array: one that a parameter stands for, a calling routine's, or a part.
and private emitDimension ctx array dimension =
    let cell =
        match array with
        | RefArg target -> Some(emitTargetCellRef ctx target)
        | ValueArg(ReadVar(symbolId, _, _)) -> Some(storageCellRef ctx symbolId)
        | ValueArg(DynamicReadVar(name, _, _)) -> Some(dynamicCell name)
        | ValueArg(ReadArrayElem(symbolId, indexes, hirType, pos)) -> Some(emitTargetCellRef ctx (WriteArrayElem(symbolId, indexes, hirType, pos)))
        | ValueArg(DynamicReadArrayElem(name, indexes, hirType, pos)) -> Some(emitTargetCellRef ctx (DynamicWriteArrayElem(name, indexes, hirType, pos)))
        | _ -> None
    let dimension =
        match dimension with
        | Some(ValueArg dimension) -> $"as_int({emitExpr ctx dimension})"
        | _ -> "1"
    match cell with
    | Some cell -> emitCall "get_dimension" [ cell; dimension ]
    | None -> "make_int(0)"

and private emitExpr ctx expr =
    let elementValue cell indexes =
        emitOrdered (operands ctx indexes) (fun texts -> makesTexts ctx (emitCall "get_array_value" (cell :: string (List.length indexes) :: texts)))
    let characterValue cell index =
        match index with
        | Binary(SliceRange, _, _, _, _) -> elementValue cell [ index ]
        | _ -> emitCall "get_string_char_value" [ cell; $"as_int({emitExpr ctx index})" ]
    match expr with
    | Missing _ -> "make_null()"
    | Literal(ConstInt value, _, _) -> $"make_int({value})"
    | Literal(ConstFloat value, _, _) ->
        let rendered = value.ToString("G17", CultureInfo.InvariantCulture)
        $"make_float({rendered})"
    | Literal(ConstString value, _, _) -> stringValue value
    | ReadVar(symbolId, _, _) -> cellValueExpr (storageCellRef ctx symbolId)
    | ReadArrayElem(symbolId, indexes, _, _) -> elementValue (storageCellRef ctx symbolId) indexes
    | ReadStringChar(symbolId, index, _, _) -> characterValue (storageCellRef ctx symbolId) index
    | DynamicReadVar(name, _, _) -> cellValueExpr (dynamicCell name)
    | DynamicReadArrayElem(name, indexes, _, _) -> elementValue (dynamicCell name) indexes
    | DynamicReadStringChar(name, index, _, _) -> characterValue (dynamicCell name) index
    | Unary(op, inner, _, _) ->
        let value = emitExpr ctx inner
        match op with
        | Identity
        | Hash
        | FollowedBy _
        | Brackets
        | FalseOnError -> value // emitIf sees to its errors.
        | Negate -> $"negate_value({value})"
        // HIR's Bitwise operators are SuperBASIC's NOT, AND, OR and XOR, which are logical.
        | BitwiseNot -> $"logical_not_value({value})"
        | IntegerNot -> $"bitwise_not_value({value})"
        | UnaryUnknown name -> $"unsupported_unary(\"{escapeCString name}\", {value})"
    | Binary(OrElse, lhs, rhs, _, _) -> $"make_int(is_true({emitExpr ctx lhs}) || is_true({emitExpr ctx rhs}))"
    | Binary(AndAlso, lhs, rhs, _, _) -> $"make_int(is_true({emitExpr ctx lhs}) && is_true({emitExpr ctx rhs}))"
    | Binary(op, lhs, rhs, _, _) ->
        let name, firstArguments =
            match op with
            | Add -> "add_value", []
            | Subtract -> "subtract_value", []
            | Multiply -> "multiply_value", []
            | Divide -> "divide_value", []
            | Power -> "power_value", []
            | Concat -> "concat_value", []
            | IntegerDivide -> "integer_divide_value", []
            | Modulo -> "modulo_value", []
            | BitwiseAnd
            | AndAlso -> "logical_and_value", []
            | IntegerAnd -> "bitwise_and_value", []
            | BitwiseOr
            | OrElse -> "logical_or_value", []
            | IntegerOr -> "bitwise_or_value", []
            | BitwiseXor -> "logical_xor_value", []
            | IntegerXor -> "bitwise_xor_value", []
            | Equal -> "compare_equal", []
            | AlmostEqual -> "compare_almost_equal", []
            | NotEqual -> "compare_not_equal", []
            | LessThan -> "compare_less_than", []
            | LessThanOrEqual -> "compare_less_than_or_equal", []
            | GreaterThan -> "compare_greater_than", []
            | GreaterThanOrEqual -> "compare_greater_than_or_equal", []
            | Instr -> "instr_value", []
            | SliceRange -> "slice_range_value", []
            | BinaryUnknown name -> "unsupported_binary", [ $"\"{escapeCString name}\"" ]
        if op = Concat then ctx.MakesTexts.Value <- true
        emitOrdered (operands ctx [ lhs; rhs ]) (fun texts -> emitCall name (firstArguments @ texts))
    | ReadsSlice ctx (Choice1Of2 slice) -> emitExpr ctx slice
    | ReadsSlice ctx (Choice2Of2(text, range)) ->
        emitOrdered (operands ctx [ text; range ]) (fun texts -> makesTexts ctx (emitCall "get_slice" texts))
    | CallFunc(symbolId, args, _, _) when Set.contains symbolId ctx.RoutineSymbols -> emitRoutineCall ctx symbolId args
    | CallFunc(symbolId, array :: others, _, _) when String.Equals(builtInName ctx symbolId, "DIMN", StringComparison.OrdinalIgnoreCase) ->
        emitDimension ctx array (List.tryHead others)
    | CallFunc(symbolId, args, _, _) ->
        let args = builtInFunctionOperands ctx symbolId args
        ctx.MakesTexts.Value <- true
        emitOrdered args (fun texts ->
            emitCall "invoke_builtin_function" ($"\"{escapeCString (builtInName ctx symbolId)}\"" :: string args.Length :: texts))

and private emitRoutineCall ctx symbolId args =
    ctx.MakesTexts.Value <- true
    emitOrdered (args |> List.map (routineCallOperand ctx)) (emitCall (routineName ctx symbolId))

let private isParameter ctx symbolId =
    match (storageInfo ctx symbolId).Class with
    | RoutineParameterStorage _ -> true
    | _ -> false

/// Whether a target is a variable whose type its name tells. One that is found by its name when the program runs,
/// and a parameter, which can stand for another variable, give what is assigned their own type.
let private isTyped ctx = function
    | WriteVar(symbolId, (HirType.Int | HirType.Float | HirType.String), _) ->
        not (Set.contains symbolId ctx.FoundByName)
        && not (isParameter ctx symbolId)
    | _ -> false

// The subscripts of the target are worked out before the value.
let private emitTargetWriteValue ctx target sourceType value =
    let withIndexes indexes emit =
        let count = List.length indexes
        emitOrdered (operands ctx indexes @ [ value ]) (fun texts -> makesTexts ctx (emit (List.take count texts) (List.last texts))) + ";"
    let sliceWrite cell elementIndexes start finish =
        withIndexes (elementIndexes @ [ start; finish ]) (fun texts value ->
            let element, bounds = List.splitAt (List.length elementIndexes) texts
            let element =
                if element.IsEmpty then cell
                else emitCall "get_array_cell" (cell :: string element.Length :: element)
            emitCall "set_string_slice" (element :: bounds @ [ value ]))
    let elementWrite cell indexes =
        withIndexes indexes (fun texts value -> emitCall "set_array_value" (cell :: value :: string texts.Length :: texts))
    let characterWrite cell index =
        withIndexes [ index ] (fun texts value -> emitCall "set_string_char_value" [ cell; $"as_int({texts.Head})"; value ])
    match target with
    | WriteArrayElem(symbolId, SliceSubscripts(elementIndexes, start, finish), _, _) ->
        sliceWrite (storageCellRef ctx symbolId) elementIndexes start finish
    | WriteStringChar(symbolId, Binary(SliceRange, start, finish, _, _), _, _) ->
        sliceWrite (storageCellRef ctx symbolId) [] start finish
    | DynamicWriteArrayElem(name, SliceSubscripts(elementIndexes, start, finish), _, _) ->
        sliceWrite (dynamicCell name) elementIndexes start finish
    | DynamicWriteStringChar(name, Binary(SliceRange, start, finish, _, _), _, _) -> sliceWrite (dynamicCell name) [] start finish
    | WriteVar(_, HirType.String, _) when isTyped ctx target -> emitCall "store_string" [ emitTargetCellRef ctx target; value.Text ] + ";"
    | WriteVar _ when isTyped ctx target ->
        let converted =
            if targetType target = sourceType then value.Text
            else emitCall "coerce_assignment_value" [ typeTag (targetType target); value.Text ]
        $"{cellValueExpr (emitTargetCellRef ctx target)} = {converted};"
    | WriteVar _
    | DynamicWriteVar _ -> emitCall "store_value" [ emitTargetCellRef ctx target; value.Text ] + ";"
    | WriteArrayElem(symbolId, indexes, _, _) -> elementWrite (storageCellRef ctx symbolId) indexes
    | DynamicWriteArrayElem(name, indexes, _, _) -> elementWrite (dynamicCell name) indexes
    | WriteStringChar(symbolId, index, _, _) -> characterWrite (storageCellRef ctx symbolId) index
    | DynamicWriteStringChar(name, index, _, _) -> characterWrite (dynamicCell name) index

/// The type that INPUT and GET read for a target. That of an array's element is known, even when the element is one
/// of an array that a parameter stands for, as it converts what it is given.
let private readType ctx target =
    match target with
    | _ when isTyped ctx target -> typeTag (targetType target)
    | WriteVar _
    | DynamicWriteVar _ -> $"input_type({emitTargetCellRef ctx target})"
    | _ -> typeTag HirType.String

/// A value that the run-time reads, for INPUT and READ.
let private readOperand ctx text = { Text = text; KeptText = (fun () -> text); IsFixed = false; HasCall = false; Temporaries = ctx.ValueTemporaries }

let private emitTargetWrite ctx target value =
    // An integer expression such as a% + b% can be too large for an integer variable, so it is
    // converted like a float, which checks its range.
    let sourceType =
        match targetType target, value with
        | HirType.Int, Literal(ConstInt value, _, _) when value >= -32768 && value <= 32767 -> HirType.Int
        | HirType.Int, _ -> HirType.Float
        | _ -> exprType value
    emitTargetWriteValue ctx target sourceType (operand ctx value)

// A clause returns how it ended to the scope that had the error, which acts on it.
let private retryAction = 1
let private continueAction = 2
let private goToAction = 3
let private returnAction = 4

// What run_main is given besides a clause's number: to run the program, or a subroutine for a routine.
let private runProgram = -1
let private runSubroutine = -2
// Where the RETurn of such a subroutine goes: back to the routine.
let private subroutineReturnId = -1

let private frameArgument ctx = if ctx.Scope.IsSome then "__f" else "NULL"

let private badLine = "sb_raise_error(-21, \"ERR_BL\", \"Bad line of Basic\");"

let private leaveClause (line: string) = $"{{ sb_resume_line = {line}; __action = {goToAction}; goto __clause_done; }}"

/// GO TO's jump. One that leaves a WHEN ERROR clause goes on in the scope that had the error, or from there.
/// No target is the C variable line, when it is none of those that a switch lists.
let private emitGotoJump ctx target =
    let inClause line = ctx.ClauseLines |> Option.forall (Set.contains line)
    match target with
    | Some EndOfProgram -> "exit(0);"
    | Some(ScopeLine line) when inClause line -> $"goto line_{line};"
    | Some(ScopeLine line) when ctx.Scope.IsSome -> $"if (sb_error_is_in(__f)) {leaveClause (string line)} goto line_{line};"
    | Some(ScopeLine line | EndOfRoutine line | MainLine line | OtherLine line) when ctx.ClauseLines.IsSome -> leaveClause (string line)
    | None when ctx.ClauseLines.IsSome -> leaveClause "line"
    | Some(EndOfRoutine _) -> "goto sb_exit;"
    | Some(MainLine line) -> $"sb_jump_to_main({line});"
    | Some(ScopeLine _ | OtherLine _)
    | None -> badLine

/// GO SUB's jump. A routine's subroutine in the main program runs as a call.
let private emitGosubJump returnId ctx target =
    match target with
    | Some EndOfProgram -> "exit(0);"
    | Some(ScopeLine line) -> $"sb_push_gosub(&{framePrefix ctx}__gosub, {returnId}); goto line_{line};"
    | Some(EndOfRoutine _) -> "goto sb_exit;"
    | Some(MainLine line) -> $"sb_resume_line = {line}; run_main({runSubroutine}); goto __gosub_return_{returnId};"
    | Some(OtherLine _)
    | None -> badLine

let private emitClauseExit ctx builder level action =
    appendLine builder level $"__action = {action};"
    appendLine builder level "goto __clause_done;"

let rec private emitBlock ctx builder level currentLine (block: HirBlock) =
    let ids = block |> List.map (fun _ -> nextStatementId ctx)
    let makesTexts = ctx.MakesTexts.Value
    // The end of the block, where CONTINUE goes after an error in its last statement.
    let endId = if ctx.TrapsErrors then nextStatementId ctx else 0
    let mutable line = currentLine
    // An error in a part of a statement is one in its first part, before which RETRY starts.
    let mutable statement = None
    for id, nextId, stmt in List.zip3 ids (List.tail (ids @ [ endId ])) block do
        match stmt with
        | LineNumber(value, _)
        | SourceLine(value, _) -> line <- value
        | _ -> ()
        if ctx.TrapsErrors then
            ctx.StatementPlaces[id] <- (line, nextId)
            match statement, stmt with
            | Some(firstId, first), _ when arePartsOfOne first stmt ->
                ctx.StatementPlaces[firstId] <- (line, nextId)
                appendLine builder level $"stmt_{id}: ;"
            | _, (LineNumber _ | SourceLine _) -> appendLine builder level $"stmt_{id}: ;"
            | _ ->
                statement <- Some(id, stmt)
                appendLine builder level $"stmt_{id}: __stmt = {id};"
        ctx.ValueTemporaries.Next <- 0
        ctx.ArgumentTemporaries.Next <- 0
        ctx.MakesTexts.Value <- false
        let text = StringBuilder()
        emitStmt ctx text level id line stmt
        // What a statement makes is freed when another one starts to make something.
        if ctx.MakesTexts.Value then
            ctx.UsesMark.Value <- true
            appendLine builder level "sb_free_texts(__mark);"
        builder.Append(text) |> ignore
    ctx.MakesTexts.Value <- makesTexts
    if ctx.TrapsErrors then
        ctx.StatementPlaces[endId] <- (line, endId)
        appendLine builder level $"stmt_{endId}: ;"

// CONTINUE after an error in the line that starts a block goes on in the block, as on the QL.
and private continueInBlock ctx id line =
    if ctx.TrapsErrors then
        ctx.StatementPlaces[id] <- (line, ctx.NextStatementId.Value)

and private emitIf ctx builder level id line condition thenBlock elseBlock =
    match condition with
    | Unary(FalseOnError, condition, _, _) ->
        appendLine builder level "{"
        appendLine builder (level + 1) "jmp_buf range_error;"
        appendLine builder (level + 1) "volatile int matches = 0;"
        appendLine builder (level + 1) "sb_begin_range(&range_error);"
        appendLine builder (level + 1) $"if (setjmp(range_error) == 0) matches = is_true({emitExpr ctx condition});"
        appendLine builder (level + 1) "sb_pop_error_frame();"
        emitBranches ctx builder (level + 1) id line "matches" thenBlock elseBlock
        appendLine builder level "}"
    | _ -> emitBranches ctx builder level id line $"is_true({emitExpr ctx condition})" thenBlock elseBlock

and private emitBranches ctx builder level id line condition thenBlock elseBlock =
    appendLine builder level $"if ({condition})"
    continueInBlock ctx id line
    appendLine builder level "{"
    emitBlock ctx builder (level + 1) line thenBlock
    appendLine builder level "}"
    match elseBlock with
    | Some branch ->
        appendLine builder level "else"
        appendLine builder level "{"
        emitBlock ctx builder (level + 1) line branch
        appendLine builder level "}"
    | None -> ()

// As on the QL, a loop's values are worked out when it comes to them, and a range's start is in the variable
// before its end and step are. After an error the loop's end works out the same item again.
// The loop's state belongs to the scope, not to the block, because GO SUB and GO TO can leave the block
// and come back.
and private emitFor ctx builder level id line loopId symbolId (items: HirForItem list) body =
    let (LoopId number) = loopId
    let loop = $"{framePrefix ctx}loop_{number}"
    let isInteger = if (Map.find symbolId ctx.Storages).Name.EndsWith '%' then 1 else 0
    let onParameter = if isParameter ctx symbolId then 1 else 0
    appendLine builder level $"{loop} = new_for_loop({storageCellRef ctx symbolId}, {isInteger}, {number}, {items.Length}, {onParameter});"
    appendLine builder level "while (1)"
    appendLine builder level "{"
    appendLine builder (level + 1) $"if (!next_in_for_range(&{loop})) switch ({loop}.item)"
    appendLine builder (level + 1) "{"
    items
    |> List.iteri (fun index item ->
        match item with
        | ForValue value -> appendLine builder (level + 1) $"case {index}: take_for_value(&{loop}, {emitExpr ctx value}); break;"
        | ForRange(start, finish, step) ->
            appendLine builder (level + 1) $"case {index}: start_for_range(&{loop}, {emitExpr ctx start});"
            appendLine builder (level + 2) $"end_for_range(&{loop}, {emitExpr ctx finish});"
            appendLine builder (level + 2) $"if (step_for_range(&{loop}, {emitExpr ctx step})) break; /* or go on */")
    // After the last pass the program goes on behind the NEXT that ended it.
    let nextCount = body |> statementsIn true |> Seq.filter (function Next(id, _) -> id = loopId | _ -> false) |> Seq.length
    if nextCount > 0 then
        ctx.NextPlaces[loopId] <- [ 1 .. nextCount ]
        appendLine builder (level + 1) $"default: switch (take_for_next(&{loop}))"
        appendLine builder (level + 1) "{"
        for place in 1 .. nextCount do
            appendLine builder (level + 2) $"case {place}: goto loop_{number}_after_{place};"
        appendLine builder (level + 1) "}"
        appendLine builder (level + 1) $"goto loop_{number}_exit;"
    else
        appendLine builder (level + 1) $"default: goto loop_{number}_exit;"
    appendLine builder (level + 1) "}"
    let passId, nextAfter = if ctx.TrapsErrors then (nextStatementId ctx, snd ctx.StatementPlaces[id]) else (0, 0)
    continueInBlock ctx id line
    emitBlock ctx builder (level + 1) line body
    appendLine builder (level + 1) $"loop_{number}_next: ;"
    if ctx.TrapsErrors then
        // The loop's end is a statement of its own, and CONTINUE goes on after the loop from there.
        ctx.StatementPlaces[passId] <- (endLineOf line body, nextAfter)
        appendLine builder (level + 1) $"stmt_{passId}: __stmt = {passId};"
    appendLine builder level "}"
    appendLine builder level $"loop_{number}_exit: ;"

and private emitRepeat ctx builder level line loopId body =
    let (LoopId id) = loopId
    appendLine builder level "while (1)"
    appendLine builder level "{"
    emitBlock ctx builder (level + 1) line body
    appendLine builder (level + 1) $"loop_{id}_next: ;"
    appendLine builder level "}"
    appendLine builder level $"loop_{id}_exit: ;"

/// Jumps to a line, which if it does not exist means the next one that does.
and private emitJump ctx builder level (jump: EmitterContext -> JumpTarget option -> string) target =
    let jumpTo target = jump ctx (Some target)
    match tryGetLineNumber target with
    | Some line -> appendLine builder level (jumpTo (jumpTarget ctx.Lines ctx.MainLines ctx.ScopeLines ctx.EndLine line))
    | None ->
        appendLine builder level "{"
        appendLine builder (level + 1) $"int line = sb_find_line(as_integer({emitExpr ctx target}));"
        appendLine builder (level + 1) "switch (line)"
        appendLine builder (level + 1) "{"
        for line in ctx.ScopeLines do
            appendLine builder (level + 2) $"case {line}: {jumpTo (ScopeLine line)}"
        ctx.EndLine |> Option.iter (fun line -> appendLine builder (level + 2) $"case {line}: {jumpTo (EndOfRoutine line)}")
        if ctx.Scope.IsSome then
            for line in ctx.MainLines do
                appendLine builder (level + 2) $"case {line}: {jumpTo (MainLine line)}"
        appendLine builder (level + 2) $"default: {jump ctx None}"
        appendLine builder (level + 1) "}"
        appendLine builder level "}"

/// ON GO TO and ON GO SUB. As on the QL, the lines of the list are worked out in order, and only as far as the
/// one chosen.
and private emitOnJump ctx builder level jump selector targets =
    appendLine builder level "{"
    appendLine builder (level + 1) $"int chosen = as_integer({emitExpr ctx selector});"
    targets
    |> List.iteri (fun index target ->
        if (tryGetLineNumber target).IsNone then
            appendLine builder (level + 1) $"if (chosen > {index + 1}) as_integer({emitExpr ctx target});")
    appendLine builder (level + 1) "switch (chosen)"
    appendLine builder (level + 1) "{"
    targets
    |> List.iteri (fun index target ->
        appendLine builder (level + 2) $"case {index + 1}:"
        emitJump ctx builder (level + 3) jump target
        if (tryGetLineNumber target).IsNone then appendLine builder (level + 3) "break;")
    appendLine builder (level + 2) "default: sb_raise_error(-4, \"ERR_OR\", \"Out of range\");"
    appendLine builder (level + 1) "}"
    appendLine builder level "}"

/// Emits a GO SUB or ON GO SUB, given what emits its jump, and the place where RETurn comes back to.
and private emitGosub ctx builder level emit =
    let returnId = nextGosubReturnId ctx
    emit (emitGosubJump returnId)
    appendLine builder level $"__gosub_return_{returnId}: ;"

/// Leaves the routine. In a WHEN ERROR clause that is for the scope that had the error to do.
and private emitScopeExit ctx builder level =
    if ctx.ClauseLines.IsSome then
        appendLine builder level $"__action = {returnAction}; goto __clause_done;"
    elif ctx.Scope.IsNone then
        appendLine builder level "sb_raise_error(-7, \"ERR_NF\", \"Not found\");"
    else
        appendLine builder level "goto sb_exit;"

and private emitBareReturnDispatch ctx builder level =
    if not ctx.GosubReturnIds.IsEmpty then
        let stack = $"{framePrefix ctx}__gosub"
        // A clause's RETurn ends its own GO SUBs only.
        let start = if ctx.ClauseLines.IsSome then "__clause_gosubs" else "0"
        appendLine builder level $"if ({stack}.count > {start}) switch (sb_pop_gosub(&{stack}))"
        appendLine builder level "{"
        ctx.GosubReturnIds
        |> List.iter (fun id ->
            let place = if id = subroutineReturnId then "__clause_done" else $"__gosub_return_{id}"
            appendLine builder (level + 1) $"case {id}: goto {place};")
        appendLine builder level "}"
    emitScopeExit ctx builder level

and private emitStmt ctx builder level id currentLine stmt =
    match stmt with
    | Assign(target, value, _) ->
        appendLine builder level (emitTargetWrite ctx target value)
    | ProcCall(symbolId, _, args, _) ->
        appendLine builder level (emitRoutineCall ctx symbolId args + ";")
    | BuiltInCall(NamedBuiltIn("RETRY" | "CONTINUE" as name), _, _, _) when not ctx.TrapsErrors ->
        appendLine builder level $"runtime_not_supported(\"{name} requires WHEN ERROR in generated C backend.\");"
    | BuiltInCall(NamedBuiltIn("RETRY" | "CONTINUE" as name), _, args, _) ->
        match args with
        | head :: _ -> appendLine builder level $"sb_resume_line = sb_find_line(as_integer({emitExpr ctx head}));"
        | [] -> appendLine builder level "sb_resume_line = 0;"
        let action = if name = "RETRY" then retryAction else continueAction
        if ctx.ClauseLines.IsNone then
            // A clause left by GO TO goes on running until here.
            appendLine builder level $"if (sb_clause_was_left({frameArgument ctx}))"
            appendLine builder level "{"
            appendLine builder (level + 1) $"__action = {action}; __stmt = sb_error_statement; goto __resume;"
            appendLine builder level "}"
            appendLine builder level $"if (__clause < 0) runtime_not_supported(\"{name} is only for a WHEN ERROR clause.\");"
        emitClauseExit ctx builder level action
    // STOP ends the program from a routine or a clause too.
    | BuiltInCall(NamedBuiltIn "STOP", _, _, _) ->
        appendLine builder level "exit(0);"
    | ReadsFile(transfer, targets) ->
        ctx.MakesTexts.Value <- true
        appendLine builder level "{"
        let returnsPosition = transfer.Place.IsSome
        if returnsPosition then appendLine builder (level + 1) "Value position;"
        let start =
            emitOrdered (fileTransferOperands ctx transfer []) (function
                | [ channel; position ] when returnsPosition -> emitCall "start_file_transfer" [ channel; $"position = {position}" ]
                | texts -> emitCall "start_file_transfer" texts)
        appendLine builder (level + 1) $"int file_id = {start};"
        let reader = if transfer.IsBytes then "get_byte_from_file" else "get_from_file"
        let getCharacter cell index = $"get_character_from_file(file_id, {cell}, {emitExpr ctx index}, {if transfer.IsBytes then 1 else 0});"
        for target in targets do
            let text =
                match target with
                | WriteStringChar(symbolId, index, _, _) -> getCharacter (storageCellRef ctx symbolId) index
                | DynamicWriteStringChar(name, index, _, _) -> getCharacter (dynamicCell name) index
                | _ ->
                    let itemType =
                        match target with
                        | WriteArrayElem(symbolId, _, (HirType.Int | HirType.Float as hirType), _) when not (isParameter ctx symbolId) -> typeTag hirType
                        | WriteArrayElem _
                        | DynamicWriteArrayElem _ -> $"input_type({emitTargetCellRef ctx target})"
                        | _ -> readType ctx target
                    let sourceType = if transfer.IsBytes then HirType.Void else targetType target
                    emitTargetWriteValue ctx target sourceType (readOperand ctx $"{reader}(file_id, {itemType})")
            appendLine builder (level + 1) text
        if returnsPosition then appendLine builder (level + 1) "return_file_position(file_id, position);"
        appendLine builder level "}"
    | WritesFile(transfer, values) ->
        ctx.MakesTexts.Value <- true
        let writer = if transfer.IsBytes then "put_bytes_to_file" else "put_to_file"
        let write texts = emitCall writer (List.take 2 texts @ string values.Length :: List.skip 2 texts)
        appendLine builder level (emitOrdered (fileTransferOperands ctx transfer values) write + ";")
    // REFERENCE has done its work in the routine's parameters.
    | BuiltInCall(Reference, _, _, _) -> ()
    | BuiltInCall(kind, channel, args, _) ->
        let args = withoutSeparators args
        let args =
            match kind with
            | NamedBuiltIn name when flattensRangeArguments name -> flattenRangeArguments args
            | _ -> args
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
        ctx.MakesTexts.Value <- true
        let call =
            emitOrdered (channelArguments ctx channel args) (fun texts ->
                emitCall "execute_builtin_statement" ($"\"{escapeCString kindName}\"" :: texts.Head :: string args.Length :: texts.Tail))
        appendLine builder level (call + ";")
    | Input(channel, prompts, targets, _) ->
        let hasVariables = if targets.IsEmpty then 0 else 1
        let call =
            emitOrdered (channelArguments ctx channel prompts) (fun texts ->
                emitCall "execute_input" (texts.Head :: string hasVariables :: string prompts.Length :: texts.Tail))
        appendLine builder level (call + ";")
        // Each variable takes a line of its own. A parameter is what its argument is.
        ctx.MakesTexts.Value <- true
        for target in targets do
            appendLine builder level (emitTargetWriteValue ctx target (targetType target) (readOperand ctx $"read_input_value({readType ctx target})"))
    | WhenError(trapLevel, body, _) ->
        let clauseId = nextWhenErrorId ctx
        ctx.ClauseOwners[clauseId] <- ctx.Scope
        let clauseLines = collectDeclaredLineNumbers body
        appendLine builder level $"sb_set_when_error({trapLevel}, {clauseId}, {frameArgument ctx});"
        appendLine builder level $"goto __when_error_after_{clauseId};"
        appendLine builder level $"__when_error_{clauseId}: ;"
        if not ctx.GosubReturnIds.IsEmpty then
            appendLine builder level $"__clause_gosubs = {framePrefix ctx}__gosub.count;"
        let clauseCtx = { ctx with ClauseLines = Some clauseLines; FoundByName = Set.union ctx.FoundByName ctx.OwnVariables }
        emitBlock clauseCtx builder level currentLine body
        // END WHEN does what CONTINUE does. Turbo's END_WHEN passes a WHEN_ERROR 1 error on to the level 0 handler.
        emitClauseExit ctx builder level (if trapLevel = 0 then continueAction else 0)
        appendLine builder level $"__when_error_after_{clauseId}: ;"
    | If(condition, thenBlock, elseBlock, _) -> emitIf ctx builder level id currentLine condition thenBlock elseBlock
    | For(loopId, symbolId, startExpr, endExpr, stepExpr, body, _) ->
        emitFor ctx builder level id currentLine loopId symbolId [ ForRange(startExpr, endExpr, stepExpr) ] body
    | ForSequence(loopId, symbolId, items, body, _) -> emitFor ctx builder level id currentLine loopId symbolId items body
    | Repeat(loopId, _, body, _) -> emitRepeat ctx builder level currentLine loopId body
    | Exit(loopId, _) ->
        let (LoopId id) = loopId
        appendLine builder level $"goto loop_{id}_exit;"
    | Next(loopId, _) ->
        let (LoopId id) = loopId
        match ctx.NextPlaces.TryGetValue loopId with
        | true, place :: others ->
            ctx.NextPlaces[loopId] <- others
            appendLine builder level $"{framePrefix ctx}loop_{id}.ended_by = {place};"
            appendLine builder level $"goto loop_{id}_next;"
            appendLine builder level $"loop_{id}_after_{place}: ;"
        | _ -> appendLine builder level $"goto loop_{id}_next;"
    | Goto(target, _) -> emitJump ctx builder level emitGotoJump target
    | OnGoto(selector, targets, _) -> emitOnJump ctx builder level emitGotoJump selector targets
    | Gosub(target, _) -> emitGosub ctx builder level (fun jump -> emitJump ctx builder level jump target)
    | OnGosub(selector, targets, _) -> emitGosub ctx builder level (fun jump -> emitOnJump ctx builder level jump selector targets)
    | Return(Some expr, _) ->
        // f% gives an integer, and f$ text.
        let resultType = ctx.ReturnType |> Option.map typeTag |> Option.defaultValue "TYPE_NULL"
        let result =
            match ctx.ReturnType, exprType expr with
            | Some HirType.Float, HirType.Float -> emitExpr ctx expr
            | _ -> makesTexts ctx $"result_value({resultType}, {emitExpr ctx expr})"
        if ctx.Scope.IsSome then appendLine builder level $"{framePrefix ctx}__result = {result};"
        emitScopeExit ctx builder level
    | Return(None, _) -> emitBareReturnDispatch ctx builder level
    | SourceLine _ -> ()
    | LineNumber(value, _) ->
        if ctx.ProgramHasLineControlFlow && Set.contains value ctx.ReferencedLineNumbers then
            appendLine builder level $"line_{value}: ;"
    | Restore(value, _) ->
        match value with
        | Some expr -> appendLine builder level $"restore_to_line(as_integer({emitExpr ctx expr}));"
        | None -> appendLine builder level "sb_data_pointer = 0;"
    | Read(targets, _) ->
        for target in targets do
            // A variable whose type its name does not tell converts the item itself.
            let valueType = if isTyped ctx target then typeTag (targetType target) else "TYPE_NULL"
            appendLine builder level (emitTargetWriteValue ctx target (targetType target) (readOperand ctx $"read_data_value({valueType})"))
    | Remark(text, _) ->
        let text = (escapeCString text).Replace("*/", "* /")
        appendLine builder level $"/* {text} */"
    | Dim(symbolId, bounds, _) ->
        let cell = storageCellRef ctx symbolId
        match Map.tryFind symbolId ctx.Storages |> Option.map _.Type with
        | Some(Array elementType) ->
            let call = emitOrdered (operands ctx bounds) (fun texts -> emitCall "dimension_array" (cell :: typeTag elementType :: string bounds.Length :: texts))
            appendLine builder level (call + ";")
        | Some HirType.String -> appendLine builder level (emitCall "dimension_string" [ cell; emitExpr ctx (List.last bounds) ] + ";")
        | _ -> ()

/// Where a GET, BGET, PUT or BPUT starts, which is its channel and its place in the file, and the values to write.
and private fileTransferOperands ctx transfer values =
    let position = transfer.Start |> Option.defaultValue (Missing(hirExprPosition transfer.Channel))
    match argumentOperands ctx (transfer.Channel :: position :: values), transfer.Place with
    | channel :: _ :: values, Some place -> channel :: placeOperand ctx place :: values
    | operands, _ -> operands

/// A built-in statement's channel, if it has one, and its other arguments.
and private channelArguments ctx channel args =
    match channel with
    | Some(ExplicitChannel(expr: HirExpr))
    | Some(ImplicitChannel(expr: HirExpr)) -> argumentOperands ctx (expr :: args)
    | None ->
        { Text = "make_null()"; KeptText = (fun () -> "make_null()"); IsFixed = true; HasCall = false; Temporaries = ctx.ValueTemporaries }
        :: argumentOperands ctx args

/// What a variable holds until it is set, as in the interpreter.
let private initialCell = function
    | Array elementType -> $"make_cell(make_array({typeTag elementType}))"
    | HirType.String -> "make_cell(make_string(\"\"))"
    | HirType.Float -> "make_cell(make_float(0.0))"
    | HirType.Int -> "make_cell(make_int(0))"
    | HirType.Void -> "make_typed_cell(TYPE_NULL, make_int(0))"

let private emitStorageDeclarations (ctx: EmitterContext) (builder: StringBuilder) level (storages: HirStorage list) =
    storages |> List.iter (fun storage -> appendLine builder level $"static Cell {storageName ctx storage.Symbol};")

let private emitArrayDimensionRegistration ctx builder level (storage: HirStorage) =
    match storage.Type, storage.Dimensions with
    | Array elementType, Some dimensions when not dimensions.IsEmpty ->
        let args =
            dimensions
            |> List.map string
            |> String.concat ", "
        appendLine builder level $"register_array_dimensions({storageCellRef ctx storage.Symbol}, {typeTag elementType}, {dimensions.Length}, {args});"
    | _ -> ()

let private collectForLoops block =
    statementsIn true block
    |> Seq.choose (function
        | For(LoopId id, _, _, _, _, _, _)
        | ForSequence(LoopId id, _, _, _, _) -> Some id
        | _ -> None)
    |> List.ofSeq

let private emitMark ctx builder =
    if ctx.UsesMark.Value then appendLine builder 1 "int __mark = sb_text_mark();"

let private emitTemporaries ctx builder =
    for typeName, pool in [ "Value", ctx.ValueTemporaries; "ParamBinding", ctx.ArgumentTemporaries ] do
        if pool.Most > 0 then
            appendLine builder 1 $"{typeName} {pool.Array}[{pool.Most}];"

let private startTemporaries ctx =
    for pool in [ ctx.ValueTemporaries; ctx.ArgumentTemporaries ] do
        pool.Next <- 0
        pool.Most <- 0

/// What GO SUB and the FOR loops of a scope keep. The main program's is static, since a clause can run
/// the main program a second time, and a routine's is in its frame when errors are trapped.
let private emitScopeState ctx builder qualifier needsStart (block: HirBlock) =
    let start = if needsStart then " = { 0 }" else ""
    if not ctx.GosubReturnIds.IsEmpty then
        appendLine builder 1 $"{qualifier}GosubStack __gosub{start};"
    for id in collectForLoops block do
        appendLine builder 1 $"{qualifier}ForLoop loop_{id}{start};"

let private enterScope ctx scope (block: HirBlock) =
    let firstReturnId = ctx.NextGosubReturnId.Value
    ctx.UsesMark.Value <- false
    ctx.MakesTexts.Value <- false
    startTemporaries ctx
    { ctx with
        Scope = scope
        ScopeLines = collectDeclaredLineNumbers block
        // The main program runs with a routine's variables in force only after an error or a GO TO in the routine.
        FoundByName = (if ctx.TrapsErrors || scope.IsSome then ctx.SharedGlobals else Set.empty)
        GosubReturnIds =
            [ if ctx.TrapsErrors && scope.IsNone then subroutineReturnId
              yield! [ firstReturnId .. firstReturnId + countGosubSitesInBlock block - 1 ] ] }

/// The body of a routine or of the main program in a program that traps errors. An error in one of its
/// statements comes back to setjmp, which has the active clause run and then goes on as that says. The
/// clause runs in a call of the function that holds it, so it is given its number: __clause is -1 for a
/// call of the routine itself.
let private emitTrappingBody ctx (builder: StringBuilder) header (block: HirBlock) =
    let body = StringBuilder()
    let firstId = ctx.NextStatementId.Value
    let firstClauseId = ctx.NextWhenErrorId.Value
    emitBlock ctx body 1 0 block
    let clauseIds = [ firstClauseId .. ctx.NextWhenErrorId.Value - 1 ]
    appendLine builder 0 header
    appendLine builder 0 "{"
    let isMain = ctx.Scope.IsNone
    if isMain then emitScopeState ctx builder "static " false block
    emitMark ctx builder
    emitTemporaries ctx builder
    appendLine builder 1 "jmp_buf __err_jmp;"
    appendLine builder 1 "volatile int __stmt = -1;"
    appendLine builder 1 "int __action = 0;"
    if not clauseIds.IsEmpty && not ctx.GosubReturnIds.IsEmpty then
        appendLine builder 1 "volatile int __clause_gosubs = 0;"
    appendBlankLine builder
    appendLine builder 1 $"sb_push_error_frame(&__err_jmp, {(if isMain then 1 else 0)});"
    appendLine builder 1 "if (setjmp(__err_jmp) != 0)"
    appendLine builder 1 "{"
    if isMain then
        // A routine's GO TO comes here with its line.
        appendLine builder 2 "if (sb_resume_line != 0) goto __jump;"
    appendLine builder 2 $"__action = sb_handle_error(run_clause, __stmt, sb_statements[__stmt].line, {frameArgument ctx});"
    appendLine builder 0 "__resume:"
    appendLine builder 2 $"if (__action == {returnAction})"
    appendLine builder 2 "{"
    emitBareReturnDispatch ctx builder 3
    appendLine builder 2 "}"
    appendLine builder 2 "if (sb_resume_line != 0) goto __jump;"
    appendLine builder 2 $"switch (__action == {retryAction} ? __stmt : sb_statements[__stmt].next)"
    appendLine builder 2 "{"
    for id in firstId .. ctx.NextStatementId.Value - 1 do
        appendLine builder 3 $"case {id}: goto stmt_{id};"
    appendLine builder 2 "}"
    appendLine builder 1 "}"
    if isMain then
        appendLine builder 1 $"if (__clause == {runSubroutine})"
        appendLine builder 1 "{"
        appendLine builder 2 $"sb_push_gosub(&__gosub, {subroutineReturnId});"
        appendLine builder 2 "goto __jump;"
        appendLine builder 1 "}"
    if not clauseIds.IsEmpty then
        appendLine builder 1 "switch (__clause)"
        appendLine builder 1 "{"
        for id in clauseIds do
            appendLine builder 2 $"case {id}: goto __when_error_{id};"
        appendLine builder 1 "}"
    appendBlankLine builder
    builder.Append(body) |> ignore
    appendLine builder 1 "goto sb_exit;"
    appendBlankLine builder
    appendLine builder 0 "__jump:"
    appendLine builder 1 "{"
    appendLine builder 2 "int line = sb_resume_line;"
    appendLine builder 2 "sb_resume_line = 0;"
    appendLine builder 2 "switch (line)"
    appendLine builder 2 "{"
    for line in ctx.ScopeLines do
        appendLine builder 2 $"case {line}: goto line_{line};"
    ctx.EndLine |> Option.iter (fun line -> appendLine builder 2 $"case {line}: goto sb_exit;")
    appendLine builder 2 (if isMain then "default: sb_fail_bad_line();" else "default: sb_jump_to_main(line);")
    appendLine builder 2 "}"
    appendLine builder 1 "}"
    appendBlankLine builder
    appendLine builder 0 "sb_exit: ;"
    if isMain then
        // The end of the program, reached from a clause or a subroutine.
        appendLine builder 1 $"if (__clause != {runProgram}) exit(0);"
    else
        // A clause can go on in its routine to the end. That leaves the routine that failed.
        appendLine builder 1 $"if (__clause >= 0) __action = {returnAction};"
    appendLine builder 0 "__clause_done: ;"
    appendLine builder 1 "sb_pop_error_frame();"
    appendLine builder 1 "return __action;"
    appendLine builder 0 "}"
    appendBlankLine builder

let private emitRoutineParameters ctx (routine: HirRoutine) =
    match routine.Parameters with
    | [] -> "void"
    | items -> items |> List.map (fun parameter -> $"ParamBinding {storageFieldNameOf ctx parameter.Storage.Symbol}_arg") |> String.concat ", "

let private emitRoutinePrototype (ctx: EmitterContext) (builder: StringBuilder) level (routine: HirRoutine) =
    appendLine builder level $"static Value {routineName ctx routine.Symbol}({emitRoutineParameters ctx routine});"

/// The routine's variables, as declarations, or as assignments to the frame that holds them.
let private emitRoutineVariables ctx builder (routine: HirRoutine) =
    let start typeName symbolId = if ctx.TrapsErrors then storageName ctx symbolId else $"{typeName} {storageName ctx symbolId}"
    for parameter in routine.Parameters do
        let symbolId = parameter.Storage.Symbol
        let cellType = match parameter.Storage.Type with Array _ -> "TYPE_NULL" | hirType -> typeTag hirType
        appendLine builder 1 $"""{start "Cell" symbolId}_local = make_typed_cell({cellType}, make_null());"""
        appendLine builder 1 $"""{start "Cell*" symbolId} = bind_parameter(&{storageFieldNameOf ctx symbolId}_arg, &{storageName ctx symbolId}_local);"""
    for storage in routine.Locals do
        appendLine builder 1 $"""{start "Cell" storage.Symbol} = {initialCell storage.Type};"""
    routine.Parameters
    |> List.iter (fun parameter -> emitArrayDimensionRegistration ctx builder 1 parameter.Storage)
    routine.Locals
    |> List.iter (emitArrayDimensionRegistration ctx builder 1)

let private routineBindings (routine: HirRoutine) = (routine.Parameters |> List.map _.Storage) @ routine.Locals

/// The strings and the holds on arrays that a routine's variables have, which end with it.
let private emitClearVariables ctx builder (routine: HirRoutine) =
    for parameter in routine.Parameters do
        appendLine builder 1 $"clear_cell(&{storageName ctx parameter.Storage.Symbol}_local);"
    for storage in routine.Locals do
        match storage.Type with
        | HirType.Int
        | HirType.Float -> ()
        | _ -> appendLine builder 1 $"clear_cell(&{storageName ctx storage.Symbol});"

let private emitPushDynamicFrame ctx builder (bindings: HirStorage list) =
    if bindings.IsEmpty then
        appendLine builder 1 "sb_check_stack();"
    else
        let prefix = framePrefix ctx
        bindings
        |> List.iteri (fun index storage ->
            appendLine builder 1 $"{prefix}__frame_bindings[{index}].name = \"{escapeCString storage.Name}\";"
            appendLine builder 1 $"{prefix}__frame_bindings[{index}].cell = {storageCellRef ctx storage.Symbol};")
        appendLine builder 1 $"push_dynamic_frame({prefix}__frame_bindings, {bindings.Length});"

let private emitPlainRoutine ctx (builder: StringBuilder) (routine: HirRoutine) =
    let body = StringBuilder()
    emitBlock ctx body 1 0 routine.Body
    let bindings = routineBindings routine
    appendLine builder 0 $"static Value {routineName ctx routine.Symbol}({emitRoutineParameters ctx routine})"
    appendLine builder 0 "{"
    appendLine builder 1 "Value __result = make_null();"
    appendLine builder 1 "int __mark = sb_text_mark();"
    // An error in the routine's own lines ends the program, wherever it was called.
    if ctx.RangesCallRoutines then
        appendLine builder 1 "sb_push_error_frame(NULL, 0);"
    emitRoutineVariables ctx builder routine
    if not bindings.IsEmpty then
        appendLine builder 1 $"DynamicBinding __frame_bindings[{bindings.Length}];"
    emitScopeState ctx builder "" true routine.Body
    emitTemporaries ctx builder
    appendBlankLine builder
    emitPushDynamicFrame ctx builder bindings
    builder.Append(body) |> ignore
    appendBlankLine builder
    appendLine builder 0 "sb_exit:"
    if not bindings.IsEmpty then
        appendLine builder 1 "pop_dynamic_frame();"
    if not ctx.GosubReturnIds.IsEmpty then
        appendLine builder 1 "sb_free_gosub(&__gosub);"
    if ctx.RangesCallRoutines then
        appendLine builder 1 "sb_pop_error_frame();"
    emitClearVariables ctx builder routine
    appendLine builder 1 "return keep_result(__mark, __result);"
    appendLine builder 0 "}"
    appendBlankLine builder

let private emitTrappingRoutine ctx (builder: StringBuilder) (routine: HirRoutine) =
    let name = routineName ctx routine.Symbol
    let bindings = routineBindings routine
    appendLine builder 0 "typedef struct"
    appendLine builder 0 "{"
    appendLine builder 1 "Value __result;"
    for parameter in routine.Parameters do
        let field = storageFieldNameOf ctx parameter.Storage.Symbol
        appendLine builder 1 $"Cell {field}_local;"
        appendLine builder 1 $"Cell* {field};"
    for storage in routine.Locals do
        appendLine builder 1 $"Cell {storageFieldNameOf ctx storage.Symbol};"
    if not bindings.IsEmpty then
        appendLine builder 1 $"DynamicBinding __frame_bindings[{bindings.Length}];"
    emitScopeState ctx builder "" false routine.Body
    appendLine builder 0 $"}} {name}_frame;"
    appendBlankLine builder
    emitTrappingBody ctx builder $"static int run_{name}({name}_frame* __f, int __clause)" routine.Body
    appendLine builder 0 $"static Value {name}({emitRoutineParameters ctx routine})"
    appendLine builder 0 "{"
    appendLine builder 1 "Value __result;"
    appendLine builder 1 "int __mark = sb_text_mark();"
    appendLine builder 1 $"{name}_frame* __f = ({name}_frame*)sb_new_frame(sizeof({name}_frame));"
    appendLine builder 1 "void* __caller_variables = sb_dynamic_frame();"
    emitRoutineVariables ctx builder routine
    emitPushDynamicFrame ctx builder bindings
    appendLine builder 1 $"run_{name}(__f, {runProgram});"
    appendLine builder 1 "sb_restore_dynamic_frame(__caller_variables);"
    appendLine builder 1 "__result = __f->__result;"
    if blockHasWhenError routine.Body then
        appendLine builder 1 "/* The frame stays, for the WHEN ERROR clause goes on after the routine has ended. */"
    else
        if not ctx.GosubReturnIds.IsEmpty then
            appendLine builder 1 "sb_free_gosub(&__f->__gosub);"
        emitClearVariables ctx builder routine
        appendLine builder 1 "free(__f);"
    appendLine builder 1 "return keep_result(__mark, __result);"
    appendLine builder 0 "}"
    appendBlankLine builder

let private emitRoutine (ctx: EmitterContext) (builder: StringBuilder) (routine: HirRoutine) =
    let scope = enterScope ctx (Some routine.Symbol) routine.Body
    let ctx =
        { scope with
            EndLine = routine.EndLineNumber
            ReturnType = routine.ReturnType
            OwnVariables = routineBindings routine |> List.map _.Symbol |> Set.ofList }
    appendLine builder 0 $"/* Routine: {routine.Name} */"
    if ctx.TrapsErrors then emitTrappingRoutine ctx builder routine else emitPlainRoutine ctx builder routine

/// Runs a clause, in the function that holds it.
let private emitRunClause ctx builder =
    appendLine builder 0 "static int run_clause(int clause, void* frame)"
    appendLine builder 0 "{"
    appendLine builder 1 "switch (clause)"
    appendLine builder 1 "{"
    for KeyValue(clauseId, owner) in ctx.ClauseOwners do
        let call =
            match owner with
            | None -> "run_main(clause)"
            | Some symbolId -> $"run_{routineName ctx symbolId}(({routineName ctx symbolId}_frame*)frame, clause)"
        appendLine builder 2 $"case {clauseId}: return {call};"
    appendLine builder 1 "}"
    appendLine builder 1 "return 0;"
    appendLine builder 0 "}"
    appendBlankLine builder

/// Each statement's line, and the statement that CONTINUE goes on with.
let private emitStatementPlaces ctx builder =
    appendLine builder 0 "static const struct { int line; int next; } sb_statements[] ="
    appendLine builder 0 "{"
    [ 0 .. ctx.NextStatementId.Value - 1 ]
    |> List.map (fun id -> let line, next = ctx.StatementPlaces[id] in $"{{ {line}, {next} }}")
    |> List.chunkBySize 10
    |> List.iter (fun places -> appendLine builder 1 (String.concat ", " places + ","))
    appendLine builder 0 "};"
    appendBlankLine builder

/// The DATA items that are not constants, each worked out when READ comes to it.
let private emitDataExpressions ctx builder (program: HirProgram) =
    let ctx = { enterScope ctx None [] with FoundByName = ctx.SharedGlobals }
    let expressions =
        program.DataEntries
        |> List.indexed
        |> List.choose (fun (slot, entry) ->
            match entry.Value with
            | Literal _ -> None
            | expression -> Some $"case {slot}: return {emitExpr ctx expression};")
    appendLine builder 0 "Value evaluate_data(int slot)"
    appendLine builder 0 "{"
    emitTemporaries ctx builder
    if not expressions.IsEmpty then
        appendLine builder 1 "switch (slot)"
        appendLine builder 1 "{"
        expressions |> List.iter (appendLine builder 2)
        appendLine builder 1 "}"
    appendLine builder 1 "return make_null();"
    appendLine builder 0 "}"
    appendBlankLine builder

let private emitDataLayout builder (program: HirProgram) =
    let renderEntry entry =
        match entry.Value with
        | Literal(ConstInt value, _, _) ->
            let rendered = (float value).ToString("G17", CultureInfo.InvariantCulture)
            $"{{ TYPE_INT, {value}, {rendered}, NULL, NULL, 0 }}"
        | Literal(ConstFloat value, _, _) ->
            let rendered = value.ToString("G17", CultureInfo.InvariantCulture)
            $"{{ TYPE_FLOAT, 0, {rendered}, NULL, NULL, 0 }}"
        | Literal(ConstString value, _, _) ->
            $"{{ TYPE_STRING, 0, 0.0, \"{escapeCString value}\", NULL, {(characterBytes value).Length} }}"
        // READ has evaluate_data work out any other item, even -3.
        | _ -> "{ TYPE_NULL, 0, 0.0, NULL, NULL, 0 }"

    let restorePoints =
        program.RestorePoints
        |> List.map (fun point ->
            let (DataSlotId slot) = point.Slot
            $"{{ {point.LineNumber}, {slot} }}")
        |> String.concat ", "

    let dataItems = String.concat ", " (program.DataEntries |> List.map renderEntry)
    appendLine builder 0 "/* DATA */"
    appendLine builder 0 $"DataValue sb_data[] = {{ {dataItems} }};"
    appendLine builder 0 $"int sb_data_count = {program.DataEntries.Length};"
    appendLine builder 0 $"RestorePoint sb_restore_points[] = {{ {restorePoints} }};"
    appendLine builder 0 $"int sb_restore_point_count = {program.RestorePoints.Length};"
    appendLine builder 0 "int sb_data_pointer = 0;"
    appendLine builder 0 "/* The program's lines */"
    let lines = programLines program
    let linesText = if lines.Length = 0 then "0" else lines |> Array.map string |> String.concat ", "
    appendLine builder 0 $"const int sb_lines[] = {{ {linesText} }};"
    appendLine builder 0 $"const int sb_line_count = {lines.Length};"
    appendBlankLine builder

let cRuntimeHeaderFileName = "sbruntime_c.h"
let cRuntimeSourceFileName = "sbruntime_c.c"

let generateCFromHir programName (program: HirProgram) =
    let ctx = buildContext programName program
    let builder = StringBuilder()

    builder.AppendLine($"#include \"{cRuntimeHeaderFileName}\"") |> ignore
    appendBlankLine builder
    emitDataLayout builder program
    if not (List.isEmpty program.Globals) then
        appendLine builder 0 "/* Global storage */"
        emitStorageDeclarations ctx builder 0 program.Globals
        appendBlankLine builder
    if not (List.isEmpty program.Routines) then
        appendLine builder 0 "/* Routine prototypes */"
        program.Routines |> List.iter (emitRoutinePrototype ctx builder 0)
        appendBlankLine builder
    appendLine builder 0 "int main(void);"
    appendBlankLine builder
    let functions = StringBuilder()
    emitDataExpressions ctx functions program
    program.Routines |> List.iter (emitRoutine ctx functions)
    appendLine functions 0 "/* Program entry point */"
    let main = enterScope ctx None program.Main
    if ctx.TrapsErrors then
        emitTrappingBody main functions "static int run_main(int __clause)" program.Main
        emitRunClause ctx functions
        appendLine builder 0 "static int run_clause(int clause, void* frame);"
        appendLine builder 0 "static int run_main(int __clause);"
        appendBlankLine builder
        emitStatementPlaces ctx builder
    let body = StringBuilder()
    if not ctx.TrapsErrors then
        emitBlock main body 1 0 program.Main
    builder.Append(functions) |> ignore
    appendLine builder 0 "int main(void)"
    appendLine builder 0 "{"
    if not ctx.TrapsErrors then
        emitScopeState main builder "static " false program.Main
        emitTemporaries main builder
        if main.UsesMark.Value then appendLine builder 1 "int __mark;"
        appendBlankLine builder
    appendLine builder 1 "sb_runtime_init();"
    program.Globals
    |> List.iter (fun storage ->
        appendLine builder 1 $"{storageName ctx storage.Symbol} = {initialCell storage.Type};"
        emitArrayDimensionRegistration ctx builder 1 storage
        appendLine builder 1 $"register_global(\"{escapeCString storage.Name}\", &{storageName ctx storage.Symbol});")
    if not program.Globals.IsEmpty then
        appendBlankLine builder
    if ctx.TrapsErrors then
        appendLine builder 1 $"run_main({runProgram});"
    else
        if main.UsesMark.Value then appendLine builder 1 "__mark = sb_text_mark();"
        builder.Append(body) |> ignore
        appendBlankLine builder
        appendLine builder 0 "sb_exit:"
    appendLine builder 1 "return 0;"
    appendLine builder 0 "}"

    builder.ToString()
