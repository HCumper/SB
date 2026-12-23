module Interpreter

open System
open System.Collections.Generic
open System.Globalization
open System.Diagnostics
open System.Threading

open HIR
open SBRuntime
open Types

type RuntimeValue =
    | IntValue of int
    | FloatValue of double
    | StringValue of string
    | ArrayValue of HirType * int list * Dictionary<string, Cell>

/// A variable or array element. DIM gives a string the most characters it can hold.
and Cell = { mutable Value: RuntimeValue; mutable MaxLength: int option }

type RuntimeErrorCode =
    | MissingStorageCell
    | MissingDynamicStorageCell
    | InvalidArrayTarget
    | BuiltInArityMismatch
    | BuiltInUnsupportedArguments
    | BuiltInFunctionNotImplemented
    | InvalidReferenceActual
    | EscapedStop
    | MissingGotoTarget
    | MissingGosubTarget
    | EscapedLoopControl
    | UnsupportedChannelExecution
    | BuiltInStatementNotImplemented
    | ProcedureNotImplemented
    | InvalidForBounds
    | InvalidRestoreTarget
    | ReadPastData
    | EscapedReturn
    | Overflow
    | OutOfRange
    | RetryPointNotFound

type RuntimeError = {
    Code: RuntimeErrorCode
    Message: string
    Position: SourcePosition option
}

type private ErrorInfo = {
    Number: int
    Name: string
    Description: string
    LineNumber: int option
    RetryLineNumber: int option
    ContinueLineNumber: int option
    RuntimeError: RuntimeError
}

type RuntimeLoadedProgram = {
    Ast: SyntaxAst.Ast
    Hir: HirProgram
}

type RuntimeOptions = {
    Host: IRuntimeHost
    Random: Random
    Clock: unit -> DateTime
    Sleeper: int -> unit
    ExecutionThrottle: ExecutionThrottleSettings option
    InitialSourceProgram: SyntaxAst.Ast option
    LoadProgram: string -> Result<RuntimeLoadedProgram, string>
    MergeProgram: SyntaxAst.Ast * string -> Result<RuntimeLoadedProgram, string>
}

and ExecutionThrottleSettings = {
    TargetStatementsPerSecond: int
    MaxRunAheadMilliseconds: int
}

type ExecutionResult = {
    Output: string list
}

/// The default host's input and output on the process console.
let consoleHostOptions : DefaultHostOptions =
        {
            ReadLine = fun () -> Console.ReadLine() |> Option.ofObj
            ReadScreenLine = fun _ -> Console.ReadLine() |> Option.ofObj
            FlushInput = fun () -> ()
            ReadKey =
                fun () ->
                    try
                        if Console.KeyAvailable then
                            let key = Console.ReadKey(true)
                            Some {
                                KeyCode = int key.KeyChar
                                Character = Some key.KeyChar
                                Shift = key.Modifiers.HasFlag(ConsoleModifiers.Shift)
                                Control = key.Modifiers.HasFlag(ConsoleModifiers.Control)
                            }
                        else
                            None
                    with
                    | _ -> None
            KeyAvailable =
                fun () ->
                    try Console.KeyAvailable with _ -> false
            KeyRowState = fun _ -> 0
            WriteLine = Console.WriteLine
        }

let defaultRuntimeOptions =
    { Host = DefaultHost.create consoleHostOptions
      Random = QlRandom()
      Clock = fun () -> DateTime.UtcNow
      Sleeper = fun milliseconds -> System.Threading.Thread.Sleep(milliseconds)
      ExecutionThrottle = None
      InitialSourceProgram = None
      LoadProgram = fun path -> Result.Error $"Runtime program loading is not configured for '{path}'."
      MergeProgram = fun (_, path) -> Result.Error $"Runtime program merge is not configured for '{path}'." }

let private qlEpoch = DateTime(1961, 1, 1, 0, 0, 0, DateTimeKind.Utc)

type private Frame = {
    Cells: Map<SymbolId, Cell>
    ReturnType: HirType option
    ScreenChannel: ChannelId
}

type private RuntimeState = {
    Program: HirProgram
    SourceProgram: SyntaxAst.Ast option
    Globals: Map<SymbolId, Cell>
    Frames: Frame list
    DataPointer: int
    Output: string list
    CurrentScreenChannel: ChannelId
    DefaultGraphicsScale: double * double * double
    ChannelGraphicsScales: Map<ChannelId, double * double * double>
    CurrentLineNumber: int option
    NextLineNumber: int option
    ActiveErrorHandler: HirBlock option
    // Turbo's second trap, WHEN_ERROR 1, tried before ActiveErrorHandler.
    ActiveLevelOneHandler: HirBlock option
    LastError: ErrorInfo option
    InErrorHandler: bool
    // Where RETRY resumes, Turbo's retry_point and retry1_point: RETRY_HERE sets both, RETRY_HERE 0
    // or 1 one of them. RETRY in WHEN ERROR uses the first, in WHEN_ERROR 1 the second.
    RetryPoint: ResumePoint option
    LevelOneRetryPoint: ResumePoint option
    ClockOffsetSeconds: int64
    RandomSource: Random
    ExecutionGovernor: (unit -> unit) option
    Options: RuntimeOptions
}

/// A place in a block that runs: the statement to run next, the GOSUB stack, and the frames of the
/// routine invocation the block runs in.
and private ResumePoint =
    { ResumeBlock: HirBlock
      ResumePc: int
      ResumeGosubStack: GosubReturn list
      ResumeFrames: Frame list }

and private ControlFlow =
    | Continue
    | TransferredContinue
    | ReturnFromRoutine of RuntimeValue option
    | BareReturn
    | RetryError of int option
    | ContinueError of int option
    // RETRY or CONTINUE resuming at a place in a block, which that block's run takes up (see
    // executeInlineBlock). A run that has finished passes it on; a routine passes it to its caller.
    | ResumeAt of ResumePoint
    | ExitLoop of LoopId
    | NextLoop of LoopId
    | JumpToLine of int
    | GosubToLine of int
    | ReplaceProgram of HirProgram * SyntaxAst.Ast option
    | RestartProgram of HirProgram * SyntaxAst.Ast option * int option
    | StopExecution of string option

and private BlockContinuation = RuntimeState -> GosubReturn list -> Result<ControlFlow * RuntimeState, RuntimeError>

and private PendingBlock =
    { State: RuntimeState
      Block: HirBlock
      Pc: int
      GosubStack: GosubReturn list
      KContinue: BlockContinuation }

and private ExecutionOutcome =
    | Completed of Result<ControlFlow * RuntimeState, RuntimeError>
    | Transfer of PendingBlock

and private GosubReturn = RuntimeState -> PendingBlock
and private LineTarget = RuntimeState -> GosubReturn list -> PendingBlock

/// RETRY's resumption on its way out of a routine to the block that ran RETRY_HERE, with the state
/// after the routine (see callRoutine). Statements turn it back into ResumeAt (executeBlockCore).
type private RetryUnwind(point: ResumePoint, stateAfterRoutine: RuntimeState) =
    inherit Exception("RETRY resumes after a RETRY_HERE in a caller.")
    member _.Point = point
    member _.StateAfterRoutine = stateAfterRoutine

let private formatRuntimeErrorCode = function
    | MissingStorageCell -> "MissingStorageCell"
    | MissingDynamicStorageCell -> "MissingDynamicStorageCell"
    | InvalidArrayTarget -> "InvalidArrayTarget"
    | BuiltInArityMismatch -> "BuiltInArityMismatch"
    | BuiltInUnsupportedArguments -> "BuiltInUnsupportedArguments"
    | BuiltInFunctionNotImplemented -> "BuiltInFunctionNotImplemented"
    | InvalidReferenceActual -> "InvalidReferenceActual"
    | EscapedStop -> "EscapedStop"
    | MissingGotoTarget -> "MissingGotoTarget"
    | MissingGosubTarget -> "MissingGosubTarget"
    | EscapedLoopControl -> "EscapedLoopControl"
    | UnsupportedChannelExecution -> "UnsupportedChannelExecution"
    | BuiltInStatementNotImplemented -> "BuiltInStatementNotImplemented"
    | ProcedureNotImplemented -> "ProcedureNotImplemented"
    | InvalidForBounds -> "InvalidForBounds"
    | InvalidRestoreTarget -> "InvalidRestoreTarget"
    | ReadPastData -> "ReadPastData"
    | EscapedReturn -> "EscapedReturn"
    | Overflow -> "Overflow"
    | OutOfRange -> "OutOfRange"
    | RetryPointNotFound -> "RetryPointNotFound"

/// The BASIC line, then the line and column in the file, as compile-time messages give them:
/// "Runtime error [code] line 120 (5:3): ...".
let private formatRuntimeErrorLocation = function
    | Some position -> $" {describeSourcePosition position}"
    | None -> ""

let private runtimeError code position detail =
    let message =
        $"Runtime error [{formatRuntimeErrorCode code}]{formatRuntimeErrorLocation position}: {detail}"

    Result.Error { Code = code; Message = message; Position = position }

let private qlErrorTable =
    dict [
        MissingStorageCell, (-15, "ERR_BP", "Bad parameter")
        MissingDynamicStorageCell, (-15, "ERR_BP", "Bad parameter")
        InvalidArrayTarget, (-15, "ERR_BP", "Bad parameter")
        BuiltInArityMismatch, (-15, "ERR_BP", "Bad parameter")
        BuiltInUnsupportedArguments, (-15, "ERR_BP", "Bad parameter")
        BuiltInFunctionNotImplemented, (-19, "ERR_NI", "Not implemented")
        InvalidReferenceActual, (-15, "ERR_BP", "Bad parameter")
        EscapedStop, (-19, "ERR_NI", "Not implemented")
        MissingGotoTarget, (-21, "ERR_BL", "Bad line of Basic")
        MissingGosubTarget, (-21, "ERR_BL", "Bad line of Basic")
        EscapedLoopControl, (-21, "ERR_BL", "Bad line of Basic")
        UnsupportedChannelExecution, (-16, "ERR_FE", "File error")
        BuiltInStatementNotImplemented, (-19, "ERR_NI", "Not implemented")
        ProcedureNotImplemented, (-19, "ERR_NI", "Not implemented")
        InvalidForBounds, (-15, "ERR_BP", "Bad parameter")
        InvalidRestoreTarget, (-21, "ERR_BL", "Bad line of Basic")
        ReadPastData, (-21, "ERR_BL", "Bad line of Basic")
        EscapedReturn, (-21, "ERR_BL", "Bad line of Basic")
        Overflow, (-18, "ERR_OV", "Overflow")
        OutOfRange, (-4, "ERR_OR", "Out of range")
        RetryPointNotFound, (-7, "ERR_NF", "Not found")
    ]

let private errorInfoFromRuntimeError state (error: RuntimeError) =
    let number, name, description =
        match qlErrorTable.TryGetValue error.Code with
        | true, value -> value
        | _ -> -19, "ERR_NI", "Not implemented"

    { Number = number
      Name = name
      Description = description
      LineNumber = state.CurrentLineNumber
      RetryLineNumber = state.CurrentLineNumber
      ContinueLineNumber = state.NextLineNumber
      RuntimeError = error }

let private formatReportedError (errorInfo: ErrorInfo) =
    match errorInfo.LineNumber with
    | Some lineNumber -> $"{errorInfo.Description} ({errorInfo.Number}) at line {lineNumber}"
    | None -> $"{errorInfo.Description} ({errorInfo.Number})"

let private resetErrorProcessing state =
    { state with
        ActiveErrorHandler = None
        ActiveLevelOneHandler = None
        LastError = None
        InErrorHandler = false
        RetryPoint = None
        LevelOneRetryPoint = None }

let private mergeProgramAst currentAst incomingAst =
    let mergeLines currentLines incomingLines =
        let incomingByLine =
            incomingLines
            |> List.choose (fun (SyntaxAst.Line(_, lineNumber, _) as line) -> lineNumber |> Option.map (fun value -> value, line))
            |> Map.ofList

        let mergedExisting =
            currentLines
            |> List.choose (fun (SyntaxAst.Line(_, lineNumber, _) as line) ->
                match lineNumber with
                | Some value ->
                    match incomingByLine.TryFind value with
                    | Some replacement -> Some replacement
                    | None -> Some line
                | None -> Some line)

        let existingNumbered =
            currentLines
            |> List.choose (fun (SyntaxAst.Line(_, lineNumber, _)) -> lineNumber)
            |> Set.ofList

        let appendedIncoming =
            incomingLines
            |> List.choose (fun (SyntaxAst.Line(_, lineNumber, _) as line) ->
                match lineNumber with
                | Some value when not (existingNumbered.Contains value) -> Some(value, line)
                | _ -> None)
            |> List.sortBy fst
            |> List.map snd

        mergedExisting @ appendedIncoming

    match currentAst, incomingAst with
    | SyntaxAst.Program(pos, currentLines), SyntaxAst.Program(_, incomingLines) -> SyntaxAst.Program(pos, mergeLines currentLines incomingLines)

let private defaultValue hirType dimensions =
    match hirType with
    | HIR.HirType.Int -> IntValue 0
    | HIR.HirType.Float -> FloatValue 0.0
    | HIR.HirType.String -> StringValue ""
    | HIR.HirType.Void -> IntValue 0
    | HIR.HirType.Array inner -> ArrayValue(inner, dimensions |> Option.defaultValue [], Dictionary<string, Cell>())

let private tryParseHexInt (value: string) =
    if value.StartsWith("$") && value.Length > 1 then
        match UInt32.TryParse(value[1..], NumberStyles.AllowHexSpecifier, CultureInfo.InvariantCulture) with
        | true, parsed -> Some(int (int32 parsed))
        | _ -> None
    else
        None

let private normalizeNumber value =
    match value with
    | IntValue n -> double n
    | FloatValue f -> f
    | StringValue s ->
        match tryParseHexInt s with
        | Some n -> float n
        | None ->
            match Double.TryParse(s, NumberStyles.Float ||| NumberStyles.AllowThousands, CultureInfo.InvariantCulture) with
            | true, n -> n
            | _ -> 0.0
    | ArrayValue _ -> 0.0

let private asInt value =
    match value with
    | IntValue n -> n
    | FloatValue f -> int (RuntimeValues.roundToInteger f)
    | StringValue s ->
        match tryParseHexInt s with
        | Some n -> n
        | None ->
            match Int32.TryParse(s, NumberStyles.Integer, CultureInfo.InvariantCulture) with
            | true, n -> n
            | _ -> 0
    | ArrayValue _ -> 0

// Numbers become text as on the QL (RuntimeValues.formatNumber).
let private asString value =
    match value with
    | IntValue n -> RuntimeValues.formatNumber (float n)
    | FloatValue f -> RuntimeValues.formatNumber f
    | StringValue s -> s
    | ArrayValue _ -> "<array>"

let private truthy value =
    match value with
    | StringValue s -> not (String.IsNullOrEmpty s)
    | ArrayValue _ -> true
    | _ -> normalizeNumber value <> 0.0

/// The result of integer arithmetic is an integer while it fits one: a%+1 is 32768, a float, when
/// a% is 32767. Only storing it in an integer overflows.
let private makeNumericValue hirType number =
    match hirType with
    | HIR.HirType.Float -> FloatValue number
    | _ ->
        let rounded = RuntimeValues.roundToInteger number
        if RuntimeValues.fitsInteger rounded then IntValue(int rounded) else FloatValue rounded

/// A value as a 16-bit integer, or None when it does not fit, which is an overflow.
let private tryInteger value =
    match value with
    | FloatValue f ->
        let rounded = RuntimeValues.roundToInteger f
        if RuntimeValues.fitsInteger rounded then Some(int rounded) else None
    | _ ->
        let number = asInt value
        if RuntimeValues.fitsInteger (float number) then Some number else None

let private targetType target =
    match target with
    | WriteVar(_, hirType, _)
    | WriteArrayElem(_, _, hirType, _)
    | WriteStringChar(_, _, hirType, _)
    | DynamicWriteVar(_, hirType, _)
    | DynamicWriteArrayElem(_, _, hirType, _)
    | DynamicWriteStringChar(_, _, hirType, _) -> hirType

let private coerceAssignmentValue hirType pos value =
    match hirType with
    | HIR.HirType.Int ->
        match tryInteger value with
        | Some number -> Result.Ok(IntValue number)
        | None -> runtimeError Overflow (Some pos) $"Overflow: {asString value} does not fit an integer."
    | HIR.HirType.Float -> Result.Ok(FloatValue(normalizeNumber value))
    | HIR.HirType.String -> Result.Ok(StringValue(asString value))
    | _ -> Result.Ok value

let private targetPosition target =
    match target with
    | WriteVar(_, _, pos)
    | WriteArrayElem(_, _, _, pos)
    | WriteStringChar(_, _, _, pos)
    | DynamicWriteVar(_, _, pos)
    | DynamicWriteArrayElem(_, _, _, pos)
    | DynamicWriteStringChar(_, _, _, pos) -> pos

/// Stores a value, cut to the length DIM gave a string.
let private storeValue (cell: Cell) value =
    cell.Value <-
        match value, cell.MaxLength with
        | StringValue text, Some length when text.Length > length -> StringValue(text.Substring(0, length))
        | _ -> value

let private encodeCompositeColorSpec values =
    match values with
    | [] -> None
    | [ color ] -> Some(color &&& 0xFF)
    | [ mainColor; contrastColor ] ->
        let main = abs mainColor % 8
        let contrast = abs contrastColor % 8
        Some(main ||| ((main ^^^ contrast) <<< 3) ||| (3 <<< 6))
    | mainColor :: contrastColor :: stipple :: _ ->
        let main = abs mainColor % 8
        let contrast = abs contrastColor % 8
        let pattern = abs stipple % 4
        Some(main ||| ((main ^^^ contrast) <<< 3) ||| (pattern <<< 6))

let private toRuntimeBuiltInValue value =
    match value with
    | IntValue n -> RuntimeValues.ofInt n
    | FloatValue f -> RuntimeValues.ofFloat f
    | StringValue s -> RuntimeValues.ofString s
    | ArrayValue _ -> Uninitialized

let private fromRuntimeBuiltInValue value =
    match value with
    | Numeric(IntNumber n) -> IntValue n
    | Numeric(FloatNumber f) -> FloatValue f
    | Text s -> StringValue s
    | Uninitialized -> IntValue 0

let private printContinueSentinel = "\uE000PRINT_CONTINUE\uE000"
let private printCommaSentinel = "\uE000PRINT_COMMA\uE000"
let private printPlingSentinel = "\uE000PRINT_PLING\uE000"
let private printToSentinel = "\uE000PRINT_TO\uE000"
let private printNewlineSentinel = "\uE000PRINT_NEWLINE\uE000"

let private isPrintSeparator value =
    match value with
    | StringValue text -> text = printCommaSentinel || text = printPlingSentinel || text = printToSentinel
    | _ -> false

/// PRINT's items as the QL lays them out in a window: from the column where the cursor is, with
/// a new line where the window has too few columns left.
let private formatScreenPrintValues column columns values =
    let buffer = Text.StringBuilder()
    let mutable column = column
    // The columns left on the line at a '!' that waits for the next item.
    let mutable pling = None

    let append (text: string) =
        buffer.Append(text) |> ignore
        let lastBreak = text.LastIndexOf '\n'
        column <- (if lastBreak < 0 then column + text.Length else text.Length - lastBreak - 1) % columns

    let rec loop remaining =
        match remaining with
        | [] -> ()
        | StringValue sentinel :: rest when sentinel = printCommaSentinel ->
            pling <- None
            let zone = (column / 8 + 1) * 8
            append (if zone + 8 > columns then "\n" else String.replicate (zone - column) " ")
            loop rest
        | StringValue sentinel :: rest when sentinel = printPlingSentinel ->
            pling <- if column > 0 then Some(columns - column) else None
            loop rest
        | StringValue sentinel :: target :: rest when sentinel = printToSentinel ->
            pling <- None
            let target = asInt target
            append (if target > columns then "\n" else String.replicate (max 1 (target - column)) " ")
            loop rest
        | value :: rest ->
            let text = asString value
            match pling with
            | Some left -> append ((if text.Length + 1 > left then "\n" else " ") + text)
            | None -> append text
            pling <- None
            loop rest

    loop values
    buffer.ToString()

let private lookupCell state symbolId =
    let rec find frames =
        match frames with
        | frame :: tail ->
            match Map.tryFind symbolId frame.Cells with
            | Some cell -> Some cell
            | None -> find tail
        | [] -> Map.tryFind symbolId state.Globals

    find state.Frames

let private symbolName state symbolId =
    Map.tryFind symbolId state.Program.SymbolNames |> Option.defaultValue (string symbolId)

let private requireCell state symbolId pos =
    match lookupCell state symbolId with
    | Some cell -> Result.Ok cell
    | None -> runtimeError MissingStorageCell (Some pos) $"No storage cell exists for symbol {symbolId} ({symbolName state symbolId})."

let private lookupDynamicCell state name =
    let normalized = normalizeIdentifier name
    let tryFindByName cells =
        cells
        |> Map.toList
        |> List.tryPick (fun (symbolId, cell) ->
            if normalizeIdentifier (symbolName state symbolId) = normalized then Some cell else None)

    let rec findInFrames frames =
        match frames with
        | frame :: tail ->
            match tryFindByName frame.Cells with
            | Some cell -> Some cell
            | None -> findInFrames tail
        | [] -> tryFindByName state.Globals

    findInFrames state.Frames

let private requireDynamicCell state name pos =
    match lookupDynamicCell state name with
    | Some cell -> Result.Ok cell
    | None -> runtimeError MissingDynamicStorageCell (Some pos) $"No dynamic storage cell exists for '{name}'."

let private arrayKey indexes =
    indexes |> List.map string |> String.concat ","

let private getArrayDimensions (value: RuntimeValue) =
    match value with
    | ArrayValue(_, dimensions, _) -> dimensions
    | _ -> []

/// What a subscripted name refers to: an array element, or one character or a range of a string's.
/// A range without a finish goes to the end.
type private Subscripted =
    | Element of Cell
    | Character of Cell * int
    | Slice of Cell * start: int * finish: int option

/// Finds what name(indexes) refers to. The last bound of a string array is the length of its
/// elements, so with DIM a$(2,3), a$(1) is a string and a$(1,2) its second character.
let private subscript (cell: Cell) indexValues pos =
    let indexes = indexValues |> List.map asInt
    match cell.Value, indexes with
    | ArrayValue(innerType, dimensions, entries), _ ->
        let bounds, textLength =
            match innerType, List.rev dimensions with
            | HIR.HirType.String, length :: (_ :: _ as others) -> List.rev others, Some length
            | _ -> dimensions, None
        let elementIndexes, character =
            if textLength.IsSome && indexes.Length = dimensions.Length then
                List.take bounds.Length indexes, Some(List.last indexes)
            else
                indexes, None
        // An array that has not met its DIM yet has no bounds.
        if elementIndexes.Length = bounds.Length
           && List.exists2 (fun index bound -> index < 0 || index > bound) elementIndexes bounds then
            let indexText = elementIndexes |> List.map string |> String.concat ","
            runtimeError OutOfRange (Some pos) $"Array index {indexText} is out of range."
        else
            let key = arrayKey elementIndexes
            let entry =
                match entries.TryGetValue key with
                | true, existing -> existing
                | _ ->
                    let created =
                        { Value = defaultValue innerType None
                          MaxLength = textLength |> Option.map RuntimeValues.dimensionedStringLength }
                    entries[key] <- created
                    created
            match character with
            | Some index -> Result.Ok(Character(entry, index))
            | None -> Result.Ok(Element entry)
    | StringValue _, [ index ] -> Result.Ok(Character(cell, index))
    | _ -> runtimeError InvalidArrayTarget (Some pos) "Target is not an array."

/// Character 0 of a DIMmed string is its length, and those past its text read as spaces.
let private readCharacter (cell: Cell) index pos =
    let text = asString cell.Value
    if index >= 1 && index <= text.Length then
        Result.Ok(StringValue(string text[index - 1]))
    else
        match cell.MaxLength with
        | Some _ when index = 0 -> Result.Ok(IntValue text.Length)
        | Some length when index < 0 || index > length ->
            runtimeError OutOfRange (Some pos) $"String index {index} is out of range."
        | Some _ -> Result.Ok(StringValue " ")
        | None -> Result.Ok(StringValue "")

/// Changes a character of the text. Room that DIM made past the text can be written to, but the
/// string's length stays as it is.
let private writeCharacter (cell: Cell) index replacement pos =
    let text = asString cell.Value
    if index >= 1 && index <= text.Length then
        let replacementText = asString replacement
        let character = if replacementText = "" then ' ' else replacementText[0]
        cell.Value <- StringValue(text.Substring(0, index - 1) + string character + text.Substring index)
        Result.Ok()
    else
        match cell.MaxLength with
        | Some length when index >= 1 && index <= length -> Result.Ok()
        | _ -> runtimeError OutOfRange (Some pos) $"String index {index} is out of range."

let private writeSlice (cell: Cell) start finish replacement pos =
    match RuntimeValues.replaceSlice (asString cell.Value) (Option.toNullable cell.MaxLength) start (Option.toNullable finish) (asString replacement) with
    | Some text ->
        cell.Value <- StringValue text
        Result.Ok()
    | None ->
        let range = $"""{start} TO {finish |> Option.map string |> Option.defaultValue ""}"""
        runtimeError OutOfRange (Some pos) $"String range {range} is out of range."

let private allocateCells (storages: HirStorage list) =
    storages
    |> List.map (fun storage -> storage.Symbol, { Value = defaultValue storage.Type storage.Dimensions; MaxLength = None })
    |> Map.ofList

let private updateOutput line state =
    state.Options.Host.Screen.WriteText line
    { state with Output = state.Output @ [ line ] }

let private hostErrorText = function
    | ChannelNotFound(ChannelId channelId) -> $"Channel #{channelId} does not exist."
    | DeviceOpenFailed detail -> detail
    | UnsupportedHostOperation detail -> detail
    | InvalidHostArgument detail -> detail

let private mapMemoryFunctionError pos = function
    | InvalidHostArgument detail -> runtimeError BuiltInUnsupportedArguments (Some pos) detail
    | hostError -> runtimeError BuiltInFunctionNotImplemented (Some pos) (hostErrorText hostError)

let private mapMemoryStatementError pos = function
    | InvalidHostArgument detail -> runtimeError BuiltInUnsupportedArguments (Some pos) detail
    | hostError -> runtimeError BuiltInStatementNotImplemented (Some pos) (hostErrorText hostError)

let private peekMemory state pos name address =
    let operation =
        match normalizeIdentifier name with
        | "PEEK" -> state.Options.Host.Memory.Peek8
        | "PEEK_W" -> state.Options.Host.Memory.Peek16
        | "PEEK_L" -> state.Options.Host.Memory.Peek32
        | _ -> failwith $"Unsupported memory function '{name}'."

    match operation address with
    | Result.Ok value -> Result.Ok(IntValue value, state)
    | Result.Error hostError -> mapMemoryFunctionError pos hostError

let private pokeMemory state pos name address value =
    let operation =
        match normalizeIdentifier name with
        | "POKE" -> state.Options.Host.Memory.Poke8
        | "POKE_W" -> state.Options.Host.Memory.Poke16
        | "POKE_L" -> state.Options.Host.Memory.Poke32
        | _ -> failwith $"Unsupported memory statement '{name}'."

    match operation (address, value) with
    | Result.Ok() -> Result.Ok(Continue, state)
    | Result.Error hostError -> mapMemoryStatementError pos hostError

let private screenModeFromNumber = function
    | 4 -> QlMode4
    | 8 -> QlMode8
    | value -> ExtendedMode value

let private createExecutionGovernor settings sleeper =
    let targetStatementsPerSecond = max 1 settings.TargetStatementsPerSecond
    let maxRunAheadMilliseconds = max 0 settings.MaxRunAheadMilliseconds
    let stopwatch = Stopwatch.StartNew()
    let mutable executedStatements = 0L

    fun () ->
        executedStatements <- executedStatements + 1L
        let expectedElapsedMilliseconds =
            (float executedStatements * 1000.0) / float targetStatementsPerSecond
        let actualElapsedMilliseconds = stopwatch.Elapsed.TotalMilliseconds
        let runAheadMilliseconds = expectedElapsedMilliseconds - actualElapsedMilliseconds

        if runAheadMilliseconds > float maxRunAheadMilliseconds then
            let delay = int (Math.Ceiling(runAheadMilliseconds - float maxRunAheadMilliseconds))
            if delay > 0 then
                sleeper delay

let private reinitializeProgramState state program sourceProgram =
    { state with
        Program = program
        SourceProgram = sourceProgram
        Globals = allocateCells program.Globals
        Frames = []
        DataPointer = 0
        CurrentScreenChannel = ChannelId 1
        CurrentLineNumber = None
        NextLineNumber = None }
    |> resetErrorProcessing

let private qlSecondsFromDateTime (value: DateTime) =
    int64 (value.ToUniversalTime().Subtract(qlEpoch).TotalSeconds)

let private effectiveClock state =
    state.Options.Clock().ToUniversalTime().AddSeconds(float state.ClockOffsetSeconds)

let private writeOutputToChannel channelId line state pos =
    match channelId with
    | None ->
        state.Options.Host.Screen.WriteText line
        Result.Ok { state with Output = state.Output @ [ line ] }
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok channel ->
            channel.WriteText line
            let captureOutput =
                match channel.Kind with
                | NamedChannel "NUL" -> false
                | _ -> true
            if captureOutput then
                Result.Ok { state with Output = state.Output @ [ line ] }
            else
                Result.Ok state
        | Result.Error hostError ->
            runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)

let private writeRenderedOutputToChannel channelId renderedLine capturedLine state pos =
    match channelId with
    | None ->
        state.Options.Host.Screen.WriteText renderedLine
        Result.Ok { state with Output = state.Output @ [ capturedLine ] }
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok channel ->
            channel.WriteText renderedLine
            let captureOutput =
                match channel.Kind with
                | NamedChannel "NUL" -> false
                | _ -> true
            if captureOutput then
                Result.Ok { state with Output = state.Output @ [ capturedLine ] }
            else
                Result.Ok state
        | Result.Error hostError ->
            runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)

let private isScreenLikeOutputChannel channelId state =
    match channelId with
    | None -> true
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok (:? IScreenChannel) -> true
        | Result.Ok _ -> false
        | Result.Error _ -> false

/// The cursor's column in a window, and the number of columns that the window has.
let private printPosition channelId state =
    let host = state.Options.Host
    let position column (width, _, _, _) characterSize =
        let advance, _ = TextCells.size (host.Screen.GetMode()) characterSize
        column, max 1 (width / advance)
    match channelId |> Option.map host.Channels.Get with
    | Some(Result.Ok (:? IScreenChannel as channel)) ->
        position (fst (channel.GetCursor())) (channel.GetWindow()) (channel.GetCharacterSize())
    | _ -> position (fst (host.Screen.GetCursor())) (host.Screen.GetWindow()) (host.Screen.GetCharacterSize())

let private advanceScreenLine channelId state pos =
    match channelId with
    | None ->
        state.Options.Host.Screen.NewLine()
        Result.Ok state
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok (:? IScreenChannel as screenChannel) ->
            screenChannel.NewLine()
            Result.Ok state
        | Result.Ok _ ->
            Result.Ok state
        | Result.Error hostError ->
            runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)

let private readInputFromChannel channelId state pos =
    let rec waitForHostLine () =
        match state.Options.Host.Input.ReadLine() with
        | Some line -> Some line
        | None ->
            state.Options.Sleeper 50
            waitForHostLine ()

    let rec waitForChannelLine (reader: unit -> string option) =
        match reader () with
        | Some line -> Some line
        | None ->
            state.Options.Sleeper 50
            waitForChannelLine reader

    match channelId with
    | None ->
        match state.Options.Host.Channels.Get(ChannelId 1) with
        | Result.Ok channel -> Result.Ok(waitForChannelLine channel.ReadText)
        | Result.Error hostError ->
            runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok (:? SBRuntime.IScreenChannel as screenChannel) -> Result.Ok(waitForChannelLine screenChannel.ReadText)
        | Result.Ok channel -> Result.Ok(channel.ReadText())
        | Result.Error hostError ->
            runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)

let private validateScreenChannel channelId state pos =
    match channelId with
    | None -> Result.Ok()
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok channel ->
            match channel with
            | :? IScreenChannel -> Result.Ok()
            | _ ->
                runtimeError
                    UnsupportedChannelExecution
                    (Some pos)
                    $"Channel is not a screen channel for screen operation '{resolvedChannelId}'."
        | Result.Error hostError ->
            runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)

let private executeChannelScreenOp channelId state pos (channelAction: IScreenChannel -> unit) (defaultAction: IScreenDevice -> unit) =
    match channelId with
    | None ->
        defaultAction state.Options.Host.Screen
        Result.Ok state
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok (:? IScreenChannel as screenChannel) ->
            channelAction screenChannel
            Result.Ok state
        | Result.Ok _ ->
            let (ChannelId id) = resolvedChannelId
            runtimeError UnsupportedChannelExecution (Some pos) $"Channel #{id} is not a screen channel."
        | Result.Error hostError ->
            runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)

let private currentGraphicsScale channelId state =
    match channelId with
    | Some resolvedChannelId ->
        state.ChannelGraphicsScales
        |> Map.tryFind resolvedChannelId
        |> Option.defaultValue state.DefaultGraphicsScale
    | None -> state.DefaultGraphicsScale

let private currentDrawingWindow channelId state pos =
    match channelId with
    | None -> Result.Ok(state.Options.Host.Screen.GetWindow(), state.Options.Host.Screen.GetPan())
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok (:? IScreenChannel as screenChannel) ->
            Result.Ok(screenChannel.GetWindow(), screenChannel.GetPan())
        | Result.Ok _ ->
            let (ChannelId id) = resolvedChannelId
            runtimeError UnsupportedChannelExecution (Some pos) $"Channel #{id} is not a screen channel."
        | Result.Error hostError ->
            runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)

let private executeGraphicsOp channelId state pos (action: IGraphicsDevice -> unit) =
    let run nextState =
        currentDrawingWindow channelId nextState pos
        |> Result.bind (fun (window, pan) ->
            let scale = currentGraphicsScale channelId nextState
            nextState.Options.Host.Graphics.SelectChannel(channelId)
            nextState.Options.Host.Graphics.SetDrawingContext(window, pan, scale)
            action nextState.Options.Host.Graphics
            Result.Ok nextState)

    match channelId with
    | None -> run state
    | Some _ ->
        validateScreenChannel channelId state pos
        |> Result.bind (fun () -> run state)

let private withFrame frame state =
    { state with Frames = frame :: state.Frames }

let private popFrame state =
    match state.Frames with
    | frame :: rest -> { state with Frames = rest; CurrentScreenChannel = frame.ScreenChannel }
    | [] -> state

let rec private evalExpr state expr =
    match expr with
    // The interpreter has no unset value, so an omitted argument reads as 0.
    | Missing _ -> Result.Ok(IntValue 0, state)
    | Literal(ConstInt n, _, _) -> Result.Ok(IntValue n, state)
    | Literal(ConstFloat n, _, _) -> Result.Ok(FloatValue n, state)
    | Literal(ConstString s, _, _) -> Result.Ok(StringValue s, state)
    | ReadVar(symbolId, _, pos) ->
        requireCell state symbolId pos
        |> Result.map (fun cell -> cell.Value, state)
    | ReadArrayElem(symbolId, indexes, _, pos) ->
        requireCell state symbolId pos |> Result.bind (readSubscripted state indexes pos)
    | ReadStringChar(symbolId, index, _, pos) ->
        requireCell state symbolId pos |> Result.bind (readSubscripted state [ index ] pos)
    | DynamicReadVar(name, _, pos) ->
        requireDynamicCell state name pos
        |> Result.map (fun cell -> cell.Value, state)
    | DynamicReadArrayElem(name, indexes, _, pos) ->
        requireDynamicCell state name pos |> Result.bind (readSubscripted state indexes pos)
    | DynamicReadStringChar(name, index, _, pos) ->
        requireDynamicCell state name pos |> Result.bind (readSubscripted state [ index ] pos)
    | Unary(op, inner, hirType, unaryPos) ->
        evalExpr state inner
        |> Result.bind (fun (value, nextState) ->
            match op with
            | Identity
            | Hash
            | FollowedBy _
            | UnaryUnknown _ -> Result.Ok(value, nextState)
            | Negate -> Result.Ok(makeNumericValue hirType (-normalizeNumber value), nextState)
            // NOT is 1 for zero and 0 for anything else; ~~ inverts the bits of an integer.
            | BitwiseNot -> Result.Ok(IntValue(if normalizeNumber value = 0.0 then 1 else 0), nextState)
            | IntegerNot ->
                match tryInteger value with
                | Some number -> Result.Ok(IntValue(~~~number), nextState)
                | None -> runtimeError Overflow (Some unaryPos) "Overflow: the operand does not fit an integer.")
    | Binary(op, lhs, rhs, hirType, binaryPos) ->
        evalExpr state lhs
        |> Result.bind (fun (leftValue, leftState) ->
            evalExpr leftState rhs
            |> Result.bind (fun (rightValue, rightState) ->
                let compareNumbers cmp = if cmp (normalizeNumber leftValue) (normalizeNumber rightValue) then IntValue 1 else IntValue 0
                let compareStrings (cmp: int -> int -> bool) =
                    IntValue(if cmp (RuntimeValues.compareStrings false (asString leftValue) (asString rightValue)) 0 then 1 else 0)
                // AND, OR and XOR are logical: any number but 0 is true, and the result is 1 or 0.
                let logical combine =
                    IntValue(if combine (normalizeNumber leftValue <> 0.0) (normalizeNumber rightValue <> 0.0) then 1 else 0)
                // DIV, MOD, && and the like round their operands to integers. Dividing by zero, or an
                // operand that does not fit, is SuperBASIC's overflow error, which WHEN ERROR can trap.
                let integers operation =
                    match tryInteger leftValue, tryInteger rightValue with
                    | Some left, Some right when right <> 0 || (op <> IntegerDivide && op <> Modulo) ->
                        makeNumericValue HIR.HirType.Int (float (operation left right: int))
                    | _ -> FloatValue Double.NaN
                let result =
                    match op with
                    | Add -> makeNumericValue hirType (normalizeNumber leftValue + normalizeNumber rightValue)
                    | Subtract -> makeNumericValue hirType (normalizeNumber leftValue - normalizeNumber rightValue)
                    | Multiply -> makeNumericValue hirType (normalizeNumber leftValue * normalizeNumber rightValue)
                    | Divide -> FloatValue (normalizeNumber leftValue / normalizeNumber rightValue)
                    | Power -> FloatValue (Math.Pow(normalizeNumber leftValue, normalizeNumber rightValue))
                    | Concat -> StringValue (asString leftValue + asString rightValue)
                    | IntegerDivide -> integers RuntimeValues.floorDivide
                    | Modulo -> integers RuntimeValues.floorModulo
                    | BitwiseAnd -> logical (&&)
                    | BitwiseOr -> logical (||)
                    | BitwiseXor -> logical (<>)
                    | IntegerAnd -> integers (&&&)
                    | IntegerOr -> integers (|||)
                    | IntegerXor -> integers (^^^)
                    | Equal ->
                        match leftValue, rightValue with
                        | StringValue _, _
                        | _, StringValue _ -> compareStrings (=)
                        | _ -> compareNumbers (=)
                    | AlmostEqual ->
                        match leftValue, rightValue with
                        | StringValue _, _
                        | _, StringValue _ ->
                            IntValue(if RuntimeValues.almostEqualStrings (asString leftValue) (asString rightValue) then 1 else 0)
                        | IntValue _, IntValue _ -> compareNumbers (=)
                        | _ -> compareNumbers RuntimeValues.almostEqualFloats
                    | NotEqual ->
                        match leftValue, rightValue with
                        | StringValue _, _
                        | _, StringValue _ -> compareStrings (<>)
                        | _ -> compareNumbers (<>)
                    | LessThan ->
                        match leftValue, rightValue with
                        | StringValue _, _
                        | _, StringValue _ -> compareStrings (<)
                        | _ -> compareNumbers (<)
                    | LessThanOrEqual ->
                        match leftValue, rightValue with
                        | StringValue _, _
                        | _, StringValue _ -> compareStrings (<=)
                        | _ -> compareNumbers (<=)
                    | GreaterThan ->
                        match leftValue, rightValue with
                        | StringValue _, _
                        | _, StringValue _ -> compareStrings (>)
                        | _ -> compareNumbers (>)
                    | GreaterThanOrEqual ->
                        match leftValue, rightValue with
                        | StringValue _, _
                        | _, StringValue _ -> compareStrings (>=)
                        | _ -> compareNumbers (>=)
                    | SliceRange -> rightValue
                    | Instr ->
                        IntValue(RuntimeValues.findString (asString leftValue) (asString rightValue))
                    | BinaryUnknown _ -> IntValue 0
                match result with
                | FloatValue number when not (Double.IsFinite number) ->
                    runtimeError Overflow (Some binaryPos) "Overflow: a division by zero, or a value out of range."
                | _ -> Result.Ok(result, rightState)))
    | CallFunc(symbolId, args, hirType, pos) ->
        match state.Program.Routines |> List.tryFind (fun (routine: HirRoutine) -> routine.Symbol = symbolId) with
        | Some routine ->
            callRoutine state routine args pos
        | None ->
            let valueArgs = args |> List.choose (function | ValueArg expr -> Some expr | RefArg _ -> None)
            evalBuiltInFunction state symbolId valueArgs hirType pos

and private readSubscripted state indexes pos cell =
    evalExprList state indexes
    |> Result.bind (fun (indexValues, nextState) ->
        subscript cell indexValues pos
        |> Result.bind (function
            | Element entry -> Result.Ok(entry.Value, nextState)
            | Character(text, index) -> readCharacter text index pos |> Result.map (fun value -> value, nextState)
            // Lowering turns a slice that is read into calls of LEFT$, RIGHT$ and MID$.
            | Slice _ -> runtimeError InvalidArrayTarget (Some pos) "A string slice cannot be read here."))

and private evalExprList state exprs =
    let folder acc expr =
        acc
        |> Result.bind (fun (values, currentState) ->
            evalExpr currentState expr
            |> Result.map (fun (value, nextState) -> values @ [ value ], nextState))

    List.fold folder (Result.Ok([], state)) exprs

and private evalLineNumber state expr pos =
    evalExpr state expr
    |> Result.map (fun (value, nextState) -> asInt value, nextState)

and private evalBuiltInFunction state symbolId argExprs hirType pos =
    let name = symbolName state symbolId
    let normalizedName = normalizeIdentifier name
    let allowRangePair =
        match normalizedName, argExprs with
        | "RND", [ Binary(SliceRange, _, _, _, _) ] -> true
        | _ -> false
    let runtimeArgs =
        argExprs
        |> List.collect (function
            | Binary(SliceRange, lhs, rhs, _, _) -> [ lhs; rhs ]
            | expr -> [ expr ])

    evalExprList state runtimeArgs
    |> Result.bind (fun (values, nextState) ->
        match normalizedName, values with
        | "ERLIN", [] ->
            let value =
                nextState.LastError
                |> Option.bind _.LineNumber
                |> Option.defaultValue 0
            Result.Ok(IntValue value, nextState)
        | "ERNUM", [] ->
            let value =
                nextState.LastError
                |> Option.map _.Number
                |> Option.defaultValue 0
            Result.Ok(IntValue value, nextState)
        | ("ERR_NC" | "ERR_NJ" | "ERR_OM" | "ERR_OR" | "ERR_BO" | "ERR_NO" | "ERR_NF" | "ERR_EX" | "ERR_IU" | "ERR_EF" | "ERR_DF" | "ERR_BN" | "ERR_TE" | "ERR_FF" | "ERR_BP" | "ERR_FE" | "ERR_XP" | "ERR_OV" | "ERR_NI" | "ERR_RO" | "ERR_BL" as errorName), [] ->
            let value =
                match nextState.LastError with
                | Some errorInfo when errorInfo.Name = errorName -> 1
                | _ -> 0
            Result.Ok(IntValue value, nextState)
        | "BEEPING", [] ->
            Result.Ok(IntValue(if nextState.Options.Host.Sound.IsBeeping() then 1 else 0), nextState)
        | "BEEPING", _ ->
            runtimeError BuiltInArityMismatch (Some pos) $"Built-in function '{name}' expects zero arguments."
        // DIMN(array) is DIMN(array, 1).
        | "DIMN", arrayValue :: dimensionValues when dimensionValues.Length <= 1 ->
            match arrayValue with
            | ArrayValue _ ->
                let requestedDimension =
                    match dimensionValues with
                    | [ dimensionValue ] -> asInt dimensionValue
                    | _ -> 1
                let dimensions = getArrayDimensions arrayValue
                let value =
                    if requestedDimension >= 1 && requestedDimension <= dimensions.Length then
                        dimensions[requestedDimension - 1]
                    else
                        0
                Result.Ok(IntValue value, nextState)
            | _ ->
                runtimeError BuiltInUnsupportedArguments (Some pos) $"Built-in function '{name}' requires an array as its first argument."
        | "DIMN", _ ->
            runtimeError BuiltInArityMismatch (Some pos) $"Built-in function '{name}' expects one or two arguments."
        | ("PEEK" | "PEEK_W" | "PEEK_L"), [ addressValue ] ->
            peekMemory nextState pos name (asInt addressValue)
        | ("PEEK" | "PEEK_W" | "PEEK_L"), _ ->
            runtimeError BuiltInArityMismatch (Some pos) $"Built-in function '{name}' expects one argument."
        | _ ->
            BuiltInFunctions.evaluate
                name
                (hirType = HIR.HirType.Float)
                (fun () -> effectiveClock nextState)
                (fun () -> nextState.RandomSource)
                nextState.Options.Host.Environment.GetVariable
                nextState.Options.Host.Input.ReadKey
                nextState.Options.Sleeper
                nextState.Options.Host.Input.GetKeyRow
                (fun channelNumber ->
                    match nextState.Options.Host.Channels.Get(ChannelId channelNumber) with
                    | Result.Ok channel -> channel.IsEndOfFile()
                    | Result.Error _ -> true)
                allowRangePair
                (values |> List.map toRuntimeBuiltInValue)
            |> function
                // SQRT(-1), LN(0) and the like.
                | Result.Ok(Numeric(FloatNumber number)) when not (Double.IsFinite number) ->
                    runtimeError Overflow (Some pos) $"Overflow: '{name}' has no value for this argument."
                | Result.Ok value -> Result.Ok(fromRuntimeBuiltInValue value, nextState)
                | Result.Error(ArityMismatch message) -> runtimeError BuiltInArityMismatch (Some pos) message
                | Result.Error(UnsupportedArguments message) -> runtimeError BuiltInUnsupportedArguments (Some pos) message
                | Result.Error(NotImplemented message) -> runtimeError BuiltInFunctionNotImplemented (Some pos) message)

and private resolveChannelId state channelExpr =
    match channelExpr with
    | None -> Result.Ok(None, state)
    | Some(ExplicitChannel(expr: HirExpr)) ->
        evalExpr state expr
        |> Result.map (fun (value, nextState) -> Some(ChannelId(asInt value)), nextState)
    | Some(ImplicitChannel _) ->
        runtimeError UnsupportedChannelExecution None "Implicit channels are only supported for selected built-ins."

and private withResolvedChannel state channelExpr pos action =
    match channelExpr with
    | None -> action None state
    | Some(ExplicitChannel(expr: HirExpr)) ->
        evalExpr state expr
        |> Result.bind (fun (value, nextState) -> action (Some(ChannelId(asInt value))) nextState)
    | Some(ImplicitChannel(expr: HirExpr)) ->
        evalExpr state expr
        |> Result.bind (fun (value, nextState) ->
            match nextState.Options.Host.Channels.Open(asString value) with
            | Result.Ok channelId ->
                action (Some channelId) nextState
                |> Result.bind (fun (flow, finalState) ->
                    match finalState.Options.Host.Channels.Close(channelId) with
                    | Result.Ok() -> Result.Ok(flow, finalState)
                    | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError))
            | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError))

and private withEffectiveChannel state channelExpr defaultChannel pos action =
    match channelExpr with
    | Some _ -> withResolvedChannel state channelExpr pos action
    | None -> action defaultChannel state

and private defaultScreenChannelId state =
    Some(ChannelId 1)

and private resolveRequiredChannelId state channelExpr defaultChannel pos name =
    match channelExpr with
    | None -> Result.Ok(defaultChannel, state)
    | Some(ExplicitChannel(expr: HirExpr)) ->
        evalExpr state expr
        |> Result.map (fun (value, nextState) -> ChannelId(asInt value), nextState)
    | Some(ImplicitChannel _) ->
        runtimeError UnsupportedChannelExecution (Some pos) $"Built-in '{name}' does not support implicit channel execution."

and private reportErrorToChannel resolvedChannel errorInfo state pos =
    writeOutputToChannel resolvedChannel (formatReportedError errorInfo) state pos
    |> Result.bind (fun finalState -> advanceScreenLine resolvedChannel finalState pos)

and private resolveTarget state target =
    let subscripted indexes pos cell =
        match List.tryLast indexes with
        | Some(Binary(SliceRange, start, finish, _, _)) ->
            let elementIndexes = List.take (indexes.Length - 1) indexes
            evalExprList state (elementIndexes @ [ start; finish ])
            |> Result.bind (fun (values, nextState) ->
                let bound expr value = match expr with Missing _ -> None | _ -> Some(asInt value)
                let start = bound start values[elementIndexes.Length] |> Option.defaultValue 1
                let finish = bound finish (List.last values)
                if elementIndexes.IsEmpty then
                    Result.Ok(Slice(cell, start, finish), nextState)
                else
                    subscript cell (List.take elementIndexes.Length values) pos
                    |> Result.bind (function
                        | Element text -> Result.Ok(Slice(text, start, finish), nextState)
                        | _ -> runtimeError InvalidArrayTarget (Some pos) "Only a string can be sliced."))
        | _ ->
            evalExprList state indexes
            |> Result.bind (fun (indexValues, nextState) ->
                subscript cell indexValues pos |> Result.map (fun found -> found, nextState))
    match target with
    | WriteVar(symbolId, _, pos) -> requireCell state symbolId pos |> Result.map (fun cell -> Element cell, state)
    | DynamicWriteVar(name, _, pos) -> requireDynamicCell state name pos |> Result.map (fun cell -> Element cell, state)
    | WriteArrayElem(symbolId, indexes, _, pos) -> requireCell state symbolId pos |> Result.bind (subscripted indexes pos)
    | WriteStringChar(symbolId, index, _, pos) -> requireCell state symbolId pos |> Result.bind (subscripted [ index ] pos)
    | DynamicWriteArrayElem(name, indexes, _, pos) -> requireDynamicCell state name pos |> Result.bind (subscripted indexes pos)
    | DynamicWriteStringChar(name, index, _, pos) -> requireDynamicCell state name pos |> Result.bind (subscripted [ index ] pos)

and private resolveTargetCell state target =
    resolveTarget state target
    |> Result.bind (function
        | Element cell, nextState -> Result.Ok(cell, nextState)
        | (Character _ | Slice _), _ ->
            runtimeError
                InvalidReferenceActual
                (Some(targetPosition target))
                "String character targets cannot be used as by-reference storage locations.")

and private writeTarget state target value =
    let pos = targetPosition target
    coerceAssignmentValue (targetType target) pos value
    |> Result.bind (fun coercedValue ->
        resolveTarget state target
        |> Result.bind (function
            | Element cell, nextState ->
                storeValue cell coercedValue
                Result.Ok nextState
            | Character(cell, index), nextState ->
                writeCharacter cell index coercedValue pos |> Result.map (fun () -> nextState)
            | Slice(cell, start, finish), nextState ->
                writeSlice cell start finish coercedValue pos |> Result.map (fun () -> nextState)))

/// Runs a loop's body until advance, called after each pass, says there is no other, or the body
/// leaves the loop.
and private runLoop resolveLine gosubStack state loopId body (advance: unit -> bool) =
    let mutable current = state
    let mutable result = None
    while result.IsNone do
        match executeBlock resolveLine current body 0 gosubStack (fun state _ -> Result.Ok(Continue, state)) with
        | Result.Ok(ExitLoop exited, bodyState) when exited = loopId -> result <- Some(Result.Ok(Continue, bodyState))
        | Result.Ok(NextLoop other, _) as outcome when other <> loopId -> result <- Some outcome
        | Result.Ok((Continue | NextLoop _), bodyState) ->
            current <- bodyState
            if not (advance ()) then result <- Some(Result.Ok(Continue, bodyState))
        | outcome -> result <- Some outcome
    result.Value

/// Runs FOR over its values and ranges, all of which are evaluated before the first pass.
and private executeFor resolveLine gosubStack state loopId symbolId items body pos =
    evalExprList state (items |> List.collect forItemExprs)
    |> Result.bind (fun (values, nextState) ->
        requireCell nextState symbolId pos
        |> Result.map (fun cell -> cell, List.map normalizeNumber values, nextState))
    |> Result.bind (fun (cell, values, nextState) ->
        // The loop variable is a float, unless its name ends in %.
        let isInteger = (symbolName nextState symbolId).EndsWith '%'
        let setVariable value =
            cell.Value <- if isInteger then IntValue(int (RuntimeValues.roundToInteger value)) else FloatValue value
        let remaining = ref (items, values)
        // The end and step of the range that the current pass is in, if it is in one.
        let range = ref None

        // A range with no pass still sets the variable to its start.
        let rec startNextItem () =
            match remaining.Value with
            | ForValue _ :: otherItems, value :: otherValues ->
                remaining.Value <- otherItems, otherValues
                range.Value <- None
                setVariable value
                true
            | ForRange _ :: otherItems, start :: finish :: step :: otherValues ->
                remaining.Value <- otherItems, otherValues
                range.Value <- Some(finish, step)
                setVariable start
                RuntimeValues.forLoopCovers start finish step || startNextItem ()
            | _ -> false

        // The next pass of a range steps on from the variable, which the body may have changed.
        // After the last pass the variable keeps the value it had there.
        let advance () =
            let next =
                match range.Value with
                | Some(finish, step) -> RuntimeValues.nextForValue (normalizeNumber cell.Value) finish step
                | None -> nan
            if Double.IsNaN next then
                startNextItem ()
            else
                setVariable next
                true

        if startNextItem () then runLoop resolveLine gosubStack nextState loopId body advance
        else Result.Ok(Continue, nextState))

and private callRoutine state (routine: HirRoutine) args pos =
    let bindCallArg currentState parameter arg =
        match parameter.Binding, arg with
        | ReferenceBinding, RefArg target
        | FlexibleBinding, RefArg target ->
            resolveTargetCell currentState target
            |> Result.map (fun (cell, nextState) -> (parameter.Storage.Symbol, cell), nextState)
        // An omitted argument (PROC a,,b) leaves the formal at its type's empty value.
        | _, ValueArg(Missing _) ->
            let empty = { Value = defaultValue parameter.Storage.Type parameter.Storage.Dimensions; MaxLength = None }
            Result.Ok((parameter.Storage.Symbol, empty), currentState)
        | ReferenceBinding, ValueArg _ ->
            runtimeError InvalidReferenceActual (Some parameter.Storage.Position) $"Parameter '{parameter.Storage.Name}' requires a writable argument."
        | FlexibleBinding, ValueArg expr ->
            evalExpr currentState expr
            |> Result.map (fun (value, nextState) -> (parameter.Storage.Symbol, { Value = value; MaxLength = None }), nextState)

    let parameterCellsResult =
        ((Result.Ok([], state), List.zip routine.Parameters args)
         ||> List.fold (fun acc (parameter, arg) ->
             acc
             |> Result.bind (fun (pairs, currentState) ->
                 bindCallArg currentState parameter arg
                 |> Result.map (fun (pair, nextState) -> pairs @ [ pair ], nextState))))
        |> Result.map (fun (pairs, nextState) -> Map.ofList pairs, nextState)

    parameterCellsResult
    |> Result.bind (fun (parameterCells, stateAfterArgs) ->
        let localCells =
            allocateCells routine.Locals

        let frame =
            { Cells = Map.fold (fun acc key value -> Map.add key value acc) localCells parameterCells
              ReturnType = routine.ReturnType
              ScreenChannel = stateAfterArgs.CurrentScreenChannel }

        let stateWithFrame = withFrame frame stateAfterArgs

        let resolveLine = buildLineTargets routine.Body

        executeBlock resolveLine stateWithFrame routine.Body 0 [] (fun state _ -> Result.Ok(Continue, state))
        |> Result.bind (fun (flow, afterBody) ->
            let finalState = popFrame afterBody
            match flow, routine.ReturnType with
            | ReturnFromRoutine value, Some _ -> Result.Ok(value |> Option.defaultValue (IntValue 0), finalState)
            | ReturnFromRoutine _, None -> Result.Ok(IntValue 0, finalState)
            | BareReturn, _ -> Result.Ok(IntValue 0, finalState)
            | Continue, Some _ -> Result.Ok(IntValue 0, finalState)
            | Continue, None -> Result.Ok(IntValue 0, finalState)
            | TransferredContinue, Some _ -> Result.Ok(IntValue 0, finalState)
            | TransferredContinue, None -> Result.Ok(IntValue 0, finalState)
            | JumpToLine lineNumber, _ when routine.EndLineNumber = Some lineNumber -> Result.Ok(IntValue 0, finalState)
            // RETRY resumes after a RETRY_HERE that ran in a caller. An exception carries it out
            // of the expression or statement that called this routine.
            | ResumeAt point, _ -> raise (RetryUnwind(point, finalState))
            | StopExecution diagnostic, _ ->
                let detail = diagnostic |> Option.map (fun message -> " " + message) |> Option.defaultValue ""
                runtimeError EscapedStop (Some pos) ($"STOP escaped from routine '{routine.Name}'." + detail)
            | JumpToLine lineNumber, _ -> runtimeError MissingGotoTarget (Some pos) $"GOTO target line {lineNumber} does not exist in routine '{routine.Name}'."
            | GosubToLine lineNumber, _ -> runtimeError MissingGosubTarget (Some pos) $"GOSUB target line {lineNumber} does not exist in routine '{routine.Name}'."
            | RetryError _, _
            | ContinueError _, _
            | ReplaceProgram _, _
            | RestartProgram _, _
            | ExitLoop _, _
            | NextLoop _, _ -> runtimeError EscapedLoopControl (Some pos) $"Loop control escaped from routine '{routine.Name}'."))

and private executeBuiltInCall state kind channel args targets pos =
    match kind with
    | Print ->
        withEffectiveChannel state channel (defaultScreenChannelId state) pos (fun resolvedChannel stateAfterChannel ->
            evalExprList stateAfterChannel args
            |> Result.bind (fun (values, nextState) ->
                let suppressNewline, printableValues =
                    match List.rev values with
                    | StringValue sentinel :: rest when sentinel = printContinueSentinel -> true, List.rev rest
                    | _ -> false, values
                let capturedLine =
                    printableValues
                    |> List.map toRuntimeBuiltInValue
                    |> BuiltInStatements.formatPrintLine
                let renderedLine =
                    if isScreenLikeOutputChannel resolvedChannel nextState then
                        let column, columns =
                            if List.exists isPrintSeparator printableValues then printPosition resolvedChannel nextState
                            else 0, Int32.MaxValue
                        formatScreenPrintValues column columns printableValues
                    else
                        capturedLine
                writeRenderedOutputToChannel resolvedChannel renderedLine capturedLine nextState pos
                |> Result.bind (fun finalState ->
                    if suppressNewline then Result.Ok finalState
                    else advanceScreenLine resolvedChannel finalState pos)
                |> Result.map (fun finalState -> Continue, finalState)))
    | BuiltInKind.Input ->
        withEffectiveChannel state channel (defaultScreenChannelId state) pos (fun resolvedChannel stateAfterChannel ->
            let promptStateResult =
                if List.isEmpty args then
                    Result.Ok stateAfterChannel
                else
                    let promptText =
                        // Prompts are laid out by the PRINT markers among them (AstToHir.lowerInputArgs);
                        // prompts that meet, after ';', are written one after the other.
                        let text = Text.StringBuilder()
                        let mutable column = 0
                        let append (piece: string) =
                            text.Append(piece) |> ignore
                            column <- column + piece.Length
                        let rec layOut remaining =
                            match remaining with
                            | [] -> ()
                            | Literal(ConstString marker, _, _) :: rest when marker = printContinueSentinel -> layOut rest
                            | Literal(ConstString marker, _, _) :: rest when marker = printCommaSentinel ->
                                append (System.String(' ', max 1 (((column / 8) + 1) * 8 - column)))
                                layOut rest
                            | Literal(ConstString marker, _, _) :: rest when marker = printPlingSentinel ->
                                if column > 0 then append " "
                                layOut rest
                            | Literal(ConstString marker, _, _) :: rest when marker = printNewlineSentinel ->
                                text.Append('\n') |> ignore
                                column <- 0
                                layOut rest
                            | Literal(ConstString marker, _, _) :: target :: rest when marker = printToSentinel ->
                                match evalExpr stateAfterChannel target with
                                | Result.Ok(value, _) when asInt value > column -> append (System.String(' ', asInt value - column))
                                | _ -> ()
                                layOut rest
                            | expr :: rest ->
                                match evalExpr stateAfterChannel expr with
                                | Result.Ok(value, _) -> append (asString value)
                                | Result.Error _ -> ()
                                layOut rest
                        layOut args
                        text.ToString()
                    writeOutputToChannel resolvedChannel promptText stateAfterChannel pos

            promptStateResult
            |> Result.bind (fun promptState ->
                readInputFromChannel resolvedChannel promptState pos
                |> Result.map BuiltInStatements.splitInputLine
                |> Result.bind (fun sourceValues ->
                    let assignInput currentState target index =
                        let raw = if index < sourceValues.Length then sourceValues[index] else ""
                        let expectedType =
                            match target with
                            | WriteVar(_, HIR.HirType.String, _)
                            | WriteArrayElem(_, _, HIR.HirType.String, _)
                            | DynamicWriteVar(_, HIR.HirType.String, _)
                            | DynamicWriteArrayElem(_, _, HIR.HirType.String, _) -> BuiltInInputType.InputString
                            | WriteVar(_, HIR.HirType.Float, _)
                            | WriteArrayElem(_, _, HIR.HirType.Float, _)
                            | DynamicWriteVar(_, HIR.HirType.Float, _)
                            | DynamicWriteArrayElem(_, _, HIR.HirType.Float, _) -> BuiltInInputType.InputFloat
                            | WriteVar(_, HIR.HirType.Void, _)
                            | WriteArrayElem(_, _, HIR.HirType.Void, _)
                            | DynamicWriteVar(_, HIR.HirType.Void, _)
                            | DynamicWriteArrayElem(_, _, HIR.HirType.Void, _) ->
                                // Unsuffixed numeric INPUT targets can still reach HIR as Void
                                // when semantic typing remains unresolved; SuperBASIC defaults these
                                // to real-valued input rather than truncating to integer.
                                BuiltInInputType.InputFloat
                            | _ -> BuiltInInputType.InputInt
                        writeTarget currentState target (BuiltInStatements.parseInputValue expectedType raw |> fromRuntimeBuiltInValue)

                    ((Result.Ok promptState, targets |> List.indexed)
                     ||> List.fold (fun acc (index, target) ->
                         acc |> Result.bind (fun currentState -> assignInput currentState target index)))
                    |> Result.map (fun nextState -> Continue, nextState))))
    | Reference -> Result.Ok(Continue, state)
    | NamedBuiltIn name ->
        let normalized = normalizeIdentifier name
        let separatedArgs = args
        let args = withoutSeparators args
        let args =
            match normalized with
            // These draw where TO stands before a point, and only move there otherwise.
            | "LINE" | "LINE_R" | "ARC" | "ARC_R" -> args
            | _ when flattensRangeArguments normalized -> flattenRangeArguments args
            | _ -> args
        let unsupportedChannel () =
            match channel with
            | Some _ -> runtimeError UnsupportedChannelExecution (Some pos) $"Built-in '{name}' does not support channel execution in the interpreter yet."
            | None -> Result.Ok(Continue, state)

        let requireArity expected actual =
            if actual = expected then Result.Ok()
            else runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects {expected} argument(s)."

        let requireAtLeast minimum actual =
            if actual >= minimum then Result.Ok()
            else runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects at least {minimum} argument(s)."

        let requireChannelId resolvedChannel =
            match resolvedChannel with
            | Some channelId -> Result.Ok channelId
            | None -> runtimeError UnsupportedChannelExecution (Some pos) $"Built-in '{name}' requires a channel id."

        let executeScreenOp expectedArgCount atLeast (action: ChannelId option -> RuntimeState -> int list -> Result<RuntimeState, RuntimeError>) =
            withEffectiveChannel state channel (defaultScreenChannelId state) pos (fun resolvedChannel stateAfterChannel ->
                validateScreenChannel resolvedChannel stateAfterChannel pos
                |> Result.bind (fun () ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        let arityCheck =
                            if atLeast then requireAtLeast expectedArgCount values.Length
                            else requireArity expectedArgCount values.Length
                        arityCheck
                        |> Result.bind (fun () ->
                            let numericArgs = values |> List.map asInt
                            action resolvedChannel nextState numericArgs
                            |> Result.map (fun finalState -> Continue, finalState)))))

        let executeGraphicsStatement (body: ChannelId option -> RuntimeState -> Result<ControlFlow * RuntimeState, RuntimeError>) =
            withEffectiveChannel state channel (defaultScreenChannelId state) pos (fun resolvedChannel stateAfterChannel ->
                validateScreenChannel resolvedChannel stateAfterChannel pos
                |> Result.bind (fun () -> body resolvedChannel stateAfterChannel))

        let executeOptionalGraphicsStatement (body: ChannelId option -> RuntimeState -> Result<ControlFlow * RuntimeState, RuntimeError>) =
            withEffectiveChannel state channel (defaultScreenChannelId state) pos (fun resolvedChannel stateAfterChannel ->
                validateScreenChannel resolvedChannel stateAfterChannel pos
                |> Result.bind (fun () -> body resolvedChannel stateAfterChannel))

        let trySplitRange expr =
            match expr with
            | Binary(SliceRange, lhs, rhs, _, _) -> Some(lhs, rhs)
            | _ -> None

        let parseCircleGroups values =
            let rec loop remaining =
                match remaining with
                | [] -> Some []
                | [ x; y; radius ] ->
                    Some [ Choice1Of2(x, y, radius) ]
                | [ x; y; radius; ratio; ecc ] ->
                    Some [ Choice2Of2(x, y, radius, ratio, ecc) ]
                | x :: y :: radius :: ratio :: ecc :: rest ->
                    match loop rest with
                    | Some groups -> Some(Choice2Of2(x, y, radius, ratio, ecc) :: groups)
                    | None ->
                        match loop (ratio :: ecc :: rest) with
                        | Some groups -> Some(Choice1Of2(x, y, radius) :: groups)
                        | None -> None
                | x :: y :: radius :: rest ->
                    match loop rest with
                    | Some groups -> Some(Choice1Of2(x, y, radius) :: groups)
                    | None -> None
                | _ -> None

            loop values

        let executeArcStatement relative =
            let invalidArcArity () =
                runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects arguments in groups of x1,y1 TO x2,y2,angle or TO x2,y2,angle."

            let validateArcAngle value =
                if abs value >= (2.0 * Math.PI) then
                    runtimeError BuiltInUnsupportedArguments (Some pos) $"Built-in statement '{name}' requires ABS(angle) to be less than 2*PI."
                else
                    Result.Ok()

            let executeArcGroup resolvedChannel currentState useCurrentPoint x1Expr y1Expr x2Expr y2Expr angleExpr =
                let startResult =
                    match x1Expr, y1Expr with
                    | Some sx, Some sy ->
                        evalExpr currentState sx
                        |> Result.bind (fun (x1Value, stateAfterX1) ->
                            evalExpr stateAfterX1 sy
                            |> Result.map (fun (y1Value, stateAfterY1) -> Some(normalizeNumber x1Value, normalizeNumber y1Value), stateAfterY1))
                    | _ -> Result.Ok(None, currentState)

                startResult
                |> Result.bind (fun (startPoint, stateAfterStart) ->
                    evalExpr stateAfterStart x2Expr
                    |> Result.bind (fun (x2Value, stateAfterX2) ->
                        evalExpr stateAfterX2 y2Expr
                        |> Result.bind (fun (y2Value, stateAfterY2) ->
                            evalExpr stateAfterY2 angleExpr
                            |> Result.bind (fun (angleValue, stateAfterAngle) ->
                                let x2 = normalizeNumber x2Value
                                let y2 = normalizeNumber y2Value
                                let angle = normalizeNumber angleValue

                                validateArcAngle angle
                                |> Result.bind (fun () ->
                                    let startX, startY =
                                        match startPoint with
                                        | Some(x1, y1) -> x1, y1
                                        | None when useCurrentPoint -> Double.NaN, Double.NaN
                                        | None -> Double.NaN, Double.NaN

                                    executeGraphicsOp resolvedChannel stateAfterAngle pos (fun graphics ->
                                        if relative then
                                            graphics.ArcRelative(startX, startY, x2, y2, angle)
                                        else
                                            graphics.Arc(startX, startY, x2, y2, angle)))))))

            let rec executeArcGroups resolvedChannel currentState pendingEndX remaining =
                match pendingEndX, remaining with
                | None, [] -> Result.Ok currentState
                | Some _, [] -> invalidArcArity ()
                | Some endXExpr, y2Expr :: angleOrContinuation :: rest ->
                    let angleExpr, nextEndX =
                        match trySplitRange angleOrContinuation with
                        | Some(angleExpr, chainedEndXExpr) -> angleExpr, Some chainedEndXExpr
                        | None -> angleOrContinuation, None

                    executeArcGroup resolvedChannel currentState true None None endXExpr y2Expr angleExpr
                    |> Result.bind (fun stateAfterGroup -> executeArcGroups resolvedChannel stateAfterGroup nextEndX rest)
                | None, Binary(SliceRange, Missing _, endXExpr, _, _) :: rest ->
                    executeArcGroups resolvedChannel currentState (Some endXExpr) rest
                | None, x1Expr :: Binary(SliceRange, y1Expr, x2Expr, _, _) :: y2Expr :: angleOrContinuation :: rest ->
                    let angleExpr, nextEndX =
                        match trySplitRange angleOrContinuation with
                        | Some(angleExpr, chainedEndXExpr) -> angleExpr, Some chainedEndXExpr
                        | None -> angleOrContinuation, None

                    executeArcGroup resolvedChannel currentState false (Some x1Expr) (Some y1Expr) x2Expr y2Expr angleExpr
                    |> Result.bind (fun stateAfterGroup -> executeArcGroups resolvedChannel stateAfterGroup nextEndX rest)
                | None, x1Expr :: y1Expr :: x2Expr :: y2Expr :: angleExpr :: rest ->
                    executeArcGroup resolvedChannel currentState false (Some x1Expr) (Some y1Expr) x2Expr y2Expr angleExpr
                    |> Result.bind (fun stateAfterGroup -> executeArcGroups resolvedChannel stateAfterGroup None rest)
                | None, x2Expr :: y2Expr :: angleExpr :: rest ->
                    executeArcGroup resolvedChannel currentState true None None x2Expr y2Expr angleExpr
                    |> Result.bind (fun stateAfterGroup -> executeArcGroups resolvedChannel stateAfterGroup None rest)
                | _ -> invalidArcArity ()

            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    executeArcGroups resolvedChannel stateAfterChannel None args
                    |> Result.map (fun finalState -> Continue, finalState))

        /// LINE and LINE_R: a point after TO is drawn to, from the last one; any other is only moved to.
        let executeLineStatement relative =
            let rec coordinates remaining =
                match remaining with
                | [] -> []
                | Binary(SliceRange, Missing _, x, _, _) :: rest -> (x, true) :: coordinates rest
                | Binary(SliceRange, y, x, _, _) :: rest -> (y, false) :: (x, true) :: coordinates rest
                | coordinate :: rest -> (coordinate, false) :: coordinates rest

            let rec drawPoints (graphics: IGraphicsDevice) points =
                match points with
                | (false, (x1, y1)) :: (true, (x2, y2)) :: rest when not relative ->
                    graphics.Line(x1, y1, x2, y2)
                    drawPoints graphics rest
                | (isDrawnTo, (x, y)) :: rest ->
                    match relative, isDrawnTo with
                    | false, false -> graphics.MoveTo(x, y)
                    | false, true -> graphics.Draw(x, y)
                    | true, false -> graphics.MoveRelative(x, y)
                    | true, true -> graphics.LineRelative([ x; y ])
                    drawPoints graphics rest
                | [] -> ()

            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                let coordinates = coordinates args
                evalExprList stateAfterChannel (coordinates |> List.map fst)
                |> Result.bind (fun (values, nextState) ->
                    requireAtLeast 2 values.Length
                    |> Result.bind (fun () ->
                        if values.Length % 2 <> 0 then
                            runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects an even number of coordinate arguments."
                        else
                            let points =
                                List.zip coordinates (values |> List.map normalizeNumber)
                                |> List.chunkBySize 2
                                |> List.choose (function
                                    | [ ((_, isDrawnTo), x); (_, y) ] -> Some(isDrawnTo, (x, y))
                                    | _ -> None)
                            executeGraphicsOp resolvedChannel nextState pos (fun graphics -> drawPoints graphics points)
                            |> Result.map (fun finalState -> Continue, finalState))))

        let executePointStatement relative =
            executeGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    requireAtLeast 2 values.Length
                    |> Result.bind (fun () ->
                        if values.Length % 2 <> 0 then
                            runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects an even number of coordinate arguments."
                        else
                            executeGraphicsOp resolvedChannel nextState pos (fun graphics ->
                                for point in values |> List.map normalizeNumber |> List.chunkBySize 2 do
                                    match point with
                                    | [ x; y ] when relative -> graphics.PointRelative(x, y)
                                    | [ x; y ] -> graphics.Point(x, y)
                                    | _ -> ())
                            |> Result.map (fun finalState -> Continue, finalState))))

        /// CLS, SCROLL and PAN: the last argument chooses a part of the window, those of parts.
        let windowPart parts part (action: unit -> Result<RuntimeState, RuntimeError>) =
            if List.contains part parts then action ()
            else runtimeError BuiltInUnsupportedArguments (Some pos) $"Built-in statement '{name}' does not take {part} as a part of the window."

        /// The figures of a CIRCLE or ELLIPSE statement: a semicolon stands between them.
        let circleGroups values =
            let ends =
                separatedArgs
                |> List.indexed
                |> List.choose (function
                    | index, Unary(FollowedBy Semicolon, _, _, _) -> Some(index + 1)
                    | _ -> None)
            if ends.IsEmpty || separatedArgs.Length <> List.length values then
                parseCircleGroups values
            else
                List.pairwise (0 :: ends @ [ values.Length ])
                |> List.map (fun (first, last) -> parseCircleGroups values[first .. last - 1])
                |> List.fold (Option.map2 (@)) (Some [])

        let executeCircleStatement relative =
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        requireAtLeast 3 values.Length
                        |> Result.bind (fun () ->
                            match circleGroups values with
                            | None ->
                                runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects arguments in groups of 3 or 5."
                            | Some groups ->
                                groups
                                |> List.fold
                                    (fun acc group ->
                                        acc
                                        |> Result.bind (fun currentState ->
                                            match group with
                                            | Choice1Of2(x, y, radius) ->
                                                if relative then
                                                    executeGraphicsOp resolvedChannel currentState pos (fun graphics -> graphics.CircleRelative(normalizeNumber x, normalizeNumber y, normalizeNumber radius))
                                                else
                                                    executeGraphicsOp resolvedChannel currentState pos (fun graphics -> graphics.Circle(normalizeNumber x, normalizeNumber y, normalizeNumber radius))
                                            | Choice2Of2(x, y, radius, ratio, ecc) ->
                                                if relative then
                                                    executeGraphicsOp resolvedChannel currentState pos (fun graphics -> graphics.EllipseRelative(normalizeNumber x, normalizeNumber y, normalizeNumber radius, normalizeNumber ratio, normalizeNumber ecc))
                                                else
                                                    executeGraphicsOp resolvedChannel currentState pos (fun graphics -> graphics.Ellipse(normalizeNumber x, normalizeNumber y, normalizeNumber radius, normalizeNumber ratio, normalizeNumber ecc))))
                                    (Result.Ok nextState)
                                |> Result.map (fun finalState -> Continue, finalState))))

        match normalized with
        | "STOP" ->
            let diagnostic = match args with [Literal(ConstString message, _, _)] -> Some message | _ -> None
            Result.Ok(StopExecution diagnostic, state)
        | ("POKE" | "POKE_W" | "POKE_L") ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [ addressValue; dataValue ] ->
                        pokeMemory nextState pos name (asInt addressValue) (asInt dataValue)
                    | _ ->
                        runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects two arguments."))
        | "MODE" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 1 values.Length
                    |> Result.bind (fun () ->
                        let requestedMode =
                            values
                            |> List.head
                            |> asInt
                            |> screenModeFromNumber

                        match nextState.Options.Host.Screen.SetMode requestedMode with
                        | Result.Ok() -> Result.Ok(Continue, nextState)
                        | Result.Error hostError ->
                            runtimeError BuiltInStatementNotImplemented (Some pos) (hostErrorText hostError))))
        | "RANDOMISE" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [] ->
                        let seed = int (nextState.Options.Clock().Subtract(DateTime.UnixEpoch).TotalSeconds)
                        Result.Ok(Continue, { nextState with RandomSource = QlRandom(seed) :> Random })
                    | [ seedValue ] ->
                        Result.Ok(Continue, { nextState with RandomSource = QlRandom(asInt seedValue) :> Random })
                    | _ ->
                        runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects zero or one argument."))
        | "RUN" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [] -> Result.Ok(RestartProgram(nextState.Program, nextState.SourceProgram, None), resetErrorProcessing nextState)
                    | [ lineValue ] -> Result.Ok(RestartProgram(nextState.Program, nextState.SourceProgram, Some(asInt lineValue)), resetErrorProcessing nextState)
                    | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects zero or one argument."))
        | "NEW" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                requireArity 0 args.Length
                |> Result.map (fun () ->
                    let emptyProgram =
                        { state.Program with
                            Globals = []
                            Routines = []
                            DataEntries = []
                            RestorePoints = []
                            Main = [] }
                    ReplaceProgram(emptyProgram, Some(SyntaxAst.Program(pos, []))), resetErrorProcessing state))
        | "LOAD" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [ pathValue ] ->
                        match nextState.Options.LoadProgram(asString pathValue) with
                        | Result.Ok loaded ->
                            Result.Ok(ReplaceProgram(loaded.Hir, Some loaded.Ast), resetErrorProcessing nextState)
                        | Result.Error message ->
                            runtimeError UnsupportedChannelExecution (Some pos) message
                    | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects one argument."))
        | "LRUN" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [ pathValue ] ->
                        match nextState.Options.LoadProgram(asString pathValue) with
                        | Result.Ok loaded ->
                            Result.Ok(RestartProgram(loaded.Hir, Some loaded.Ast, None), resetErrorProcessing nextState)
                        | Result.Error message ->
                            runtimeError UnsupportedChannelExecution (Some pos) message
                    | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects one argument."))
        | "MERGE" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values, nextState.SourceProgram with
                    | [ pathValue ], Some currentAst ->
                        match nextState.Options.MergeProgram(currentAst, asString pathValue) with
                        | Result.Ok loaded ->
                            Result.Ok(ReplaceProgram(loaded.Hir, Some loaded.Ast), resetErrorProcessing nextState)
                        | Result.Error message ->
                            runtimeError UnsupportedChannelExecution (Some pos) message
                    | [ _ ], None ->
                        runtimeError BuiltInStatementNotImplemented (Some pos) "MERGE requires source program support."
                    | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects one argument."))
        | "MRUN" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values, nextState.SourceProgram with
                    | [ pathValue ], Some currentAst ->
                        match nextState.Options.MergeProgram(currentAst, asString pathValue) with
                        | Result.Ok loaded ->
                            Result.Ok(RestartProgram(loaded.Hir, Some loaded.Ast, None), resetErrorProcessing nextState)
                        | Result.Error message ->
                            runtimeError UnsupportedChannelExecution (Some pos) message
                    | [ _ ], None ->
                        runtimeError BuiltInStatementNotImplemented (Some pos) "MRUN requires source program support."
                    | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects one argument."))
        | "REPORT" ->
            withEffectiveChannel state channel (Some(ChannelId 0)) pos (fun resolvedChannel stateAfterChannel ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    let reportedError =
                        match values, nextState.LastError with
                        | [], Some errorInfo -> Some errorInfo
                        | [], None -> None
                        | [ errorNumber ], _ ->
                            let number = asInt errorNumber
                            let name, description =
                                qlErrorTable.Values
                                |> Seq.tryFind (fun (candidateNumber, _, _) -> candidateNumber = number)
                                |> Option.map (fun (_, candidateName, candidateDescription) -> candidateName, candidateDescription)
                                |> Option.defaultValue("ERR_NI", "Not implemented")
                            Some {
                                Number = number
                                Name = name
                                Description = description
                                LineNumber = None
                                RetryLineNumber = None
                                ContinueLineNumber = None
                                RuntimeError = { Code = BuiltInStatementNotImplemented; Message = description; Position = Some pos }
                            }
                        | _ -> None

                    match reportedError with
                    | None when values.Length <= 1 -> Result.Ok(Continue, nextState)
                    | None -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects zero or one argument."
                    | Some errorInfo when values.Length <= 1 ->
                        reportErrorToChannel resolvedChannel errorInfo nextState pos
                        |> Result.map (fun finalState -> Continue, finalState)
                    | Some _ ->
                        runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects zero or one argument."))
        | "CONTINUE" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                if not state.InErrorHandler then
                    runtimeError BuiltInStatementNotImplemented (Some pos) "CONTINUE is only valid inside WHEN ERROR."
                else
                    evalExprList state args
                    |> Result.bind (fun (values, nextState) ->
                        match values with
                        | [] -> Result.Ok(ContinueError None, nextState)
                        | [ lineValue ] -> Result.Ok(ContinueError(Some(asInt lineValue)), nextState)
                        | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects zero or one argument."))
        | "RETRY" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                if not state.InErrorHandler then
                    runtimeError BuiltInStatementNotImplemented (Some pos) "RETRY is only valid inside WHEN ERROR."
                else
                    evalExprList state args
                    |> Result.bind (fun (values, nextState) ->
                        match values with
                        | [] -> Result.Ok(RetryError None, nextState)
                        | [ lineValue ] -> Result.Ok(RetryError(Some(asInt lineValue)), nextState)
                        | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects zero or one argument."))
        | "OPEN" ->
            resolveRequiredChannelId state channel (ChannelId 3) pos name
            |> Result.bind (fun (channelId, stateAfterChannel) ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 1 values.Length
                    |> Result.bind (fun () ->
                        match values with
                        | [ pathValue ] ->
                            match nextState.Options.Host.Channels.OpenAs(channelId, asString pathValue) with
                            | Result.Ok() -> Result.Ok(Continue, nextState)
                            | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)
                        | _ -> Result.Ok(Continue, nextState))))
        | "OPEN_IN" ->
            resolveRequiredChannelId state channel (ChannelId 3) pos name
            |> Result.bind (fun (channelId, stateAfterChannel) ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 1 values.Length
                    |> Result.bind (fun () ->
                        match values with
                        | [ pathValue ] ->
                            match nextState.Options.Host.Files.OpenFileAs(channelId, asString pathValue, OpenForInput) with
                            | Result.Ok() -> Result.Ok(Continue, nextState)
                            | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)
                        | _ -> Result.Ok(Continue, nextState))))
        | "OPEN_NEW" ->
            resolveRequiredChannelId state channel (ChannelId 3) pos name
            |> Result.bind (fun (channelId, stateAfterChannel) ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 1 values.Length
                    |> Result.bind (fun () ->
                        match values with
                        | [ pathValue ] ->
                            match nextState.Options.Host.Files.OpenFileAs(channelId, asString pathValue, OpenForOutput) with
                            | Result.Ok() -> Result.Ok(Continue, nextState)
                            | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)
                        | _ -> Result.Ok(Continue, nextState))))
        | "APPEND" ->
            resolveRequiredChannelId state channel (ChannelId 3) pos name
            |> Result.bind (fun (channelId, stateAfterChannel) ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 1 values.Length
                    |> Result.bind (fun () ->
                        match values with
                        | [ pathValue ] ->
                            match nextState.Options.Host.Files.OpenFileAs(channelId, asString pathValue, OpenForAppend) with
                            | Result.Ok() -> Result.Ok(Continue, nextState)
                            | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)
                        | _ -> Result.Ok(Continue, nextState))))
        | "CLOSE" ->
            resolveRequiredChannelId state channel (ChannelId 3) pos name
            |> Result.bind (fun (channelId, stateAfterChannel) ->
                requireArity 0 args.Length
                |> Result.bind (fun () ->
                    match stateAfterChannel.Options.Host.Channels.Close(channelId) with
                    | Result.Ok() -> Result.Ok(Continue, stateAfterChannel)
                    | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)))
        | "DIR" ->
            withEffectiveChannel state channel (defaultScreenChannelId state) pos (fun resolvedChannel stateAfterChannel ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    if values.Length > 1 then
                        runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects zero or one argument."
                    else
                        let pathSpec =
                            match values with
                            | [] -> None
                            | [ pathValue ] -> Some(asString pathValue)
                            | _ -> None
                        match nextState.Options.Host.Files.ListDirectory(pathSpec) with
                        | Result.Error hostError ->
                            runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)
                        | Result.Ok entries ->
                            ((Result.Ok nextState, entries)
                             ||> List.fold (fun acc entry ->
                                 acc
                                 |> Result.bind (fun currentState ->
                                     writeOutputToChannel resolvedChannel entry currentState pos
                                     |> Result.bind (fun stateAfterWrite -> advanceScreenLine resolvedChannel stateAfterWrite pos))))
                            |> Result.map (fun finalState -> Continue, finalState)))
        | "DELETE" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [ pathValue ] ->
                        match nextState.Options.Host.Files.Delete(asString pathValue) with
                        | Result.Ok() -> Result.Ok(Continue, nextState)
                        | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)
                    | _ ->
                        runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects one argument."))
        | "COPY"
        | "COPY_N" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [ sourcePath; targetPath ] ->
                        match nextState.Options.Host.Files.Copy(asString sourcePath, asString targetPath) with
                        | Result.Ok() -> Result.Ok(Continue, nextState)
                        | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)
                    | _ ->
                        runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects two arguments."))
        | "MOVE" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [ sourcePath; targetPath ] ->
                        match nextState.Options.Host.Files.Move(asString sourcePath, asString targetPath) with
                        | Result.Ok() -> Result.Ok(Continue, nextState)
                        | Result.Error hostError -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)
                    | _ ->
                        runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects two arguments."))
        | "PAUSE" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | []
                    | [ _ ] ->
                        // Without a value it waits for a key as long as it takes, as with a negative one.
                        let frames =
                            match values with
                            | [ value ] -> RuntimeValues.roundToInteger (normalizeNumber value) |> max -32768.0 |> min 32767.0 |> int
                            | _ -> -1

                        BuiltInFunctions.readKeyWithin
                            nextState.Options.Host.Input.ReadKey
                            nextState.Options.Clock
                            nextState.Options.Sleeper
                            frames
                        |> ignore

                        Result.Ok(Continue, nextState)
                    | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects one value at most."))
        | "WAIT" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 1 values.Length
                    |> Result.map (fun () ->
                        let duration =
                            values
                            |> List.head
                            |> asInt
                            |> max 0

                        nextState.Options.Host.Input.Flush()

                        let rec pause remaining =
                            if remaining > 0 then
                                if nextState.Options.Host.Input.KeyAvailable() then
                                    nextState.Options.Host.Input.ReadKey() |> ignore
                                else
                                    let slice = min 20 remaining
                                    nextState.Options.Sleeper slice
                                    pause (remaining - slice)

                        pause duration
                        Continue, nextState)))
        | "SDATE" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [ desiredDate ] ->
                        let offset = int64 (asInt desiredDate) - qlSecondsFromDateTime (nextState.Options.Clock())
                        Result.Ok(Continue, { nextState with ClockOffsetSeconds = offset })
                    | [ year; month; day; hours; minutes; seconds ] ->
                        let desired = DateTime(asInt year, asInt month, asInt day, asInt hours, asInt minutes, asInt seconds, DateTimeKind.Utc)
                        let offset = qlSecondsFromDateTime desired - qlSecondsFromDateTime (nextState.Options.Clock())
                        Result.Ok(Continue, { nextState with ClockOffsetSeconds = offset })
                    | _ ->
                        runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects one or six arguments."))
        | "SLUG" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 1 values.Length
                    |> Result.map (fun () ->
                        let count =
                            values
                            |> List.head
                            |> asInt
                            |> max 0

                        for _ = 1 to count do
                            Thread.SpinWait(1000)

                        Continue, nextState)))
        | "FLUSH" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 0 values.Length
                    |> Result.map (fun () ->
                        nextState.Options.Host.Input.Flush()
                        Continue, nextState)))
        | "BEEP" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 2 values.Length
                    |> Result.map (fun () ->
                        match values with
                        | [ pitch; duration ] ->
                            nextState.Options.Host.Sound.Beep(asInt pitch, asInt duration)
                            Continue, nextState
                        | _ -> Continue, nextState)))
        | "CLS" ->
            executeScreenOp 0 true (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | []
                | [ 0 ] ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.Clear()) (fun screen -> screen.Clear())
                | part :: _ ->
                    windowPart [ 1 .. 4 ] part (fun () ->
                        executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.ClearPart(part)) (fun screen -> screen.ClearPart(part))))
        | "WINDOW" ->
            executeScreenOp 4 false (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | [ width; height; x; y ] ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetWindow(width, height, x, y)) (fun screen -> screen.SetWindow(width, height, x, y))
                | _ -> Result.Ok nextState)
        | "AT" ->
            executeScreenOp 2 false (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | [ row; column ] ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetCursor(column, row)) (fun screen -> screen.SetCursor(column, row))
                | _ -> Result.Ok nextState)
        | "CURSOR" ->
            executeScreenOp 2 false (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | [ x; y ] ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetCursorPosition(x, y)) (fun screen -> screen.SetCursorPosition(x, y))
                | _ -> Result.Ok nextState)
        | "CSIZE" ->
            executeScreenOp 2 false (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | [ width; height ] ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetCharacterSize(width, height)) (fun screen -> screen.SetCharacterSize(width, height))
                | _ -> Result.Ok nextState)
        | "CHAR_USE"
        | "S_FONT" ->
            executeScreenOp 2 false (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | [ font1; font2 ] ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetCharacterFonts(font1, font2)) (fun screen -> screen.SetCharacterFonts(font1, font2))
                | _ -> Result.Ok nextState)
        | "INK" ->
            executeScreenOp 1 true (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | [] -> Result.Ok nextState
                | _ ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetInk(numericArgs)) (fun screen -> screen.SetInk(numericArgs))
                    |> Result.bind (fun stateAfterScreen ->
                        executeGraphicsOp resolvedChannel stateAfterScreen pos (fun graphics -> graphics.SetInk(numericArgs))))
        | "PAPER" ->
            executeScreenOp 1 true (fun resolvedChannel nextState numericArgs ->
                match encodeCompositeColorSpec numericArgs with
                | Some color ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetPaper(color)) (fun screen -> screen.SetPaper(color))
                | None -> Result.Ok nextState)
        | "STRIP" ->
            executeScreenOp 1 true (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | [] -> Result.Ok nextState
                | _ ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetStrip(numericArgs)) (fun screen -> screen.SetStrip(numericArgs)))
        | "BORDER" ->
            withEffectiveChannel state channel (defaultScreenChannelId state) pos (fun resolvedChannel stateAfterChannel ->
                validateScreenChannel resolvedChannel stateAfterChannel pos
                |> Result.bind (fun () ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        let numericArgs = values |> List.map asInt
                        match numericArgs with
                        | [] ->
                            executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetBorder(0, None)) (fun screen -> screen.SetBorder(0, None))
                            |> Result.map (fun finalState -> Continue, finalState)
                        | size :: colorParts when colorParts.Length <= 3 ->
                            let color = encodeCompositeColorSpec colorParts
                            executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetBorder(size, color)) (fun screen -> screen.SetBorder(size, color))
                            |> Result.map (fun finalState -> Continue, finalState)
                        | _ ->
                            runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects zero to four arguments.")))
        | "CLEAR" ->
            executeGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                validateScreenChannel resolvedChannel stateAfterChannel pos
                |> Result.bind (fun () ->
                    requireArity 0 args.Length
                    |> Result.bind (fun () ->
                        executeGraphicsOp resolvedChannel stateAfterChannel pos (fun graphics -> graphics.Clear())
                        |> Result.map (fun finalState -> Continue, finalState))))
        | "SCROLL" ->
            executeScreenOp 1 true (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | distance :: rest ->
                    let part = rest |> List.tryHead |> Option.defaultValue 0
                    windowPart [ 0; 1; 2 ] part (fun () ->
                        executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetScroll(distance, part)) (fun screen -> screen.SetScroll(distance, part)))
                | _ -> Result.Ok nextState)
        | "WIDTH" ->
            executeScreenOp 1 true (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | first :: _ ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetWidth(first)) (fun screen -> screen.SetWidth(first))
                | _ -> Result.Ok nextState)
        | "PAN" ->
            executeScreenOp 1 true (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | distance :: rest ->
                    let part = rest |> List.tryHead |> Option.defaultValue 0
                    windowPart [ 0; 3; 4 ] part (fun () ->
                        executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetPan(distance, part)) (fun screen -> screen.SetPan(distance, part)))
                | _ -> Result.Ok nextState)
        | "RECOL" ->
            executeScreenOp 1 true (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | [] -> Result.Ok nextState
                | _ ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetRecolor(numericArgs)) (fun screen -> screen.SetRecolor(numericArgs)))
        | "PALETTE" ->
            executeScreenOp 1 true (fun resolvedChannel nextState numericArgs ->
                match numericArgs with
                | [] -> Result.Ok nextState
                | _ ->
                    executeChannelScreenOp resolvedChannel nextState pos (fun screenChannel -> screenChannel.SetPalette(numericArgs)) (fun screen -> screen.SetPalette(numericArgs)))
        | "PLOT" ->
            executeGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 2 values.Length
                    |> Result.bind (fun () ->
                        match values with
                        | [ x; y ] ->
                            executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.Plot(normalizeNumber x, normalizeNumber y))
                            |> Result.map (fun finalState -> Continue, finalState)
                        | _ -> Result.Ok(Continue, nextState))))
        | "POINT" ->
            executePointStatement false
        | "POINT_R" ->
            executePointStatement true
        | "DRAW" ->
            executeGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    requireArity 2 values.Length
                    |> Result.bind (fun () ->
                        match values with
                        | [ x; y ] ->
                            executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.Draw(normalizeNumber x, normalizeNumber y))
                            |> Result.map (fun finalState -> Continue, finalState)
                        | _ -> Result.Ok(Continue, nextState))))
        | "DLINE" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        requireAtLeast 4 values.Length
                        |> Result.bind (fun () ->
                            if values.Length % 2 <> 0 then
                                runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects an even number of coordinate arguments."
                            else
                                executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.DLine(values |> List.map normalizeNumber))
                                |> Result.map (fun finalState -> Continue, finalState))))
        | "LINE" ->
            executeLineStatement false
        | "LINE_R" ->
            executeLineStatement true
        | "CIRCLE" | "ELLIPSE" ->
            executeCircleStatement false
        | "CIRCLE_R" | "ELLIPSE_R" ->
            executeCircleStatement true
        | "ARC" ->
            executeArcStatement false
        | "ARC_R" ->
            executeArcStatement true
        | "BLOCK" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        match values with
                        | width :: height :: x :: y :: color when color.Length >= 1 && color.Length <= 3 ->
                            let color = color |> List.map asInt |> encodeCompositeColorSpec |> Option.defaultValue 0
                            executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.Block(normalizeNumber width, normalizeNumber height, normalizeNumber x, normalizeNumber y, color))
                            |> Result.map (fun finalState -> Continue, finalState)
                        | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects 5 to 7 arguments."))
        | "FILL" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        requireArity 1 values.Length
                        |> Result.bind (fun () ->
                            match values with
                            | [ fillValue ] ->
                                executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.SetFill(asInt fillValue))
                                |> Result.map (fun finalState -> Continue, finalState)
                            | _ -> Result.Ok(Continue, nextState))))
        | "SCALE" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        requireArity 3 values.Length
                        |> Result.bind (fun () ->
                            match values with
                            | [ x; y; z ] ->
                                executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.SetScale(normalizeNumber x, normalizeNumber y, normalizeNumber z))
                                |> Result.map (fun finalState ->
                                    let scale = normalizeNumber x, normalizeNumber y, normalizeNumber z
                                    let updatedState =
                                        match resolvedChannel with
                                        | Some channelId ->
                                            { finalState with ChannelGraphicsScales = Map.add channelId scale finalState.ChannelGraphicsScales }
                                        | None ->
                                            { finalState with DefaultGraphicsScale = scale }
                                    Continue, updatedState)
                            | _ -> Result.Ok(Continue, nextState))))
        | "OVER" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        requireAtLeast 1 values.Length
                        |> Result.bind (fun () ->
                            match values with
                            | mode :: _ ->
                                executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.SetOver(asInt mode))
                                |> Result.map (fun finalState -> Continue, finalState)
                            | _ -> Result.Ok(Continue, nextState))))
        | "UNDER" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        requireAtLeast 1 values.Length
                        |> Result.bind (fun () ->
                            match values with
                            | mode :: _ ->
                                executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.SetUnder(asInt mode))
                                |> Result.map (fun finalState -> Continue, finalState)
                            | _ -> Result.Ok(Continue, nextState))))
        | "FLASH" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        requireAtLeast 1 values.Length
                        |> Result.bind (fun () ->
                            match values with
                            | mode :: _ ->
                                executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.SetFlash(asInt mode))
                                |> Result.map (fun finalState -> Continue, finalState)
                            | _ -> Result.Ok(Continue, nextState))))
        | "PENDOWN" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    requireArity 0 args.Length
                    |> Result.bind (fun () ->
                        executeGraphicsOp resolvedChannel stateAfterChannel pos (fun graphics -> graphics.SetPenDown(true))
                        |> Result.map (fun finalState -> Continue, finalState)))
        | "PENUP" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    requireArity 0 args.Length
                    |> Result.bind (fun () ->
                        executeGraphicsOp resolvedChannel stateAfterChannel pos (fun graphics -> graphics.SetPenDown(false))
                        |> Result.map (fun finalState -> Continue, finalState)))
        | "TURN" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        requireArity 1 values.Length
                        |> Result.bind (fun () ->
                            match values with
                            | [ angle ] ->
                                executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.Turn(normalizeNumber angle))
                                |> Result.map (fun finalState -> Continue, finalState)
                            | _ -> Result.Ok(Continue, nextState))))
        | "TURNTO" ->
            executeOptionalGraphicsStatement (fun resolvedChannel stateAfterChannel ->
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        requireArity 1 values.Length
                        |> Result.bind (fun () ->
                            match values with
                            | [ angle ] ->
                                executeGraphicsOp resolvedChannel nextState pos (fun graphics -> graphics.TurnTo(normalizeNumber angle))
                                |> Result.map (fun finalState -> Continue, finalState)
                            | _ -> Result.Ok(Continue, nextState))))
        | _ when normalized.StartsWith("TURBO") -> Result.Ok(Continue, state)
        | _ ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                runtimeError BuiltInStatementNotImplemented (Some pos) $"Built-in statement '{kind}' is not implemented.")
    | GotoBuiltIn
    | GosubBuiltIn
    | OnGotoBuiltIn
    | OnGosubBuiltIn -> runtimeError BuiltInStatementNotImplemented (Some pos) $"Built-in statement '{kind}' is not implemented."

and private executeStmt resolveLine gosubStack state stmt =
    let rec blockHasLineJump block =
        let rec stmtHasLineJump stmt =
            match stmt with
            | Goto _
            | OnGoto _ -> true
            | If(_, thenBlock, elseBlock, _) ->
                blockHasLineJump thenBlock
                || (elseBlock |> Option.exists blockHasLineJump)
            | For(_, _, _, _, _, body, _)
            | ForSequence(_, _, _, body, _)
            | Repeat(_, _, body, _)
            | WhenError(_, body, _) -> blockHasLineJump body
            | _ -> false

        block |> List.exists stmtHasLineJump

    match stmt with
    | Assign(target, expr, _) ->
        evalExpr state expr
        |> Result.bind (fun (value, nextState) ->
            writeTarget nextState target value
            |> Result.map (fun finalState -> Continue, finalState))
    | ProcCall(symbolId, _, args, pos) ->
        match state.Program.Routines |> List.tryFind (fun routine -> routine.Symbol = symbolId) with
        | Some routine ->
            callRoutine state routine args pos
            |> Result.map (fun (_, finalState) -> Continue, finalState)
        | None -> runtimeError ProcedureNotImplemented (Some pos) $"Procedure '{symbolName state symbolId}' is not implemented."
    | BuiltInCall(kind, channel, args, pos) ->
        executeBuiltInCall state kind channel args [] pos
    | Input(channel, prompts, targets, pos) ->
        executeBuiltInCall state BuiltInKind.Input channel prompts targets pos
    | WhenError(0, body, _) ->
        Result.Ok(Continue, { state with ActiveErrorHandler = Some body })
    | WhenError(_, body, _) ->
        Result.Ok(Continue, { state with ActiveLevelOneHandler = Some body })
    | If(condition, thenBlock, elseBlock, _) ->
        evalExpr state condition
        |> Result.bind (fun (value, nextState) ->
            let runBranch block =
                if blockHasLineJump block then
                    executeInlineBlock resolveLine nextState block 0 gosubStack (fun state _ -> Result.Ok(Continue, state)) |> fst
                else
                    executeBlock resolveLine nextState block 0 gosubStack (fun state _ -> Result.Ok(Continue, state))

            if truthy value then runBranch thenBlock
            else
                match elseBlock with
                | Some block -> runBranch block
                | None -> Result.Ok(Continue, nextState))
    | For(loopId, symbolId, startExpr, endExpr, stepExpr, body, pos) ->
        executeFor resolveLine gosubStack state loopId symbolId [ ForRange(startExpr, endExpr, stepExpr) ] body pos
    | ForSequence(loopId, symbolId, items, body, pos) ->
        executeFor resolveLine gosubStack state loopId symbolId items body pos
    | Repeat(loopId, _, body, _) -> runLoop resolveLine gosubStack state loopId body (fun () -> true)
    | Exit(loopId, _) -> Result.Ok(ExitLoop loopId, state)
    | Next(loopId, _) -> Result.Ok(NextLoop loopId, state)
    | Goto(target, pos) ->
        evalLineNumber state target pos
        |> Result.map (fun (lineNumber, nextState) -> JumpToLine lineNumber, nextState)
    | OnGoto(selector, targets, pos) ->
        evalExpr state selector
        |> Result.bind (fun (selectorValue, nextState) ->
            let index = asInt selectorValue
            if index < 1 || index > targets.Length then
                Result.Ok(Continue, nextState)
            else
                evalLineNumber nextState targets[index - 1] pos
                |> Result.map (fun (lineNumber, finalState) -> JumpToLine lineNumber, finalState))
    | Gosub(target, pos) ->
        evalLineNumber state target pos
        |> Result.map (fun (lineNumber, nextState) -> GosubToLine lineNumber, nextState)
    | OnGosub(selector, targets, pos) ->
        evalExpr state selector
        |> Result.bind (fun (selectorValue, nextState) ->
            let index = asInt selectorValue
            if index < 1 || index > targets.Length then
                Result.Ok(Continue, nextState)
            else
                evalLineNumber nextState targets[index - 1] pos
                |> Result.map (fun (lineNumber, finalState) -> GosubToLine lineNumber, finalState))
    | Return(expr, _) ->
        match expr with
        | Some valueExpr ->
            evalExpr state valueExpr |> Result.map (fun (value, nextState) -> ReturnFromRoutine(Some value), nextState)
        | None -> Result.Ok(BareReturn, state)
    | LineNumber _ -> Result.Ok(Continue, state)
    | Restore(lineNumberExpr, pos) ->
        match lineNumberExpr with
        | None -> Result.Ok(Continue, { state with DataPointer = 0 })
        | Some expr ->
            evalExpr state expr
            |> Result.bind (fun (value, nextState) ->
                let lineNumber = asInt value
                match nextState.Program.RestorePoints |> List.tryFind (fun point -> point.LineNumber >= lineNumber) with
                | Some point ->
                    let (DataSlotId slot) = point.Slot
                    Result.Ok(Continue, { nextState with DataPointer = slot })
                | None -> runtimeError InvalidRestoreTarget (Some pos) $"RESTORE line {lineNumber} does not exist.")
    | Read(targets, pos) ->
        let rec assign currentState remaining =
            match remaining with
            | [] -> Result.Ok(Continue, currentState)
            | target :: tail ->
                match currentState.Program.DataEntries |> List.tryItem currentState.DataPointer with
                | Some entry ->
                    evalExpr currentState entry.Value
                    |> Result.bind (fun (value, nextState) ->
                        writeTarget { nextState with DataPointer = nextState.DataPointer + 1 } target value
                        |> Result.bind (fun updated -> assign updated tail))
                | None -> runtimeError ReadPastData (Some pos) "READ moved past the end of DATA."
        assign state targets
    | Remark _ -> Result.Ok(Continue, state)
    // DIM empties the array or string and gives it its size, every time it runs.
    | Dim(symbolId, bounds, pos) ->
        evalExprList state bounds
        |> Result.bind (fun (values, nextState) ->
            let sizes = values |> List.map asInt
            if sizes |> List.exists (fun size -> size < 0) then
                runtimeError OutOfRange (Some pos) "A DIM size cannot be negative."
            else
                match lookupCell nextState symbolId with
                | Some({ Value = ArrayValue(innerType, _, _) } as cell) ->
                    cell.Value <- ArrayValue(innerType, sizes, Dictionary<string, Cell>())
                | Some({ Value = StringValue _ } as cell) ->
                    cell.Value <- StringValue ""
                    cell.MaxLength <- Some(RuntimeValues.dimensionedStringLength (List.last sizes))
                | _ -> ()
                Result.Ok(Continue, nextState))

and private findNextLineNumber block pc inheritedNextLine =
    block
    |> List.skip (pc + 1)
    |> List.tryPick (function
        | LineNumber(value, _) -> Some value
        | _ -> None)
    |> Option.orElse inheritedNextLine

and private handleRuntimeError resolveLine block pc gosubStack state (error: RuntimeError) =
    let runHandler handler (error: RuntimeError) state =
        let handlerState =
            { state with
                LastError = Some(errorInfoFromRuntimeError state error)
                InErrorHandler = true }

        executeBlock resolveLine handlerState handler 0 gosubStack (fun currentState _ -> Result.Ok(Continue, currentState))
        |> Result.map (fun (flow, finalState) -> flow, { finalState with InErrorHandler = false })

    // RETRY and CONTINUE resume in this block's run, which then carries on as before: a loop
    // whose body failed goes on to its next pass.
    let inThisBlock resumedState statement =
        { ResumeBlock = block
          ResumePc = statement
          ResumeGosubStack = gosubStack
          ResumeFrames = resumedState.Frames }

    // retryPoint is the handler's retry point (the state's RetryPoint or LevelOneRetryPoint).
    let resume retryPoint flow resumedState =
        match flow with
        | RetryError lineOpt ->
            match lineOpt with
            | Some lineNumber -> Result.Ok(JumpToLine lineNumber, resumedState)
            | None ->
                // After RETRY_HERE, as in Turbo (lib537 retry); without one, the statement that
                // failed runs again, as in SuperBASIC.
                let point = retryPoint resumedState |> Option.defaultValue (inThisBlock resumedState pc)
                Result.Ok(ResumeAt point, resumedState)
        | ContinueError lineOpt ->
            match lineOpt with
            | Some lineNumber -> Result.Ok(JumpToLine lineNumber, resumedState)
            | None -> Result.Ok(ResumeAt(inThisBlock resumedState (pc + 1)), resumedState)
        | StopExecution diagnostic -> Result.Ok(StopExecution diagnostic, resumedState)
        | ResumeAt _
        | JumpToLine _
        | GosubToLine _
        | ReturnFromRoutine _
        | BareReturn
        | ReplaceProgram _
        | RestartProgram _
        | ExitLoop _
        | NextLoop _
        | Continue
        | TransferredContinue ->
            runtimeError EscapedReturn error.Position "WHEN ERROR handler must exit with RETRY, CONTINUE, or STOP."

    let levelZero (error: RuntimeError) state =
        match state.ActiveErrorHandler with
        | Some handler ->
            runHandler handler error state
            |> Result.bind (fun (flow, resumedState) -> resume (fun state -> state.RetryPoint) flow resumedState)
        | None -> Result.Error error
    let resumeLevelOne = resume (fun state -> state.LevelOneRetryPoint)

    if state.InErrorHandler then
        Result.Error error
    else
        match state.ActiveLevelOneHandler with
        | Some handler ->
            // Turbo's WHEN_ERROR 1 is tried first. Unless it RETRYs or STOPs, the error passes
            // to the WHEN ERROR (level 0) handler: at END WHEN, at CONTINUE, or when the
            // handler itself fails, when that error passes instead.
            match runHandler handler error state with
            | Result.Ok((RetryError _ | StopExecution _) as flow, resumedState) -> resumeLevelOne flow resumedState
            | Result.Ok((Continue | TransferredContinue | ContinueError _), resumedState) -> levelZero error resumedState
            | Result.Ok(flow, resumedState) -> resumeLevelOne flow resumedState
            | Result.Error handlerError -> levelZero handlerError state
        | None -> levelZero error state

and private executeBlock resolveLine state block pc gosubStack kContinue =
    let mutable pending =
        { State = state
          Block = block
          Pc = pc
          GosubStack = gosubStack
          KContinue = kContinue }

    let mutable finished = false
    let mutable result = Result.Ok(Continue, state)

    while not finished do
        let inlineResult, context =
            executeInlineBlock resolveLine pending.State pending.Block pending.Pc pending.GosubStack pending.KContinue

        match inlineResult with
        | Result.Ok(JumpToLine lineNumber, nextState) ->
            match resolveLine lineNumber with
            | Some target ->
                let targetPending = target nextState context.GosubStack
                if LanguagePrimitives.PhysicalEquality targetPending.Block context.Block then
                    pending <- targetPending
                else
                    let wrappedContinue state gosubStack =
                        targetPending.KContinue state gosubStack
                        |> Result.map (fun (flow, state) ->
                            match flow with
                            | Continue -> TransferredContinue, state
                            | _ -> flow, state)

                    pending <- { targetPending with KContinue = wrappedContinue }
            | None ->
                result <- Result.Ok(JumpToLine lineNumber, nextState)
                finished <- true
        | Result.Ok(GosubToLine lineNumber, nextState) ->
            let returnCont returnState =
                { State = returnState
                  Block = context.Block
                  Pc = context.Pc + 1
                  GosubStack = context.GosubStack
                  KContinue = context.KContinue }

            match resolveLine lineNumber with
            | Some target ->
                pending <- target nextState (returnCont :: context.GosubStack)
            | None ->
                result <- Result.Ok(GosubToLine lineNumber, nextState)
                finished <- true
        | Result.Ok(BareReturn, nextState) ->
            match context.GosubStack with
            | returnCont :: _ ->
                pending <- returnCont nextState
            | [] ->
                result <- Result.Ok(BareReturn, nextState)
                finished <- true
        | completedResult ->
            result <- completedResult
            finished <- true

    result

and private executeInlineBlock resolveLine state block pc gosubStack kContinue =
    let mutable pending =
        { State = state
          Block = block
          Pc = pc
          GosubStack = gosubStack
          KContinue = kContinue }

    let mutable finished = false
    let mutable result = Result.Ok(Continue, state)

    while not finished do
        match executeBlockCore resolveLine pending.State pending.Block pending.Pc pending.GosubStack pending.KContinue with
        | Completed(Result.Ok(ResumeAt point, resumedState))
            when LanguagePrimitives.PhysicalEquality point.ResumeBlock pending.Block
                 && LanguagePrimitives.PhysicalEquality point.ResumeFrames resumedState.Frames ->
            pending <-
                { pending with
                    State = resumedState
                    Pc = point.ResumePc
                    GosubStack = point.ResumeGosubStack }
        | Completed completedResult ->
            result <- completedResult
            finished <- true
        | Transfer next ->
            pending <- next

    result, pending

and private executeBlockCore resolveLine state block pc gosubStack kContinue =
    if pc >= block.Length then
        Completed(kContinue state gosubStack)
    else
        let currentStmt = block[pc]
        let currentLineNumber =
            match currentStmt with
            | LineNumber(value, _) -> Some value
            | _ -> state.CurrentLineNumber
        let stateAtStmt =
            { state with
                CurrentLineNumber = currentLineNumber
                NextLineNumber = findNextLineNumber block pc state.NextLineNumber }

        let continueWithFlow (flow, nextState) =
            match currentStmt, nextState.ExecutionGovernor with
            | LineNumber _, _
            | _, None -> ()
            | _, Some governor -> governor ()

            match flow with
            | Continue ->
                Transfer
                    { State = nextState
                      Block = block
                      Pc = pc + 1
                      GosubStack = gosubStack
                      KContinue = kContinue }
            | _ -> Completed(Result.Ok(flow, nextState))

        let stepOutcome =
            match currentStmt with
            // Turbo's RETRY_HERE directive (P 17042, 23370) sets where RETRY resumes: here, after it.
            | BuiltInCall(NamedBuiltIn name, _, args, pos) when String.Equals(name, "RETRY_HERE", StringComparison.OrdinalIgnoreCase) ->
                let here =
                    { ResumeBlock = block
                      ResumePc = pc + 1
                      ResumeGosubStack = gosubStack
                      ResumeFrames = stateAtStmt.Frames }
                match args with
                | [] -> Result.Ok(Continue, { stateAtStmt with RetryPoint = Some here; LevelOneRetryPoint = Some here })
                | [ levelExpr ] ->
                    evalExpr stateAtStmt levelExpr
                    |> Result.bind (fun (level, nextState) ->
                        match asInt level with
                        | 0 -> Result.Ok(Continue, { nextState with RetryPoint = Some here })
                        | 1 -> Result.Ok(Continue, { nextState with LevelOneRetryPoint = Some here })
                        | _ -> runtimeError BuiltInUnsupportedArguments (Some pos) "RETRY_HERE takes no argument, or 0 or 1.")
                | _ -> runtimeError BuiltInArityMismatch (Some pos) "RETRY_HERE takes no argument, or 0 or 1."
            | _ ->
                try
                    executeStmt resolveLine gosubStack stateAtStmt currentStmt
                with :? RetryUnwind as unwind ->
                    Result.Ok(ResumeAt unwind.Point, unwind.StateAfterRoutine)

        let stepResult =
            match stepOutcome with
            | Result.Ok result -> Result.Ok result
            | Result.Error error -> handleRuntimeError resolveLine block pc gosubStack stateAtStmt error

        match stepResult with
        | Result.Ok result -> continueWithFlow result
        | Result.Error error -> Completed(Result.Error error)

and private buildLineTargets rootBlock =
    let rec build block kContinue =
        block
        |> List.mapi (fun index stmt ->
            let directTargets =
                match stmt with
                | LineNumber(value, _) ->
                    [ value,
                      (fun state gosubStack ->
                          { State = state
                            Block = block
                            Pc = index
                            GosubStack = gosubStack
                            KContinue = kContinue }) ]
                | _ -> []

            let continueAfter state gosubStack =
                executeBlock resolveLine state block (index + 1) gosubStack kContinue

            let nestedTargets =
                match stmt with
                | If(_, thenBlock, elseBlock, _) ->
                    let elseTargets =
                        match elseBlock with
                        | Some block -> build block continueAfter
                        | None -> []

                    build thenBlock continueAfter @ elseTargets
                | WhenError(_, handlerBlock, _) -> build handlerBlock continueAfter
                | For(_, _, _, _, _, body, _)
                | ForSequence(_, _, _, body, _)
                | Repeat(_, _, body, _) ->
                    // A GOTO into a loop body must still complete through the loop's
                    // own control flow so falling off the end reiterates correctly.
                    build body (fun state _ -> Result.Ok(Continue, state))
                | _ -> []

            directTargets @ nestedTargets)
        |> List.concat

    and resolveLine lineNumber =
        targets.Value |> Map.tryFind lineNumber

    and targets : Lazy<Map<int, LineTarget>> =
        lazy (build rootBlock (fun state _ -> Result.Ok(Continue, state)) |> Map.ofList)

    resolveLine

let rec private executeTopLevelProgram state startLine =
    let resolveLine = buildLineTargets state.Program.Main

    let startResult =
        match startLine with
        | Some lineNumber ->
            match resolveLine lineNumber with
            | Some target ->
                let pending = target state []
                executeBlock resolveLine pending.State pending.Block pending.Pc pending.GosubStack pending.KContinue
            | None -> runtimeError MissingGotoTarget None $"RUN target line {lineNumber} does not exist."
        | None ->
            executeBlock resolveLine state state.Program.Main 0 [] (fun currentState _ -> Result.Ok(Continue, currentState))

    startResult
    |> Result.bind (fun (flow, finalState) ->
        match flow with
        | Continue
        | TransferredContinue
        | StopExecution _ -> Result.Ok { Output = finalState.Output }
        | ReplaceProgram(program, sourceProgram) ->
            let _ = reinitializeProgramState finalState program sourceProgram
            Result.Ok { Output = finalState.Output }
        | RestartProgram(program, sourceProgram, startLineNumber) ->
            let restartedState = reinitializeProgramState finalState program sourceProgram
            executeTopLevelProgram restartedState startLineNumber
        | ReturnFromRoutine _
        | BareReturn -> runtimeError EscapedReturn None "Return escaped the top-level program."
        | RetryError _
        | ContinueError _ -> runtimeError EscapedLoopControl None "Error control escaped the top-level program."
        | ResumeAt _ ->
            runtimeError
                RetryPointNotFound
                None
                "RETRY_HERE point not found: RETRY resumes in a block or routine that has finished."
        | JumpToLine lineNumber -> runtimeError MissingGotoTarget None $"GOTO target line {lineNumber} does not exist."
        | GosubToLine lineNumber -> runtimeError MissingGosubTarget None $"GOSUB target line {lineNumber} does not exist."
        | ExitLoop _
        | NextLoop _ -> runtimeError EscapedLoopControl None "Loop control escaped the top-level program.")

let interpretProgramWithOptions options (program: HirProgram) =
    let executionGovernor =
        options.ExecutionThrottle
        |> Option.map (fun settings -> createExecutionGovernor settings options.Sleeper)

    let initialState =
        { Program = program
          SourceProgram = options.InitialSourceProgram
          Globals = allocateCells program.Globals
          Frames = []
          DataPointer = 0
          Output = []
          CurrentScreenChannel = ChannelId 1
          DefaultGraphicsScale = (100.0, 0.0, 0.0)
          ChannelGraphicsScales = Map.empty
          CurrentLineNumber = None
          NextLineNumber = None
          ActiveErrorHandler = None
          ActiveLevelOneHandler = None
          LastError = None
          InErrorHandler = false
          RetryPoint = None
          LevelOneRetryPoint = None
          ClockOffsetSeconds = 0L
          RandomSource = options.Random
          ExecutionGovernor = executionGovernor
          Options = options }
        |> resetErrorProcessing

    executeTopLevelProgram initialState None

let interpretProgram program =
    interpretProgramWithOptions defaultRuntimeOptions program
