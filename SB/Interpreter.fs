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
    | ArrayValue of ArrayPart

/// A variable or array element. DIM gives a string the most characters it can hold. A parameter that takes a
/// variable by reference is the variable's own cell, so what is assigned to it becomes the variable's type.
and Cell =
    { mutable Value: RuntimeValue
      mutable MaxLength: int option
      Type: HirType
      /// As on the QL, a variable has the state of the last FOR loop that it was in, which the END FOR of any other
      /// loop on it finds there.
      mutable Loop: ForState option }

/// How far a FOR loop has come.
and ForState =
    { Id: LoopId
      OnParameter: bool
      /// The values and ranges that the loop has yet to come to.
      mutable Remaining: HirForItem list
      /// The end and step of the last range that it came to, unless a value came after it.
      mutable Range: struct (double * double) option }

/// An array, or the part of one that a(1) or a(2 TO 4) is, which shares the array's elements.
and ArrayPart =
    { ElementType: HirType
      /// For each dimension, its greatest index and how far apart its neighbouring indexes are among the elements.
      Bounds: struct (int * int) list
      /// The most characters of a string array's elements, the last bound of its DIM.
      TextLength: int option
      /// Where the part starts.
      First: int
      /// The elements in the order of their indexes. One that has not been used yet is null.
      Elements: Cell[]
      /// The elements of an array that has not met its DIM yet, and so has no bounds.
      Unbounded: Dictionary<string, Cell> }

type RuntimeErrorCode =
    | MissingStorageCell
    | MissingDynamicStorageCell
    | InvalidArrayTarget
    | BuiltInArityMismatch
    | BuiltInUnsupportedArguments
    | BuiltInFunctionNotImplemented
    | InvalidReferenceActual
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
    | LoopNotStarted
    /// Text that is not a number, used as one.
    | ErrorInExpression
    | EndOfFile
    /// Another of SuperBASIC's errors, by its number, ERR_ name and description.
    | QlError of int * string * string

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
    /// Whether the result has the program's output, which otherwise only goes to the host.
    KeepOutput: bool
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

/// Reads a line from the process console. Where a window without a line yet has INPUT wait, the console
/// waits by itself, so that no line is the end of its input.
let private readConsoleLine () =
    match Console.ReadLine() with
    | null -> raise (SuperBasicError.EndOfFile())
    | line -> Some line

/// The default host's input and output on the process console.
let consoleHostOptions : DefaultHostOptions =
        {
            ReadLine = readConsoleLine
            ReadScreenLine = fun _ -> readConsoleLine ()
            FlushInput = fun () -> ()
            ReadKey =
                fun () ->
                    try
                        if Console.KeyAvailable then
                            let key = Console.ReadKey(true)
                            let code = QlKeys.ofConsoleKey key
                            Some {
                                KeyCode = code
                                Character = Some(char code)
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
      KeepOutput = true
      LoadProgram = fun path -> Result.Error $"Runtime program loading is not configured for '{path}'."
      MergeProgram = fun (_, path) -> Result.Error $"Runtime program merge is not configured for '{path}'." }

let private qlEpoch = DateTime(1961, 1, 1, 0, 0, 0, DateTimeKind.Utc)

type private Frame = {
    Cells: Map<SymbolId, Cell>
    ReturnType: HirType option
    ScreenChannel: ChannelId
}

/// A FOR loop that has started, kept while its routine runs. A loop left by GO TO goes on when it is entered again.
type private ForLoop =
    { Id: LoopId
      Counter: Cell
      IsInteger: bool
      OnParameter: bool
      Position: SourcePosition }

/// What finds the lines and the names of a program.
type private ProgramIndex =
    { Lines: int array
      Routines: Dictionary<SymbolId, HirRoutine>
      Parameters: HashSet<SymbolId>
      Data: HirDataEntry array
      Symbols: Dictionary<string, SymbolId list>
      // The variables whose names routines declare, so that the name decides which one is meant.
      SharedNames: Dictionary<SymbolId, string>
      // The variables that have no value yet and no place among the global ones.
      UnsetCells: Dictionary<string, Cell> }

type private RuntimeState = {
    Program: HirProgram
    Index: ProgramIndex
    // The main program's FOR loops.
    MainLoops: Dictionary<LoopId, ForLoop>
    SourceProgram: SyntaxAst.Ast option
    Globals: Map<SymbolId, Cell>
    Frames: Frame list
    DataPointer: int
    // What the program has printed, shared by every state.
    Output: ResizeArray<string>
    CurrentScreenChannel: ChannelId
    DefaultGraphicsScale: double * double * double
    ChannelGraphicsScales: Map<ChannelId, double * double * double>
    CurrentLineNumber: int option
    NextLineNumber: int option
    // Where the WHEN ERROR clause in force starts.
    ActiveErrorHandler: CodePlace option
    // Turbo's second trap, WHEN_ERROR 1, tried before ActiveErrorHandler.
    ActiveLevelOneHandler: CodePlace option
    LastError: ErrorInfo option
    InErrorHandler: bool
    // Where RETRY resumes, Turbo's retry_point and retry1_point: RETRY_HERE sets both, RETRY_HERE 0
    // or 1 one of them. RETRY in WHEN ERROR uses the first, in WHEN_ERROR 1 the second.
    RetryPoint: ResumePoint option
    LevelOneRetryPoint: ResumePoint option
    ClockOffsetSeconds: int64
    RandomSource: Random
    ExecutionGovernor: (unit -> unit) option
    // The steps of each block run so far: the main program's and the routines' (see codeOf).
    CompiledBlocks: Dictionary<HirBlock, Code>
    // Set when a WHEN ERROR clause has failed. That ends the program: no clause is run for its error in
    // the routines it passes on its way out.
    HandlerFailed: bool ref
    // The last error that came out of the lines of a routine.
    RoutineError: RuntimeError option ref
    Options: RuntimeOptions
}

/// The main program, or a routine's body, as a list of steps. Loops and IFs are jumps between steps, so
/// that GO TO, GO SUB, RETurn, NEXT and EXIT only choose the next step, wherever they stand and lead.
and private Code =
    { Steps: Step[]
      // For each step: its line, and the next line.
      StepLines: int option[]
      NextLines: int option[]
      LineSteps: Dictionary<int, int>
      /// For each step, the first one of its statement and the one after the statement: RETRY and CONTINUE go there.
      Statements: struct (int * int)[]
      // For each loop, the steps that NEXT and EXIT go to.
      LoopSteps: Dictionary<LoopId, struct (int * int)> }

and private Step =
    | RunStatement of HirStmt
    /// Turbo's RETRY_HERE directive (P 17042, 23370) sets where RETRY resumes: at the next step.
    | RetryHere of HirExpr list * SourcePosition
    | BranchUnless of HirExpr * int
    | GoToStep of int
    /// Starts a FOR loop, or goes to the given step when it has no pass.
    | BeginFor of LoopId * SymbolId * HirForItem list * SourcePosition * int
    /// The end of a FOR loop's body: goes back to the given step for the next pass, if there is one.
    /// NEXT does the same. After the last pass the program goes on with the next step, so after NEXT that is the
    /// statement behind it, as on the QL.
    | EndFor of LoopId * int
    /// Notes the WHEN ERROR clause that starts at the next step, and goes to the given step after it.
    | SetHandler of level: int * int
    | EndHandler

/// A step, and the FOR loops of the run of the code.
and private CodePlace = { Code: Code; Step: int; Loops: Dictionary<LoopId, ForLoop> }

/// A step to run next, the GOSUB stack, and the frames of the routine invocation that runs it.
and private ResumePoint =
    { ResumePlace: CodePlace
      ResumeGosubStack: CodePlace list
      ResumeFrames: Frame list }

and private ControlFlow =
    | Continue
    | ReturnFromRoutine of RuntimeValue option
    | BareReturn
    | RetryError of int option
    | ContinueError of int option
    // RETRY or CONTINUE resuming at a place in the code, which the run of that code takes up (see
    // runCode). A routine passes one that is not its own to its caller.
    | ResumeAt of ResumePoint
    | ExitLoop of LoopId
    | NextLoop of LoopId
    | JumpToLine of int
    | GosubToLine of int
    | ReplaceProgram of HirProgram * SyntaxAst.Ast option
    | RestartProgram of HirProgram * SyntaxAst.Ast option * int option
    | StopExecution of string option

/// RETRY's resumption on its way out of a routine to the one that ran RETRY_HERE, with the state
/// after the routine (see callRoutine). Statements turn it back into ResumeAt (runCode).
type private RetryUnwind(point: ResumePoint, stateAfterRoutine: RuntimeState) =
    inherit Exception("RETRY resumes after a RETRY_HERE in a caller.")
    member _.Point = point
    member _.StateAfterRoutine = stateAfterRoutine

/// A GO TO on its way out of a routine to a line of the main program. The routine's variables stay in force,
/// as on the QL.
type private LineUnwind(line: int, stateAtJump: RuntimeState) =
    inherit Exception("GO TO a line of the main program.")
    member _.Line = line
    member _.StateAtJump = stateAtJump

/// The end of the program, or a STOP in the main program's lines, which can be reached while a routine runs.
type private ProgramStopped(finalState: RuntimeState) =
    inherit Exception("The program has stopped.")
    member _.FinalState = finalState

let private formatRuntimeErrorCode = function
    | MissingStorageCell -> "MissingStorageCell"
    | MissingDynamicStorageCell -> "MissingDynamicStorageCell"
    | InvalidArrayTarget -> "InvalidArrayTarget"
    | BuiltInArityMismatch -> "BuiltInArityMismatch"
    | BuiltInUnsupportedArguments -> "BuiltInUnsupportedArguments"
    | BuiltInFunctionNotImplemented -> "BuiltInFunctionNotImplemented"
    | InvalidReferenceActual -> "InvalidReferenceActual"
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
    | LoopNotStarted -> "LoopNotStarted"
    | ErrorInExpression -> "ErrorInExpression"
    | EndOfFile -> "EndOfFile"
    | QlError(_, name, _) -> name

/// The BASIC line, then the line and column in the file, as compile-time messages give them:
/// "Runtime error [code] line 120 (5:3): ...".
let private formatRuntimeErrorLocation = function
    | Some position -> $" {describeSourcePosition position}"
    | None -> ""

let private runtimeError code position detail =
    let message =
        $"Runtime error [{formatRuntimeErrorCode code}]{formatRuntimeErrorLocation position}: {detail}"

    Result.Error { Code = code; Message = message; Position = position }

let private superBasicError position (error: SuperBasicError) =
    let code =
        match error.Number with
        | -4 -> OutOfRange
        | -10 -> EndOfFile
        | -17 -> ErrorInExpression
        | -18 -> Overflow
        | number -> QlError(number, error.Name, error.Message)
    runtimeError code position $"{error.Message}."

let private qlErrorTable =
    dict [
        MissingStorageCell, (-15, "ERR_BP", "Bad parameter")
        MissingDynamicStorageCell, (-15, "ERR_BP", "Bad parameter")
        InvalidArrayTarget, (-15, "ERR_BP", "Bad parameter")
        BuiltInArityMismatch, (-15, "ERR_BP", "Bad parameter")
        BuiltInUnsupportedArguments, (-15, "ERR_BP", "Bad parameter")
        BuiltInFunctionNotImplemented, (-19, "ERR_NI", "Not implemented")
        InvalidReferenceActual, (-15, "ERR_BP", "Bad parameter")
        MissingGotoTarget, (-21, "ERR_BL", "Bad line of Basic")
        MissingGosubTarget, (-21, "ERR_BL", "Bad line of Basic")
        EscapedLoopControl, (-21, "ERR_BL", "Bad line of Basic")
        UnsupportedChannelExecution, (-16, "ERR_FE", "File error")
        BuiltInStatementNotImplemented, (-19, "ERR_NI", "Not implemented")
        ProcedureNotImplemented, (-19, "ERR_NI", "Not implemented")
        InvalidForBounds, (-15, "ERR_BP", "Bad parameter")
        InvalidRestoreTarget, (-21, "ERR_BL", "Bad line of Basic")
        ReadPastData, (-10, "ERR_EF", "End of file")
        EscapedReturn, (-7, "ERR_NF", "Not found")
        Overflow, (-18, "ERR_OV", "Overflow")
        OutOfRange, (-4, "ERR_OR", "Out of range")
        RetryPointNotFound, (-7, "ERR_NF", "Not found")
        LoopNotStarted, (-7, "ERR_NF", "Not found")
        ErrorInExpression, (-17, "ERR_XP", "Error in expression")
        EndOfFile, (-10, "ERR_EF", "End of file")
    ]

let private errorInfoFromRuntimeError state (error: RuntimeError) =
    let number, name, description =
        match error.Code, qlErrorTable.TryGetValue error.Code with
        | QlError(number, name, description), _ -> number, name, description
        | _, (true, value) -> value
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

/// The array that DIM makes. The last bound of a string array is the length of its elements.
let private newArray innerType (dimensions: int list) =
    let bounds, textLength =
        match innerType, List.rev dimensions with
        | HIR.HirType.String, length :: (_ :: _ as others) -> List.rev others, Some(RuntimeValues.dimensionedStringLength length)
        | _ -> dimensions, None
    let count = bounds |> List.fold (fun count bound -> count * (bigint bound + 1I)) 1I
    if count > 100_000_000I then raise (SuperBasicError.OutOfMemory())
    let bounds, _ = List.mapFoldBack (fun bound stride -> struct (bound, stride), stride * (bound + 1)) bounds 1
    ArrayValue
        { ElementType = innerType
          Bounds = bounds
          TextLength = textLength
          First = 0
          Elements = if bounds.IsEmpty then null else Array.zeroCreate (int count)
          Unbounded = if bounds.IsEmpty then Dictionary<string, Cell>() else null }

let private defaultValue hirType dimensions =
    match hirType with
    | HIR.HirType.Int -> IntValue 0
    | HIR.HirType.Float -> FloatValue 0.0
    | HIR.HirType.String -> StringValue ""
    | HIR.HirType.Void -> IntValue 0
    | HIR.HirType.Array inner -> newArray inner (dimensions |> Option.defaultValue [])

let private newCell hirType dimensions = { Value = defaultValue hirType dimensions; MaxLength = None; Type = hirType; Loop = None }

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
        | None -> RuntimeValues.parseNumber s
    | ArrayValue _ -> 0.0

let private asInt value =
    match value with
    | IntValue n -> n
    | FloatValue f -> int (RuntimeValues.roundToInteger f)
    | StringValue s ->
        match tryParseHexInt s with
        | Some n -> n
        | None -> RuntimeValues.parseInteger s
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
/// a% is 32767. Only storing it in an integer overflows. An operand of no known type, such as a
/// parameter, may be a fraction, so the result is one too.
let private makeNumericValue hirType number =
    match hirType with
    | HIR.HirType.Int ->
        let rounded = RuntimeValues.roundToInteger number
        if RuntimeValues.fitsInteger rounded then IntValue(int rounded) else FloatValue rounded
    | _ -> FloatValue number

/// A value as a 16-bit integer, or None when it does not fit, which is an overflow.
let private tryInteger value =
    match value with
    | FloatValue f ->
        let rounded = RuntimeValues.roundToInteger f
        if RuntimeValues.fitsInteger rounded then Some(int rounded) else None
    | StringValue s when (tryParseHexInt s).IsNone -> Some(RuntimeValues.parseShortInteger s)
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
/// What a variable, an element or a value among a built-in's arguments is now.
let private valueOfPlace (place: Choice<Cell, RuntimeValue>) =
    match place with
    | Choice1Of2 cell -> cell.Value
    | Choice2Of2 value -> value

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
    | StringValue text -> text = printCommaSentinel || text = printPlingSentinel || text = printToSentinel || text = printNewlineSentinel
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

    /// Writes an item, after the space or new line that a '!' before it stands for. Another separator behind
    /// the '!' is an empty item.
    let appendItem (text: string) =
        match pling with
        | Some left -> append ((if text.Length + 1 > left then "\n" else " ") + text)
        | None -> append text
        pling <- None

    let rec loop remaining =
        match remaining with
        | [] -> ()
        | StringValue sentinel :: rest when sentinel = printCommaSentinel ->
            appendItem ""
            let zone = (column / 8 + 1) * 8
            append (if zone + 8 > columns then "\n" else String.replicate (zone - column) " ")
            loop rest
        | StringValue sentinel :: rest when sentinel = printPlingSentinel ->
            appendItem ""
            pling <- if column > 0 then Some(columns - column) else None
            loop rest
        | StringValue sentinel :: target :: rest when sentinel = printToSentinel ->
            appendItem ""
            let target = asInt target
            append (if target > columns then "\n" else String.replicate (max 1 (target - column)) " ")
            loop rest
        | StringValue sentinel :: rest when sentinel = printNewlineSentinel ->
            pling <- None
            append "\n"
            loop rest
        | value :: rest ->
            appendItem (asString value)
            loop rest

    loop values
    buffer.ToString()

let private symbolName state symbolId =
    Map.tryFind symbolId state.Program.SymbolNames |> Option.defaultWith (fun () -> string symbolId)

let private indexProgram (program: HirProgram) =
    let routineNames = routineVariableNames program
    let symbols = Dictionary<string, SymbolId list>()
    let sharedNames = Dictionary<SymbolId, string>()
    for KeyValue(symbolId, name) in program.SymbolNames do
        let name = normalizeIdentifier name
        symbols[name] <- symbolId :: (match symbols.TryGetValue name with | true, others -> others | _ -> [])
        if routineNames.Contains name then sharedNames[symbolId] <- name
    let routines = Dictionary<SymbolId, HirRoutine>()
    for routine in program.Routines do
        routines.TryAdd(routine.Symbol, routine) |> ignore
    { Lines = programLines program
      Routines = routines
      Parameters = HashSet(program.Routines |> Seq.collect _.Parameters |> Seq.map _.Storage.Symbol)
      Data = List.toArray program.DataEntries
      Symbols = symbols
      SharedNames = sharedNames
      UnsetCells = Dictionary<string, Cell>() }

/// The variable that a name means now, as on the QL: that of the latest routine that declares it, or the global one.
let private lookupDynamicCell state name =
    let name = normalizeIdentifier name
    let symbols = match state.Index.Symbols.TryGetValue name with | true, symbols -> symbols | _ -> []
    let find cells = symbols |> List.tryPick (fun symbolId -> Map.tryFind symbolId cells)
    state.Frames
    |> List.tryPick (fun frame -> find frame.Cells)
    |> Option.orElseWith (fun () -> find state.Globals)
    |> Option.orElseWith (fun () ->
        match state.Index.UnsetCells.TryGetValue name with
        | true, cell -> Some cell
        | _ -> None)

let private lookupCell state symbolId =
    match state.Frames with
    | frame :: _ when frame.Cells.ContainsKey symbolId -> Some frame.Cells[symbolId]
    | _ ->
        match state.Index.SharedNames.TryGetValue symbolId with
        | true, name ->
            lookupDynamicCell state name
            |> Option.orElseWith (fun () ->
                // A routine's variable, in its WHEN ERRor clause after the routine has returned.
                let cell =
                    if name.EndsWith '$' then newCell HIR.HirType.String None
                    elif name.EndsWith '%' then newCell HIR.HirType.Int None
                    else { newCell HIR.HirType.Float None with Value = IntValue 0 }
                state.Index.UnsetCells[name] <- cell
                Some cell)
        | _ -> Map.tryFind symbolId state.Globals

let private requireCell state symbolId pos =
    match lookupCell state symbolId with
    | Some cell -> Result.Ok cell
    | None -> runtimeError MissingStorageCell (Some pos) $"No storage cell exists for symbol {symbolId} ({symbolName state symbolId})."

let private requireDynamicCell state name pos =
    match lookupDynamicCell state name with
    | Some cell -> Result.Ok cell
    | None -> runtimeError MissingDynamicStorageCell (Some pos) $"No dynamic storage cell exists for '{name}'."

/// The bounds that DIMN gives, the last of a string array's being the length of its elements.
let private arrayDimensions (cell: Cell) =
    match cell.Value with
    | ArrayValue part -> [ for struct (bound, _) in part.Bounds -> bound ] @ Option.toList part.TextLength
    | _ -> Option.toList cell.MaxLength

/// What a subscripted name refers to: an array element, a part of an array, or one character or a range of a
/// string's. A range without a finish goes to the end.
type private Subscripted =
    | Element of Cell
    | Part of ArrayPart
    | Character of Cell * int
    | Slice of Cell * start: int * finish: int option

type private Subscript =
    | Index of int
    | Range of start: int option * finish: int option

/// Finds what name(indexes) refers to. The last bound of a string array is the length of its
/// elements, so with DIM a$(2,3), a$(1) is a string and a$(1,2) its second character.
let private subscript (cell: Cell) (indexes: Subscript list) pos =
    let characters (text: Cell) index =
        match index with
        | Index index -> Character(text, index)
        | Range(start, finish) -> Slice(text, Option.defaultValue 1 start, finish)
    let indexText () =
        indexes
        |> List.map (function
            | Index index -> string index
            | Range(start, finish) ->
                let text = Option.map string >> Option.defaultValue ""
                $"{text start} TO {text finish}")
        |> String.concat ","
    match cell.Value, indexes with
    // An array that has not met its DIM yet has no bounds.
    | ArrayValue({ Bounds = [] } as part), _ ->
        let key = indexText ()
        match part.Unbounded.TryGetValue key with
        | true, existing -> Result.Ok(Element existing)
        | _ ->
            let created = newCell part.ElementType None
            part.Unbounded[key] <- created
            Result.Ok(Element created)
    | ArrayValue part, _ ->
        let outOfRange () = runtimeError OutOfRange (Some pos) $"Array index {indexText ()} is out of range."
        let rec find first bounds kept (remaining: Subscript list) =
            match bounds, remaining with
            | struct (bound, stride) :: otherBounds, Index index :: others ->
                if index < 0 || index > bound then outOfRange ()
                else find (first + index * stride) otherBounds kept others
            | struct (bound, stride) :: otherBounds, Range(start, finish) :: others ->
                let start, finish = Option.defaultValue 0 start, Option.defaultValue bound finish
                if start < 0 || start > finish || finish > bound then outOfRange ()
                else find (first + start * stride) otherBounds (struct (finish - start, stride) :: kept) others
            | [], others when kept.IsEmpty ->
                if isNull (box part.Elements[first]) then
                    part.Elements[first] <- { newCell part.ElementType None with MaxLength = part.TextLength }
                let element = part.Elements[first]
                match others with
                | [] -> Result.Ok(Element element)
                | [ index ] when part.TextLength.IsSome -> Result.Ok(characters element index)
                | _ -> outOfRange ()
            | _, [] -> Result.Ok(Part { part with First = first; Bounds = List.rev kept @ bounds })
            | _ -> outOfRange ()
        find part.First part.Bounds [] indexes
    | StringValue _, [ index ] -> Result.Ok(characters cell index)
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
        | None when index = 0 && text.Length = 0 -> Result.Ok(StringValue "")
        | None -> runtimeError OutOfRange (Some pos) $"String index {index} is out of range."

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

let private sliceOutOfRange start finish pos =
    let range = $"""{start} TO {finish |> Option.map string |> Option.defaultValue ""}"""
    runtimeError OutOfRange (Some pos) $"String range {range} is out of range."

let private readSlice text capacity start finish pos =
    match RuntimeValues.readSlice text (Option.toNullable capacity) start (Option.toNullable finish) with
    | Some text -> Result.Ok(StringValue text)
    | None -> sliceOutOfRange start finish pos

let private writeSlice (cell: Cell) start finish replacement pos =
    match RuntimeValues.replaceSlice (asString cell.Value) (Option.toNullable cell.MaxLength) start (Option.toNullable finish) (asString replacement) with
    | Some text ->
        cell.Value <- StringValue text
        Result.Ok()
    | None -> sliceOutOfRange start finish pos

let private allocateCells (storages: HirStorage list) =
    storages
    |> List.map (fun storage -> storage.Symbol, newCell storage.Type storage.Dimensions)
    |> Map.ofList

let private keepOutput line state =
    if state.Options.KeepOutput then state.Output.Add line
    state

let private updateOutput line state =
    state.Options.Host.Screen.WriteText line
    keepOutput line state

let private hostErrorText = function
    | ChannelNotFound(ChannelId channelId) -> $"Channel #{channelId} does not exist."
    | SuperBasicFailure error -> $"{error.Message}."
    | DeviceOpenFailed detail -> detail
    | UnsupportedHostOperation detail -> detail
    | InvalidHostArgument detail -> detail

/// The error of a channel or a file.
let private channelError pos hostError =
    match hostError with
    | SuperBasicFailure error -> superBasicError (Some pos) error
    | ChannelNotFound _ -> runtimeError (QlError(-6, "ERR_NO", "Channel not open")) (Some pos) (hostErrorText hostError)
    | _ -> runtimeError UnsupportedChannelExecution (Some pos) (hostErrorText hostError)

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
    // On the QL a long word is a float.
    | Result.Ok value -> Result.Ok((if normalizeIdentifier name = "PEEK_L" then FloatValue(float value) else IntValue value), state)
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
        Index = indexProgram program
        MainLoops = Dictionary<LoopId, ForLoop>()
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

/// Writes a line that has been laid out for the channel, and keeps it as PRINT to a file would write it.
let private writeRenderedOutputToChannel channelId renderedLine capturedLine state pos =
    match channelId with
    | None ->
        state.Options.Host.Screen.WriteText renderedLine
        Result.Ok(keepOutput capturedLine state)
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok channel ->
            channel.WriteText renderedLine
            match channel with
            | :? IFileChannel as channel -> channel.File.Column <- BuiltInStatements.printColumnAfter channel.File.Column renderedLine
            | _ -> ()
            match channel.Kind with
            | NamedChannel "NUL" -> Result.Ok state
            | _ -> Result.Ok(keepOutput capturedLine state)
        | Result.Error hostError -> channelError pos hostError

let private writeOutputToChannel channelId line state pos = writeRenderedOutputToChannel channelId line line state pos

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
        | Result.Ok (:? IFileChannel as channel) ->
            channel.File.Write "\n"
            channel.File.Column <- 0
            Result.Ok state
        | Result.Ok _ ->
            Result.Ok state
        | Result.Error hostError ->
            channelError pos hostError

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
            channelError pos hostError
    | Some resolvedChannelId ->
        match state.Options.Host.Channels.Get resolvedChannelId with
        | Result.Ok (:? SBRuntime.IScreenChannel as screenChannel) -> Result.Ok(waitForChannelLine screenChannel.ReadText)
        | Result.Ok channel -> Result.Ok(channel.ReadText())
        | Result.Error hostError ->
            channelError pos hostError

let private tryFileChannel state channelNumber =
    match state.Options.Host.Channels.Get(ChannelId channelNumber) with
    | Result.Ok (:? IFileChannel as channel) -> Some channel.File
    | _ -> None

let private requireFileChannel state channelNumber pos =
    match state.Options.Host.Channels.Get(ChannelId channelNumber) with
    | Result.Ok (:? IFileChannel as channel) -> Result.Ok channel.File
    | Result.Ok _ -> superBasicError (Some pos) (SuperBasicError.BadParameter())
    | Result.Error hostError -> channelError pos hostError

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
            channelError pos hostError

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
            channelError pos hostError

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
            channelError pos hostError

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

/// Leaves a routine, with whatever GO TO has left in force in it.
let private popFrame callerState state =
    { state with Frames = callerState.Frames; CurrentScreenChannel = callerState.CurrentScreenChannel }

/// After a GO TO out of routines, one frame keeps their variables in force: the routines will not return.
/// depth is the number of frames of the routines that go on.
let private joinFrames depth state =
    match state.Frames.Length - depth with
    | 0
    | 1 -> state
    | count ->
        let left, others = List.splitAt count state.Frames
        let names = HashSet<string>()
        let cells =
            left
            |> List.collect (fun frame -> Map.toList frame.Cells)
            |> List.filter (fun (symbolId, _) -> names.Add(normalizeIdentifier (symbolName state symbolId)))
            |> Map.ofList
        { state with Frames = { List.last left with Cells = cells } :: others }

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
    | Unary(FalseOnError, condition, _, _) ->
        // An exception comes from the value itself: a routine that it calls turns its own into a RoutineError.
        match (try evalExpr state condition with :? SuperBasicError -> Result.Ok(IntValue 0, state)) with
        | Result.Error error when state.RoutineError.Value |> Option.forall (fun other -> not (obj.ReferenceEquals(other, error))) ->
            Result.Ok(IntValue 0, state)
        | result -> result
    | Binary(OrElse, left, right, _, _) ->
        evalExpr state left
        |> Result.bind (fun (value, nextState) -> if truthy value then Result.Ok(IntValue 1, nextState) else evalExpr nextState right)
    | Binary(AndAlso, left, right, _, _) ->
        evalExpr state left
        |> Result.bind (fun (value, nextState) -> if truthy value then evalExpr nextState right else Result.Ok(IntValue 0, nextState))
    | Unary(op, inner, hirType, unaryPos) ->
        evalExpr state inner
        |> Result.bind (fun (value, nextState) ->
            match op with
            | Identity
            | Hash
            | FollowedBy _
            | Brackets
            | FalseOnError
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
                    | Add -> makeNumericValue hirType (QlFloat.add (normalizeNumber leftValue) (normalizeNumber rightValue))
                    | Subtract -> makeNumericValue hirType (QlFloat.subtract (normalizeNumber leftValue) (normalizeNumber rightValue))
                    | Multiply -> makeNumericValue hirType (QlFloat.multiply (normalizeNumber leftValue) (normalizeNumber rightValue))
                    | Divide -> FloatValue(QlFloat.divide (normalizeNumber leftValue) (normalizeNumber rightValue))
                    | Power -> FloatValue(QlFloat.power (normalizeNumber leftValue) (normalizeNumber rightValue))
                    | Concat -> StringValue (asString leftValue + asString rightValue)
                    | IntegerDivide -> integers RuntimeValues.floorDivide
                    | Modulo -> integers RuntimeValues.floorModulo
                    | BitwiseAnd
                    | AndAlso -> logical (&&)
                    | BitwiseOr
                    | OrElse -> logical (||)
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
        match state.Index.Routines.TryGetValue symbolId with
        | true, routine -> callRoutine state routine args pos
        | _ ->
            match tryReadSlice (symbolName state) symbolId args with
            | Some(text, start, finish) ->
                match trySliceSubscripts text start finish with
                | Some slice -> evalExpr state slice
                | None ->
                    evalExpr state text
                    |> Result.bind (fun (text, nextState) ->
                        evalSubscripts nextState [ Binary(SliceRange, start, finish, hirType, pos) ]
                        |> Result.bind (function
                            | [ Range(start, finish) ], nextState ->
                                readSlice (asString text) None (Option.defaultValue 1 start) finish pos
                                |> Result.map (fun slice -> slice, nextState)
                            | _ -> runtimeError InvalidArrayTarget (Some pos) "Target is not a string."))
            | None ->
                let valueArgs = args |> List.choose (function | ValueArg expr -> Some expr | RefArg _ -> None)
                evalBuiltInFunction state symbolId valueArgs hirType pos

and private readSubscripted state indexes pos cell =
    evalSubscripts state indexes
    |> Result.bind (fun (subscripts, nextState) ->
        subscript cell subscripts pos
        |> Result.bind (readPlace pos)
        |> Result.map (fun value -> value, nextState))

and private readPlace pos place =
    match place with
    | Element entry -> Result.Ok entry.Value
    | Part part -> Result.Ok(ArrayValue part)
    | Character(text, index) -> readCharacter text index pos
    | Slice(cell, start, finish) -> readSlice (asString cell.Value) cell.MaxLength start finish pos

and private evalSubscripts state indexes =
    let index state expr =
        evalExpr state expr
        |> Result.bind (fun (value, nextState) ->
            match tryInteger value with
            | Some index -> Result.Ok(index, nextState)
            | None -> runtimeError Overflow (Some(hirExprPosition expr)) $"Overflow: {asString value} does not fit an integer.")
    let bound state expr =
        match expr with
        | Missing _ -> Result.Ok(None, state)
        | _ -> index state expr |> Result.map (fun (value, nextState) -> Some value, nextState)
    ((Result.Ok([], state), indexes)
     ||> List.fold (fun acc expr ->
         acc
         |> Result.bind (fun (subscripts, currentState) ->
             match expr with
             | Binary(SliceRange, start, finish, _, _) ->
                 bound currentState start
                 |> Result.bind (fun (start, stateAfterStart) ->
                     bound stateAfterStart finish
                     |> Result.map (fun (finish, nextState) -> Range(start, finish) :: subscripts, nextState))
             | _ -> index currentState expr |> Result.map (fun (index, nextState) -> Index index :: subscripts, nextState))))
    |> Result.map (fun (subscripts, nextState) -> List.rev subscripts, nextState)

and private evalExprList state exprs =
    let folder acc expr =
        acc
        |> Result.bind (fun (values, currentState) ->
            evalExpr currentState expr
            |> Result.map (fun (value, nextState) -> values @ [ value ], nextState))

    List.fold folder (Result.Ok([], state)) exprs

and private evalLineNumber state expr pos =
    evalExpr state expr
    |> Result.bind (fun (value, nextState) ->
        match tryInteger value with
        | Some line -> Result.Ok(line, nextState)
        | None -> runtimeError Overflow (Some pos) $"Overflow: {asString value} is no line number.")

/// Works out arguments, of which the names are left to be read: each is a variable or element, or a value. An
/// element's subscripts are worked out in their turn.
and private evalPlaces state exprs =
    ((Result.Ok([], state), exprs)
     ||> List.fold (fun acc expr ->
         acc
         |> Result.bind (fun (places, currentState) ->
             match tryTarget (withoutSeparator expr) with
             | None -> evalExpr currentState expr |> Result.map (fun (value, nextState) -> Choice2Of2 value :: places, nextState)
             | Some target ->
                 resolveTarget currentState target
                 |> Result.bind (function
                     | Element cell, nextState -> Result.Ok(Choice1Of2 cell :: places, nextState)
                     | place, nextState ->
                         readPlace (targetPosition target) place |> Result.map (fun value -> Choice2Of2 value :: places, nextState)))))
    |> Result.map (fun (places, nextState) -> List.rev places, nextState)

/// The values of a built-in's arguments, of which those that are names are read last.
and private evalArguments state exprs =
    if readsNamesLast state.Index.Routines.ContainsKey exprs then
        evalPlaces state exprs |> Result.map (fun (places, nextState) -> List.map valueOfPlace places, nextState)
    else evalExprList state exprs

/// A built-in statement's channel and arguments with the values that they have when the statement starts.
and private workOutArguments state channel args =
    let rec parts expr =
        match expr with
        | Unary((FollowedBy _ | Hash), inner, _, _) -> parts inner
        | Binary(SliceRange, start, finish, _, _) -> parts start @ parts finish
        | Missing _
        | Literal _ -> []
        | _ -> [ expr ]
    let rec withValues expr values =
        match expr, values with
        | Unary((FollowedBy _ | Hash) as op, inner, hirType, pos), _ ->
            let inner, others = withValues inner values
            Unary(op, inner, hirType, pos), others
        | Binary(SliceRange, start, finish, hirType, pos), _ ->
            let start, others = withValues start values
            let finish, others = withValues finish others
            Binary(SliceRange, start, finish, hirType, pos), others
        | (Missing _ | Literal _), _
        | _, [] -> expr, values
        | _, value :: others ->
            let literal constant hirType = Literal(constant, hirType, hirExprPosition expr)
            (match value with
             | IntValue number -> literal (ConstInt number) HirType.Int
             | FloatValue number -> literal (ConstFloat number) HirType.Float
             | StringValue text -> literal (ConstString text) HirType.String
             | ArrayValue _ -> expr), others
    let channelExprs = channel |> Option.map (function ExplicitChannel expr | ImplicitChannel expr -> expr) |> Option.toList
    evalArguments state (channelExprs @ args |> List.collect parts)
    |> Result.map (fun (values, nextState) ->
        let exprs, _ = List.mapFold (fun values expr -> withValues expr values) values (channelExprs @ args)
        match channel with
        | Some(ExplicitChannel _) -> Some(ExplicitChannel exprs.Head), exprs.Tail, nextState
        | Some(ImplicitChannel _) -> Some(ImplicitChannel exprs.Head), exprs.Tail, nextState
        | None -> None, exprs, nextState)

/// The line that ON GO TO or ON GO SUB goes to. As on the QL, those of its list are worked out in order, and
/// only as far as the one chosen.
and private evalOnLine state selector targets pos =
    evalExpr state selector
    |> Result.bind (fun (value, nextState) ->
        match tryInteger value with
        | None -> runtimeError Overflow (Some pos) $"Overflow: {asString value} does not fit an integer."
        | Some chosen ->
            let rec find state number remaining =
                match remaining with
                | target :: others when chosen >= 1 ->
                    evalLineNumber state target pos
                    |> Result.bind (fun (line, nextState) ->
                        if number = chosen then Result.Ok(line, nextState) else find nextState (number + 1) others)
                | _ -> runtimeError OutOfRange (Some pos) $"ON {chosen} is out of range: its list has {List.length targets}."
            find nextState 1 targets)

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

    match normalizedName, runtimeArgs with
    // DIMN(array) is DIMN(array, 1). A string's is the length that DIM gave it.
    | "DIMN", (ReadVar _ | DynamicReadVar _ | ReadArrayElem _ | DynamicReadArrayElem _ as array) :: dimension when dimension.Length <= 1 ->
        let target =
            match array with
            | ReadVar(symbolId, hirType, pos) -> WriteVar(symbolId, hirType, pos)
            | DynamicReadVar(name, hirType, pos) -> DynamicWriteVar(name, hirType, pos)
            | ReadArrayElem(symbolId, indexes, hirType, pos) -> WriteArrayElem(symbolId, indexes, hirType, pos)
            | DynamicReadArrayElem(name, indexes, hirType, pos) -> DynamicWriteArrayElem(name, indexes, hirType, pos)
            | _ -> invalidOp "DIMN's argument is a name."
        resolveTargetCell state target
        |> Result.bind (fun (cell, stateAfterArray) ->
            evalExprList stateAfterArray dimension
            |> Result.map (fun (values, nextState) ->
                let dimension = match values with [ value ] -> asInt value | _ -> 1
                IntValue(arrayDimensions cell |> List.tryItem (dimension - 1) |> Option.defaultValue 0), nextState))
    | _ ->
    evalArguments state runtimeArgs
    |> Result.bind (fun (values, nextState) ->
        let fileOfChannelArgument =
            match runtimeArgs, values with
            | Unary(Hash, _, _, _) :: _, channel :: _ -> tryFileChannel nextState (asInt channel)
            | _ -> None
        match normalizedName, values with
        // INKEY$(#7) of a file is its next character.
        | ("INKEY$" | "INKEY"), _ when fileOfChannelArgument.IsSome ->
            let file = fileOfChannelArgument.Value
            let key = if file.IsEndOfFile then 0 else file.ReadByte()
            Result.Ok((if normalizedName = "INKEY" then IntValue key else StringValue(string (char key))), nextState)
        | "FPOS", [ channel ] ->
            requireFileChannel nextState (asInt channel) pos
            |> Result.map (fun file -> FloatValue(float file.Position), nextState)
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
            Result.Ok(FloatValue(if nextState.Options.Host.Sound.IsBeeping() then 1.0 else 0.0), nextState)
        | "BEEPING", _ ->
            runtimeError BuiltInArityMismatch (Some pos) $"Built-in function '{name}' expects zero arguments."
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
                    | Result.Error _ -> raise (SuperBasicError.ChannelNotOpen()))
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
                    | Result.Error hostError -> channelError pos hostError)
            | Result.Error hostError -> channelError pos hostError)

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
        evalSubscripts state indexes
        |> Result.bind (fun (subscripts, nextState) ->
            subscript cell subscripts pos |> Result.map (fun found -> found, nextState))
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
        | Part part, nextState ->
            Result.Ok({ Value = ArrayValue part; MaxLength = None; Type = HIR.HirType.Array part.ElementType; Loop = None }, nextState)
        | (Character _ | Slice _), _ ->
            runtimeError
                InvalidReferenceActual
                (Some(targetPosition target))
                "String character targets cannot be used as by-reference storage locations.")

and private writeTarget state target value =
    let pos = targetPosition target
    resolveTarget state target
    |> Result.bind (function
        | Element cell, nextState ->
            let valueType =
                match cell.Type with
                | HIR.HirType.Int | HIR.HirType.Float | HIR.HirType.String -> cell.Type
                | _ -> targetType target
            coerceAssignmentValue valueType pos value
            |> Result.map (fun coercedValue ->
                storeValue cell coercedValue
                nextState)
        | Part _, _ -> runtimeError InvalidArrayTarget (Some pos) "Only one element of an array can be assigned at a time."
        | Character(cell, index), nextState ->
            writeCharacter cell index value pos |> Result.map (fun () -> nextState)
        | Slice(cell, start, finish), nextState ->
            writeSlice cell start finish value pos |> Result.map (fun () -> nextState))

/// Moves a FOR loop to its next value or range that has a pass, if there is one. As on the QL, the values are worked
/// out now: a range's start is in the variable before its end and step are. A range with no pass still sets the
/// variable to its start. After an error the loop's end works out the same item again.
and private startNextForItem state (loop: ForLoop) (progress: ForState) =
    let start expr =
        evalExpr state expr
        |> Result.map (fun (value, nextState) ->
            let value = normalizeNumber value
            loop.Counter.Value <- if loop.IsInteger then IntValue(int (RuntimeValues.roundToInteger value)) else FloatValue value
            value, nextState)
    match progress.Remaining with
    | [] -> Result.Ok(false, state)
    | ForValue value :: otherItems ->
        start value
        |> Result.map (fun (_, nextState) ->
            progress.Range <- None
            progress.Remaining <- otherItems
            true, nextState)
    | ForRange(startExpr, finishExpr, stepExpr) :: otherItems ->
        start startExpr
        |> Result.bind (fun (start, stateAfterStart) ->
            evalExpr stateAfterStart finishExpr
            |> Result.bind (fun (finish, stateAfterFinish) ->
                let finish = normalizeNumber finish
                // An error in the step leaves the old step with the new end.
                progress.Range <- progress.Range |> Option.map (fun struct (_, step) -> struct (finish, step))
                evalExpr stateAfterFinish stepExpr
                |> Result.bind (fun (step, nextState) ->
                    let step = normalizeNumber step
                    progress.Range <- Some(struct (finish, step))
                    progress.Remaining <- otherItems
                    if RuntimeValues.forLoopCovers start finish step then Result.Ok(true, nextState)
                    else startNextForItem nextState loop progress)))

/// The next pass of a range steps on from the variable, which the body may have changed. After the
/// last pass the variable keeps the value it had there.
and private advanceForLoop state (loop: ForLoop) =
    match loop.Counter.Loop with
    | None -> runtimeError LoopNotStarted None "END FOR or NEXT of a FOR loop that has not started."
    | Some progress ->
        let next =
            match progress.Range with
            | Some(struct (finish, step)) -> RuntimeValues.nextForValue (normalizeNumber loop.Counter.Value) finish step
            | None -> nan
        // A later FOR on the variable has taken it from this loop, which ends when that one has no more passes. When
        // it has, the QL goes on in that loop, even in a routine that has returned. That is an error here. The QL
        // drops a loop on a parameter when its routine returns, so that this one finds none.
        let isOther = progress.Id <> loop.Id
        if isOther && (not progress.Remaining.IsEmpty || (progress.OnParameter && not loop.OnParameter) || not (Double.IsNaN next)) then
            runtimeError LoopNotStarted (Some loop.Position) "At the end of this loop its variable is in another FOR loop, which has not ended."
        elif Double.IsNaN next then
            startNextForItem state loop progress
        else
            loop.Counter.Value <- if loop.IsInteger then IntValue(int (RuntimeValues.roundToInteger next)) else FloatValue next
            Result.Ok(true, state)

and private callRoutine state (routine: HirRoutine) args pos =
    if not (Runtime.CompilerServices.RuntimeHelpers.TryEnsureSufficientExecutionStack()) then
        raise (SuperBasicError.OutOfMemory())
    let bindCallArg currentState parameter arg =
        match parameter.Binding, arg with
        | ReferenceBinding, RefArg target
        | FlexibleBinding, RefArg target ->
            resolveTargetCell currentState target
            |> Result.map (fun (cell, nextState) -> (parameter.Storage.Symbol, cell), nextState)
        // An omitted argument (PROC a,,b) leaves the formal at its type's empty value.
        | _, ValueArg(Missing _) ->
            Result.Ok((parameter.Storage.Symbol, newCell parameter.Storage.Type parameter.Storage.Dimensions), currentState)
        | ReferenceBinding, ValueArg _ ->
            runtimeError InvalidReferenceActual (Some parameter.Storage.Position) $"Parameter '{parameter.Storage.Name}' requires a writable argument."
        | FlexibleBinding, ValueArg expr ->
            evalExpr currentState expr
            |> Result.map (fun (value, nextState) ->
                let value =
                    match value with
                    | IntValue number when isFloatOnQl expr -> FloatValue(float number)
                    | _ -> value
                (parameter.Storage.Symbol, { Value = value; MaxLength = None; Type = parameter.Storage.Type; Loop = None }), nextState)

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

        runCode { Code = codeOf stateWithFrame routine.Body; Step = 0; Loops = Dictionary<LoopId, ForLoop>() } None stateWithFrame []
        |> Result.mapError (fun error ->
            state.RoutineError.Value <- Some error
            error)
        |> Result.bind (fun (flow, afterBody) ->
            let finalState = popFrame stateAfterArgs afterBody
            match flow, routine.ReturnType with
            // f% gives an integer, and f$ text.
            | ReturnFromRoutine(Some value), Some returnType ->
                coerceAssignmentValue returnType pos value |> Result.map (fun result -> result, finalState)
            | ReturnFromRoutine None, Some _ -> Result.Ok(IntValue 0, finalState)
            | ReturnFromRoutine _, None -> Result.Ok(IntValue 0, finalState)
            | BareReturn, _ -> Result.Ok(IntValue 0, finalState)
            | Continue, Some _ -> Result.Ok(IntValue 0, finalState)
            | Continue, None -> Result.Ok(IntValue 0, finalState)
            | JumpToLine lineNumber, _ when routine.EndLineNumber = Some lineNumber -> Result.Ok(IntValue 0, finalState)
            // RETRY resumes after a RETRY_HERE that ran in a caller. An exception carries it out
            // of the expression or statement that called this routine.
            | ResumeAt point, _ -> raise (RetryUnwind(point, finalState))
            | StopExecution _, _ -> raise (ProgramStopped afterBody)
            // An exception carries a GO TO the main program out too.
            | JumpToLine lineNumber, _ when (codeOf state state.Program.Main).LineSteps.ContainsKey lineNumber ->
                raise (LineUnwind(lineNumber, afterBody))
            | JumpToLine lineNumber, _ -> runtimeError MissingGotoTarget (Some pos) $"GOTO target line {lineNumber} in '{routine.Name}' is in another procedure or function."
            | GosubToLine lineNumber, _ -> runtimeError MissingGosubTarget (Some pos) $"GOSUB target line {lineNumber} in '{routine.Name}' is in another procedure or function."
            | RetryError _, _
            | ContinueError _, _
            | ReplaceProgram _, _
            | RestartProgram _, _
            | ExitLoop _, _
            | NextLoop _, _ -> runtimeError EscapedLoopControl (Some pos) $"Loop control escaped from routine '{routine.Name}'."))

/// Runs a built-in statement. As on the QL, it starts when all of its arguments have been worked out: one of them can
/// call a function that changes a variable among the others, or that opens the channel.
and private executeBuiltInCall state kind channel args targets pos =
    let calls = callsRoutine state.Index.Routines.ContainsKey
    if List.exists calls args || channel |> Option.exists (function ExplicitChannel expr | ImplicitChannel expr -> calls expr) then
        workOutArguments state channel args
        |> Result.bind (fun (channel, args, nextState) -> startBuiltInCall nextState kind channel args targets pos)
    else startBuiltInCall state kind channel args targets pos

and private startBuiltInCall state kind channel args targets pos =
    // As on the QL, INPUT writes its prompts only to a window, not to a file that it reads.
    let isFile channel (state: RuntimeState) =
        match channel with
        | Some(ChannelId number) -> (tryFileChannel state number).IsSome
        | None -> false
    match kind with
    // "INPUT" has the prompts behind the last variable.
    | Print
    | NamedBuiltIn "INPUT" ->
        withEffectiveChannel state channel (defaultScreenChannelId state) pos (fun resolvedChannel stateAfterChannel ->
            evalExprList stateAfterChannel args
            |> Result.bind (fun (values, nextState) ->
                if kind <> Print && isFile resolvedChannel nextState then Result.Ok(Continue, nextState) else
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
                        match resolvedChannel |> Option.map nextState.Options.Host.Channels.Get with
                        | Some(Result.Ok(:? IFileChannel as channel)) when channel.File.Column > 0 ->
                            printableValues
                            |> List.map toRuntimeBuiltInValue
                            |> BuiltInStatements.formatPrintLineAt channel.File.Column
                        | _ -> capturedLine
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
                    // Prompts are laid out as PRINT's items are, by the markers among them (AstToHir.lowerInputArgs).
                    evalExprList stateAfterChannel args
                    |> Result.bind (fun (values, nextState) ->
                        if isFile resolvedChannel nextState then Result.Ok nextState else
                        let promptText = values |> List.map toRuntimeBuiltInValue |> BuiltInStatements.formatPrintLine
                        writeOutputToChannel resolvedChannel promptText nextState pos)

            promptStateResult
            |> Result.bind (fun promptState ->
                // Each variable takes a line of its own: INPUT a,b reads two.
                let readLine currentState =
                    readInputFromChannel resolvedChannel currentState pos
                    |> Result.bind (function
                        | Some line -> Result.Ok line
                        | None -> runtimeError EndOfFile (Some pos) "INPUT moved past the end of the file.")
                let assignInput currentState target =
                    readLine currentState
                    |> Result.bind (fun line ->
                        let inputType, nextState =
                            match targetType target with
                            | HIR.HirType.String -> Result.Ok BuiltInInputType.InputString, currentState
                            | HIR.HirType.Int -> Result.Ok BuiltInInputType.InputInt, currentState
                            | HIR.HirType.Float -> Result.Ok BuiltInInputType.InputFloat, currentState
                            // A parameter is what its argument is: text for a string variable.
                            | _ ->
                                match resolveTargetCell currentState target with
                                | Result.Ok({ Value = StringValue _ }, nextState) -> Result.Ok BuiltInInputType.InputString, nextState
                                | Result.Ok(_, nextState) -> Result.Ok BuiltInInputType.InputFloat, nextState
                                | Result.Error error -> Result.Error error, currentState
                        inputType
                        |> Result.bind (fun inputType ->
                            writeTarget nextState target (BuiltInStatements.parseInputValue inputType line |> fromRuntimeBuiltInValue)))
                if List.isEmpty targets && isFile resolvedChannel promptState then Result.Ok(Continue, promptState)
                elif List.isEmpty targets then
                    readInputFromChannel resolvedChannel promptState pos |> Result.map (fun _ -> Continue, promptState)
                else
                    (Result.Ok promptState, targets)
                    ||> List.fold (fun acc target -> acc |> Result.bind (fun currentState -> assignInput currentState target))
                    |> Result.map (fun nextState -> Continue, nextState)))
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
                    | index, Unary(FollowedBy ArgumentSeparator.Semicolon, _, _, _) -> Some(index + 1)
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
                        Result.Ok(Continue, { nextState with RandomSource = QlRandom() :> Random })
                    | [ seedValue ] ->
                        let seed = Math.Floor(normalizeNumber seedValue)
                        if abs seed > 2147483647.0 then
                            runtimeError Overflow (Some pos) $"Overflow: {asString seedValue} is too large for RANDOMISE."
                        else
                            Result.Ok(Continue, { nextState with RandomSource = QlRandom(int seed) :> Random })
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
                            | Result.Error hostError -> channelError pos hostError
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
                            | Result.Error hostError -> channelError pos hostError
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
                            | Result.Error hostError -> channelError pos hostError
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
                            | Result.Error hostError -> channelError pos hostError
                        | _ -> Result.Ok(Continue, nextState))))
        | "CLOSE" ->
            resolveRequiredChannelId state channel (ChannelId 3) pos name
            |> Result.bind (fun (channelId, stateAfterChannel) ->
                requireArity 0 args.Length
                |> Result.bind (fun () ->
                    match stateAfterChannel.Options.Host.Channels.Close(channelId) with
                    | Result.Ok()
                    // CLOSE of a channel that is not open does nothing.
                    | Result.Error(ChannelNotFound _) -> Result.Ok(Continue, stateAfterChannel)
                    | Result.Error hostError -> channelError pos hostError))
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
                            channelError pos hostError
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
                        | Result.Error hostError -> channelError pos hostError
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
                        | Result.Error hostError -> channelError pos hostError
                    | _ ->
                        runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' expects two arguments."))
        | "TRUNCATE"
        | "SET_POSITION" ->
            resolveRequiredChannelId state channel (ChannelId 3) pos name
            |> Result.bind (fun (ChannelId channelNumber, stateAfterChannel) ->
                evalExprList stateAfterChannel args
                |> Result.bind (fun (values, nextState) ->
                    requireFileChannel nextState channelNumber pos
                    |> Result.bind (fun file ->
                        match normalized, values with
                        | "TRUNCATE", [] ->
                            file.Truncate()
                            Result.Ok(Continue, nextState)
                        | "SET_POSITION", [ position ] ->
                            file.Position <- int64 (normalizeNumber position)
                            Result.Ok(Continue, nextState)
                        | _ -> runtimeError BuiltInArityMismatch (Some pos) $"Built-in statement '{name}' has too many or too few arguments.")))
        | "RENAME"
        | "MOVE" ->
            unsupportedChannel ()
            |> Result.bind (fun _ ->
                evalExprList state args
                |> Result.bind (fun (values, nextState) ->
                    match values with
                    | [ sourcePath; targetPath ] ->
                        match nextState.Options.Host.Files.Move(asString sourcePath, asString targetPath) with
                        | Result.Ok() -> Result.Ok(Continue, nextState)
                        | Result.Error hostError -> channelError pos hostError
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
                    let beep pitch milliseconds =
                        nextState.Options.Host.Sound.Beep(pitch, milliseconds)
                        Result.Ok(Continue, nextState)
                    // BEEP duration, pitch and then a second pitch and how to go from one to the other, which no host
                    // plays. BEEP alone stops the sound.
                    match values with
                    | [] -> beep 0 0
                    | _ :: _ :: _ when values.Length <= 8 ->
                        match tryInteger values.Head, tryInteger values.Tail.Head with
                        | Some duration, Some pitch -> beep pitch (BuiltInStatements.beepMilliseconds duration)
                        | _ -> runtimeError Overflow (Some pos) "Overflow: BEEP's numbers are 16-bit integers."
                    | _ -> runtimeError BuiltInArityMismatch (Some pos) "BEEP expects a duration and a pitch, or nothing."))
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

/// Works out the values to write, and then goes to where the transfer starts: a value's function may have moved in
/// the file. As in Toolkit II, a float variable that gives the place to start is given the place where the file is
/// after the transfer, but not one that a FOR loop has used.
and private transferWithFile state (transfer: FileTransfer) values pos action =
    evalPlaces state (transfer.Channel :: Option.toList transfer.Start @ values)
    |> Result.bind (fun (places, nextState) ->
        requireFileChannel nextState (asInt (valueOfPlace places.Head)) pos
        |> Result.bind (fun file ->
            let start, places = if transfer.Start.IsSome then Some places.Tail.Head, places.Tail.Tail else None, places.Tail
            start |> Option.iter (fun place -> file.Position <- int64 (normalizeNumber (valueOfPlace place)))
            action file (List.map valueOfPlace places) nextState
            |> Result.map (fun finalState ->
                match start with
                | Some(Choice1Of2 { Type = HIR.HirType.Int | HIR.HirType.String }) -> ()
                | Some(Choice1Of2({ Type = HIR.HirType.Float; Loop = None } as cell))
                | Some(Choice1Of2({ Value = FloatValue _; Loop = None } as cell)) -> cell.Value <- FloatValue(float file.Position)
                | _ -> ()
                Continue, finalState)))

and private executeStmt state stmt =
    match stmt with
    | Assign(target, expr, _) ->
        evalExpr state expr
        |> Result.bind (fun (value, nextState) ->
            writeTarget nextState target value
            |> Result.map (fun finalState -> Continue, finalState))
    | ProcCall(symbolId, _, args, pos) ->
        match state.Index.Routines.TryGetValue symbolId with
        | true, routine ->
            callRoutine state routine args pos
            |> Result.map (fun (_, finalState) -> Continue, finalState)
        | _ -> runtimeError ProcedureNotImplemented (Some pos) $"Procedure '{symbolName state symbolId}' is not implemented."
    | ReadsFile(transfer, targets) ->
        transferWithFile state transfer [] (hirStmtPosition stmt) (fun file _ stateAfterStart ->
            (Result.Ok stateAfterStart, targets)
            ||> List.fold (fun acc target ->
                acc
                |> Result.bind (fun currentState ->
                    let pos = targetPosition target
                    let write = writeTarget currentState target
                    let badParameter () = superBasicError (Some pos) (SuperBasicError.BadParameter())
                    // A parameter is what its argument is, so the value there tells the type.
                    resolveTarget currentState target
                    |> Result.bind (fun (place, _) ->
                        match place, target with
                        | (Character _ | Slice _), (WriteArrayElem _ | DynamicWriteArrayElem _) -> badParameter ()
                        | (Character(cell, _) | Slice(cell, _, _)), _ ->
                            readPlace pos place
                            |> Result.bind (fun _ ->
                                if transfer.IsBytes then badParameter ()
                                else
                                    // Toolkit II changes a copy of the character, unless DIM made the string.
                                    let text = StringValue(file.GetString())
                                    if cell.MaxLength.IsSome then write text else Result.Ok currentState)
                        | Element { Value = StringValue _ }, _ -> if transfer.IsBytes then badParameter () else write (StringValue(file.GetString()))
                        | _ when transfer.IsBytes -> write (IntValue(file.ReadByte()))
                        | Element { Value = IntValue _ }, _ -> write (IntValue(file.GetInteger()))
                        | _ -> write (FloatValue(file.GetFloat()))))))
    | WritesFile(transfer, values) ->
        transferWithFile state transfer values (hirStmtPosition stmt) (fun file values nextState ->
            for value in values do
                (if transfer.IsBytes then file.PutBytes else file.Put) (toRuntimeBuiltInValue value)
            Result.Ok nextState)
    | BuiltInCall(kind, channel, args, pos) ->
        executeBuiltInCall state kind channel args [] pos
    | Input(channel, prompts, targets, pos) ->
        executeBuiltInCall state BuiltInKind.Input channel prompts targets pos
    // codeOf makes steps of these.
    | WhenError _
    | If _
    | For _
    | ForSequence _
    | Repeat _ -> invalidOp "A block statement is run as steps."
    | Exit(loopId, _) -> Result.Ok(ExitLoop loopId, state)
    | Next(loopId, _) -> Result.Ok(NextLoop loopId, state)
    | Goto(target, pos) ->
        evalLineNumber state target pos
        |> Result.map (fun (lineNumber, nextState) -> JumpToLine lineNumber, nextState)
    | OnGoto(selector, targets, pos) ->
        evalOnLine state selector targets pos
        |> Result.map (fun (lineNumber, nextState) -> JumpToLine lineNumber, nextState)
    | Gosub(target, pos) ->
        evalLineNumber state target pos
        |> Result.map (fun (lineNumber, nextState) -> GosubToLine lineNumber, nextState)
    | OnGosub(selector, targets, pos) ->
        evalOnLine state selector targets pos
        |> Result.map (fun (lineNumber, nextState) -> GosubToLine lineNumber, nextState)
    | Return(expr, _) ->
        match expr with
        | Some valueExpr ->
            evalExpr state valueExpr |> Result.map (fun (value, nextState) -> ReturnFromRoutine(Some value), nextState)
        | None -> Result.Ok(BareReturn, state)
    | LineNumber _
    | SourceLine _ -> Result.Ok(Continue, state)
    | Restore(lineNumberExpr, pos) ->
        match lineNumberExpr with
        | None -> Result.Ok(Continue, { state with DataPointer = 0 })
        | Some expr ->
            evalLineNumber state expr pos
            |> Result.bind (fun (lineNumber, nextState) ->
                match nextState.Program.RestorePoints |> List.tryFind (fun point -> point.LineNumber >= lineNumber) with
                | Some point ->
                    let (DataSlotId slot) = point.Slot
                    Result.Ok(Continue, { nextState with DataPointer = slot })
                // After the last DATA there is nothing for READ.
                | None -> Result.Ok(Continue, { nextState with DataPointer = nextState.Index.Data.Length }))
    | Read(targets, pos) ->
        let rec assign currentState remaining =
            match remaining with
            | [] -> Result.Ok(Continue, currentState)
            | target :: tail ->
                match currentState.Index.Data |> Array.tryItem currentState.DataPointer with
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
                | Some({ Value = ArrayValue part } as cell) -> cell.Value <- newArray part.ElementType sizes
                | Some({ Value = StringValue _ } as cell) ->
                    cell.Value <- StringValue ""
                    cell.MaxLength <- Some(RuntimeValues.dimensionedStringLength (List.last sizes))
                | _ -> ()
                Result.Ok(Continue, nextState))

/// The steps of a block: the main program or a routine's body. They are made once.
and private codeOf state (block: HirBlock) =
    match state.CompiledBlocks.TryGetValue block with
    | true, code -> code
    | _ ->
        let steps = ResizeArray<Step>()
        let stepLines = ResizeArray<int option>()
        let nextLines = ResizeArray<int option>()
        let lineSteps = Dictionary<int, int>()
        let loopSteps = Dictionary<LoopId, struct (int * int)>()
        let forBodies = Dictionary<LoopId, int>()

        // Adds a step, which can be replaced once the steps it leads to are known.
        let add line nextLine step =
            steps.Add step
            stepLines.Add line
            nextLines.Add nextLine
            steps.Count - 1

        // Returns the line that the block ends on.
        let rec addBlock line nextLine (block: HirBlock) =
            // For each statement, the first line after it in this block, or else the one after the block.
            let followingLines =
                List.foldBack
                    (fun stmt (following, lines) ->
                        match stmt with
                        | LineNumber(value, _)
                        | SourceLine(value, _) -> Some value, following :: lines
                        | _ -> following, following :: lines)
                    block
                    (nextLine, [])
                |> snd
            let mutable line = line
            for stmt, nextLine in List.zip block followingLines do
                match stmt with
                | SourceLine(value, _) -> line <- Some value
                | LineNumber(value, _) ->
                    line <- Some value
                    lineSteps[value] <- steps.Count
                    add line nextLine (RunStatement stmt) |> ignore
                | If(condition, thenBlock, elseBlock, _) ->
                    let branch = add line nextLine (RunStatement stmt)
                    addBlock line nextLine thenBlock |> ignore
                    match elseBlock with
                    | Some elseBlock ->
                        let skip = add line nextLine (RunStatement stmt)
                        steps[branch] <- BranchUnless(condition, steps.Count)
                        addBlock line nextLine elseBlock |> ignore
                        steps[skip] <- GoToStep steps.Count
                    | None -> steps[branch] <- BranchUnless(condition, steps.Count)
                | For(loopId, symbolId, startExpr, endExpr, stepExpr, body, pos) ->
                    addForLoop line nextLine loopId symbolId [ ForRange(startExpr, endExpr, stepExpr) ] body pos
                | ForSequence(loopId, symbolId, items, body, pos) -> addForLoop line nextLine loopId symbolId items body pos
                | Repeat(loopId, _, body, _) ->
                    let start = steps.Count
                    addBlock line nextLine body |> ignore
                    add line nextLine (GoToStep start) |> ignore
                    loopSteps[loopId] <- struct (start, steps.Count)
                | WhenError(level, body, _) ->
                    let set = add line nextLine (RunStatement stmt)
                    addBlock line nextLine body |> ignore
                    add line nextLine EndHandler |> ignore
                    steps[set] <- SetHandler(level, steps.Count)
                | BuiltInCall(NamedBuiltIn name, _, args, pos) when String.Equals(name, "RETRY_HERE", StringComparison.OrdinalIgnoreCase) ->
                    add line nextLine (RetryHere(args, pos)) |> ignore
                | _ -> add line nextLine (RunStatement stmt) |> ignore
            line

        and addForLoop line nextLine loopId symbolId items body pos =
            let start = add line nextLine EndHandler
            forBodies[loopId] <- start + 1
            let endLine = addBlock line nextLine body
            let finish = add endLine nextLine (EndFor(loopId, start + 1))
            steps[start] <- BeginFor(loopId, symbolId, items, pos, steps.Count)
            loopSteps[loopId] <- struct (finish, steps.Count)

        addBlock None None block |> ignore
        for index in 0 .. steps.Count - 1 do
            match steps[index] with
            | RunStatement(Next(loopId, _)) when forBodies.ContainsKey loopId -> steps[index] <- EndFor(loopId, forBodies[loopId])
            | _ -> ()
        let statements = Array.init steps.Count (fun step -> struct (step, step + 1))
        for step in 1 .. steps.Count - 1 do
            match steps[step - 1], steps[step] with
            | RunStatement previous, RunStatement stmt when arePartsOfOne previous stmt ->
                let struct (first, _) = statements[step - 1]
                for part in first .. step do statements[part] <- struct (first, step + 1)
            | _ -> ()
        let code =
            { Steps = steps.ToArray()
              StepLines = stepLines.ToArray()
              NextLines = nextLines.ToArray()
              LineSteps = lineSteps
              Statements = statements
              LoopSteps = loopSteps }
        state.CompiledBlocks[block] <- code
        code

/// Runs the WHEN ERROR clause in force for an error at a place in the code, and says how that code goes on.
and private handleRuntimeError place gosubStack state (error: RuntimeError) =
    // A clause left by GO TO goes on running, until RETRY or CONTINUE: no clause is run for another error.
    let runHandler handler (error: RuntimeError) state =
        let handlerState =
            { state with
                LastError = Some(errorInfoFromRuntimeError state error)
                InErrorHandler = true }

        runCode handler (Some place) handlerState gosubStack

    let finished state = { state with InErrorHandler = false }

    // RETRY and CONTINUE resume in this run of the code, which then carries on as before: a loop
    // whose body failed goes on to its next pass.
    let inThisRun resumedState step =
        { ResumePlace = { place with Step = step }
          ResumeGosubStack = gosubStack
          ResumeFrames = resumedState.Frames }

    let struct (thisStatement, nextStatement) = place.Code.Statements[place.Step]

    // retryPoint is the handler's retry point (the state's RetryPoint or LevelOneRetryPoint).
    let resume retryPoint flow resumedState =
        match flow with
        | RetryError(Some lineNumber)
        | ContinueError(Some lineNumber) -> Result.Ok(JumpToLine lineNumber, finished resumedState)
        | RetryError None ->
            // After RETRY_HERE, as in Turbo (lib537 retry); without one, the statement that
            // failed runs again, as in SuperBASIC.
            let point = retryPoint resumedState |> Option.defaultValue (inThisRun resumedState thisStatement)
            Result.Ok(ResumeAt point, finished resumedState)
        // END WHEN does what CONTINUE does.
        | Continue
        | ContinueError None -> Result.Ok(ResumeAt(inThisRun resumedState nextStatement), finished resumedState)
        // RETurn leaves the subroutine or the routine that failed.
        | BareReturn -> Result.Ok(ReturnFromRoutine None, resumedState)
        | StopExecution _
        | ReturnFromRoutine _
        | JumpToLine _
        | GosubToLine _
        | ReplaceProgram _
        | RestartProgram _ -> Result.Ok(flow, resumedState)
        | ResumeAt _
        | ExitLoop _
        | NextLoop _ ->
            runtimeError EscapedReturn error.Position "A WHEN ERROR clause must end with RETRY, CONTINUE, STOP or END WHEN."

    let levelZero (error: RuntimeError) state =
        match state.ActiveErrorHandler with
        | Some handler ->
            runHandler handler error state
            |> Result.bind (fun (flow, resumedState) -> resume (fun state -> state.RetryPoint) flow resumedState)
        | None -> Result.Error error
    let resumeLevelOne = resume (fun state -> state.LevelOneRetryPoint)

    let failed result =
        if Result.isError result then state.HandlerFailed.Value <- true
        result

    if state.InErrorHandler || state.HandlerFailed.Value then
        Result.Error error
    elif state.ActiveErrorHandler.IsNone && state.ActiveLevelOneHandler.IsNone then
        Result.Error error
    else
        failed <|
        match state.ActiveLevelOneHandler with
        | Some handler ->
            // Turbo's WHEN_ERROR 1 is tried first. Unless it RETRYs or STOPs, the error passes
            // to the WHEN ERROR (level 0) handler: at END WHEN, at CONTINUE, or when the
            // handler itself fails, when that error passes instead.
            match runHandler handler error state with
            | Result.Ok((RetryError _ | StopExecution _) as flow, resumedState) -> resumeLevelOne flow resumedState
            | Result.Ok((Continue | ContinueError _), resumedState) -> levelZero error (finished resumedState)
            | Result.Ok(flow, resumedState) -> resumeLevelOne flow resumedState
            | Result.Error handlerError -> levelZero handlerError state
        | None -> levelZero error state

/// Runs steps from a place until the code ends, or something happens that the caller must deal with.
/// For a WHEN ERROR clause, failed is where the error was. The clause can go on in that code, and in the main
/// program, where it finds its lines too.
and private runCode place (failed: CodePlace option) state gosubStack =
    let mutable code = place.Code
    let mutable step = place.Step
    let mutable loops = place.Loops
    let mutable state = state
    let mutable gosubStack: CodePlace list = gosubStack
    let mutable result = None
    let depth = state.Frames.Length
    let mainCode = codeOf state state.Program.Main
    let isMain () = LanguagePrimitives.PhysicalEquality code mainCode
    let findLine line =
        let find (place: CodePlace) =
            match place.Code.LineSteps.TryGetValue line with
            | true, step -> Some { place with Step = step }
            | _ -> None
        find { Code = code; Step = step; Loops = loops }
        |> Option.orElseWith (fun () -> failed |> Option.bind find)
        |> Option.orElseWith (fun () -> if failed.IsSome then find { Code = mainCode; Step = 0; Loops = state.MainLoops } else None)

    while result.IsNone do
        if step >= code.Steps.Length then
            // The end of the main program or of a routine. A clause can come here by GO TO.
            if failed.IsSome && isMain () then raise (ProgramStopped state)
            result <- Some(Result.Ok((if failed.IsNone then Continue else ReturnFromRoutine None), state))
        else
            let current = code.Steps[step]
            let atStep =
                { state with
                    CurrentLineNumber = code.StepLines[step] |> Option.orElse state.CurrentLineNumber
                    NextLineNumber = code.NextLines[step] }
            let nextForPass (passed: Result<bool * RuntimeState, RuntimeError>) body exit =
                passed |> Result.map (fun (hasPass, nextState) -> struct (Continue, nextState, (if hasPass then body else exit)))
            let outcome =
                try
                    match current with
                    | RunStatement(Return(_, pos)) when gosubStack.IsEmpty && failed.IsNone && state.Frames.IsEmpty ->
                        runtimeError EscapedReturn (Some pos) "RETurn outside a routine or a subroutine."
                    | RunStatement stmt ->
                        executeStmt atStep stmt |> Result.map (fun (flow, nextState) -> struct (flow, nextState, step + 1))
                    | GoToStep target -> Result.Ok(struct (Continue, atStep, target))
                    | BranchUnless(condition, target) ->
                        evalExpr atStep condition
                        |> Result.map (fun (value, nextState) ->
                            struct (Continue, nextState, (if truthy value then step + 1 else target)))
                    | BeginFor(loopId, symbolId, items, pos, exit) ->
                        requireCell atStep symbolId pos
                        |> Result.bind (fun cell ->
                            let onParameter = atStep.Index.Parameters.Contains symbolId
                            let loop =
                                { Id = loopId
                                  Counter = cell
                                  // The loop variable is a float, unless its name ends in %.
                                  IsInteger = (symbolName atStep symbolId).EndsWith '%'
                                  OnParameter = onParameter
                                  Position = pos }
                            let progress = { Id = loopId; OnParameter = onParameter; Remaining = items; Range = None }
                            loops[loopId] <- loop
                            cell.Loop <- Some progress
                            // As on the QL, FOR n=n TO 5 starts from 0.
                            cell.Value <- if loop.IsInteger then IntValue 0 else FloatValue 0.0
                            nextForPass (startNextForItem atStep loop progress) (step + 1) exit)
                    | EndFor(loopId, body) ->
                        match loops.TryGetValue loopId with
                        | true, loop -> nextForPass (advanceForLoop atStep loop) body (step + 1)
                        | _ -> runtimeError LoopNotStarted None "END FOR or NEXT of a FOR loop that has not started."
                    | SetHandler(level, afterwards) ->
                        let handler = Some { Code = code; Step = step + 1; Loops = loops }
                        let nextState =
                            if level = 0 then { atStep with ActiveErrorHandler = handler }
                            else { atStep with ActiveLevelOneHandler = handler }
                        Result.Ok(struct (Continue, nextState, afterwards))
                    // A GO TO into the clause goes on after it.
                    | EndHandler -> Result.Ok(struct (Continue, atStep, step + 1))
                    | RetryHere(args, pos) ->
                        let here =
                            Some
                                { ResumePlace = { Code = code; Step = step + 1; Loops = loops }
                                  ResumeGosubStack = gosubStack
                                  ResumeFrames = atStep.Frames }
                        match args with
                        | [] -> Result.Ok(struct (Continue, { atStep with RetryPoint = here; LevelOneRetryPoint = here }, step + 1))
                        | [ levelExpr ] ->
                            evalExpr atStep levelExpr
                            |> Result.bind (fun (level, nextState) ->
                                match asInt level with
                                | 0 -> Result.Ok(struct (Continue, { nextState with RetryPoint = here }, step + 1))
                                | 1 -> Result.Ok(struct (Continue, { nextState with LevelOneRetryPoint = here }, step + 1))
                                | _ -> runtimeError BuiltInUnsupportedArguments (Some pos) "RETRY_HERE takes no argument, or 0 or 1.")
                        | _ -> runtimeError BuiltInArityMismatch (Some pos) "RETRY_HERE takes no argument, or 0 or 1."
                with
                | :? RetryUnwind as unwind ->
                    Result.Ok(struct (ResumeAt unwind.Point, unwind.StateAfterRoutine, step + 1))
                | :? LineUnwind as unwind when failed.IsSome || isMain () ->
                    Result.Ok(struct (JumpToLine unwind.Line, joinFrames depth unwind.StateAtJump, step + 1))
                | :? SuperBasicError as error ->
                    let position =
                        match current with
                        | RunStatement stmt -> Some(hirStmtPosition stmt)
                        | BranchUnless(condition, _) -> Some(hirExprPosition condition)
                        | BeginFor(_, _, _, pos, _) -> Some pos
                        | _ -> None
                    superBasicError position error

            let handled =
                match outcome with
                | Result.Ok _ -> outcome
                | Result.Error error ->
                    handleRuntimeError { Code = code; Step = step; Loops = loops } gosubStack atStep error
                    |> Result.map (fun (flow, nextState) -> struct (flow, nextState, (step + 1)))

            match handled with
            | Result.Error error -> result <- Some(Result.Error error)
            | Result.Ok(struct (flow, nextState, nextStep)) ->
                state <- nextState
                match current, state.ExecutionGovernor with
                | (GoToStep _ | EndFor _ | EndHandler | RunStatement(LineNumber _)), _
                | _, None -> ()
                | _, Some governor -> governor ()

                let finishWith flow = result <- Some(Result.Ok(flow, state))
                let finish () = finishWith flow
                let goTo (place: CodePlace) =
                    code <- place.Code
                    step <- place.Step
                    loops <- place.Loops
                match flow with
                | Continue ->
                    match current with
                    | EndHandler when failed.IsSome -> finish ()
                    | _ -> step <- nextStep
                | JumpToLine line ->
                    match tryFindLine state.Index.Lines line with
                    | None -> raise (ProgramStopped state)
                    | Some line ->
                        match findLine line with
                        | Some target -> goTo target
                        | None -> finishWith (JumpToLine line)
                | GosubToLine line ->
                    match tryFindLine state.Index.Lines line with
                    | None -> raise (ProgramStopped state)
                    | Some line ->
                        match findLine line with
                        | Some target ->
                            gosubStack <- { Code = code; Step = nextStep; Loops = loops } :: gosubStack
                            goTo target
                        | None when mainCode.LineSteps.ContainsKey line ->
                            // A routine's GO SUB to the main program runs that until its RETurn.
                            match runCode { Code = mainCode; Step = mainCode.LineSteps[line]; Loops = state.MainLoops } None state [] with
                            | Result.Error error -> result <- Some(Result.Error error)
                            | Result.Ok(subroutineFlow, stateAfter) ->
                                state <- stateAfter
                                match subroutineFlow with
                                // The second is RETurn in a clause for an error in the subroutine.
                                | BareReturn
                                | ReturnFromRoutine None -> step <- nextStep
                                | Continue -> raise (ProgramStopped state)
                                | JumpToLine line when code.LineSteps.ContainsKey line -> step <- code.LineSteps[line]
                                | other -> finishWith other
                        | None -> finishWith (GosubToLine line)
                | BareReturn ->
                    match gosubStack with
                    | returnTo :: others ->
                        gosubStack <- others
                        goTo returnTo
                    | [] -> finish ()
                | NextLoop loopId ->
                    match code.LoopSteps.TryGetValue loopId with
                    | true, struct (next, _) -> step <- next
                    | _ -> finish ()
                | ExitLoop loopId ->
                    match code.LoopSteps.TryGetValue loopId with
                    | true, struct (_, exit) -> step <- exit
                    | _ -> finish ()
                | ResumeAt point when
                    LanguagePrimitives.PhysicalEquality point.ResumePlace.Code code
                    && LanguagePrimitives.PhysicalEquality point.ResumeFrames state.Frames ->
                    gosubStack <- point.ResumeGosubStack
                    goTo point.ResumePlace
                | StopExecution _ when isMain () -> raise (ProgramStopped state)
                | _ -> finish ()

    result.Value

let rec private executeTopLevelProgram state startLine =
    let code = codeOf state state.Program.Main
    let runFrom step = runCode { Code = code; Step = step; Loops = state.MainLoops } None state []

    let startResult =
        try
            match startLine with
            | None -> runFrom 0
            | Some lineNumber ->
                match tryFindLine state.Index.Lines lineNumber with
                | None -> Result.Ok(Continue, state)
                | Some line ->
                    match code.LineSteps.TryGetValue line with
                    | true, step -> runFrom step
                    | _ -> runtimeError MissingGotoTarget None $"RUN target line {line} is in a procedure or function."
        with :? ProgramStopped as stopped -> Result.Ok(StopExecution None, stopped.FinalState)

    startResult
    |> Result.bind (fun (flow, finalState) ->
        match flow with
        | Continue
        | StopExecution _ -> Result.Ok { Output = List.ofSeq finalState.Output }
        | ReplaceProgram(program, sourceProgram) ->
            let _ = reinitializeProgramState finalState program sourceProgram
            Result.Ok { Output = List.ofSeq finalState.Output }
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
                "RETRY_HERE point not found: it is in a routine that has finished."
        | JumpToLine lineNumber -> runtimeError MissingGotoTarget None $"GOTO target line {lineNumber} is in a procedure or function."
        | GosubToLine lineNumber -> runtimeError MissingGosubTarget None $"GOSUB target line {lineNumber} is in a procedure or function."
        | ExitLoop _
        | NextLoop _ -> runtimeError EscapedLoopControl None "Loop control escaped the top-level program.")

let interpretProgramWithOptions options (program: HirProgram) =
    let executionGovernor =
        options.ExecutionThrottle
        |> Option.map (fun settings -> createExecutionGovernor settings options.Sleeper)

    let initialState =
        { Program = program
          Index = indexProgram program
          MainLoops = Dictionary<LoopId, ForLoop>()
          SourceProgram = options.InitialSourceProgram
          Globals = allocateCells program.Globals
          Frames = []
          DataPointer = 0
          Output = ResizeArray<string>()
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
          HandlerFailed = ref false
          RoutineError = ref None
          CompiledBlocks = Dictionary<HirBlock, Code>(HashIdentity.Reference)
          Options = options }
        |> resetErrorProcessing

    // A routine's calls take the stack of the thread that runs the program, so it has one of its own with
    // room for as deep a recursion as the QL has memory for.
    let mutable outcome = Unchecked.defaultof<_>
    let run () =
        outcome <-
            try Choice1Of2(executeTopLevelProgram initialState None)
            with failure -> Choice2Of2(Runtime.ExceptionServices.ExceptionDispatchInfo.Capture failure)
    let thread = Thread(run, 256 * 1024 * 1024)
    thread.Start()
    thread.Join()
    match outcome with
    | Choice1Of2 result -> result
    | Choice2Of2 failure ->
        failure.Throw()
        invalidOp "The program has failed."

let interpretProgram program =
    interpretProgramWithOptions defaultRuntimeOptions program
