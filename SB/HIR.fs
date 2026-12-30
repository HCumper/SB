module HIR

open System
open Types

// HIR is a semantically-resolved, interpreter-friendly representation.
//
// It sits between the source-shaped AST and execution/lowering so later stages
// can work with explicit symbols, types, targets, and control-flow constructs
// instead of re-querying semantic state.

type SymbolId = SymbolId of int

type LabelId = LabelId of int

type LoopId = LoopId of int

type StorageSlotId = StorageSlotId of int

type DataSlotId = DataSlotId of int

type HirType =
    | Int
    | Float
    | String
    | Void
    | Array of HirType

type HirConst =
    | ConstInt of int
    | ConstFloat of double
    | ConstString of string

/// The separators SuperBASIC allows after a call argument. TO is a SliceRange instead.
[<RequireQualifiedAccess>]
type ArgumentSeparator =
    | Comma
    | Semicolon
    | Backslash
    | Exclamation

type HirUnaryOp =
    | Identity
    | Negate
    /// SuperBASIC's NOT keyword.
    | BitwiseNot
    /// SuperBASIC's ~~: bitwise NOT of a 16-bit integer.
    | IntegerNot
    /// A '#' on a call argument after the first, as in CLOSE #3, #4. The value is unchanged;
    /// Turbo passes the mark to the resident routine.
    | Hash
    /// The separator written after a call argument, where it is not the ',' between two of them.
    /// The value is unchanged; Turbo passes the separator to the resident routine.
    | FollowedBy of ArgumentSeparator
    /// The brackets of an argument such as (n), which make a value of a name. A built-in statement reads the names
    /// among its arguments last, and GET and PUT change one that gives the place in the file.
    | Brackets
    /// The test of a SELect clause's values: 0 if an error comes from working them out, which SuperBASIC
    /// takes for no match and not for an error. An error in the lines of a function that they call is one,
    /// though. Only an If's condition has it.
    | FalseOnError
    | UnaryUnknown of string

type HirBinaryOp =
    | Add
    | Subtract
    | Multiply
    | Divide
    | Power
    | Concat
    | IntegerDivide
    | Modulo
    /// SuperBASIC's AND, OR and XOR keywords.
    | BitwiseAnd
    | BitwiseOr
    | BitwiseXor
    /// OR for the values of a SELect clause: those after the one that matches aren't worked out.
    | OrElse
    /// AND for the bounds of a range there: the upper isn't worked out when the lower rules a match out.
    | AndAlso
    /// SuperBASIC's &&, || and ^^: bitwise on 16-bit integers.
    | IntegerAnd
    | IntegerOr
    | IntegerXor
    | Equal
    /// SuperBASIC '==': strings equal ignoring case, numbers equal to about 1 part in 10^7.
    | AlmostEqual
    | NotEqual
    | LessThan
    | LessThanOrEqual
    | GreaterThan
    | GreaterThanOrEqual
    | Instr
    | SliceRange
    | BinaryUnknown of string

type BuiltInKind =
    | Reference
    | Input
    | Print
    | GotoBuiltIn
    | GosubBuiltIn
    | OnGotoBuiltIn
    | OnGosubBuiltIn
    | NamedBuiltIn of string

type LoopName =
    | AnonymousLoop
    | NamedLoop of string

type StorageClass =
    | GlobalStorage
    | RoutineLocalStorage of string
    | RoutineParameterStorage of string

type HirStorage = {
    Symbol: SymbolId
    Slot: StorageSlotId
    Name: string
    Type: HirType
    Dimensions: int list option
    Class: StorageClass
    Position: SourcePosition
}

type HirParameterBinding =
    | FlexibleBinding
    | ReferenceBinding

type HirParameter = {
    Storage: HirStorage
    Binding: HirParameterBinding
}

type HirRestorePoint = {
    LineNumber: int
    Slot: DataSlotId
}

type HirExpr =
    | Literal of HirConst * HirType * SourcePosition
    | ReadVar of SymbolId * HirType * SourcePosition
    | ReadArrayElem of SymbolId * HirExpr list * HirType * SourcePosition
    | ReadStringChar of SymbolId * HirExpr * HirType * SourcePosition
    | DynamicReadVar of string * HirType * SourcePosition
    | DynamicReadArrayElem of string * HirExpr list * HirType * SourcePosition
    | DynamicReadStringChar of string * HirExpr * HirType * SourcePosition
    | Unary of HirUnaryOp * HirExpr * HirType * SourcePosition
    | Binary of HirBinaryOp * HirExpr * HirExpr * HirType * SourcePosition
    | CallFunc of SymbolId * HirCallArg list * HirType * SourcePosition
    /// An omitted call argument: the empty one before a leading TO (LINE TO x,y), or between
    /// two separators (PROC a,,b).
    | Missing of SourcePosition

and HirChannel =
    | ExplicitChannel of HirExpr
    | ImplicitChannel of HirExpr

and HirTarget =
    | WriteVar of SymbolId * HirType * SourcePosition
    | WriteArrayElem of SymbolId * HirExpr list * HirType * SourcePosition
    | WriteStringChar of SymbolId * HirExpr * HirType * SourcePosition
    | DynamicWriteVar of string * HirType * SourcePosition
    | DynamicWriteArrayElem of string * HirExpr list * HirType * SourcePosition
    | DynamicWriteStringChar of string * HirExpr * HirType * SourcePosition

and HirCallArg =
    | ValueArg of HirExpr
    | RefArg of HirTarget

type HirDataEntry = {
    Slot: DataSlotId
    Value: HirExpr
    Position: SourcePosition
    LineNumber: int option
}

type HirForItem =
    | ForValue of HirExpr
    | ForRange of start: HirExpr * finish: HirExpr * step: HirExpr

type HirBlock = HirStmt list

and HirStmt =
    | Assign of HirTarget * HirExpr * SourcePosition
    | ProcCall of SymbolId * HirChannel option * HirCallArg list * SourcePosition
    | BuiltInCall of BuiltInKind * HirChannel option * HirExpr list * SourcePosition
    | Input of HirChannel option * HirExpr list * HirTarget list * SourcePosition
    // level is Turbo's trap: 0 for WHEN ERROR, 1 for WHEN_ERROR 1, which is tried first.
    | WhenError of level: int * HirBlock * SourcePosition
    | If of HirExpr * HirBlock * HirBlock option * SourcePosition
    | For of LoopId * SymbolId * HirExpr * HirExpr * HirExpr * HirBlock * SourcePosition
    /// A FOR whose list is more than one range: FOR i = 1, 5 TO 9 STEP 2, 20 TO 30.
    | ForSequence of LoopId * SymbolId * HirForItem list * HirBlock * SourcePosition
    | Repeat of LoopId * LoopName * HirBlock * SourcePosition
    | Exit of LoopId * SourcePosition
    | Next of LoopId * SourcePosition
    | Goto of HirExpr * SourcePosition
    | OnGoto of HirExpr * HirExpr list * SourcePosition
    | Gosub of HirExpr * SourcePosition
    | OnGosub of HirExpr * HirExpr list * SourcePosition
    | Return of HirExpr option * SourcePosition
    | LineNumber of int * SourcePosition
    /// The line that the next statements are on, where GO TO does not go to them: an ON line of a SELect.
    | SourceLine of int * SourcePosition
    | Restore of HirExpr option * SourcePosition
    /// A DIM, or a LOCal with bounds, where it stands: the declared upper bounds, the last of a
    /// string array's (or of DIM a$(n)) being the maximum length. Storage already carries the
    /// bounds that fold to constants, so only the Turbo IR backend acts on it.
    | Dim of SymbolId * HirExpr list * SourcePosition
    | Read of HirTarget list * SourcePosition
    | Remark of string * SourcePosition

type HirRoutine = {
    Name: string
    Symbol: SymbolId
    Parameters: HirParameter list
    Locals: HirStorage list
    Body: HirBlock
    ReturnType: HirType option
    EndLineNumber: int option
    Position: SourcePosition
}

type HirProgram = {
    SymbolNames: Map<SymbolId, string>
    Globals: HirStorage list
    Routines: HirRoutine list
    DataEntries: HirDataEntry list
    RestorePoints: HirRestorePoint list
    Main: HirBlock
}

let hirExprPosition expr =
    match expr with
    | Literal(_, _, pos)
    | ReadVar(_, _, pos)
    | ReadArrayElem(_, _, _, pos)
    | ReadStringChar(_, _, _, pos)
    | DynamicReadVar(_, _, pos)
    | DynamicReadArrayElem(_, _, _, pos)
    | DynamicReadStringChar(_, _, _, pos)
    | Unary(_, _, _, pos)
    | Binary(_, _, _, _, pos)
    | CallFunc(_, _, _, pos)
    | Missing pos -> pos

let hirStmtPosition stmt =
    match stmt with
    | Assign(_, _, pos)
    | ProcCall(_, _, _, pos)
    | BuiltInCall(_, _, _, pos)
    | Input(_, _, _, pos)
    | WhenError(_, _, pos)
    | If(_, _, _, pos)
    | For(_, _, _, _, _, _, pos)
    | ForSequence(_, _, _, _, pos)
    | Repeat(_, _, _, pos)
    | Exit(_, pos)
    | Next(_, pos)
    | Goto(_, pos)
    | OnGoto(_, _, pos)
    | Gosub(_, pos)
    | OnGosub(_, _, pos)
    | Return(_, pos)
    | LineNumber(_, pos)
    | SourceLine(_, pos)
    | Restore(_, pos)
    | Dim(_, _, pos)
    | Read(_, pos)
    | Remark(_, pos) -> pos

/// The expressions of a FOR list item, in the order they are evaluated: a value, or a range's start, end and step.
/// Whether two statements that follow each other are parts of one statement of the program, such as those of
/// READ a(f(1)),b. As on the QL, after an error in a part RETRY runs the statement again and CONTINUE goes on after it.
let arePartsOfOne first second =
    let isPart = function
        | Assign _ | ProcCall _ | BuiltInCall _ | Input _ | Read _ | Dim _ -> true
        | _ -> false
    isPart first && isPart second && hirStmtPosition first = hirStmtPosition second

/// A block's statements, with those together that are parts of one.
let statementParts (block: HirBlock) : HirBlock list =
    List.foldBack
        (fun stmt groups ->
            match groups with
            | (next :: _ as parts) :: others when arePartsOfOne stmt next -> (stmt :: parts) :: others
            | _ -> [ stmt ] :: groups)
        block
        []

let forItemExprs item =
    match item with
    | ForValue value -> [ value ]
    | ForRange(start, finish, step) -> [ start; finish; step ]

let mapForItem mapping item =
    match item with
    | ForValue value -> ForValue(mapping value)
    | ForRange(start, finish, step) -> ForRange(mapping start, mapping finish, mapping step)

/// A call argument without the mark of the separator after it.
let withoutSeparator arg =
    match arg with
    | Unary(FollowedBy _, inner, _, _) -> inner
    | other -> other

/// A call argument without the mark of its brackets, which Turbo takes no notice of.
let rec withoutBrackets arg =
    match arg with
    | Unary(Brackets, inner, _, _) -> inner
    | Unary(FollowedBy separator, inner, hirType, pos) -> Unary(FollowedBy separator, withoutBrackets inner, hirType, pos)
    | Binary(SliceRange, start, finish, hirType, pos) -> Binary(SliceRange, withoutBrackets start, withoutBrackets finish, hirType, pos)
    | other -> other

/// Whether an expression calls one of the program's own functions.
let rec callsRoutine isRoutine expr =
    let calls = callsRoutine isRoutine
    match expr with
    | CallFunc(symbolId, args, _, _) ->
        isRoutine symbolId
        || args
           |> List.exists (function
               | ValueArg value -> calls value
               | RefArg(WriteArrayElem(_, indexes, _, _) | DynamicWriteArrayElem(_, indexes, _, _)) -> List.exists calls indexes
               | RefArg(WriteStringChar(_, index, _, _) | DynamicWriteStringChar(_, index, _, _)) -> calls index
               | RefArg(WriteVar _ | DynamicWriteVar _) -> false)
    | ReadArrayElem(_, indexes, _, _) | DynamicReadArrayElem(_, indexes, _, _) -> List.exists calls indexes
    | ReadStringChar(_, inner, _, _) | DynamicReadStringChar(_, inner, _, _) | Unary(_, inner, _, _) -> calls inner
    | Binary(_, left, right, _, _) -> calls left || calls right
    | Literal _ | ReadVar _ | DynamicReadVar _ | Missing _ -> false

/// The variable or array element that an expression reads, as one to write to.
let tryTarget expr =
    match expr with
    | ReadVar(symbol, hirType, pos) -> Some(WriteVar(symbol, hirType, pos))
    | ReadArrayElem(symbol, indexes, hirType, pos) -> Some(WriteArrayElem(symbol, indexes, hirType, pos))
    | DynamicReadVar(name, hirType, pos) -> Some(DynamicWriteVar(name, hirType, pos))
    | DynamicReadArrayElem(name, indexes, hirType, pos) -> Some(DynamicWriteArrayElem(name, indexes, hirType, pos))
    // In a routine, b$(1) can be an element of an array.
    | ReadStringChar(symbol, index, hirType, pos) -> Some(WriteStringChar(symbol, index, hirType, pos))
    | DynamicReadStringChar(name, index, hirType, pos) -> Some(DynamicWriteStringChar(name, index, hirType, pos))
    | _ -> None

/// Whether it matters that a built-in, as on the QL, reads the names among its arguments, with or without subscripts,
/// when it has worked out the subscripts and the other arguments. It does when one of these calls a function of the
/// program, which can change the variables: PRINT x;f(1) prints the new x.
let readsNamesLast isRoutine args =
    match args with
    | []
    | [ _ ] -> false
    | _ ->
        args |> List.exists (withoutSeparator >> tryTarget >> Option.isSome)
        && args |> List.exists (callsRoutine isRoutine)

/// Call arguments as SB's own backends take them: no separators, and no omitted argument that
/// only stands before a leading one.
let withoutSeparators args =
    match args |> List.map withoutSeparator with
    | Missing _ :: rest -> rest
    | plain -> plain

/// The same for a function's arguments.
let withoutArgSeparators args =
    let plain = args |> List.map (function ValueArg value -> ValueArg(withoutSeparator value) | reference -> reference)
    match plain with
    | ValueArg(Missing _) :: rest -> rest
    | _ -> plain

/// The values among a function's arguments.
let argumentValues args = args |> List.choose (function ValueArg value -> Some value | RefArg _ -> None)

/// What GET, BGET, PUT and BPUT of Toolkit II do, for the routes that run on a PC.
type FileTransfer =
    { Channel: HirExpr
      /// Whether each item is a byte, rather than a value as the QL holds it.
      IsBytes: bool
      /// Where in the file to start: GET #7\0,x.
      Start: HirExpr option }

    /// The variable that gives the place to start, as in GET #7\n,x. If it is a float, it is given the place where the
    /// file is afterwards.
    member this.Place = Option.bind tryTarget this.Start

let private fileTransfer isBytes channel args pos =
    let args = withoutSeparators args
    let number value = Literal(ConstInt value, HirType.Int, pos)
    match channel, args with
    | Some(ExplicitChannel(Unary(FollowedBy ArgumentSeparator.Backslash, channel, _, _))), start :: items ->
        Some({ Channel = channel; IsBytes = isBytes; Start = Some start }, items)
    | Some(ExplicitChannel channel), items -> Some({ Channel = withoutSeparator channel; IsBytes = isBytes; Start = None }, items)
    | None, items -> Some({ Channel = number 3; IsBytes = isBytes; Start = None }, items)
    | _ -> None

/// GET and BGET, with the variables that they read.
let (|ReadsFile|_|) stmt =
    match stmt with
    | BuiltInCall(NamedBuiltIn("GET" | "BGET" as name), channel, args, pos) ->
        fileTransfer (name = "BGET") channel args pos
        |> Option.bind (fun (transfer, items) ->
            let targets = List.map tryTarget items
            if List.forall Option.isSome targets then Some(transfer, List.choose id targets) else None)
    | _ -> None

/// An expression whose whole number the QL has as a float: a number in the program, and what comes of a sum of
/// integers, a comparison or a logical operator. PUT and GET show the difference, for what they are given and for a
/// parameter that has the value.
let rec isFloatOnQl expr =
    match expr with
    | Unary((Hash | FollowedBy _ | Brackets), inner, _, _) -> isFloatOnQl inner
    | Unary(IntegerNot, _, _, _)
    | Binary((IntegerDivide | Modulo | IntegerAnd | IntegerOr | IntegerXor | Instr), _, _, _, _) -> false
    | Literal(ConstInt _, _, _)
    | Unary(_, _, HirType.Int, _)
    | Binary(_, _, _, HirType.Int, _) -> true
    | _ -> false

/// Such an expression as one that gives a float.
let asQlNumber expr =
    match expr with
    | Literal(ConstInt value, _, pos) -> Literal(ConstFloat(float value), HirType.Float, pos)
    | _ when isFloatOnQl expr ->
        let pos = hirExprPosition expr
        Binary(Add, expr, Literal(ConstFloat 0.0, HirType.Float, pos), HirType.Float, pos)
    | _ -> expr

/// The same for C and C#, where a sum of integers gives a float already.
let asQlArgument expr =
    match expr with
    | Unary(Negate, _, _, _)
    | Binary((Add | Subtract | Multiply | Divide | Power), _, _, _, _) -> expr
    | _ -> asQlNumber expr

/// PUT and BPUT, with the values that they write. PUT writes the value of an integer variable as an integer,
/// and any other number as a float.
let (|WritesFile|_|) stmt =
    match stmt with
    | BuiltInCall(NamedBuiltIn("PUT" | "BPUT" as name), channel, args, pos) ->
        fileTransfer (name = "BPUT") channel args pos
        |> Option.map (fun (transfer, items) -> transfer, (if name = "PUT" then List.map asQlNumber items else items))
    | _ -> None

/// AstToHir makes a slice that is read, a$(2 TO 4), a call: MID$(a$, 2, (4 - 2) + 1), and for a$(2 TO)
/// RIGHT$(a$, (LEN(a$) - 2) + 1). This gives back the text and the range.
let tryReadSlice (nameOf: SymbolId -> string) symbolId args =
    let isNamed name symbolId = String.Equals(nameOf symbolId, name, StringComparison.OrdinalIgnoreCase)
    match args with
    | [ ValueArg text; ValueArg start; ValueArg(Binary(Add, Binary(Subtract, finish, start2, _, _), Literal(ConstInt 1, _, _), _, _)) ]
        when isNamed "MID$" symbolId && start = start2 -> Some(text, start, finish)
    | [ ValueArg text; ValueArg(Binary(Add, Binary(Subtract, CallFunc(length, [ ValueArg text2 ], _, _), start, _, _), Literal(ConstInt 1, _, _), _, pos)) ]
        when isNamed "RIGHT$" symbolId && isNamed "LEN" length && text = text2 -> Some(text, start, Missing pos)
    | _ -> None

/// The same as subscripts, a$(2 TO 4) or b$(1, 2 TO 4), when the text is a variable's or an array element's, which
/// can have spaces after it that DIM made room for.
let trySliceSubscripts text start finish =
    let range pos = Binary(SliceRange, start, finish, HirType.String, pos)
    match text with
    | ReadVar(symbolId, hirType, pos) -> Some(ReadStringChar(symbolId, range pos, hirType, pos))
    | DynamicReadVar(name, hirType, pos) -> Some(DynamicReadStringChar(name, range pos, hirType, pos))
    | ReadArrayElem(symbolId, indexes, hirType, pos) -> Some(ReadArrayElem(symbolId, indexes @ [ range pos ], hirType, pos))
    | DynamicReadArrayElem(name, indexes, hirType, pos) -> Some(DynamicReadArrayElem(name, indexes @ [ range pos ], hirType, pos))
    | _ -> None

/// Built-ins whose TO separators SB's own backends read as plain coordinates: LINE x1,y1 TO x2,y2
/// joins the points (x1,y1) and (x2,y2), and ARC x1,y1 TO x2,y2,a draws between them.
let flattensRangeArguments name =
    match name with
    | "LINE" | "LINE_R" | "ARC" | "ARC_R"
    // COPY a$ TO b$, and other file statements of the QL ROM and Toolkit II.
    | "COPY" | "COPY_N" | "COPY_O" | "COPY_H" | "RENAME" | "SPL" | "SPLF" | "WCOPY" | "WREN" -> true
    | _ -> false

/// Replaces each 'a TO b' argument by a and b, and a leading 'TO b' (an omitted argument
/// followed by TO) by b alone. The Turbo IR backend keeps the TO instead (separator 5).
let flattenRangeArguments (args: HirExpr list) =
    args
    |> List.collect (function
        | Binary(SliceRange, Missing _, rhs, _, _) -> [ rhs ]
        | Binary(SliceRange, lhs, rhs, _, _) -> [ lhs; rhs ]
        | arg -> [ arg ])

/// The numbered lines of a block, with those of the blocks inside it.
let rec lineNumbersIn (block: HirBlock) : int list =
    block
    |> List.collect (function
        | LineNumber(line, _) -> [ line ]
        | If(_, thenBlock, elseBlock, _) -> lineNumbersIn thenBlock @ lineNumbersIn (Option.defaultValue [] elseBlock)
        | WhenError(_, body, _)
        | For(_, _, _, _, _, body, _)
        | ForSequence(_, _, _, body, _)
        | Repeat(_, _, body, _) -> lineNumbersIn body
        | _ -> [])

/// The line that a block ends on, which for a loop is that of its END. line is where the block starts.
let endLineOf line (block: HirBlock) =
    block
    |> List.fold (fun line stmt ->
        match stmt with
        | LineNumber(value, _)
        | SourceLine(value, _) -> value
        | _ -> line) line

/// All the numbered lines of a program, in order.
let programLines (program: HirProgram) =
    [| yield! lineNumbersIn program.Main
       for routine in program.Routines do
           yield! lineNumbersIn routine.Body
           yield! Option.toList routine.EndLineNumber |]
    |> Array.distinct
    |> Array.sort

/// The line that GO TO and the like go to: this one, or if it does not exist the next one that does. After the
/// last line the program ends.
let tryFindLine (lines: int array) line =
    let index = Array.BinarySearch(lines, line)
    let index = if index < 0 then ~~~index else index
    if index < lines.Length then Some lines[index] else None

/// The line that a constant in GO TO and the like gives. One that is no 16-bit integer is an overflow error when
/// the program runs, so it is left to be worked out then, as a computed line is.
let tryGetLineNumber target =
    match target with
    | Literal(ConstInt line, _, _) when line >= -32768 && line <= 32767 -> Some line
    | _ -> None

/// The names of the variables that routines declare, as parameters or LOCals. While such a routine runs, the name
/// means its variable everywhere, as on the QL.
let routineVariableNames (program: HirProgram) =
    program.Routines
    |> Seq.collect (fun routine -> (routine.Parameters |> List.map _.Storage) @ routine.Locals)
    |> Seq.map (fun storage -> normalizeIdentifier storage.Name)
    |> Set.ofSeq

/// The blocks a statement owns, in source order.
let childBlocks = function
    | If(_, thenBlock, elseBlock, _) -> thenBlock :: Option.toList elseBlock
    | WhenError(_, body, _)
    | For(_, _, _, _, _, body, _)
    | ForSequence(_, _, _, body, _)
    | Repeat(_, _, body, _) -> [ body ]
    | _ -> []

/// Every statement in the block and in the blocks nested inside it, in source order. The statements of WHEN ERRor
/// clauses, which do not run where they stand, are left out unless includeHandlers is set.
let rec statementsIn includeHandlers (block: HirBlock) : HirStmt seq =
    seq {
        for stmt in block do
            yield stmt
            let children =
                match stmt with
                | WhenError _ when not includeHandlers -> []
                | _ -> childBlocks stmt
            for child in children do
                yield! statementsIn includeHandlers child
    }

/// The lines that the GO TOs and GO SUBs of a block name, with those of the blocks inside it.
let rec jumpTargetsIn (block: HirBlock) : HirExpr list =
    block
    |> List.collect (function
        | Goto(target, _)
        | Gosub(target, _) -> [ target ]
        | OnGoto(_, targets, _)
        | OnGosub(_, targets, _) -> targets
        | If(_, thenBlock, elseBlock, _) -> jumpTargetsIn thenBlock @ jumpTargetsIn (Option.defaultValue [] elseBlock)
        | WhenError(_, body, _)
        | For(_, _, _, _, _, body, _)
        | ForSequence(_, _, _, body, _)
        | Repeat(_, _, body, _) -> jumpTargetsIn body
        | _ -> [])

/// Whether a routine can jump to a line of the main program. A computed line may be anywhere.
let routineCanLeave lines (mainLines: Set<int>) (routine: HirRoutine) =
    jumpTargetsIn routine.Body
    |> List.exists (function
        | Literal(ConstInt line, _, _) -> tryFindLine lines line |> Option.exists mainLines.Contains
        | _ -> true)

/// Where a jump to a line goes from the main program or a routine.
type JumpTarget =
    | EndOfProgram
    | ScopeLine of int
    | EndOfRoutine of int
    | MainLine of int
    /// In another routine, where the QL would go on without a call to return from.
    | OtherLine of int

let jumpTarget lines (mainLines: Set<int>) (scopeLines: Set<int>) endLine line =
    match tryFindLine lines line with
    | None -> EndOfProgram
    | Some line when scopeLines.Contains line -> ScopeLine line
    | Some line when endLine = Some line -> EndOfRoutine line
    | Some line when mainLines.Contains line -> MainLine line
    | Some line -> OtherLine line
