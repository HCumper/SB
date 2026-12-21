module HIR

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

/// A call argument without the mark of the separator after it.
/// The expressions of a FOR list item, in the order they are evaluated: a value, or a range's start, end and step.
let forItemExprs item =
    match item with
    | ForValue value -> [ value ]
    | ForRange(start, finish, step) -> [ start; finish; step ]

let mapForItem mapping item =
    match item with
    | ForValue value -> ForValue(mapping value)
    | ForRange(start, finish, step) -> ForRange(mapping start, mapping finish, mapping step)

let withoutSeparator arg =
    match arg with
    | Unary(FollowedBy _, inner, _, _) -> inner
    | other -> other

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
