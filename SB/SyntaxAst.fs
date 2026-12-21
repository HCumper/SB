module SyntaxAst

open Types

// SyntaxAst defines the normalized syntax tree consumed after parsing.
//
// The parse-tree visitor lowers ANTLR contexts into this smaller DU-based model
// so downstream stages can work with language structure instead of grammar
// mechanics. The AST preserves source positions and important syntactic
// distinctions while avoiding parser-specific wrappers.
//
let mutable private nextNodeIdValue = 1

let freshNodeId () =
    let nodeId = NodeId nextNodeIdValue
    nextNodeIdValue <- nextNodeIdValue + 1
    nodeId

let resetNodeIds () =
    nextNodeIdValue <- 1

// The normalized AST shape produced by the parser visitor and consumed by later stages.
type Ast =
    | Program of SourcePosition * Line list

and Line =
    | Line of SourcePosition * int option * Stmt list

and Block =
    | StatementBlock of Stmt list
    | LineBlock of Line list

and SelectClause =
    | SelectClause of SourcePosition * Expr * Expr * Block option

and Stmt =
    | ProcedureDef of SourcePosition * string * string list * Line list * string option * int option
    | FunctionDef of SourcePosition * string * string list * Line list * string option * int option
    | DimStmt of SourcePosition * (string * Expr list) list
    | LocalStmt of SourcePosition * (string * Expr list option) list
    | ImplicitStmt of SourcePosition * string * string list
    | ManifestStmt of SourcePosition * (string * Expr) list
    | ReferenceStmt of SourcePosition * Expr list
    | Assignment of SourcePosition * Expr * Expr
    | GotoStmt of SourcePosition * Expr
    | GosubStmt of SourcePosition * Expr
    | OnGotoStmt of SourcePosition * Expr * Expr list
    | OnGosubStmt of SourcePosition * Expr * Expr list
    | ProcedureCall of SourcePosition * string * Expr list
    | ChannelProcedureCall of SourcePosition * string * Expr * Expr list
    | ImplicitChannelProcedureCall of SourcePosition * string * Expr * Expr list
    /// FOR: the name, the list's items before its first range, that range's start and end, the items
    /// after it, its step, the body and the closing name. An item is a value, or for a later range a
    /// SliceRange, the left operand of forStepOperator when it has a step. A list without a range
    /// has all its values before an omitted start and end.
    | ForStmt of SourcePosition * string * Expr list * Expr * Expr * Expr list * Expr option * Block * string option
    | RepeatStmt of SourcePosition * string * Block * string option
    | IfStmt of SourcePosition * Expr * Block * Block option
    | SelectStmt of SourcePosition * Expr * SelectClause list
    // WHEN ERROR has no condition; level is Turbo's trap, 0 for WHEN ERROR and WHEN_ERROR 0,
    // 1 for WHEN_ERROR 1.
    | WhenStmt of SourcePosition * Expr option * Line list * level: int
    | ReturnStmt of SourcePosition * Expr option
    | DataStmt of SourcePosition * Expr list
    | ReadStmt of SourcePosition * Expr list
    | RestoreStmt of SourcePosition * Expr option
    | ExitStmt of SourcePosition * string
    | NextStmt of SourcePosition * string
    | Remark of SourcePosition * string

and Expr =
    | GroupedExpr of NodeId * SourcePosition * Expr
    | PostfixName of NodeId * SourcePosition * string * Expr list option
    | SliceRange of NodeId * SourcePosition * Expr * Expr
    | BinaryExpr of NodeId * SourcePosition * string * Expr * Expr
    | UnaryExpr of NodeId * SourcePosition * string * Expr
    | NumberLiteral of NodeId * SourcePosition * string
    | StringLiteral of NodeId * SourcePosition * string
    | Identifier of NodeId * SourcePosition * string

let nodeIdOfExpr expr =
    match expr with
    | GroupedExpr(nodeId, _, _)
    | PostfixName(nodeId, _, _, _)
    | SliceRange(nodeId, _, _, _)
    | BinaryExpr(nodeId, _, _, _, _)
    | UnaryExpr(nodeId, _, _, _)
    | NumberLiteral(nodeId, _, _)
    | StringLiteral(nodeId, _, _)
    | Identifier(nodeId, _, _) -> nodeId

let mkPostfixName pos name args = PostfixName(freshNodeId(), pos, name, args)
let mkSliceRange pos lhs rhs = SliceRange(freshNodeId(), pos, lhs, rhs)
let mkBinaryExpr pos op lhs rhs = BinaryExpr(freshNodeId(), pos, op, lhs, rhs)
let mkUnaryExpr pos op expr = UnaryExpr(freshNodeId(), pos, op, expr)
let mkNumberLiteral pos value = NumberLiteral(freshNodeId(), pos, value)
let mkStringLiteral pos value = StringLiteral(freshNodeId(), pos, value)
let mkIdentifier pos name = Identifier(freshNodeId(), pos, name)

/// The operator that joins a later range of a FOR list to its step: FOR i = 1 TO 3, 10 TO 4 STEP -2.
[<Literal>]
let forStepOperator = "STEP"

/// The operator of a string literal's slice, "abc"(2 TO 3): its operands are the literal and the
/// range. A variable's slice is a PostfixName instead.
[<Literal>]
let literalSliceOperator = "SLICE"

let mkGroupedExpr pos inner = GroupedExpr(freshNodeId(), pos, inner)

/// A call argument together with the separator written after it. Like '#', the separator is a
/// unary operator on the argument and leaves its value alone. A ',' between two arguments is
/// not marked; a trailing one is.
let (|FollowedBySeparator|_|) expr =
    match expr with
    | UnaryExpr(_, _, ("," | ";" | "\\" | "!" as separator), inner) -> Some(inner, separator)
    | _ -> None

let withoutArgumentSeparator expr =
    match expr with
    | FollowedBySeparator(inner, _) -> inner
    | other -> other

/// An argument that was left out, as between the commas of PROC a,,b.
let isOmittedArgument expr =
    match withoutArgumentSeparator expr with
    | Identifier(_, _, "")
    | PostfixName(_, _, "", None) -> true
    | _ -> false

/// A name that QDOS would take as a device or file: ram1_x, flp1_, win1_dir_f, ser1, par, con_,
/// con_512x256a0x0, scr_, nul, pipe_100. SuperBASIC passes an unset variable's name to a resident
/// routine, so OPEN #3,ser1 and DELETE ram1_x name the device or file.
let looksLikeDeviceName (name: string) =
    let lowered = name.ToLowerInvariant()
    not (lowered.EndsWith "$" || lowered.EndsWith "%")
    && (System.Text.RegularExpressions.Regex.IsMatch(lowered, @"^(ram|flp|win|mdv|dev|fdk|sub|nfa|nfs|mos|rom|cst|n[0-9]+_[a-z]+)[0-9]+_[a-z0-9_]*$")
        || System.Text.RegularExpressions.Regex.IsMatch(lowered, @"^(con|scr)(_[a-z0-9_]*)?$")
        || System.Text.RegularExpressions.Regex.IsMatch(lowered, @"^(ser|par|prt|nul|pipe|srx|stx|sdx)[0-9]*(_[a-z0-9_]*)?$"))

/// One item of a FOR list.
type ForListItem =
    | ForListValue of Expr
    | ForListRange of start: Expr * finish: Expr * step: Expr option

/// The items of a ForStmt's list in their order.
let forListItems prefixExprs startExpr endExpr suffixExprs stepExpr =
    [ for value in prefixExprs do
          yield ForListValue value
      if not (isOmittedArgument startExpr) then
          yield ForListRange(startExpr, endExpr, stepExpr)
      for item in suffixExprs do
          match item with
          | SliceRange(_, _, start, finish) -> yield ForListRange(start, finish, None)
          | BinaryExpr(_, _, op, SliceRange(_, _, start, finish), step) when op = forStepOperator -> yield ForListRange(start, finish, Some step)
          | value -> yield ForListValue value ]

/// The arguments alone, for a call whose target takes no notice of separators: the marks go,
/// and with them an argument omitted only because the list starts with a separator.
let withoutArgumentSeparators args =
    match args |> List.map withoutArgumentSeparator with
    | first :: rest when isOmittedArgument first && not rest.IsEmpty -> rest
    | [ only ] when isOmittedArgument only -> []
    | plain -> plain

/// The arguments of a call to one of the program's own routines. As in Turbo, TO separates two of
/// them like a comma (CopyRec a$,i TO b$,j), and a channel's '#' is ignored: setcol #4 and
/// setcol 4 both pass the number.
let routineArguments args =
    withoutArgumentSeparators args
    |> List.collect (function
        | SliceRange(_, _, first, second) -> [ first; second ]
        | other -> [ other ])
    |> List.map (function
        | UnaryExpr(_, _, "#", channel) -> channel
        | other -> other)
