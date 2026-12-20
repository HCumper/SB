module ExtensionNames

open System
open System.IO

open Types
open SyntaxAst

// ExtensionNames decides which undeclared names in a program are keywords that a resident
// toolkit provides when the compiled program runs.
//
// Turbo takes every procedure and function loaded in the machine that runs it. SB has no such
// machine to ask, so it knows the published toolkits below and is told of any others. Unlike
// BuiltIns, these names are only reserved in a program that leaves them free: one that declares
// or assigns MORE keeps its own MORE.

let private names (text: string) =
    text.Split([| ' '; ','; ';'; '\t'; '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)
    |> Array.map normalizeIdentifier
    |> Set.ofArray

/// Keywords of the later ROMs and of widely used toolkits that BuiltIns does not already hold.
let toolkitNames =
    // The ROM's version string, which SB's own runtimes do not have.
    names "VER$"
    // Toolkit II, and the later versions of it in SMSQ/E.
    + names """
        AJOB ALARM ALCHP ALTKEY BGET BIN BIN$ BPUT CDEC$ CHAR_INC CLCHP CLOCK COPY_H COPY_O CURDIS
        CURSEN DATAD$ DATA_USE DDOWN DEL_DEFB DESTD$ DEST_USE DLIST DNEXT DO DUP ED ERT ET EW EX
        EXTRAS FBKDT FDAT FDEC$ FEXP$ FLEN FMAKE_DIR FNAME$ FOPEN FOP_DIR FOP_IN FOP_NEW FOP_OVER
        FPOS FREE_MEM FSERVE FTEST FTYP FUPDT FVERS FXTRA GET HEX HEX$ HGET HPUT IDEC$ JOB$ JOBS LGET
        LPUT LRESPR MAKE_DIR NFS_USE NXJOB OJOB PARNAM$ PARSTR$ PARTYP PARUSE PJOB PRINT_USING PROGD$
        PROG_USE PUT RECHP RENAME RJOB SAVE_O SBYTES_O SET_FBKDT SET_FUPDT SET_FVERS SEXEC_O SPJOB
        SPL SPLF SPL_USE STAT TK2_EXT TRUNCATE UPUT VIEW WCOPY WDEL WDIR WGET WMON WPUT WREN WSTAT
        WTV"""
    // The Pointer Environment's outline.
    + names "OUTLN"
    // Turbo's parser functions for a vector address and a channel (P 12446-12448).
    + names "TURBO_CH TURBO_V"

/// The names given with --extensions: the words of a file, or of the text itself.
let parse (value: string) =
    names (if File.Exists value then File.ReadAllText value else value)

/// Every name a program uses, and those it gives a meaning of its own anywhere in it. A name
/// declared in one routine can be seen from others, as LOCal variables are, so one declaration
/// settles the name for the whole program.
let private usedAndDeclared (Program(_, lines)) =
    let used = Collections.Generic.HashSet<string>()
    let declared = Collections.Generic.HashSet<string>()
    let uses (name: string) = used.Add(normalizeIdentifier name) |> ignore
    let declares (name: string) = declared.Add(normalizeIdentifier name) |> ignore
    let rec expr node =
        match node with
        | GroupedExpr(_, _, inner)
        | UnaryExpr(_, _, _, inner) -> expr inner
        | SliceRange(_, _, lhs, rhs)
        | BinaryExpr(_, _, _, lhs, rhs) ->
            expr lhs
            expr rhs
        | Identifier(_, _, name) -> uses name
        | PostfixName(_, _, name, args) ->
            uses name
            args |> Option.iter exprs
        | NumberLiteral _
        | StringLiteral _ -> ()
    and exprs nodes = nodes |> List.iter expr
    let target node =
        match node with
        | Identifier(_, _, name)
        | PostfixName(_, _, name, _) -> declares name
        | _ -> ()
        expr node
    let rec line (Line(_, _, stmts)) = stmts |> List.iter stmt
    and block body =
        match body with
        | StatementBlock stmts -> stmts |> List.iter stmt
        | LineBlock lines -> lines |> List.iter line
    and call name args =
        uses name
        if normalizeIdentifier name = "INPUT" then args |> List.iter target else exprs args
    and stmt node =
        match node with
        | ProcedureDef(_, name, parameters, body, _, _)
        | FunctionDef(_, name, parameters, body, _, _) ->
            declares name
            parameters |> List.iter declares
            body |> List.iter line
        | DimStmt(_, items) ->
            for name, bounds in items do
                declares name
                exprs bounds
        | LocalStmt(_, items) ->
            for name, bounds in items do
                declares name
                bounds |> Option.iter exprs
        | ImplicitStmt(_, _, items) -> items |> List.iter declares
        | ManifestStmt(_, items) ->
            for name, value in items do
                declares name
                expr value
        | Assignment(_, lhs, rhs) ->
            target lhs
            expr rhs
        | ReadStmt(_, targets) -> targets |> List.iter target
        | ForStmt(_, name, prefix, start, finish, suffix, step, body, _) ->
            declares name
            exprs (prefix @ [ start; finish ] @ suffix @ Option.toList step)
            block body
        | RepeatStmt(_, name, body, _) ->
            declares name
            block body
        | ProcedureCall(_, name, args) -> call name args
        | ChannelProcedureCall(_, name, channel, args)
        | ImplicitChannelProcedureCall(_, name, channel, args) ->
            expr channel
            call name args
        | IfStmt(_, condition, thenBlock, elseBlock) ->
            expr condition
            block thenBlock
            elseBlock |> Option.iter block
        | SelectStmt(_, selector, clauses) ->
            expr selector
            for SelectClause(_, _, range, body) in clauses do
                expr range
                body |> Option.iter block
        | WhenStmt(_, condition, body) ->
            condition |> Option.iter expr
            body |> List.iter line
        | ReferenceStmt(_, items)
        | DataStmt(_, items) -> exprs items
        | GotoStmt(_, target)
        | GosubStmt(_, target) -> expr target
        | OnGotoStmt(_, selector, targets)
        | OnGosubStmt(_, selector, targets) -> exprs (selector :: targets)
        | ReturnStmt(_, value)
        | RestoreStmt(_, value) -> value |> Option.iter expr
        | ExitStmt _
        | NextStmt _
        | Remark _ -> ()
    lines |> List.iter line
    set used, set declared

/// The extension keywords a program calls: the known names, and those the user gave, that the
/// program uses without declaring them.
let usedBy (declaredByUser: Set<string>) (ast: Ast) =
    let used, declared = usedAndDeclared ast
    Set.difference (Set.intersect used (Set.union toolkitNames declaredByUser)) declared
