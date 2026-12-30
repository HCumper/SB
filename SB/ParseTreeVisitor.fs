module ParseTreeVisitor

open System
open Antlr4.Runtime
open Antlr4.Runtime.Tree

open ProcessingTypes
open SyntaxAst
open Types

// ParseTreeVisitor is the translation layer from the ANTLR parse tree into the
// normalized AST used by the rest of the compiler.
//
// Its job is not semantic analysis and not syntax validation beyond what the
// parser has already recovered. Instead, it:
// - converts parser contexts into the compact AST DU shape
// - preserves source positions, including ambient BASIC line numbers
// - normalizes surface-syntax variants into shared AST nodes
// - produces a best-effort tree even when ANTLR recovered from syntax errors
//
// This keeps later stages insulated from parser-specific context types and from
// many of the incidental distinctions present in the grammar.
//
// Convert ANTLR token/tree locations into the source positions carried through the AST.
let mutable private ambientBasicLineNo : int option = None

/// The source line each parsed line came from, where laying out the program put one source line's
/// blocks on several; columns are kept. Empty when the parsed text is the source.
let mutable private ambientLineMap : int array = [||]

let private sourceLineOf line =
    if line >= 1 && line <= ambientLineMap.Length then ambientLineMap[line - 1] else line

let private posOfToken (t: IToken) : SourcePosition =
    { BasicLineNo = ambientBasicLineNo
      EditorLineNo = sourceLineOf t.Line
      Column = t.Column }

let rec private firstTokenOf (tree: IParseTree) : IToken option =
    match tree with
    | :? ITerminalNode as t -> Some t.Symbol
    | _ when tree.ChildCount > 0 -> firstTokenOf (tree.GetChild 0)
    | _ -> None

let private posOfTree (tree: IParseTree) : SourcePosition =
    match firstTokenOf tree with
    | Some t -> posOfToken t
    | None -> { BasicLineNo = ambientBasicLineNo; EditorLineNo = 0; Column = 0 }

let private parseLineNumber (text: string) =
    match Int32.TryParse text with
    | true, n -> Some n
    | _ -> None

type VisitedNode =
    | RootNode of Ast
    | LineNode of Line
    | StmtNode of Stmt
    | ExprNode of Expr
    | ClauseNode of SelectClause

let private single node = [ node ]

let private singleRoot tree nodes =
    match nodes with
    | [ RootNode root ] -> root
    | _ -> Program(posOfTree tree, [])

let private singleLine tree nodes =
    match nodes with
    | [ LineNode line ] -> line
    | _ -> Line(posOfTree tree, None, [])

let private singleStmt tree nodes =
    match nodes with
    | [ StmtNode stmt ] -> stmt
    | _ -> Remark(posOfTree tree, "")

let private singleExpr tree nodes =
    match nodes with
    | [ ExprNode expr ] -> expr
    | _ -> mkIdentifier (posOfTree tree) ""

let private singleClause tree nodes =
    match nodes with
    | [ ClauseNode clause ] -> clause
    | _ -> SelectClause(posOfTree tree, mkIdentifier (posOfTree tree) "", mkIdentifier (posOfTree tree) "", None)

let private emptySeq<'T> : seq<'T> = Seq.empty

// The visitor builds a best-effort AST, even when the parser has recovered from syntax errors.
type ASTBuildingVisitor(?continuationLines: Set<int>) =
    inherit SBBaseVisitor<VisitedNode list>()

    let continuations = defaultArg continuationLines Set.empty
    let sourceLine (tree: IParseTree, pos: SourcePosition, lineNumber, statements) =
        let continues = firstTokenOf tree |> Option.exists (fun token -> continuations.Contains token.Line)
        Line(pos, (if continues then None else lineNumber), statements)

    let mutable selectSelectorStack: Expr list = []
    let printContinueSentinel = "\"\uE000PRINT_CONTINUE\uE000\""
    let printCommaSentinel = "\"\uE000PRINT_COMMA\uE000\""
    // '!' (a space unless at the start of a line) and 'TO n' (move to column n; the column
    // expression follows this marker).
    let printPlingSentinel = "\"\uE000PRINT_PLING\uE000\""
    let printToSentinel = "\"\uE000PRINT_TO\uE000\""
    let printNewlineSentinel = "\"\uE000PRINT_NEWLINE\uE000\""

    /// Turbo's compiler directives (P 11790-11846). Other TURBO_ names, such as TURBO_DUMMYP,
    /// are ordinary procedures of a Turbo toolkit.
    let turboDirectiveNames =
        [ "BUFFERSZ"; "DIAGS"; "LIST"; "LOCSTR"; "MODEL"; "OBJDAT"; "OBJFIL"; "OBJSTK"; "OPTIM"
          "REF"; "REPFIL"; "SOUND"; "STRUCT"; "TASKN"; "WINDO" ]
        |> List.map (fun name -> normalizeIdentifier ("TURBO_" + name))
        |> Set.ofList

    member private _.WithBasicLineNo (basicLineNo: int option) (action: unit -> 'T) =
        // BASIC line numbers are carried ambiently because many nested parser
        // contexts do not repeat the numbered-line information directly, but AST
        // nodes still need to know which numbered source line they came from.
        let previous = ambientBasicLineNo
        ambientBasicLineNo <- basicLineNo
        try
            action ()
        finally
            ambientBasicLineNo <- previous

    member private this.SafeAcceptExpr(tree: IParseTree) =
        if isNull tree then
            mkIdentifier { BasicLineNo = ambientBasicLineNo; EditorLineNo = 0; Column = 0 } ""
        else
            singleExpr tree (tree.Accept(this))

    member private this.SafeChildren<'T when 'T : null>(nodes: seq<'T>) =
        if isNull (box nodes) then emptySeq else nodes

    member private this.BuildSelectClauses (pos: SourcePosition) (selectorExpr: Expr) (rangeExprs: Expr list) (body: Block option) =
        rangeExprs
        |> List.map (fun rangeAst -> ClauseNode(SelectClause(pos, selectorExpr, rangeAst, body)))

    member private _.IsIgnoredDirectiveName (name: string) =
        let key = normalizeIdentifier name
        turboDirectiveNames.Contains key || key = "DATA_AREA"

    /// A directive kept as a remark. DATA_AREA n is Turbo's older name for TURBO_objdat n,
    /// which its parser substitutes (P 14066).
    member private _.DirectiveText (name: string, text: string) =
        if normalizeIdentifier name = "DATA_AREA" then "TURBO_objdat" + text.Substring(name.Length)
        else text

    // Collection helpers collapse parser-specific child lists into the exact AST
    // collections expected by later stages, so the individual Visit* overrides can
    // stay focused on shape conversion instead of list plumbing.
    member private this.VisitLineList(lines: seq<SBParser.LineContext>) =
        this.SafeChildren(lines) |> Seq.map (fun l -> singleLine l (l.Accept(this))) |> Seq.toList

    member private this.CollectStmtList(ctx: SBParser.StmtlistContext) =
        this.SafeChildren(ctx.stmt())
        |> Seq.collect (fun s ->
            s.Accept(this)
            |> Seq.choose (function
                | StmtNode stmt -> Some stmt
                | _ -> None))
        |> Seq.toList

    member private this.CollectPlainStmtList(ctx: SBParser.PlainStmtlistContext) =
        this.SafeChildren(ctx.stmt())
        |> Seq.collect (fun s ->
            s.Accept(this)
            |> Seq.choose (function
                | StmtNode stmt -> Some stmt
                | _ -> None))
        |> Seq.toList

    member private this.CollectExprList(ctx: SBParser.ExprListContext) =
        this.SafeChildren(ctx.expr()) |> Seq.map (fun e -> this.SafeAcceptExpr(e)) |> Seq.toList

    member private this.CollectParenthesizedArgs(ctx: SBParser.ParenthesizedlistContext) =
        this.SafeChildren(ctx.expr()) |> Seq.map (fun e -> this.SafeAcceptExpr(e)) |> Seq.toList

    member private this.CollectUnparenthesizedArgs(ctx: SBParser.UnparenthesizedlistContext) =
        this.SafeChildren(ctx.expr()) |> Seq.map (fun e -> this.SafeAcceptExpr(e)) |> Seq.toList

    /// Joins each argument to the separator after it, given the separators and arguments in source
    /// order. An argument is omitted before a leading separator and wherever two separators meet
    /// (PROC a,,b): SuperBASIC passes it unset and Turbo an empty parameter (Ad_Hoc_Para_List,
    /// P 21542). Only ';', '\', '!' and a trailing ',' are marked, as a plain list needs no marks.
    member private _.PairArgsWithSeparators(parts: Choice<SourcePosition * string, Expr> list) =
        let items = ResizeArray<Expr * string option>()
        for part in parts do
            match part with
            | Choice1Of2(pos, separator) ->
                if items.Count > 0 && (snd items[items.Count - 1]).IsNone then
                    items[items.Count - 1] <- (fst items[items.Count - 1], Some separator)
                else
                    items.Add(mkIdentifier pos "", Some separator)
            | Choice2Of2 arg -> items.Add(arg, None)
        items
        |> Seq.mapi (fun index (arg, separator) ->
            match separator with
            | Some "," when index < items.Count - 1 -> arg
            | Some text -> mkUnaryExpr (exprPosition arg) text arg
            | None -> arg)
        |> Seq.toList

    /// The arguments of a call statement; a leading channel or '\' argument comes first, marked
    /// like the others.
    member private this.CollectCallArgs(name: string, leading: Expr option, segments: SBParser.StmtSegmentContext seq) =
        let args =
            [ for arg in Option.toList leading do
                  Choice2Of2 arg
              for segment in segments do
                  match segment.separator() with
                  | null -> ()
                  | separator -> Choice1Of2(posOfTree segment, separator.GetText())
                  match segment.Accept(this) with
                  | [] -> ()
                  | nodes -> Choice2Of2(singleExpr segment nodes) ]
            |> this.PairArgsWithSeparators
        // INPUT keeps its separators, which lay out its prompts, but not one after its channel.
        match leading, args with
        | Some _, first :: rest when normalizeIdentifier name = "INPUT" -> withoutArgumentSeparator first :: rest
        | _ -> args

    /// Splits CollectCallArgs' result into its leading argument and the rest.
    member private this.CollectCallArgsAfter(name: string, leading: Expr, segments: SBParser.StmtSegmentContext seq) =
        match this.CollectCallArgs(name, Some leading, segments) with
        | first :: rest -> first, rest
        | [] -> leading, []

    member private this.NormalizeImplicitChannelExpr(expr: Expr) =
        match expr with
        // PRINT \ram1_x names a file, but SET_FUPDT \f$,date reads a variable.
        | Identifier(_, pos, value) when not (value.EndsWith "$" || value.EndsWith "%") -> mkStringLiteral pos ("\"" + value + "\"")
        | other -> other

    member private this.TryCollectImplicitChannelCall(name: string, tail: SBParser.StmtTailContext) =
        let segments = tail.stmtSegment() |> Seq.toList
        match segments with
        | first :: rest ->
            let isImplicitChannel =
                match first.separator(), first.stmtArg() with
                | separator, arg when not (isNull separator) && not (isNull arg) -> separator.GetText() = "\\"
                | _ -> false

            if not isImplicitChannel then
                None
            else
                let channelExpr =
                    first.stmtArg()
                    |> fun arg -> singleExpr arg (arg.Accept(this))
                    |> this.NormalizeImplicitChannelExpr

                Some(this.CollectCallArgsAfter(name, channelExpr, rest))
        | [] -> None

    member private this.PrintCallFromStmtTail(pos: SourcePosition, mkStmt: Expr list -> Stmt, tail: SBParser.StmtTailContext, ?afterChannel: bool) =
        let afterChannel = defaultArg afterChannel false
        let mutable groups : Expr list list = []
        let mutable currentGroup : Expr list = []
        let mutable endedWithExplicitBreak = false
        let mutable suppressTrailingNewline = false

        let mutable previousWasTo = false

        let segments = tail.stmtSegment()
        for index in 0 .. segments.Length - 1 do
            let segment = segments[index]
            let isLast = index = segments.Length - 1
            let separatorText =
                match segment.separator() with
                | null -> None
                // The separator after '#n' only ends the channel: Turbo's parser skips it whatever
                // it is (Decode_Print_Input, P 21758-21762), so PRINT #n\\"x" starts one new line.
                | _ when afterChannel && index = 0 -> None
                // Turbo's parser takes the separator after 'TO n' as part of the TO (P 21798-21802),
                // so it neither moves to a zone, prints a space nor starts a new line.
                | _ when previousWasTo -> Some ";"
                | separator -> Some(separator.GetText())

            // 'TO n' is an argument in the grammar but a separator in SuperBASIC. It arrives alone
            // (toChanArg) or after the item before it, which the grammar reads as 'item TO n'.
            let argOpt, toColumn =
                match segment.stmtArg() with
                | null -> None, None
                | arg when not (isNull (arg.toChanArg())) ->
                    None, Some(this.SafeAcceptExpr(arg.toChanArg().expr()))
                | arg when not (isNull (arg.rangedExpr())) && arg.rangedExpr().expr().Length = 2 ->
                    let item = arg.rangedExpr().expr(0)
                    Some(singleExpr item (item.Accept(this))), Some(this.SafeAcceptExpr(arg.rangedExpr().expr(1)))
                | arg -> Some(singleExpr arg (arg.Accept(this))), None

            match separatorText with
            | Some "\\" ->
                groups <- groups @ [ currentGroup ]
                currentGroup <- []
                endedWithExplicitBreak <- true
                suppressTrailingNewline <- false
            | Some "," ->
                currentGroup <- currentGroup @ [ mkStringLiteral pos printCommaSentinel ]
            | Some "!" when not (isLast && argOpt.IsNone && toColumn.IsNone) ->
                // A trailing '!' only keeps the cursor on the line (Parse PRINT, P 21810).
                currentGroup <- currentGroup @ [ mkStringLiteral pos printPlingSentinel ]
            | _ -> ()

            match argOpt with
            | Some arg ->
                currentGroup <- currentGroup @ [ arg ]
                endedWithExplicitBreak <- false
                suppressTrailingNewline <- false
            | None -> ()

            match toColumn with
            | Some column ->
                currentGroup <- currentGroup @ [ mkStringLiteral pos printToSentinel; column ]
                endedWithExplicitBreak <- false
                suppressTrailingNewline <- isLast
            | None -> ()

            match separatorText, argOpt, toColumn with
            | Some (";" | "," | "!"), None, None ->
                suppressTrailingNewline <- true
            | _ -> ()

            previousWasTo <- toColumn.IsSome

        if (not endedWithExplicitBreak) || not (List.isEmpty currentGroup) then
            groups <- groups @ [ currentGroup ]

        if suppressTrailingNewline && not groups.IsEmpty then
            let lastIndex = groups.Length - 1
            groups <-
                groups
                |> List.mapi (fun index group ->
                    if index = lastIndex then
                        group @ [ mkStringLiteral pos printContinueSentinel ]
                    else
                        group)

        // Each '\\' ends a line, and the last line ends with the statement.
        groups
        |> List.reduce (fun line next -> line @ mkStringLiteral pos printNewlineSentinel :: next)
        |> mkStmt
        |> StmtNode
        |> single

    member private this.PostfixArgItemToExpr(ctx: SBParser.PostfixArgItemContext) =
        let p = posOfTree ctx
        let exprs = this.SafeChildren(ctx.expr()) |> Seq.toList

        // Postfix arguments are one of the denser syntax areas in the grammar:
        // they can represent ordinary expressions, channel arguments, or slice/range
        // forms using TO. This helper normalizes those cases into the smaller Expr DU.
        // A '#' argument keeps its '#', as in a statement (VisitStmtSegment): a resident
        // function such as INKEY$(#1) needs it marked in the argument's descriptor.
        if not (isNull (ctx.chanArg())) then
            mkUnaryExpr p "#" (this.SafeAcceptExpr(ctx.chanArg().expr()))
        else
            // "TO 3" and "TO" alone leave out the start of the slice.
            let startsWithTo =
                match ctx.GetChild 0 with
                | :? ITerminalNode as first -> first.Symbol.Type = SBParser.To
                | _ -> false
            match exprs with
            | [] when startsWithTo -> mkSliceRange p (mkIdentifier p "") (mkIdentifier p "")
            | [ a ] when startsWithTo -> mkSliceRange p (mkIdentifier p "") (this.SafeAcceptExpr(a))
            | [ a ] when not (isNull (ctx.To())) ->
                let left = this.SafeAcceptExpr(a)
                mkSliceRange p left (mkIdentifier p "")
            | [ a ] -> this.SafeAcceptExpr(a)
            | [ a; b ] ->
                let left = this.SafeAcceptExpr(a)
                let right = this.SafeAcceptExpr(b)
                mkSliceRange p left right
            | _ ->
                mkIdentifier p ""

    member private this.FoldLeft(pos: SourcePosition, first: Expr, ops: string list, rest: Expr list) =
        // Expression rules are often parsed as "first operand plus repeated
        // operator/rest pairs". Folding them left here keeps precedence handling in
        // the grammar and keeps the AST in the expected binary-expression form.
        let pairCount = min ops.Length rest.Length
        let zipped = List.zip (ops |> List.truncate pairCount) (rest |> List.truncate pairCount)
        (first, zipped)
        ||> List.fold (fun acc (op, rhs) -> mkBinaryExpr pos op acc rhs)

    member private this.OperatorTexts(ctx: IRuleNode, allowed: Set<string>) =
        [ for i in 0 .. ctx.ChildCount - 1 do
              match ctx.GetChild(i) with
              | :? ITerminalNode as token ->
                  // The case-insensitive lexer still preserves the spelling of each token.
                  let operator = token.GetText().ToUpperInvariant()
                  if allowed.Contains operator then yield operator
              | _ -> () ]

    member private this.BlockFromStmtOrLine(stmtList: SBParser.StmtlistContext, lineContexts: seq<SBParser.LineContext>) =
        // Some constructs can legally contain either a single-line statement list or
        // a multi-line nested body. The AST preserves that distinction explicitly as
        // StatementBlock vs LineBlock.
        if isNull stmtList then
            LineBlock(this.VisitLineList(lineContexts))
        else
            StatementBlock(this.CollectStmtList(stmtList))

    member private this.ForBodyLineToLine(ctx: SBParser.ForBodyLineContext) =
        let lineNo =
            match ctx.lineNumber() with
            | null -> None
            | ln -> parseLineNumber (ln.GetText())
        this.WithBasicLineNo lineNo (fun () ->
            let p = posOfTree ctx
            let statements =
                match ctx.plainStmtlist() with
                | null -> []
                | stmtList -> this.CollectPlainStmtList(stmtList)

            sourceLine(ctx, p, lineNo, statements))

    /// The line that ends a block, or a part of one, with any statements before its END. It is there without
    /// them too, if it has a number, for GO TO can go to it.
    member private this.ClosingLine(ctx: IParseTree, number: SBParser.LineNumberContext, statements: unit -> Stmt list) =
        let lineNo =
            match number with
            | null -> None
            | number -> parseLineNumber (number.GetText())
        this.WithBasicLineNo lineNo (fun () ->
            match sourceLine(ctx, posOfTree ctx, lineNo, statements ()) with
            | Line(_, None, []) -> []
            | line -> [ line ])

    member private this.StatementsBeforeEnd(ctx: SBParser.PlainStmtlistContext) () =
        match ctx with
        | null -> []
        | statements -> this.CollectPlainStmtList statements

    member private this.AppendIfTerminatorLine (terminator: SBParser.IfTerminatorContext) (lines: Line list) =
        match terminator with
        | null -> lines
        | _ -> lines @ this.ClosingLine(terminator, terminator.lineNumber(), this.StatementsBeforeEnd(terminator.plainStmtlist()))

    override this.VisitProgram(ctx: SBParser.ProgramContext) =
        let p = posOfTree ctx
        let children = this.VisitLineList(ctx.line())
        single (RootNode(Program(p, children)))

    override this.VisitLine(ctx: SBParser.LineContext) =
        let lineNo =
            match ctx.lineNumber() with
            | null -> None
            | ln -> parseLineNumber (ln.GetText())
        this.WithBasicLineNo lineNo (fun () ->
            let p = posOfTree ctx
            let children =
                if isNull (ctx.stmtlist()) then [] else this.CollectStmtList(ctx.stmtlist())

            single (LineNode(sourceLine(ctx, p, lineNo, children))))

    override this.VisitStmtlist(ctx: SBParser.StmtlistContext) =
        this.SafeChildren(ctx.stmt()) |> Seq.collect (fun s -> s.Accept(this)) |> Seq.toList

    override this.VisitSimpleStatement(ctx: SBParser.SimpleStatementContext) =
        this.VisitChildren(ctx)

    override this.VisitProcedureDefinitionStmt(ctx: SBParser.ProcedureDefinitionStmtContext) =
        ctx.procedureDef().Accept(this)

    override this.VisitFunctionDefinitionStmt(ctx: SBParser.FunctionDefinitionStmtContext) =
        ctx.functionDef().Accept(this)

    override this.VisitForStatement(ctx: SBParser.ForStatementContext) =
        ctx.forStmt().Accept(this)

    override this.VisitRepeatStatement(ctx: SBParser.RepeatStatementContext) =
        ctx.repeatStmt().Accept(this)

    override this.VisitIfStatement(ctx: SBParser.IfStatementContext) =
        ctx.ifStmt().Accept(this)

    override this.VisitSelectStatement(ctx: SBParser.SelectStatementContext) =
        ctx.selectStmt().Accept(this)

    override this.VisitWhenStatement(ctx: SBParser.WhenStatementContext) =
        ctx.whenStmt().Accept(this)

    override this.VisitProcedureDef(ctx: SBParser.ProcedureDefContext) =
        // Procedure and function definitions lower almost identically: extract the
        // declared name, formal parameter list, and already-normalized body lines.
        let p = posOfTree ctx
        let ids = ctx.ID() |> Seq.toList
        let name =
            match ids with
            | id :: _ -> id.GetText()
            | [] -> ""
        let closingName =
            match ids with
            | _ :: closing :: [] -> Some(closing.GetText())
            | _ -> None
        let closingLineNumber =
            match ctx.lineNumber() with
            | null -> None
            | lineNumber -> lineNumber.GetText() |> int |> Some

        let parms =
            match ctx.formalParams() with
            | null -> []
            | fp -> fp.ID() |> Seq.map (fun id -> id.GetText()) |> Seq.toList

        let body =
            ctx.definitionBodyLine()
            |> Seq.choose (fun bodyLine ->
                match bodyLine.line() with
                | null -> None
                | line -> Some (singleLine line (line.Accept(this))))
            |> Seq.toList
        single (StmtNode(ProcedureDef(p, name, parms, body, closingName, closingLineNumber)))

    override this.VisitFunctionDef(ctx: SBParser.FunctionDefContext) =
        let p = posOfTree ctx
        let ids = ctx.ID() |> Seq.toList
        let name =
            match ids with
            | id :: _ -> id.GetText()
            | [] -> ""
        let closingName =
            match ids with
            | _ :: closing :: [] -> Some(closing.GetText())
            | _ -> None
        let closingLineNumber =
            match ctx.lineNumber() with
            | null -> None
            | lineNumber -> lineNumber.GetText() |> int |> Some

        let parms =
            match ctx.formalParams() with
            | null -> []
            | fp -> fp.ID() |> Seq.map (fun id -> id.GetText()) |> Seq.toList

        let body =
            ctx.definitionBodyLine()
            |> Seq.choose (fun bodyLine ->
                match bodyLine.line() with
                | null -> None
                | line -> Some (singleLine line (line.Accept(this))))
            |> Seq.toList
        single (StmtNode(FunctionDef(p, name, parms, body, closingName, closingLineNumber)))

    override this.VisitDim(ctx: SBParser.DimContext) =
        // Declaration-style statements are normalized into compact tuples rather
        // than retaining parser-specific list/item wrapper nodes.
        let p = posOfTree ctx
        let items =
            ctx.dimList().dimItem()
            |> Seq.map (fun item ->
                let name = item.ID().GetText()
                let dims =
                    match item.exprList() with
                    | null -> []
                    | e -> this.CollectExprList(e)
                name, dims)
            |> Seq.toList
        single (StmtNode(DimStmt(p, items)))

    override this.VisitLocalDecl(ctx: SBParser.LocalDeclContext) =
        let p = posOfTree ctx
        let items =
            ctx.localList().localItem()
            |> Seq.map (fun item ->
                let name = item.ID().GetText()
                let dims =
                    match item.exprList() with
                    | null -> None
                    | e -> Some (this.CollectExprList(e))
                name, dims)
            |> Seq.toList
        single (StmtNode(LocalStmt(p, items)))

    override this.VisitImplicitDecl(ctx: SBParser.ImplicitDeclContext) =
        let p = posOfTree ctx
        let kw = ctx.GetChild(0).GetText()
        let suffix =
            if String.IsNullOrEmpty kw then ""
            elif kw.EndsWith("%") || kw.EndsWith("$") then string kw.[kw.Length - 1]
            else string (Char.ToUpperInvariant kw.[kw.Length - 1])
        let names =
            ctx.unparenthesizedlist().expr()
            |> Seq.map (fun e -> singleExpr e (e.Accept(this)))
            |> Seq.choose (function Identifier(_, _, name) -> Some name | _ -> None)
            |> Seq.toList
        single (StmtNode(ImplicitStmt(p, suffix, names)))

    override this.VisitManifestDecl(ctx: SBParser.ManifestDeclContext) =
        ctx.manifestStmt().Accept(this)

    override this.VisitManifestStmt(ctx: SBParser.ManifestStmtContext) =
        let p = posOfTree ctx
        let items =
            ctx.manifestItem()
            |> Seq.map (fun item ->
                let name = item.ID().GetText()
                let value = this.SafeAcceptExpr(item.expr())
                name, value)
            |> Seq.toList
        single (StmtNode(ManifestStmt(p, items)))

    override this.VisitReferenceDecl(ctx: SBParser.ReferenceDeclContext) =
        let p = posOfTree ctx
        let children = this.CollectUnparenthesizedArgs(ctx.unparenthesizedlist())
        single (StmtNode(ReferenceStmt(p, children)))

    override this.VisitRemark(ctx: SBParser.RemarkContext) =
        let p = posOfTree ctx
        let txt =
            match ctx.Comment() with
            | null -> ctx.GetText()
            | c -> c.GetText()
        single (StmtNode(Remark(p, txt)))

    override this.VisitNextStmt(ctx: SBParser.NextStmtContext) =
        single (StmtNode(NextStmt(posOfTree ctx, ctx.ID().GetText())))

    override this.VisitExitStmt(ctx: SBParser.ExitStmtContext) =
        single (StmtNode(ExitStmt(posOfTree ctx, ctx.ID().GetText())))

    override this.VisitGotoStatement(ctx: SBParser.GotoStatementContext) =
        let p = posOfTree ctx
        let gotoCtx = ctx.gotoStmt()
        let args = gotoCtx.Accept(this) |> List.map (fun node -> singleExpr gotoCtx [ node ])
        let target =
            match args with
            | expr :: _ -> expr
            | [] -> mkIdentifier p ""
        single (StmtNode(GotoStmt(p, target)))

    override this.VisitGosubStatement(ctx: SBParser.GosubStatementContext) =
        let p = posOfTree ctx
        let gosubCtx = ctx.gosubStmt()
        let args = gosubCtx.Accept(this) |> List.map (fun node -> singleExpr gosubCtx [ node ])
        let target =
            match args with
            | expr :: _ -> expr
            | [] -> mkIdentifier p ""
        single (StmtNode(GosubStmt(p, target)))

    override this.VisitOnGotoStatement(ctx: SBParser.OnGotoStatementContext) =
        let p = posOfTree ctx
        let onGotoCtx = ctx.onGotoStmt()
        let args = onGotoCtx.Accept(this) |> List.map (fun node -> singleExpr onGotoCtx [ node ])
        let selector, targets =
            match args with
            | first :: rest -> first, rest
            | [] -> mkIdentifier p "", []
        single (StmtNode(OnGotoStmt(p, selector, targets)))

    override this.VisitOnGosubStatement(ctx: SBParser.OnGosubStatementContext) =
        let p = posOfTree ctx
        let onGosubCtx = ctx.onGosubStmt()
        let args = onGosubCtx.Accept(this) |> List.map (fun node -> singleExpr onGosubCtx [ node ])
        let selector, targets =
            match args with
            | first :: rest -> first, rest
            | [] -> mkIdentifier p "", []
        single (StmtNode(OnGosubStmt(p, selector, targets)))

    override this.VisitReturnStmt(ctx: SBParser.ReturnStmtContext) =
        let p = posOfTree ctx
        let value =
            match ctx.expr() with
            | null -> None
            | e -> Some (singleExpr e (e.Accept(this)))
        single (StmtNode(ReturnStmt(p, value)))

    override this.VisitDataStmt(ctx: SBParser.DataStmtContext) =
        single (StmtNode(DataStmt(posOfTree ctx, this.CollectExprList(ctx.exprList()))))

    override this.VisitReadStmt(ctx: SBParser.ReadStmtContext) =
        let lvalueCtx = ctx.lvalueList()
        let values = lvalueCtx.Accept(this) |> List.map (fun node -> singleExpr lvalueCtx [ node ])
        single (StmtNode(ReadStmt(posOfTree ctx, values)))

    override this.VisitRestoreStmt(ctx: SBParser.RestoreStmtContext) =
        let p = posOfTree ctx
        let value =
            match ctx.expr() with
            | null -> None
            | e -> Some (singleExpr e (e.Accept(this)))
        single (StmtNode(RestoreStmt(p, value)))

    override this.VisitAssignmentStatement(ctx: SBParser.AssignmentStatementContext) =
        ctx.assignmentStmt().Accept(this)

    override this.VisitChannelProcCall(ctx: SBParser.ChannelProcCallContext) =
        ctx.channelProcCallStmt().Accept(this)

    override this.VisitProcedureCallStatement(ctx: SBParser.ProcedureCallStatementContext) =
        ctx.procedureCallStmt().Accept(this)

    override this.VisitGotoStmt(ctx: SBParser.GotoStmtContext) =
        ctx.expr().Accept(this)

    override this.VisitGosubStmt(ctx: SBParser.GosubStmtContext) =
        ctx.expr().Accept(this)

    override this.VisitOnGotoStmt(ctx: SBParser.OnGotoStmtContext) =
        let selector = singleExpr (ctx.expr()) (ctx.expr().Accept(this))
        let targets = this.CollectExprList(ctx.exprList())
        ExprNode selector :: (targets |> List.map ExprNode)

    override this.VisitOnGosubStmt(ctx: SBParser.OnGosubStmtContext) =
        let selector = singleExpr (ctx.expr()) (ctx.expr().Accept(this))
        let targets = this.CollectExprList(ctx.exprList())
        ExprNode selector :: (targets |> List.map ExprNode)

    override this.VisitAssignmentStmt(ctx: SBParser.AssignmentStmtContext) =
        let p = posOfTree ctx
        let lhs = singleExpr (ctx.lvalue()) (ctx.lvalue().Accept(this))
        let rhs = singleExpr (ctx.expr()) (ctx.expr().Accept(this))
        single (StmtNode(Assignment(p, lhs, rhs)))

    override this.VisitChannelProcCallStmt(ctx: SBParser.ChannelProcCallStmtContext) =
        let p = posOfTree ctx
        let name = ctx.ID().GetText()
        if this.IsIgnoredDirectiveName name then
            single (StmtNode(Remark(p, this.DirectiveText(name, ctx.GetText()))))
        else
            let channel = singleExpr (ctx.chanArg()) (ctx.chanArg().Accept(this))
            match ctx.stmtTail() with
            | null -> single (StmtNode(ChannelProcedureCall(p, name, channel, [])))
            | tail when String.Equals(name, "PRINT", StringComparison.OrdinalIgnoreCase) ->
                this.PrintCallFromStmtTail(p, (fun args -> ChannelProcedureCall(p, name, channel, args)), tail, afterChannel = true)
            | tail ->
                let channel, args = this.CollectCallArgsAfter(name, channel, tail.stmtSegment())
                single (StmtNode(ChannelProcedureCall(p, name, channel, args)))

    override this.VisitProcedureCallStmt(ctx: SBParser.ProcedureCallStmtContext) =
        let p = posOfTree ctx
        let name = ctx.ID().GetText()
        if this.IsIgnoredDirectiveName name then
            single (StmtNode(Remark(p, this.DirectiveText(name, ctx.GetText()))))
        else
            match ctx.stmtArglist() with
            | null -> single (StmtNode(ProcedureCall(p, name, [])))
            // In PRINT a leading '\' is SuperBASIC's newline separator, as in
            // PRINT \"text", not SB's '\' channel form.
            | sa when not (isNull (sa.stmtTail())) && String.Equals(name, "PRINT", StringComparison.OrdinalIgnoreCase) ->
                this.PrintCallFromStmtTail(p, (fun args -> ProcedureCall(p, name, args)), sa.stmtTail())
            | sa when not (isNull (sa.stmtTail())) ->
                // INPUT's leading '\' is a newline before its prompt, as in INPUT\"Name? ";n$.
                let implicitChannel =
                    if String.Equals(name, "INPUT", StringComparison.OrdinalIgnoreCase) then None
                    else this.TryCollectImplicitChannelCall(name, sa.stmtTail())
                match implicitChannel with
                | Some(channelExpr, args) ->
                    single (StmtNode(ImplicitChannelProcedureCall(p, name, channelExpr, args)))
                | None ->
                    let args = this.CollectCallArgs(name, None, sa.stmtTail().stmtSegment())
                    single (StmtNode(ProcedureCall(p, name, args)))
            | sa ->
                let args =
                    sa.Accept(this)
                    |> List.map (fun node -> singleExpr sa [ node ])
                single (StmtNode(ProcedureCall(p, name, args)))

    override this.VisitLvalue(ctx: SBParser.LvalueContext) =
        ctx.postfixName().Accept(this)

    override this.VisitLvalueList(ctx: SBParser.LvalueListContext) =
        ctx.lvalue() |> Seq.map (fun lv -> singleExpr lv (lv.Accept(this)) |> ExprNode) |> Seq.toList

    override this.VisitStmtArglist(ctx: SBParser.StmtArglistContext) =
        if not (isNull (ctx.parenthesizedlist())) then
            let args = this.CollectParenthesizedArgs(ctx.parenthesizedlist())
            // A sole parenthesized procedure actual is an expression/value,
            // even when the grammar consumes its parentheses as an arglist.
            match args with
            | [arg] -> [ExprNode(mkGroupedExpr (posOfTree ctx) arg)]
            | _ -> args |> List.map ExprNode
        else
            ctx.stmtTail().Accept(this)

    override this.VisitStmtTail(ctx: SBParser.StmtTailContext) =
        this.CollectCallArgs("", None, ctx.stmtSegment()) |> List.map ExprNode

    override this.VisitStmtSegment(ctx: SBParser.StmtSegmentContext) =
        match ctx.stmtArg() with
        | null -> []
        // A '#' on an argument after the first is kept (a leading one is the statement's
        // channel): Turbo marks it in the argument's descriptor (Ad_Hoc_Para_List, P 21514).
        | arg when arg.chanArg().Length = 1 ->
            single (ExprNode(mkUnaryExpr (posOfTree arg) "#" (this.SafeAcceptExpr(arg.chanArg(0).expr()))))
        // CONNECT #4 TO #3: a range between two channels, each keeping its '#'.
        | arg when arg.chanArg().Length = 2 ->
            let channel (chanArg: SBParser.ChanArgContext) =
                mkUnaryExpr (posOfTree chanArg) "#" (this.SafeAcceptExpr(chanArg.expr()))
            single (ExprNode(mkSliceRange (posOfTree arg) (channel (arg.chanArg 0)) (channel (arg.chanArg 1))))
        // 'TO x' with nothing before it, as in LINE TO x,y or ARC TO x,y,a, is an omitted argument
        // followed by TO: a range whose lower bound is omitted (Turbo's empty parameter, P 21542).
        | arg when not (isNull (arg.toChanArg())) ->
            let p = posOfTree arg
            single (ExprNode(mkSliceRange p (mkIdentifier p "") (this.SafeAcceptExpr(arg.toChanArg().expr()))))
        | arg -> arg.Accept(this)

    override this.VisitStmtArg(ctx: SBParser.StmtArgContext) =
        if ctx.chanArg().Length > 0 then ctx.chanArg(0).Accept(this)
        elif not (isNull (ctx.toChanArg())) then ctx.toChanArg().Accept(this)
        else ctx.rangedExpr().Accept(this)

    override this.VisitToChanArg(ctx: SBParser.ToChanArgContext) =
        ctx.expr().Accept(this)

    override this.VisitRangedExpr(ctx: SBParser.RangedExprContext) =
        let p = posOfTree ctx
        let exprs = ctx.expr() |> Seq.toList

        match exprs with
        | [ startValue ] when not (isNull (ctx.To())) ->
            single (ExprNode(mkSliceRange p (singleExpr startValue (startValue.Accept(this))) (mkIdentifier p "")))
        | [ value ] ->
            value.Accept(this)
        | [ startValue; endValue ] ->
            let left = singleExpr startValue (startValue.Accept(this))
            let right = singleExpr endValue (endValue.Accept(this))
            single (ExprNode(mkSliceRange p left right))
        | _ ->
            single (ExprNode(mkIdentifier p ""))

    override this.VisitChanArg(ctx: SBParser.ChanArgContext) =
        ctx.expr().Accept(this)

    override this.VisitArg(ctx: SBParser.ArgContext) =
        if not (isNull (ctx.chanArg())) then ctx.chanArg().Accept(this)
        else ctx.expr().Accept(this)

    override this.VisitPostfixName(ctx: SBParser.PostfixNameContext) =
        let p = posOfTree ctx
        let name = ctx.ID().GetText()
        // Both bracket groups of c$(i)(a TO b) become one argument list, the SuperBASIC c$(i, a TO b).
        let children =
            ctx.postfixArg()
            |> Seq.collect (fun pa -> pa.Accept(this) |> List.map (fun node -> singleExpr pa [ node ]))
            |> List.ofSeq
        let expr =
            match children with
            | [] -> mkIdentifier p name
            | _ -> mkPostfixName p name (Some children)
        single (ExprNode expr)

    override this.VisitPostfixArg(ctx: SBParser.PostfixArgContext) =
        match ctx.postfixArgList() with
        | null -> []
        | pal -> pal.Accept(this)

    override this.VisitPostfixArgList(ctx: SBParser.PostfixArgListContext) =
        [ for index in 0 .. ctx.ChildCount - 1 do
              match ctx.GetChild(index) with
              | :? SBParser.SeparatorContext as separator -> Choice1Of2(posOfTree separator, separator.GetText())
              | :? SBParser.PostfixArgItemContext as item -> Choice2Of2(this.PostfixArgItemToExpr(item))
              | _ -> () ]
        |> this.PairArgsWithSeparators
        |> List.map ExprNode

    override this.VisitPostfixArgItem(ctx: SBParser.PostfixArgItemContext) =
        single (ExprNode(this.PostfixArgItemToExpr(ctx)))

    override this.VisitEndDef(_ctx: SBParser.EndDefContext) = []
    override this.VisitEndFor(_ctx: SBParser.EndForContext) = []
    override this.VisitEndRepeat(_ctx: SBParser.EndRepeatContext) = []
    override this.VisitEndIf(_ctx: SBParser.EndIfContext) = []
    override this.VisitEndSelect(_ctx: SBParser.EndSelectContext) = []
    override this.VisitEndWhen(_ctx: SBParser.EndWhenContext) = []

    override this.VisitForStmt(ctx: SBParser.ForStmtContext) =
        let p = posOfTree ctx
        let name =
            ctx.ID()
            |> Seq.tryHead
            |> Option.map _.GetText()
            |> Option.defaultValue ""

        // The first range of the list is the statement's own, with the items before and after it.
        // A later range is a SliceRange, under a STEP operator when it has a step (see ForStmt).
        let accept (tree: IParseTree) = this.SafeAcceptExpr tree
        let items = ctx.forItem() |> Seq.toList
        let isRange (item: SBParser.ForItemContext) = not (isNull (item.forEndExpr()))
        let value (item: SBParser.ForItemContext) = accept (item.forStartExpr().expr())
        let finish (item: SBParser.ForItemContext) = accept (item.forEndExpr().expr())
        let step (item: SBParser.ForItemContext) =
            match item.forStepExpr() with
            | null -> None
            | exprCtx -> Some(accept (exprCtx.expr()))
        let listItem item =
            if not (isRange item) then value item
            else
                let at = posOfTree item
                let range = mkSliceRange at (value item) (finish item)
                match step item with
                | None -> range
                | Some by -> mkBinaryExpr at forStepOperator range by
        let prefixItems, rest =
            match items |> List.tryFindIndex isRange with
            | Some index -> List.take index items, List.skip index items
            | None -> items, []
        let prefixExprs = prefixItems |> List.map value
        let startExpr, endExpr, stepExpr =
            match rest with
            | range :: _ -> value range, finish range, step range
            | [] -> mkIdentifier p "", mkIdentifier p "", None
        let suffixExprs = match rest with [] -> [] | _ :: later -> later |> List.map listItem

        let loopStmt, trailingNodes =
            match ctx.forBody() with
            | null ->
                let body =
                    match ctx.stmtlist() with
                    | null -> StatementBlock([])
                    | stmtList -> StatementBlock(this.CollectStmtList(stmtList))

                let closingName =
                    match body with
                    | _ -> None

                StmtNode(ForStmt(p, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, body, closingName)), []
            | bodyCtx ->
                let leadingLines =
                    bodyCtx.forBodyLine()
                    |> Seq.map this.ForBodyLineToLine
                    |> Seq.toList

                // Only a tree recovered from a syntax error has a long-form body with no terminator.
                let terminator =
                    match bodyCtx.forTerminator() with
                    | null ->
                        let line = p.BasicLineNo |> Option.map string |> Option.defaultValue $"editor line {p.EditorLineNo}"
                        failwith $"FOR {name} at line {line} has no END FOR or NEXT."
                    | terminator -> terminator
                let closingLine =
                    this.ClosingLine(terminator, terminator.lineNumber(), this.StatementsBeforeEnd(terminator.plainStmtlist()))

                let trailingNodes =
                    match terminator.stmtlist() with
                    | null -> []
                    | stmtList -> stmtList.Accept(this)
                let closingName =
                    match terminator.ID() with
                    | null -> None
                    | id -> Some(id.GetText())

                StmtNode(ForStmt(p, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, LineBlock(leadingLines @ closingLine), closingName)), trailingNodes

        loopStmt :: trailingNodes

    override this.VisitRepeatStmt(ctx: SBParser.RepeatStmtContext) =
        let p = posOfTree ctx
        let ids = ctx.ID() |> Seq.toList
        let name =
            match ids with
            | id :: _ -> id.GetText()
            | [] -> ""
        let terminator = ctx.repeatTerminator()
        let closingName =
            match terminator with
            | null ->
                match ids with
                | _ :: closing :: [] -> Some(closing.GetText())
                | _ -> None
            | t -> match t.ID() with null -> None | id -> Some(id.GetText())
        let body =
            match ctx.stmtlist() with
            | null ->
                let lines =
                    ctx.repeatBodyLine()
                    |> Seq.choose (fun bodyLine ->
                        match bodyLine.line() with
                        | null -> None
                        | line -> Some (singleLine line (line.Accept(this))))
                    |> Seq.toList
                // "a : END REPeat x" ends the loop after its own statements.
                let terminatorLine =
                    match terminator with
                    | null -> []
                    | t -> this.ClosingLine(t, t.lineNumber(), this.StatementsBeforeEnd(t.plainStmtlist()))
                LineBlock(lines @ terminatorLine)
            | stmtList ->
                StatementBlock(this.CollectStmtList(stmtList))
        single (StmtNode(RepeatStmt(p, name, body, closingName)))

    override this.VisitIfStmt(ctx: SBParser.IfStmtContext) =
        let p = posOfTree ctx
        let cond = singleExpr (ctx.expr()) (ctx.expr().Accept(this))

        let thenPart, elsePart =
            if isNull (ctx.ifBlock()) then
                // The short form. Either part may be empty: IF a : ELSE b, IF a : b : ELSE.
                let t =
                    match ctx.thenStmts() with
                    | null -> StatementBlock []
                    | part -> StatementBlock(this.CollectStmtList(part.stmtlist()))
                let e =
                    match ctx.elseStmts() with
                    | null -> None
                    | part -> Some(StatementBlock(this.CollectStmtList(part.stmtlist())))
                t, e
            else
                let terminator = ctx.ifTerminator()
                let thenLines =
                    match ctx.ifBlock() with
                    | null -> []
                    | ib ->
                        ib.ifBodyLine()
                        |> Seq.choose (fun bodyLine ->
                            match bodyLine.line() with
                            | null -> None
                            | line -> Some (singleLine line (line.Accept(this))))
                        |> Seq.toList

                match ctx.elseBlock() with
                | null ->
                    LineBlock(this.AppendIfTerminatorLine terminator thenLines), None
                | eb ->
                    let elseLines =
                        eb.elseBodyLine()
                        |> Seq.choose (fun bodyLine ->
                            match bodyLine.line() with
                            | null -> None
                            | line -> Some (singleLine line (line.Accept(this))))
                        |> Seq.toList

                    // GO TO the ELSE line goes on after the END IF.
                    let elseLine = this.ClosingLine(eb, eb.lineNumber(), fun () -> [])
                    LineBlock(thenLines @ elseLine), Some (LineBlock(this.AppendIfTerminatorLine terminator elseLines))

        single (StmtNode(IfStmt(p, cond, thenPart, elsePart)))

    override this.VisitIfBlock(ctx: SBParser.IfBlockContext) =
        ctx.ifBodyLine()
        |> Seq.choose (fun bodyLine ->
            match bodyLine.line() with
            | null -> None
            | line -> Some (LineNode(singleLine line (line.Accept(this)))))
        |> Seq.toList

    override this.VisitElseBlock(ctx: SBParser.ElseBlockContext) =
        ctx.elseBodyLine()
        |> Seq.choose (fun bodyLine ->
            match bodyLine.line() with
            | null -> None
            | line -> Some (LineNode(singleLine line (line.Accept(this)))))
        |> Seq.toList

    override this.VisitSelectStmt(ctx: SBParser.SelectStmtContext) =
        let p = posOfTree ctx
        let heads = ctx.selectClauseHead()
        let selector =
            match ctx.postfixName() with
            | null -> this.SafeAcceptExpr(ctx.expr())
            | name -> this.SafeAcceptExpr(name)
        selectSelectorStack <- selector :: selectSelectorStack

        try
            // Compact arms collect their body lines in the grammar. Explicit
            // ON arms expose subsequent lines as select items; attach those to
            // every match from the preceding header (including comma lists).
            let groups = ResizeArray<SelectClause list * ResizeArray<Line>>()
            // The short form has its clauses on the SELect's own line.
            for head in heads do
                groups.Add(this.SelectClauseHeadToClauses(head, []), ResizeArray())
            for item in this.SafeChildren(ctx.selectBodyItem()) do
                let nodes = item.Accept(this)
                let clauses = nodes |> List.choose (function ClauseNode clause -> Some clause | _ -> None)
                if not clauses.IsEmpty then
                    // Clauses that share a line are separate: the lines after it belong to the last.
                    for _, clause in clauses |> List.groupBy (fun (SelectClause(cp, _, _, _)) -> cp) do
                        groups.Add(clause, ResizeArray())
                elif groups.Count > 0 then
                    let _, lines = groups[groups.Count - 1]
                    for node in nodes do
                        match node with
                        | LineNode line -> lines.Add line
                        | _ -> ()
            // GO TO the line of an ON goes on after the END SELect, as its own line does.
            let isRead = function
                | SelectClause(_, _, Identifier(_, _, ""), None) -> false
                | _ -> true
            match groups |> Seq.filter (fst >> List.exists isRead) |> Seq.tryLast with
            | Some(_, lastLines) when not (isNull (ctx.endSelect())) && not (isNull (ctx.Newline())) ->
                groups
                |> Seq.collect fst
                |> Seq.map (fun (SelectClause(cp, _, _, _)) -> cp)
                |> Seq.distinctBy _.BasicLineNo
                |> Seq.filter (fun cp -> cp.BasicLineNo.IsSome && cp.BasicLineNo <> p.BasicLineNo)
                |> Seq.iter (fun cp -> lastLines.Add(Line(cp, cp.BasicLineNo, [])))
                lastLines.AddRange(this.ClosingLine(ctx.endSelect(), ctx.lineNumber(), fun () -> []))
            | _ -> ()
            let clauses =
                groups |> Seq.collect (fun (clauses, extraLines) ->
                    clauses |> List.map (fun (SelectClause(cp, cs, range, body) as clause) ->
                        if extraLines.Count = 0 then clause
                        else
                            let initial =
                                match body with
                                | Some(LineBlock lines) -> lines
                                // The number of an ON line is at the end of the SELect.
                                | Some(StatementBlock stmts) -> [Line(cp, None, stmts)]
                                | None -> []
                            SelectClause(cp, cs, range, Some(LineBlock(initial @ List.ofSeq extraLines)))))
                |> Seq.toList
            single (StmtNode(SelectStmt(p, selector, clauses)))
        finally
            match selectSelectorStack with
            | _ :: tail -> selectSelectorStack <- tail
            | [] -> ()

    override this.VisitSelectBodyItem(ctx: SBParser.SelectBodyItemContext) =
        ctx.selectItem().Accept(this)

    override this.VisitSelectItem(ctx: SBParser.SelectItemContext) =
        let clause (tree: IParseTree) (number: SBParser.LineNumberContext) =
            let lineNo = match number with null -> None | number -> parseLineNumber (number.GetText())
            this.WithBasicLineNo lineNo (fun () -> tree.Accept(this))
        if not (isNull (ctx.onClause())) then clause (ctx.onClause()) (ctx.onClause().lineNumber())
        elif not (isNull (ctx.compactOnClause())) then clause (ctx.compactOnClause()) (ctx.compactOnClause().lineNumber())
        elif not (isNull (ctx.line())) then ctx.line().Accept(this)
        else []

    member private this.SelectRanges(ctx: SBParser.SelectRangeListContext) =
        this.SafeChildren(ctx.rangeexpr()) |> Seq.map this.SafeAcceptExpr |> Seq.toList

    member private this.ClauseStatements(ctx: SBParser.ClauseStmtsContext) =
        match ctx with
        | null -> []
        | stmts ->
            match stmts.stmtlist() with
            | null -> []
            | list -> this.CollectStmtList(list)

    /// One "= ranges : statements" clause, and the lines after it that belong to it.
    member private this.SelectClauseHeadToClauses(ctx: SBParser.SelectClauseHeadContext, bodyLines: Line list) =
        let p = posOfTree ctx
        let selectorExpr =
            match ctx.postfixName(), selectSelectorStack with
            | name, _ when not (isNull name) -> this.SafeAcceptExpr(name)
            | _, head :: _ -> head
            | _, [] -> failwith "Compact SELect clause encountered outside of SELect ON context."
        let body =
            match this.ClauseStatements(ctx.clauseStmts()), bodyLines with
            | [], [] -> None
            | stmts, [] -> Some(StatementBlock stmts)
            | [], lines -> Some(LineBlock lines)
            | stmts, lines -> Some(LineBlock(Line(p, None, stmts) :: lines))
        this.SelectRanges(ctx.selectRangeList())
        |> List.map (fun rangeAst -> SelectClause(p, selectorExpr, rangeAst, body))

    override this.VisitOnClause(ctx: SBParser.OnClauseContext) =
        let p = posOfTree ctx
        let selectorExpr = this.SafeAcceptExpr(ctx.expr())
        let body =
            match this.ClauseStatements(ctx.clauseStmts()) with
            | [] -> None
            | stmts -> Some(StatementBlock stmts)
        this.BuildSelectClauses p selectorExpr (this.SelectRanges(ctx.selectRangeList())) body
        @ [ for head in ctx.selectClauseHead() do
                for clause in this.SelectClauseHeadToClauses(head, []) do
                    ClauseNode clause ]

    override this.VisitCompactOnClause(ctx: SBParser.CompactOnClauseContext) =
        let bodyLines =
            ctx.compactClauseBodyLine()
            |> Seq.choose (fun bodyLine ->
                match bodyLine.line() with
                | null -> None
                | line -> Some (singleLine line (line.Accept(this))))
            |> Seq.toList
        // The lines that follow belong to the last clause of their line.
        let heads = ctx.selectClauseHead()
        [ for index in 0 .. heads.Length - 1 do
              let lines = if index = heads.Length - 1 then bodyLines else []
              for clause in this.SelectClauseHeadToClauses(heads[index], lines) do
                  ClauseNode clause ]

    override this.VisitWhenErrorStmt(ctx: SBParser.WhenErrorStmtContext) =
        // WHEN_ERROR 0 is WHEN ERROR. WHEN_ERROR 1 is Turbo's second trap, tried before the first
        // (Gen_When_Error, P 23282); Turbo has only these two.
        let level = match ctx.Integer() with null -> "0" | level -> level.GetText()
        let body =
            ctx.whenBodyLine()
            |> Seq.choose (fun bodyLine ->
                match bodyLine.line() with
                | null -> None
                | line -> Some (singleLine line (line.Accept(this))))
            |> Seq.toList
        let body = body @ this.ClosingLine(ctx.endWhen(), ctx.lineNumber(), fun () -> [])
        match level with
        | "0" -> single (StmtNode(WhenStmt(posOfTree ctx, None, body, 0)))
        | "1" -> single (StmtNode(WhenStmt(posOfTree ctx, None, body, 1)))
        | _ -> single (StmtNode(ProcedureCall(posOfTree ctx, $"WHEN_ERROR {level}", [])))

    override this.VisitWhenCondStmt(ctx: SBParser.WhenCondStmtContext) =
        let p = posOfTree ctx
        let condition = this.SafeAcceptExpr(ctx.expr())
        let body =
            ctx.whenBodyLine()
            |> Seq.choose (fun bodyLine ->
                match bodyLine.line() with
                | null -> None
                | line -> Some (singleLine line (line.Accept(this))))
            |> Seq.toList
        let body = body @ this.ClosingLine(ctx.endWhen(), ctx.lineNumber(), fun () -> [])
        single (StmtNode(WhenStmt(p, Some condition, body, 0)))

    override this.VisitExpr(ctx: SBParser.ExprContext) =
        ctx.orExpr().Accept(this)

    override this.VisitOrExpr(ctx: SBParser.OrExprContext) =
        let p = posOfTree ctx
        let terms =
            this.SafeChildren(ctx.andExpr()) |> Seq.map (fun x -> this.SafeAcceptExpr(x)) |> Seq.toList
        // || and ^^ are bitwise on integers; they share OR and XOR's priority but not
        // their meaning, so they keep their own text.
        let ops = this.OperatorTexts(ctx, set [ "OR"; "||"; "XOR"; "^^" ])
        match terms with
        | [] -> []
        | first :: rest -> single (ExprNode(this.FoldLeft(p, first, ops, rest)))

    override this.VisitAndExpr(ctx: SBParser.AndExprContext) =
        let p = posOfTree ctx
        let terms =
            this.SafeChildren(ctx.notExpr()) |> Seq.map (fun x -> this.SafeAcceptExpr(x)) |> Seq.toList
        // && is bitwise on integers, at AND's priority.
        let ops = this.OperatorTexts(ctx, set [ "AND"; "&&" ])
        match terms with
        | [] -> []
        | first :: rest -> single (ExprNode(this.FoldLeft(p, first, ops, rest)))

    override this.VisitNotExpr(ctx: SBParser.NotExprContext) =
        let p = posOfTree ctx
        if not (isNull (ctx.compareExpr())) then
            ctx.compareExpr().Accept(this)
        else
            let rhs = this.SafeAcceptExpr(ctx.notExpr())
            let op = if isNull (ctx.TildeTilde()) then "NOT" else "~~"
            single (ExprNode(mkUnaryExpr p op rhs))

    override this.VisitCompareExpr(ctx: SBParser.CompareExprContext) =
        let p = posOfTree ctx
        let terms =
            this.SafeChildren(ctx.addExpr()) |> Seq.map (fun x -> this.SafeAcceptExpr(x)) |> Seq.toList
        let ops = this.OperatorTexts(ctx, set [ "="; "<>"; "<"; "<="; ">"; ">="; "==" ])
        match terms with
        | [] -> []
        | first :: rest -> single (ExprNode(this.FoldLeft(p, first, ops, rest)))

    override this.VisitInstrExpr(ctx: SBParser.InstrExprContext) =
        let p = posOfTree ctx
        let terms =
            this.SafeChildren(ctx.concatExpr()) |> Seq.map (fun x -> this.SafeAcceptExpr(x)) |> Seq.toList
        match terms with
        | [] -> []
        | first :: rest -> single (ExprNode(this.FoldLeft(p, first, List.replicate rest.Length "INSTR", rest)))

    override this.VisitConcatExpr(ctx: SBParser.ConcatExprContext) =
        let p = posOfTree ctx
        let terms =
            this.SafeChildren(ctx.unaryExpr()) |> Seq.map (fun x -> this.SafeAcceptExpr(x)) |> Seq.toList
        let ops = this.OperatorTexts(ctx, set [ "&" ])
        match terms with
        | [] -> []
        | first :: rest -> single (ExprNode(this.FoldLeft(p, first, ops, rest)))

    override this.VisitAddExpr(ctx: SBParser.AddExprContext) =
        let p = posOfTree ctx
        let terms =
            this.SafeChildren(ctx.mulExpr()) |> Seq.map (fun x -> this.SafeAcceptExpr(x)) |> Seq.toList
        let ops = this.OperatorTexts(ctx, set [ "+"; "-" ])
        match terms with
        | [] -> []
        | first :: rest -> single (ExprNode(this.FoldLeft(p, first, ops, rest)))

    override this.VisitMulExpr(ctx: SBParser.MulExprContext) =
        let p = posOfTree ctx
        let terms =
            this.SafeChildren(ctx.powExpr()) |> Seq.map (fun x -> this.SafeAcceptExpr(x)) |> Seq.toList
        let ops = this.OperatorTexts(ctx, set [ "*"; "/"; "MOD"; "DIV" ])
        match terms with
        | [] -> []
        | first :: rest -> single (ExprNode(this.FoldLeft(p, first, ops, rest)))

    override this.VisitPowExpr(ctx: SBParser.PowExprContext) =
        let p = posOfTree ctx
        let terms =
            this.SafeChildren(ctx.instrExpr()) |> Seq.map (fun x -> this.SafeAcceptExpr(x)) |> Seq.toList
        let ops = this.OperatorTexts(ctx, set [ "^" ])
        match terms with
        | [] -> []
        | first :: rest -> single (ExprNode(this.FoldLeft(p, first, ops, rest)))

    override this.VisitUnaryExpr(ctx: SBParser.UnaryExprContext) =
        let p = posOfTree ctx
        if not (isNull (ctx.primary())) then
            ctx.primary().Accept(this)
        else
            let op =
                if ctx.ChildCount > 0 then ctx.GetChild(0).GetText() else ""
            let rhs =
                match ctx.compareExpr() with
                | null -> this.SafeAcceptExpr(ctx.unaryExpr())
                | operand -> this.SafeAcceptExpr(operand)
            single (ExprNode(mkUnaryExpr p op rhs))

    override this.VisitPrimary(ctx: SBParser.PrimaryContext) =
        let p = posOfTree ctx
        if not (isNull (ctx.Integer())) then
            single (ExprNode(mkNumberLiteral p (ctx.Integer().GetText())))
        elif not (isNull (ctx.HexInteger())) then
            single (ExprNode(mkNumberLiteral p (ctx.HexInteger().GetText())))
        elif not (isNull (ctx.Real())) then
            single (ExprNode(mkNumberLiteral p (ctx.Real().GetText())))
        elif not (isNull (ctx.String())) then
            single (ExprNode(mkStringLiteral p (ctx.String().GetText())))
        elif not (isNull (ctx.stringSlice())) then
            ctx.stringSlice().Accept(this)
        elif not (isNull (ctx.postfixName())) then
            ctx.postfixName().Accept(this)
        elif not (isNull (ctx.expr())) then
            single (ExprNode(mkGroupedExpr p (this.SafeAcceptExpr(ctx.expr()))))
        else
            []

    override this.VisitStringSlice(ctx: SBParser.StringSliceContext) =
        let p = posOfTree ctx
        let text = mkStringLiteral p (ctx.String().GetText())
        let index = this.PostfixArgItemToExpr(ctx.postfixArgItem())
        single (ExprNode(mkBinaryExpr p literalSliceOperator text index))

    override this.VisitParenthesizedlist(ctx: SBParser.ParenthesizedlistContext) =
        this.CollectParenthesizedArgs(ctx) |> List.map ExprNode

    override this.VisitUnparenthesizedlist(ctx: SBParser.UnparenthesizedlistContext) =
        this.CollectUnparenthesizedArgs(ctx) |> List.map ExprNode

    override this.VisitSeparator(_ctx: SBParser.SeparatorContext) = []

    override this.VisitRangeexpr(ctx: SBParser.RangeexprContext) =
        let p = posOfTree ctx
        let exprs = this.SafeChildren(ctx.expr()) |> Seq.toList
        match exprs with
        | [ a ] -> a.Accept(this)
        | [ a; b ] ->
            let left = this.SafeAcceptExpr(a)
            let right = this.SafeAcceptExpr(b)
            single (ExprNode(mkSliceRange p left right))
        | _ when not (isNull (ctx.Remainder())) ->
            single (ExprNode(mkIdentifier p "REMAINDER"))
        | _ -> []

    override this.VisitLineNumber(_ctx: SBParser.LineNumberContext) = []

    override this.VisitTerminal(node: ITerminalNode) =
        let sym = node.Symbol
        let p = posOfToken sym
        match SBGrammarApi.GetTokenSymbolicName(sym.Type) with
        | "INTEGER" -> single (ExprNode(mkNumberLiteral p sym.Text))
        | "HEXINTEGER" -> single (ExprNode(mkNumberLiteral p sym.Text))
        | "REAL" -> single (ExprNode(mkNumberLiteral p sym.Text))
        | "STRING" -> single (ExprNode(mkStringLiteral p sym.Text))
        | _ -> []

    override this.VisitErrorNode(node: IErrorNode) =
        let p =
            match node.Symbol with
            | null -> { BasicLineNo = ambientBasicLineNo; EditorLineNo = 0; Column = 0 }
            | s -> posOfToken s
        single (ExprNode(mkIdentifier p (node.GetText())))

    override this.VisitChildren(node: IRuleNode) =
        [ for i in 0 .. node.ChildCount - 1 do
              yield! node.GetChild(i).Accept(this) ]

/// Builds the AST. lineMap gives the source line of each parsed line, and continuations the parsed
/// lines that follow another piece of their source line.
let convertTreeWithLineMap (lineMap: int array) continuations (parseTree: IParseTree) : Ast list =
    resetNodeIds()
    let visitor = ASTBuildingVisitor(continuations)
    ambientLineMap <- lineMap
    try
        [ singleRoot parseTree (parseTree.Accept(visitor)) ]
    finally
        ambientLineMap <- [||]

let convertTreeWithContinuations continuations parseTree = convertTreeWithLineMap [||] continuations parseTree

let convertTreeToAst tree = convertTreeWithContinuations Set.empty tree

let convertTreeToExpr (parseTree: IParseTree) : Expr list =
    resetNodeIds()
    let visitor = ASTBuildingVisitor()
    parseTree.Accept(visitor)
    |> List.choose (function
        | ExprNode expr -> Some expr
        | _ -> None)
