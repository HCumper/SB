module SBTests.ParseTreeVisitorTests

open Antlr4.Runtime
open NUnit.Framework

open ParseTreeVisitor
open SyntaxAst

let private parseInput (input: string) =
    let inputStream = AntlrInputStream(input)
    let lexer = CompilerPipeline.createLexer inputStream
    let tokenStream = CommonTokenStream(lexer)
    let parser = SBParser(tokenStream)
    parser.expr()

[<Test>]
let ``convertTreeToAst handles nested expressions correctly`` () =
    let testTree = parseInput "x+3"
    let ast = convertTreeToExpr testTree
    Assert.That(ast, Has.Length.EqualTo(1))

    match ast[0] with
    | BinaryExpr(_, _, "+", Identifier _, NumberLiteral _) -> Assert.Pass()
    | other -> Assert.Fail($"Unexpected AST: %A{other}")

[<TestCase("div", "DIV")>]
[<TestCase("mOd", "MOD")>]
[<TestCase("and", "AND")>]
[<TestCase("oR", "OR")>]
[<TestCase("xOr", "XOR")>]
let ``word operators are preserved regardless of case`` (spelling: string) (expected: string) =
    let ast = parseInput $"7 {spelling} 2" |> convertTreeToExpr
    match ast with
    | [ BinaryExpr(_, _, operator, NumberLiteral(_, _, "7"), NumberLiteral(_, _, "2")) ] ->
        Assert.That(operator, Is.EqualTo expected)
    | other -> Assert.Fail($"Unexpected AST: %A{other}")

[<Test>]
let ``operators in a mixed-case chain retain their operands`` () =
    let ast = parseInput "20 dIv 3 MOD 4" |> convertTreeToExpr
    match ast with
    | [ BinaryExpr(_, _, "MOD", BinaryExpr(_, _, "DIV", NumberLiteral(_, _, "20"), NumberLiteral(_, _, "3")), NumberLiteral(_, _, "4")) ] -> ()
    | other -> Assert.Fail($"Unexpected AST: %A{other}")

[<Test>]
let ``convertAssignmentToAst handles equality expressions correctly`` () =
    let testTree = parseInput "y=x+3"
    let ast = convertTreeToExpr testTree
    Assert.That(ast, Has.Length.EqualTo(1))

    match ast[0] with
    | BinaryExpr(_, _, "=", Identifier(_, _, "y"), BinaryExpr(_, _, "+", Identifier(_, _, "x"), NumberLiteral(_, _, "3"))) ->
        Assert.Pass()
    | other -> Assert.Fail($"Unexpected AST: %A{other}")

let private parseProgram (input: string) =
    let inputStream = AntlrInputStream(input)
    let lexer = CompilerPipeline.createLexer inputStream
    let tokenStream = CommonTokenStream(lexer)
    let parser = SBParser(tokenStream)
    parser.program()

[<Test>]
let ``goto statements lower to dedicated ast nodes`` () =
    let ast =
        parseProgram "10 GO TO 100\n20 GOSUB 200\n30 ON x GOTO 100,200\n40 ON y GOSUB 300,400\n"
        |> convertTreeToAst
        |> List.head

    let (Program(_, lines)) = ast
    let stmts = lines |> List.collect (fun (Line(_, _, children)) -> children)
    match stmts with
    | [ GotoStmt(_, NumberLiteral(_, _, "100"))
        GosubStmt(_, NumberLiteral(_, _, "200"))
        OnGotoStmt(_, Identifier(_, _, "x"), [ NumberLiteral(_, _, "100"); NumberLiteral(_, _, "200") ])
        OnGosubStmt(_, Identifier(_, _, "y"), [ NumberLiteral(_, _, "300"); NumberLiteral(_, _, "400") ]) ] -> Assert.Pass()
    | other -> Assert.Fail($"Unexpected statements: %A{other}")

let private firstStatement input =
    match parseProgram input |> convertTreeToAst with
    | Program(_, Line(_, _, statement :: _) :: _) :: _ -> statement
    | other -> failwith $"Unexpected program: %A{other}"

/// Each argument's name or number, with the separator marked after it.
let private describeArgs args =
    let rec describe arg =
        match arg with
        | FollowedBySeparator(inner, separator) -> describe inner + separator
        | SliceRange(_, _, low, high) -> describe low + " TO " + describe high
        | UnaryExpr(_, _, "#", inner) -> "#" + describe inner
        | Identifier(_, _, name) | PostfixName(_, _, name, None) -> $"<{name}>"
        | NumberLiteral(_, _, text) | StringLiteral(_, _, text) -> text
        | other -> failwith $"Unexpected argument: %A{other}"
    args |> List.map describe |> String.concat "|"

[<TestCase("p 1,2,3", "1|2|3")>]
[<TestCase("p 1;2\\3!4", "1;|2\\|3!|4")>]
[<TestCase("p 1,,2", "1|<>|2")>]
[<TestCase("p ,1", "<>|1")>]
[<TestCase("p 1,", "1,")>]
[<TestCase("p 1 TO 2;3", "1 TO 2;|3")>]
[<TestCase("p 1,#2;3", "1|#2;|3")>]
let ``a call statement marks the separators that are not plain commas`` (statement: string) (expected: string) =
    match firstStatement $"10 {statement}\n" with
    | ProcedureCall(_, "p", args) -> Assert.That(describeArgs args, Is.EqualTo expected)
    | other -> Assert.Fail $"Unexpected statement: {other}"

[<TestCase("p #1;2", "1;", "2")>]
[<TestCase("p #1", "1", "")>]
let ``a channel carries the separator after it`` (statement: string) (channel: string) (args: string) =
    match firstStatement $"10 {statement}\n" with
    | ChannelProcedureCall(_, "p", actualChannel, actualArgs) ->
        Assert.That(describeArgs [ actualChannel ], Is.EqualTo channel)
        Assert.That(describeArgs actualArgs, Is.EqualTo args)
    | other -> Assert.Fail $"Unexpected statement: {other}"

[<TestCase("f(\\a$)", "<>\\|<a$>")>]
[<TestCase("f(#1\\a$,2)", "#1\\|<a$>|2")>]
[<TestCase("f(1;2!3)", "1;|2!|3")>]
let ``a function call accepts every separator`` (call: string) (expected: string) =
    match firstStatement $"10 x={call}\n" with
    | Assignment(_, _, PostfixName(_, _, "f", Some args)) -> Assert.That(describeArgs args, Is.EqualTo expected)
    | other -> Assert.Fail $"Unexpected statement: {other}"

[<Test>]
let ``a backslash argument that is a string variable is not a file name`` () =
    let channel statement =
        match firstStatement $"10 {statement}\n" with
        | ImplicitChannelProcedureCall(_, _, channel, _) -> withoutArgumentSeparator channel
        | other -> failwith $"Unexpected statement: {other}"
    match channel "p \\f$,1", channel "p \\ram1_x,1" with
    | (Identifier(_, _, "f$") | PostfixName(_, _, "f$", None)), StringLiteral(_, _, text) -> Assert.That(text, Is.EqualTo "\"ram1_x\"")
    | other -> Assert.Fail $"Unexpected channels: {other}"

[<TestCase("remark_1")>]
[<TestCase("remarkLoop")>]
[<TestCase("REMARKS")>]
[<TestCase("remark2%")>]
[<TestCase("remarked$")>]
[<TestCase("remaining")>]
[<TestCase("rem_1")>]
let ``a name that begins with REMark is an ordinary name`` (name: string) =
    match firstStatement $"10 {name}=5\n" with
    | Assignment(_, (Identifier(_, _, actual) | PostfixName(_, _, actual, None)), NumberLiteral(_, _, "5")) ->
        Assert.That(actual, Is.EqualTo name)
    | other -> Assert.Fail $"Unexpected statement: {other}"

// The QL's own SuperBASIC lists each of these as a REMark.
[<TestCase("REMark")>]
[<TestCase("REMark x=5")>]
[<TestCase("remark=5")>]
[<TestCase("remark$=5")>]
[<TestCase("REMARK***")>]
[<TestCase("REMark:x=5")>]
[<TestCase("REM")>]
[<TestCase("rem x=5")>]
let ``REMark takes the rest of the line`` (statement: string) =
    match firstStatement $"10 {statement}\n" with
    | Remark(_, text) -> Assert.That(text, Is.EqualTo statement)
    | other -> Assert.Fail $"Unexpected statement: {other}"
