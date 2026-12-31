module CompilerPipeline

open System
open System.Diagnostics
open System.IO
open System.Runtime.InteropServices
open Microsoft.Extensions.Configuration
open Serilog
open Antlr4.Runtime
open Antlr4.Runtime.Tree
open FSharpPlus
open FSharpPlus.Data

open Types
open ProcessingTypes
open ScopeNames
open AstDiagnostics
open AstToHir
open Interpreter
open ParseTreeVisitor
open SymbolTableManager
open SemanticAnalysisFacts
open SemanticAnalyzer
open TypeAnalyzer
open SSB
open SyntaxAst

type SyntaxCheckingMode =
    | Relaxed
    | Rigorous

// CompilerPipeline sequences the major compiler stages.
//
// It is responsible for moving source text through preprocessing, parsing, AST
// construction, semantic analysis, and the current code-generation/debug entry
// points. The substantive logic for each stage lives elsewhere; this module owns
// the boundaries between those stages.
//
// The pipeline wires together preprocessing, parsing, AST construction, semantic analysis, and codegen.
type Configuration = {
    InputFile: string
    OutputFile: string
    Verbose: bool
}

type ProcessingError =
    | FileNotFound of string
    | ParseError of string
    | ASTConstructionError of string
    | SymbolTablePopulationError of string
    | IOError of string
    | InvalidArguments of string

type ParseError =
    | FileNotFound of string
    | ParseError of string

/// Arguments that make no sense, with what to tell the user.
exception CommandLineError of message: string with
    override this.Message = this.message

type HirLoweringError = {
    Message: string
    Scope: string
    Position: SourcePosition option
}

type PreparedSource = {
    OriginalPath: string
    EffectiveText: string
    /// The lines of EffectiveText that follow another piece of the same source line.
    ContinuationLines: Set<int>
    /// The source line each line of EffectiveText came from; columns are the same in both.
    LineMap: int array
    /// The BASIC line number of each source line, if it has one; index 0 is source line 1.
    BasicLineNumbers: int option array
    Kind: Ssb.SourceKind
    /// Changes made so the program could be read as QDOS and Turbo read it: lines put in order,
    /// and the ENDs Turbo assumes.
    Warnings: string list
}

type RuntimeSettings = {
    InputFileName: string
    OutputFileName: string
    Verbose: bool
    Backend: string
    RuntimeHost: string
    ExecutionThrottleEnabled: bool
    ExecutionThrottleTargetStatementsPerSecond: int
    ExecutionThrottleMaxRunAheadMilliseconds: int
    SyntaxChecking: SyntaxCheckingMode
    TurboHirOptimization: HirTurboOptimizer.Options
    TurboNativeRegions: bool
    TurboLocalRegisterAllocation: bool
    /// Pass arguments as Turbo does: by value unless REFERENCE names the formal or it is an
    /// array. Otherwise a plain variable of the formal's type is bound by reference, as the
    /// interpreter binds it.
    TurboArguments: bool
    /// Keywords of resident extensions, besides those ExtensionNames knows.
    Extensions: Set<string>
    AppName: string
    Logger: Core.Logger
}

let private buildConfig () =
    let basePath =
        let appBase = AppContext.BaseDirectory
        if Directory.Exists(appBase) then appBase else Directory.GetCurrentDirectory()

    ConfigurationBuilder()
        .SetBasePath(basePath)
        .AddJsonFile("appsettings.json", optional = false, reloadOnChange = true)
        .Build()

let private configureLogger (config: IConfiguration) =
    LoggerConfiguration()
        .ReadFrom.Configuration(config)
        .CreateLogger()

let private parseSyntaxCheckingMode (value: string) =
    match (if isNull value then "" else value.Trim().ToLowerInvariant()) with
    | "rigorous" -> Rigorous
    | "relaxed"
    | "" -> Relaxed
    | _ -> Relaxed

let private resolveInputFileName (input: string) =
    let extension = Path.GetExtension(input)
    if not (String.IsNullOrWhiteSpace extension) then
        input
    else
        [ ".bas"; ".sb"; ".ssb" ]
        |> List.map (fun suffix -> input + suffix)
        |> List.tryFind File.Exists
        |> Option.defaultValue input

let private resolveSiblingOutputPath (inputFileName: string) (output: string) =
    let outputDirectory = Path.GetDirectoryName(output)
    if Path.IsPathRooted(output) || not (String.IsNullOrWhiteSpace outputDirectory) then
        output
    else
        let inputDirectory = Path.GetDirectoryName(inputFileName)
        let targetDirectory =
            if String.IsNullOrWhiteSpace inputDirectory then
                Directory.GetCurrentDirectory()
            else
                inputDirectory
        Path.Combine(targetDirectory, output)

let private tryInferBackendFromOutput (output: string) =
    match (Path.GetExtension(output) |> fun ext -> if isNull ext then "" else ext.Trim().ToLowerInvariant()) with
    | ".c" -> Some "c"
    | ".cs" -> Some "csharp"
    | ".ir" -> Some "turboir"
    | _ -> None

/// The keywords that --extensions or AppSettings:Extensions gives: names, or a file of them.
let private extensionNames (value: string) =
    let names = ExtensionNames.parse value
    let isKeyword (name: string) =
        name = ExtensionNames.anyUndefined || Text.RegularExpressions.Regex.IsMatch(name, @"^[A-Za-z][A-Za-z0-9_]*[$%]?$")
    match names |> Seq.tryFind (isKeyword >> not) with
    | Some name when File.Exists value ->
        raise (CommandLineError $"'{name}' in the file '{value}' for --extensions is not the name of a keyword.")
    | Some _ -> raise (CommandLineError $"--extensions needs names of keywords or a file of them, and there is no file '{value}'.")
    | None -> names

let getSettings argv : RuntimeSettings =
    let configSettings = buildConfig ()
    let mutable turboNativeRegions = configSettings.GetValue<bool>("AppSettings:TurboNativeRegions", true)
    let mutable turboLocalRegisterAllocation = configSettings.GetValue<bool>("AppSettings:TurboLocalRegisterAllocation", true)
    let mutable turboArguments = configSettings.GetValue<bool>("AppSettings:TurboArguments", false)
    let mutable extensions = extensionNames (configSettings.GetValue<string>("AppSettings:Extensions", ""))
    let mutable turboHirOptimization =
        { HirTurboOptimizer.defaultOptions with
            Enabled = configSettings.GetValue<bool>("AppSettings:TurboHirOptimization", true) }
    let argv =
        argv |> Array.filter (fun argument ->
            match argument with
            | "--regalloc" ->
                turboLocalRegisterAllocation <- true
                false
            | "--no-regalloc" ->
                turboLocalRegisterAllocation <- false
                false
            | "--native-regions" ->
                turboNativeRegions <- true
                false
            | "--no-native-regions" ->
                turboNativeRegions <- false
                false
            | "--turbo-arguments" ->
                turboArguments <- true
                false
            | "--no-turbo-arguments" ->
                turboArguments <- false
                false
            | "--no-hir-opt" ->
                turboHirOptimization <- { turboHirOptimization with Enabled = false }
                false
            | "--hir-opt" ->
                turboHirOptimization <- { turboHirOptimization with Enabled = true }
                false
            | arg when arg.StartsWith("--extensions=", StringComparison.Ordinal) ->
                extensions <- Set.union extensions (extensionNames (arg.Substring("--extensions=".Length)))
                false
            | arg when arg.StartsWith("--dump-hir=", StringComparison.Ordinal) ->
                let prefix = arg.Substring("--dump-hir=".Length)
                if String.IsNullOrWhiteSpace prefix then raise (CommandLineError "--dump-hir needs a nonempty output prefix.")
                turboHirOptimization <- { turboHirOptimization with DumpPrefix = Some prefix }
                false
            | arg when arg.StartsWith("--", StringComparison.Ordinal) ->
                raise (CommandLineError $"Unknown option '{arg}'. SB --help lists the options.")
            | _ -> true)
    let appName = configSettings.GetValue<string>("ApplicationName")
    let inputFileName = configSettings.GetValue<string>("AppSettings:InputFile")
    let outputFileName = configSettings.GetValue<string>("AppSettings:OutputFile")
    let verbosityLevel = configSettings.GetValue<bool>("AppSettings:Verbose")
    let backend = configSettings.GetValue<string>("AppSettings:Backend")
    let runtimeHost = configSettings.GetValue<string>("AppSettings:RuntimeHost")
    let executionThrottleEnabled = configSettings.GetValue<bool>("AppSettings:ExecutionThrottle:Enabled")
    let executionThrottleTargetStatementsPerSecond = configSettings.GetValue<int>("AppSettings:ExecutionThrottle:TargetStatementsPerSecond")
    let executionThrottleMaxRunAheadMilliseconds = configSettings.GetValue<int>("AppSettings:ExecutionThrottle:MaxRunAheadMilliseconds")
    let syntaxChecking = parseSyntaxCheckingMode (configSettings.GetValue<string>("AppSettings:SyntaxChecking"))
    let logger = configureLogger configSettings
    let defaultBackend = if String.IsNullOrWhiteSpace backend then "interpret" else backend

    let defaultRuntimeHost = if String.IsNullOrWhiteSpace runtimeHost then "console" else runtimeHost

    let settings =
        { InputFileName = inputFileName
          OutputFileName = outputFileName
          Verbose = verbosityLevel
          Backend = defaultBackend
          RuntimeHost = defaultRuntimeHost
          ExecutionThrottleEnabled = executionThrottleEnabled
          ExecutionThrottleTargetStatementsPerSecond = executionThrottleTargetStatementsPerSecond
          ExecutionThrottleMaxRunAheadMilliseconds = executionThrottleMaxRunAheadMilliseconds
          SyntaxChecking = syntaxChecking
          TurboHirOptimization = turboHirOptimization
          TurboNativeRegions = turboNativeRegions
          TurboLocalRegisterAllocation = turboLocalRegisterAllocation
          TurboArguments = turboArguments
          Extensions = extensions
          AppName = appName
          Logger = logger }
    let withFiles input output (verbose: string) =
        match Boolean.TryParse verbose with
        | true, value -> { settings with InputFileName = resolveInputFileName input; OutputFileName = output; Verbose = value }
        | _ -> raise (CommandLineError $"The third argument is true or false, for whether to print the compiler's reports, and not '{verbose}'.")
    let runtimeHostOf (name: string) =
        match name.Trim().ToLowerInvariant() with
        | "" | "console" | "avalonia" | "gui" -> name
        | _ -> raise (CommandLineError $"Unknown runtime host '{name}'. The hosts are console and avalonia.")

    match argv with
    | [||] -> settings
    | [| input |] -> { settings with InputFileName = resolveInputFileName input; Backend = "interpret" }
    | [| input; output |] ->
        let resolvedInput = resolveInputFileName input
        let resolvedOutput = resolveSiblingOutputPath resolvedInput output
        { settings with
            InputFileName = resolvedInput
            OutputFileName = resolvedOutput
            Backend = tryInferBackendFromOutput resolvedOutput |> Option.defaultValue defaultBackend }
    | [| input; output; verbose |] -> withFiles input output verbose
    | [| input; output; verbose; backendName |] -> { withFiles input output verbose with Backend = backendName }
    | [| input; output; verbose; backendName; runtimeHostName |] ->
        { withFiles input output verbose with Backend = backendName; RuntimeHost = runtimeHostOf runtimeHostName }
    | _ -> raise (CommandLineError $"Too many arguments: '{argv[5]}' is the sixth. A name with spaces in it needs quotation marks.")

let createLexer (input: AntlrInputStream) =
    let factory = CommonTokenFactory() :> ITokenFactory
    SBGrammarApi.CreateLexer(input, factory)

/// A line's statements, split at colons outside string literals. A REMark statement
/// runs to the end of the line, colons and all.
let private splitStatements (text: string) =
    let statements = ResizeArray<string>()
    let current = Text.StringBuilder()
    let mutable quote = None
    let mutable i = 0
    while i < text.Length do
        let c = text[i]
        match quote with
        | Some q ->
            current.Append c |> ignore
            if c = q then quote <- None
            i <- i + 1
        | None when c = '"' || c = '\'' ->
            current.Append c |> ignore
            quote <- Some c
            i <- i + 1
        | None when c = ':' ->
            statements.Add(current.ToString())
            current.Clear() |> ignore
            i <- i + 1
            if Text.RegularExpressions.Regex.IsMatch(text.Substring(i), @"^\s*REM(ARK)?\b", Text.RegularExpressions.RegexOptions.IgnoreCase) then
                current.Append(text.Substring(i)) |> ignore
                i <- text.Length
        | None ->
            if current.Length = 0 && Text.RegularExpressions.Regex.IsMatch(text.Substring(i), @"^\s*REM(ARK)?\b", Text.RegularExpressions.RegexOptions.IgnoreCase) then
                current.Append(text.Substring(i)) |> ignore
                i <- text.Length
            else
                current.Append c |> ignore
                i <- i + 1
    statements.Add(current.ToString())
    List.ofSeq statements

/// Turbo's DEBUG and DEBUG_LEVEL directives compile lines conditionally (P 17582-17750,
/// 26970): after DEBUG n, lines are left out while n is nonzero and above the program's
/// DEBUG_LEVEL (0 unless given; only the first counts, at most 9). Left-out lines keep
/// their numbers as remarks. A program with its own DEBUG procedure keeps every line.
let private applyDebugDirectives (sourceText: string) =
    let lines = sourceText.Replace("\r\n", "\n").Split('\n')
    let directive name (body: string) =
        let m = Text.RegularExpressions.Regex.Match(body, $@"^\s*{name}(\s+(\d+))?\s*$", Text.RegularExpressions.RegexOptions.IgnoreCase)
        if m.Success then Some(if m.Groups[2].Success then min 9 (int m.Groups[2].Value) else 0) else None
    let numbered (line: string) =
        let trimmed = line.TrimStart()
        let digits = trimmed |> Seq.takeWhile Char.IsDigit |> Seq.length
        if digits = 0 then None else Some(trimmed.Substring(0, digits), trimmed.Substring(digits))
    let hasDirective = lines |> Array.exists (fun line -> match numbered line with Some(_, body) -> (directive "DEBUG" body).IsSome | None -> false)
    let declaresDebug (statement: string) =
        Text.RegularExpressions.Regex.IsMatch(statement, @"^\s*DEF(?:INE)?\s+(?:PROC(?:EDURE)?|FUNC(?:TION)?)\s+DEBUG(?=\s|\(|$)", Text.RegularExpressions.RegexOptions.IgnoreCase)
    let declaresOwnDebug line =
        match numbered line with
        | Some(_, body) -> splitStatements body |> List.exists declaresDebug
        | None -> false
    if not hasDirective || Array.exists declaresOwnDebug lines then sourceText
    else
        let mutable level = None
        let mutable current = 0
        lines
        |> Array.map (fun line ->
            match numbered line with
            | None -> line
            | Some(number, body) ->
                match directive "DEBUG_LEVEL" body, directive "DEBUG" body with
                | Some n, _ ->
                    if level.IsNone then level <- Some n
                    $"{number} REMark {body.Trim()}"
                | _, Some n ->
                    current <- n
                    $"{number} REMark {body.Trim()}"
                | _ when current <> 0 && current > defaultArg level 0 -> $"{number} REMark DEBUG {current} line left out"
                | _ -> line)
        |> String.concat "\n"

type private LineToken =
    | Word of text: string
    | Separator
    | OtherToken

/// A line's words and colons, with their offsets. Strings are single tokens, and a remark ends the line.
let private lineTokens (text: string) start =
    let isNameStart c = Char.IsAsciiLetter c || c = '_'
    let isNamePart c = Char.IsAsciiLetterOrDigit c || c = '_'
    let tokens = ResizeArray<int * LineToken>()
    let mutable i = start
    while i < text.Length do
        let at = i
        let c = text[i]
        if Char.IsWhiteSpace c then
            i <- i + 1
        elif c = '"' || c = '\'' then
            let close = text.IndexOf(c, i + 1)
            i <- if close < 0 then text.Length else close + 1
            tokens.Add(at, OtherToken)
        elif c = ':' then
            i <- i + 1
            tokens.Add(at, Separator)
        elif isNameStart c then
            while i < text.Length && isNamePart text[i] do i <- i + 1
            if i < text.Length && (text[i] = '$' || text[i] = '%') then i <- i + 1
            let word = text.Substring(at, i - at).ToUpperInvariant()
            // As in the grammar: remark_1 is a name, but remark$ is a remark.
            if word = "REM" || word.TrimEnd('$', '%') = "REMARK" then
                i <- text.Length
                tokens.Add(at, OtherToken)
            else
                tokens.Add(at, Word word)
        else
            i <- i + 1
            tokens.Add(at, OtherToken)
    tokens.ToArray()

type private InlineBlock =
    | InlineIf of hasElse: bool
    | InlineLoop of keyword: string
    | InlineSelect

/// SuperBASIC lets a block's statements share lines in any way: "a : ELSE : b", "ELSE IF x THEN",
/// "END IF : END IF", "DEFine PROCedure p : a : END DEFine". The grammar wants an ELSE, a DEFine's
/// header and the END of a SELect, DEFine or WHEN on lines of their own, and one END of any other
/// block per line, so such a line becomes several. Only statements that belong to a block opened on
/// an earlier line are moved: an ELSE or END IF after a short IF on the same line stays with that IF.
/// Each piece keeps the line's number and its own column. The result pairs each piece with whether
/// it continues the line, which leaves the number's branch target with an earlier piece.
/// Colons at the end of a line mean nothing, so "FOR i=1 TO 3:" opens a loop as it does without one.
let private layOutLine (sourceLine: string) =
    let numberEnd =
        let digits = sourceLine |> Seq.skipWhile Char.IsWhiteSpace |> Seq.takeWhile Char.IsAsciiDigit |> Seq.length
        if digits = 0 then 0 else (sourceLine.Length - sourceLine.TrimStart().Length) + digits
    let line, tokens =
        let tokens = lineTokens sourceLine numberEnd
        match tokens |> Array.tryFindIndexBack (fun (_, token) -> token <> Separator) with
        | Some last when last + 1 < tokens.Length -> sourceLine.Substring(0, fst tokens[last + 1]).TrimEnd(), Array.take (last + 1) tokens
        | _ -> sourceLine, tokens
    let wordAt index =
        if index < tokens.Length then
            match tokens[index] with
            | _, Word word -> word
            | _ -> ""
        else ""
    let isSeparator index = index < tokens.Length && snd tokens[index] = Separator
    let rec skipSeparators index = if isSeparator index then skipSeparators (index + 1) else index
    let rec statementEnd index = if index >= tokens.Length || isSeparator index then index else statementEnd (index + 1)

    // Token ranges [first, next) of the finished pieces, and the first token of the current one.
    let pieces = ResizeArray<int * int>()
    let mutable pieceStart = 0
    let mutable pieceHasCloser = false
    let mutable opened: InlineBlock list = []
    let startPieceAt index =
        if index > pieceStart then pieces.Add(pieceStart, index)
        pieceStart <- index
        pieceHasCloser <- false
        opened <- []
    let pieceIsEmpty index = skipSeparators pieceStart >= index
    let standAlone index =
        // Leading colons go too: the grammar wants the keyword first on its line.
        if pieceIsEmpty index then pieceStart <- index else startPieceAt index
    let closeInline isOpener =
        match opened |> List.tryFindIndex isOpener with
        | Some position ->
            opened <- List.skip (position + 1) opened
            true
        | None -> false
    let closeBlock index isOpener alone =
        if not (closeInline isOpener) then
            if alone || pieceHasCloser || pieceIsEmpty index then standAlone index
            pieceHasCloser <- true

    let mutable index = 0
    let mutable atStatement = true
    while index < tokens.Length do
        match snd tokens[index] with
        | Separator -> atStatement <- true
        | Word "THEN" -> atStatement <- true
        | Word word when atStatement ->
            atStatement <- false
            match word, wordAt (index + 1) with
            | "IF", _ -> opened <- InlineIf false :: opened
            | "ELSE", _ ->
                match opened |> List.tryFindIndex ((=) (InlineIf false)) with
                | Some position ->
                    opened <- InlineIf true :: List.skip (position + 1) opened
                    atStatement <- true
                | None ->
                    standAlone index
                    let next = skipSeparators (index + 1)
                    startPieceAt next
                    index <- next - 1
                    atStatement <- true
            | ("FOR" | "REPEAT" | "REP"), _ ->
                opened <- InlineLoop(if word = "FOR" then "FOR" else "REPEAT") :: opened
            | ("SELECT" | "SEL"), _ -> opened <- InlineSelect :: opened
            | ("DEFINE" | "DEF"), _
            | ("WHEN" | "WHEN_ERROR"), _ ->
                let next = skipSeparators (statementEnd index)
                startPieceAt next
                index <- next - 1
                atStatement <- true
            | "END", "IF" -> closeBlock index (function InlineIf _ -> true | _ -> false) false
            | "END", "FOR" -> closeBlock index ((=) (InlineLoop "FOR")) false
            | "END", ("REPEAT" | "REP") -> closeBlock index ((=) (InlineLoop "REPEAT")) false
            | "END", ("SELECT" | "SEL") -> closeBlock index ((=) InlineSelect) true
            | "END", ("DEFINE" | "DEF" | "WHEN")
            | "END_WHEN", _ -> closeBlock index (fun _ -> false) true
            | _ -> ()
        | _ -> atStatement <- false
        index <- index + 1
    if pieceStart < tokens.Length then pieces.Add(pieceStart, tokens.Length)

    match List.ofSeq pieces with
    | [] -> [ line, false ]
    | [ 0, _ ] -> [ line, false ]
    | pieces ->
        let textOf (first, next) =
            // Colons before the next piece separated it from this one.
            let last = Seq.initInfinite (fun back -> next - 1 - back) |> Seq.find (fun token -> token = first || not (isSeparator token))
            let start = fst tokens[first]
            let finish = if last + 1 < tokens.Length then fst tokens[last + 1] else line.Length
            line.Substring(0, numberEnd) + String.replicate (start - numberEnd) " " + line.Substring(start, finish - start).TrimEnd()
        let isElse (first, next) = next = first + 1 && wordAt first = "ELSE"
        pieces
        |> List.mapi (fun position piece ->
            // An ELSE has no statement to branch to, so a number on it belongs to the one after it.
            textOf piece, position > 1 || (position = 1 && not (isElse pieces.Head)))

type private BlockKind =
    | DefineBlock
    | IfBlock
    | SelectBlock
    | ForBlock
    | RepeatBlock
    | WhenBlock

/// A block statement on a laid-out line: one that opens a block running on to later lines, or an
/// END of a block opened on an earlier line, with the END's character range. A loop with statements after
/// it on its line is no block, but a later END may name it, and an END can be under a short IF.
type private BlockEvent =
    | Opens of BlockKind * name: string
    | OneLineLoop of BlockKind * name: string
    | ClosesInShortIf of BlockKind * name: string * start: int * finish: int
    | Closes of BlockKind * name: string * start: int * finish: int
    | Else of start: int * finish: int

let private numberPrefixLength (line: string) =
    let digits = line |> Seq.skipWhile Char.IsWhiteSpace |> Seq.takeWhile Char.IsAsciiDigit |> Seq.length
    if digits = 0 then 0 else (line.Length - line.TrimStart().Length) + digits

/// The block statements of a laid-out line, in order. A short IF governs the rest of its line, and
/// a loop with statements after it on the line ends there, so their contents are not block
/// statements; an END inside them is left to the grammar.
let private blockEvents (line: string) =
    let tokens = lineTokens line (numberPrefixLength line)
    let wordAt index =
        if index < tokens.Length then
            match snd tokens[index] with
            | Word word -> word
            | _ -> ""
        else ""
    let textEnd next = if next < tokens.Length then fst tokens[next] else line.Length
    // A loop's name as written; names are compared in upper case.
    let nameAt index =
        match wordAt index with
        | "" -> ""
        | word -> line.Substring(fst tokens[index], word.Length)
    // lineTokens gives a remark as an OtherToken, and a name such as remaining as a Word.
    let isRemark (first, _) =
        snd tokens[first] = OtherToken
        && line.Substring(fst tokens[first]).StartsWith("REM", StringComparison.OrdinalIgnoreCase)
    // Statements as token ranges [first, next); a closing remark is no statement.
    let statements =
        let ranges = ResizeArray<int * int>()
        let mutable first = 0
        for index in 0 .. tokens.Length do
            if index = tokens.Length || snd tokens[index] = Separator then
                if index > first then ranges.Add(first, index)
                first <- index + 1
        if ranges.Count > 0 && isRemark ranges[ranges.Count - 1] then ranges.RemoveAt(ranges.Count - 1)
        ranges.ToArray()
    let events = ResizeArray<BlockEvent>()
    let mutable shortLoops: (BlockKind * string) list = []
    let mutable stopped = false
    let isLoop kind name (loopKind, loopName) = loopKind = kind && String.Equals(loopName, name, StringComparison.OrdinalIgnoreCase)
    // The statements that a short IF governs, from the one at a token of statement position: a loop there is a
    // one-line loop, and an END FOR or END REPeat may be of a loop outside the IF.
    let rec underShortIf first next =
        match wordAt first, wordAt (first + 1) with
        | "ELSE", _ -> underShortIf (first + 1) next
        | "IF", _ ->
            match seq { first .. next - 1 } |> Seq.tryFind (fun index -> wordAt index = "THEN") with
            | Some thenAt -> underShortIf (thenAt + 1) next
            | None -> ()
        | ("FOR" | "REPEAT" | "REP") as keyword, _ ->
            let loop = (if keyword = "FOR" then ForBlock else RepeatBlock), nameAt (first + 1)
            events.Add(OneLineLoop loop)
            shortLoops <- loop :: shortLoops
        | "END", ("FOR" | "REPEAT" | "REP" as keyword) ->
            let kind, name = (if keyword = "FOR" then ForBlock else RepeatBlock), nameAt (first + 2)
            match shortLoops |> List.tryFindIndex (isLoop kind name) with
            | Some found -> shortLoops <- List.skip (found + 1) shortLoops
            | None -> if name <> "" then events.Add(ClosesInShortIf(kind, name, fst tokens[first], textEnd next))
        | _ -> ()
    let opens isLast kind name =
        if isLast && shortLoops.IsEmpty then events.Add(Opens(kind, name)) else stopped <- true
    for position in 0 .. statements.Length - 1 do
        if not stopped then
            let first, next = statements[position]
            let isLast = position = statements.Length - 1
            let closes kind name =
                match shortLoops |> List.tryFindIndex (isLoop kind name) with
                | Some found -> shortLoops <- List.skip (found + 1) shortLoops
                | None when shortLoops.IsEmpty -> events.Add(Closes(kind, name, fst tokens[first], textEnd next))
                | None -> stopped <- true
            match wordAt first, wordAt (first + 1) with
            | "IF", _ ->
                let thenAt = seq { first .. next - 1 } |> Seq.tryFind (fun index -> wordAt index = "THEN")
                let statementAfterThen = thenAt |> Option.exists (fun index -> index < next - 1)
                if not isLast || statementAfterThen then
                    underShortIf first next
                    for first, next in Seq.skip (position + 1) statements do underShortIf first next
                opens (isLast && not statementAfterThen) IfBlock ""
            | ("FOR" | "REPEAT" | "REP") as keyword, _ ->
                let kind = if keyword = "FOR" then ForBlock else RepeatBlock
                let name = nameAt (first + 1)
                if isLast then opens true kind name
                else
                    events.Add(OneLineLoop(kind, name))
                    shortLoops <- (kind, name) :: shortLoops
            | ("SELECT" | "SEL"), _ ->
                // SELect ON x=1 TO 9 : ... is a one-line SELect.
                let hasClause = line.Substring(fst tokens[first], textEnd next - fst tokens[first]).Contains '='
                opens (isLast && not hasClause) SelectBlock ""
            | ("DEFINE" | "DEF"), _ -> opens true DefineBlock (nameAt (first + 2))
            | ("WHEN" | "WHEN_ERROR"), _ -> opens true WhenBlock ""
            | "END", "IF" -> closes IfBlock ""
            | "END", ("SELECT" | "SEL") -> closes SelectBlock ""
            | "END", "FOR" -> closes ForBlock (nameAt (first + 2))
            | "END", ("REPEAT" | "REP") -> closes RepeatBlock (nameAt (first + 2))
            | "ELSE", _ when shortLoops.IsEmpty -> events.Add(Else(fst tokens[first], fst tokens[first] + 4))
            | "END", ("DEFINE" | "DEF") -> closes DefineBlock ""
            | "END", "WHEN"
            | "END_WHEN", _ -> closes WhenBlock ""
            | _ -> ()
    List.ofSeq events

/// SuperBASIC runs a program whose ENDs do not match its blocks, and Turbo compiles one with
/// warnings (Parse_key_End and Untangle, P 22842-23058; Close_Structs, P 23466;
/// Last_Struct_Begun_was and Assume_Block, P 23602-23714). The laid-out lines are given the ENDs
/// Turbo assumes, as lines of their own:
/// - an END DEFine, a DEFine or the end of the program closes every block still open in the routine;
/// - an END IF, END SELect or END WHEN closes the blocks opened inside the one it ends, and one
///   with no such block open in the routine is ignored ("Spare END or ELSE ignored.");
/// - an ELSE closes the blocks opened inside its IF, and one with no IF open in the routine is
///   ignored, as is the END IF after it;
/// - an END FOR or END REPeat reached through open IF and SELect blocks is a NEXT; those blocks
///   then end, and the loop is left ("END treated as NEXT.", "EXIT ... assumed."). Through any
///   other block it closes the blocks inside its loop, and with no such loop open it is ignored;
/// - but as on the QL, an END FOR or END REPeat of a loop that is on one line, or one under a short IF,
///   is a NEXT;
/// - a WHEN ERRor with statements after it on its line and no END WHEN ends with that line, as on the QL.
/// The result is the new lines, each with whether it continues its source line and the source line,
/// and a warning for each change that is not what the QL does; none when nothing needed changing.
let private repairBlocks (lines: (string * bool * int) array) (basicLineNumbers: int option array) =
    let output = ResizeArray<string * bool * int>()
    let warnings = ResizeArray<string>()
    let stack = ResizeArray<BlockKind * string * int>()
    let lineName source =
        match basicLineNumbers[source - 1] with
        | Some number -> $"line {number}"
        | None -> $"line {source} of the file"
    let where source column =
        describeSourcePosition { BasicLineNo = basicLineNumbers[source - 1]; EditorLineNo = source; Column = column }
    let endText kind name =
        match kind with
        | DefineBlock -> "END DEFine"
        | IfBlock -> "END IF"
        | SelectBlock -> "END SELect"
        | ForBlock -> $"END FOR {name}"
        | RepeatBlock -> $"END REPeat {name}"
        | WhenBlock -> "END WHEN"
    let opener kind name =
        match kind with
        | DefineBlock -> $"DEFine {name}"
        | IfBlock -> "IF"
        | SelectBlock -> "SELect"
        | ForBlock -> $"FOR {name}"
        | RepeatBlock -> $"REPeat {name}"
        | WhenBlock -> "WHEN"
    let sameName (a: string) (b: string) = String.Equals(a, b, StringComparison.OrdinalIgnoreCase)
    let warn source column (message: string) = warnings.Add($"Warning BlockStructure {where source column}: {message}")
    let floor () =
        let isRoutine index =
            match stack[index] with
            | DefineBlock, _, _ -> true
            | _ -> false
        match Seq.init stack.Count id |> Seq.tryFindBack isRoutine with
        | Some index -> index + 1
        | None -> 0
    let findBack lowest test =
        Seq.init (max 0 (stack.Count - lowest)) (fun offset -> stack.Count - 1 - offset) |> Seq.tryFind (fun index -> test stack[index])
    // Closes the blocks above stack position keep, innermost first, adding their ENDs to into.
    let closeAbove keep (into: ResizeArray<string>) source column =
        while stack.Count > keep do
            let kind, name, openedAt = stack[stack.Count - 1]
            stack.RemoveAt(stack.Count - 1)
            into.Add(endText kind name)
            warn source column $"{endText kind name} assumed for the {opener kind name} at {lineName openedAt}, as Turbo assumes it."
    let emit continues source (text: string) (before: ResizeArray<string>) (after: ResizeArray<string>) =
        let prefix = text.Substring(0, numberPrefixLength text)
        let added (statement: string) = if prefix = "" then statement else prefix + " " + statement
        // The line's own text keeps its number, for GO TO goes there and not to an END that is assumed before it.
        for statement in before do output.Add(added statement, true, source)
        output.Add(text, continues, source)
        for statement in after do output.Add(added statement, true, source)
    let events = lines |> Array.map (fun (text, _, _) -> blockEvents text)
    /// The last piece of the line of a WHEN ERRor that has statements after it there and no END WHEN.
    let endOfOneLineClause index =
        let sourceOf piece = let (_, _, source) = lines[piece] in source
        let last = seq { index .. lines.Length - 1 } |> Seq.takeWhile (fun piece -> sourceOf piece = sourceOf index) |> Seq.last
        let next =
            seq { index + 1 .. lines.Length - 1 }
            |> Seq.collect (fun piece -> events[piece])
            |> Seq.tryFind (function Opens((WhenBlock | DefineBlock), _) | Closes((WhenBlock | DefineBlock), _, _, _) -> true | _ -> false)
        match next with
        | Some(Closes(WhenBlock, _, _, _)) -> None
        | _ when last = index -> None
        | _ -> Some last
    let mutable clauseEnd = None
    let mutable changed = false
    // The one-line loops so far of the main program and of the routine that is open.
    let mainLoops = Collections.Generic.HashSet<BlockKind * string>(HashIdentity.Structural)
    let routineLoops = Collections.Generic.HashSet<BlockKind * string>(HashIdentity.Structural)
    let oneLineLoops () =
        if stack.Exists(fun (kind, _, _) -> kind = DefineBlock) then routineLoops else mainLoops
    for index in 0 .. lines.Length - 1 do
        let text, continues, source = lines[index]
        let before = ResizeArray<string>()
        let after = ResizeArray<string>()
        let mutable current = text
        let replace start finish (replacement: string) =
            current <- current.Substring(0, start) + replacement.PadRight(finish - start) + current.Substring(finish)
        for event in events[index] do
            match event with
            | Opens(WhenBlock, _) when clauseEnd.IsNone && (endOfOneLineClause index).IsSome -> clauseEnd <- endOfOneLineClause index
            | Opens(DefineBlock, name) ->
                match findBack 0 (fun (kind, _, _) -> kind = DefineBlock) with
                | Some routine -> closeAbove routine before source 1
                | None -> ()
                stack.Add(DefineBlock, name, source)
                routineLoops.Clear()
            | OneLineLoop(kind, name) -> oneLineLoops().Add(kind, name.ToUpperInvariant()) |> ignore
            | ClosesInShortIf(_, name, start, finish) ->
                replace start finish $"NEXT {name}"
                changed <- true
            | Opens(kind, name) -> stack.Add(kind, name, source)
            | Closes(DefineBlock, _, start, _) ->
                match findBack 0 (fun (kind, _, _) -> kind = DefineBlock) with
                | Some routine ->
                    closeAbove (routine + 1) before source start
                    stack.RemoveAt routine
                | None -> ()
            | Closes((IfBlock | SelectBlock | WhenBlock) as kind, name, start, finish) ->
                match findBack (floor ()) (fun (blockKind, _, _) -> blockKind = kind) with
                | Some index ->
                    closeAbove (index + 1) before source start
                    stack.RemoveAt index
                | None ->
                    replace start finish ""
                    warn source start $"spare {endText kind name} ignored, as Turbo ignores it."
            | Else(start, finish) ->
                match findBack (floor ()) (fun (blockKind, _, _) -> blockKind = IfBlock) with
                | Some index -> closeAbove (index + 1) before source start
                | None ->
                    replace start finish ""
                    warn source start "spare ELSE ignored, as Turbo ignores it."
            | Closes(kind, name, start, finish) ->
                let lowest = floor ()
                let rec untangle index =
                    if index < lowest then None
                    else
                        match stack[index] with
                        | blockKind, blockName, _ when blockKind = kind && sameName blockName name -> Some index
                        | (IfBlock | SelectBlock), _, _ -> untangle (index - 1)
                        | _ -> None
                match untangle (stack.Count - 1) with
                | Some index when index = stack.Count - 1 -> stack.RemoveAt index
                | Some index ->
                    replace start finish $"NEXT {name}"
                    warn source start $"{endText kind name} inside an unfinished block is taken as NEXT {name}, and the loop is left after that block, as Turbo takes it."
                    closeAbove (index + 1) after source start
                    after.Add($"EXIT {name}")
                    after.Add(endText kind name)
                    stack.RemoveAt index
                | None ->
                    match findBack lowest (fun (blockKind, blockName, _) -> blockKind = kind && sameName blockName name) with
                    | Some index ->
                        closeAbove (index + 1) before source start
                        stack.RemoveAt index
                    | None when oneLineLoops().Contains(kind, name.ToUpperInvariant()) ->
                        replace start finish $"NEXT {name}"
                        changed <- true
                    | None ->
                        replace start finish ""
                        warn source start $"spare {endText kind name} ignored, as Turbo ignores it."
        if clauseEnd = Some index then
            clauseEnd <- None
            after.Add(endText WhenBlock "")
            warn source 1 $"END WHEN assumed at the end of {lineName source}, where a WHEN ERRor on one line ends."
        emit continues source current before after
    // The end of the program closes what is still open, after its last numbered line.
    if stack.Count > 0 then
        let text, _, source =
            lines |> Array.tryFindBack (fun (text, _, _) -> numberPrefixLength text > 0) |> Option.defaultValue lines[lines.Length - 1]
        let atEnd = ResizeArray<string>()
        closeAbove 0 atEnd source 1
        let prefix = text.Substring(0, numberPrefixLength text)
        for statement in atEnd do output.Add((if prefix = "" then statement else prefix + " " + statement), true, source)
    if warnings.Count = 0 && not changed then None else Some(output.ToArray(), List.ofSeq warnings)

/// The order of a program's lines, as indexes, and a warning for each line moved or replaced.
/// QDOS's LOAD enters each line by its number, so a line out of order moves to its place and a
/// later line with a number already used replaces the earlier one. A program with lines that have
/// no number is left as it is.
let private orderLines (sourceLines: string array) (numbers: int option array) =
    let indexes = Array.init sourceLines.Length id
    let lines = indexes |> Array.filter (fun index -> not (String.IsNullOrWhiteSpace sourceLines[index]))
    let ascending =
        lines |> Array.pairwise |> Array.forall (fun (a, b) ->
            match numbers[a], numbers[b] with
            | Some first, Some second -> first < second
            | _ -> true)
    if ascending || lines |> Array.exists (fun index -> numbers[index].IsNone) then indexes, []
    else
        let warnings = ResizeArray<string>()
        let where index = describeSourcePosition { BasicLineNo = numbers[index]; EditorLineNo = index + 1; Column = 0 }
        let mutable highest = None
        for index in lines do
            let number = numbers[index].Value
            match highest with
            | Some (previous: int) when number < previous ->
                warnings.Add($"Warning LineOrder {where index}: line {number} follows line {previous}, so it is moved into number order, as LOAD would move it.")
            | _ -> ()
            highest <- Some(max number (defaultArg highest number))
        let kept =
            lines
            |> Array.groupBy (fun index -> numbers[index].Value)
            |> Array.map (fun (number, same) ->
                for replaced in same[.. same.Length - 2] do
                    warnings.Add($"Warning LineOrder {where replaced}: a later line {number} replaces this one, as LOAD would replace it.")
                number, Array.last same)
            |> Array.sortBy fst
            |> Array.map snd
        // Blank lines, such as the one a final newline leaves, stay at the end.
        let blank = indexes |> Array.filter (fun index -> String.IsNullOrWhiteSpace sourceLines[index])
        Array.append kept blank, List.ofSeq warnings

// Preprocess SSB inputs into numbered source text before handing them to ANTLR.
let private prepareSource (inputFileName: string) : Result<PreparedSource, ParseError> =
    try
        if not (File.Exists(inputFileName)) then
            Result.Error(FileNotFound inputFileName)
        else
            let sourceText = QlCharacterSet.readSourceText inputFileName
            let lines = sourceText.Replace("\r\n", "\n").Split('\n') |> Array.toList
            let kind = Ssb.classifySource lines
            let numberedText =
                (match kind with
                 | Ssb.SourceKind.SuperBasic -> sourceText
                 | Ssb.SourceKind.Ssb -> Ssb.transformFile inputFileName)
                |> applyDebugDirectives
            let sourceLines = numberedText.Replace("\r\n", "\n").Split('\n')
            let basicLineNumber (line: string) =
                let m = Text.RegularExpressions.Regex.Match(line, @"^\s*(\d+)")
                match Int32.TryParse(if m.Success then m.Groups[1].Value else "") with
                | true, number -> Some number
                | _ -> None
            let basicLineNumbers = sourceLines |> Array.map basicLineNumber
            let order, orderWarnings = orderLines sourceLines basicLineNumbers
            let laidOut =
                order
                |> Array.map (fun index -> layOutLine sourceLines[index] |> List.map (fun (text, continues) -> text, continues, index + 1))
                |> Seq.concat
                |> Array.ofSeq
            Ok {
                OriginalPath = inputFileName
                EffectiveText = laidOut |> Seq.map (fun (text, _, _) -> text) |> String.concat "\n"
                ContinuationLines = laidOut |> Seq.indexed |> Seq.choose (fun (index, (_, continues, _)) -> if continues then Some(index + 1) else None) |> Set.ofSeq
                LineMap = laidOut |> Array.map (fun (_, _, source) -> source)
                BasicLineNumbers = basicLineNumbers
                Kind = kind
                Warnings = orderWarnings
            }
    with
    | ex -> Result.Error(ParseError ex.Message)

/// Collects the parser's messages. A message names the BASIC line and, in brackets, the line and
/// column in the file, as the Turbo back end does: "line 20 (2:11): ...". A line with no number
/// keeps ANTLR's form, "line 2:11 ...".
type private CollectingErrorListener(lineMap: int array, basicLineNumbers: int option array) =
    inherit BaseErrorListener()

    let sourceLine line = if line >= 1 && line <= lineMap.Length then lineMap[line - 1] else line
    let basicLine source = if source >= 1 && source <= basicLineNumbers.Length then basicLineNumbers[source - 1] else None

    let mutable errors : string list = []
    
    let isIgnorableEofError (msg: string) =
        let normalized = if isNull msg then String.Empty else msg.Trim()
        normalized = "missing Newline at '<EOF>'"

    member _.Messages = List.rev errors

    override _.SyntaxError(_output, _recognizer, _offendingSymbol, line, charPositionInLine, msg, _e) =
        if not (isIgnorableEofError msg) then
            let source = sourceLine line
            let message =
                match basicLine source with
                | Some number -> $"line {number} ({source}:{charPositionInLine}): {msg}"
                | None -> $"line {source}:{charPositionInLine} {msg}"
            errors <- message :: errors

/// Every remark of a program with its place, for those that ask the compiler for something. The
/// syntax tree leaves out a remark at the end of a line such as FOR i=1 TO 3.
let remarksIn (source: PreparedSource) =
    let lexer = createLexer (AntlrInputStream source.EffectiveText)
    lexer.RemoveErrorListeners()
    [ for token in lexer.GetAllTokens() do
          if token.Type = SBLexer.Comment then
              let line = source.LineMap |> Array.tryItem (token.Line - 1) |> Option.defaultValue token.Line
              let number = source.BasicLineNumbers |> Array.tryItem (line - 1) |> Option.flatten
              token.Text, { BasicLineNo = number; EditorLineNo = line; Column = token.Column } ]

let parsePreparedSource syntaxChecking (preparedSource: PreparedSource) : Result<IParseTree * AntlrInputStream * string list, ParseError> =
    try
        let inputStream = AntlrInputStream(preparedSource.EffectiveText)
        let lexer = createLexer inputStream
        let tokenStream = CommonTokenStream(lexer)
        let parser = SBParser(tokenStream)
        let errorListener = CollectingErrorListener(preparedSource.LineMap, preparedSource.BasicLineNumbers)

        parser.RemoveErrorListeners()
        parser.AddErrorListener(errorListener)

        let parseTree = parser.program()
        let parseMessages = errorListener.Messages

        if syntaxChecking = Rigorous then
            match parseMessages with
            | [] -> Ok(parseTree, inputStream, [])
            | errors -> Result.Error(ParseError(String.concat Environment.NewLine errors))
        else
            Ok(parseTree, inputStream, parseMessages)
    with
    | ex -> Result.Error(ParseError ex.Message)

/// Parses a prepared source. When the parse fails and the program's ENDs do not match its blocks,
/// the ENDs Turbo assumes are put in (repairBlocks) and the program is parsed again; that parse is
/// kept only if it succeeds, so a program that parsed before is never changed.
let private parseWithBlockRepair syntaxChecking (source: PreparedSource) =
    let parsed = parsePreparedSource syntaxChecking source
    let succeeded result =
        match result with
        | Ok(_, _, []) -> true
        | _ -> false
    if succeeded parsed then parsed |> Result.map (fun result -> result, source)
    else
        let lines = source.EffectiveText.Split('\n')
        let pieces = lines |> Array.mapi (fun index text -> text, source.ContinuationLines.Contains(index + 1), source.LineMap[index])
        match repairBlocks pieces source.BasicLineNumbers with
        | Some(repaired, warnings) ->
            let repairedSource =
                { source with
                    EffectiveText = repaired |> Seq.map (fun (text, _, _) -> text) |> String.concat "\n"
                    ContinuationLines = repaired |> Seq.indexed |> Seq.choose (fun (index, (_, continues, _)) -> if continues then Some(index + 1) else None) |> Set.ofSeq
                    LineMap = repaired |> Array.map (fun (_, _, line) -> line)
                    Warnings = source.Warnings @ warnings }
            let reparsed = parsePreparedSource syntaxChecking repairedSource
            if succeeded reparsed then reparsed |> Result.map (fun result -> result, repairedSource)
            else parsed |> Result.map (fun result -> result, source)
        | None -> parsed |> Result.map (fun result -> result, source)

/// Turbo's REFERENCE directive stands before the DEFine it describes (P 15754-15886): it names
/// parameters of the next routine, whatever lines come between. SB keeps the directive with the
/// routine, where one written inside the body already is. Its own line stays for GO TO.
let private moveReferencesIntoRoutines lines =
    let isReference = function ReferenceStmt _ -> true | _ -> false
    let startsRoutine (Line(_, _, stmts)) = stmts |> List.exists (function ProcedureDef _ | FunctionDef _ -> true | _ -> false)
    let rec loop pending acc remaining =
        match remaining with
        | [] -> List.rev acc
        | (Line(pos, number, stmts) as line) :: tail when startsRoutine line ->
            let directives = pending |> List.rev |> List.map (fun (referencePos, stmt) -> Line(referencePos, None, [ stmt ]))
            let mutable unused = directives
            let give body =
                let taken = unused
                unused <- []
                taken @ body
            let described =
                stmts
                |> List.map (function
                    | ProcedureDef(p, name, parameters, body, closing, last) -> ProcedureDef(p, name, parameters, give body, closing, last)
                    | FunctionDef(p, name, parameters, body, closing, last) -> FunctionDef(p, name, parameters, give body, closing, last)
                    | other -> other)
            loop [] (Line(pos, number, described) :: acc) tail
        | (Line(pos, number, stmts) as line) :: tail when List.exists isReference stmts && List.exists startsRoutine tail ->
            let references, others = List.partition isReference stmts
            let pending = (references |> List.map (fun stmt -> pos, stmt) |> List.rev) @ pending
            loop pending (Line(pos, number, others) :: acc) tail
        | line :: tail -> loop pending (line :: acc) tail
    if lines |> List.exists (fun (Line(_, _, stmts)) -> List.exists isReference stmts) then loop [] [] lines else lines

let normalizeAst ast =
    let holdsLoop = List.exists (function ForStmt _ | RepeatStmt _ -> true | _ -> false)
    let routineNames =
        let (Program(_, lines)) = ast
        lines
        |> List.collect (fun (Line(_, _, stmts)) -> stmts)
        |> List.choose (function
            | ProcedureDef(_, name, _, _, _, _)
            | FunctionDef(_, name, _, _, _, _) -> Some(normalizeIdentifier name)
            | _ -> None)
        |> Set.ofList
    // Only a resident routine is told which separators its arguments had.
    let isRoutine name = routineNames.Contains(normalizeIdentifier name)

    // The names the program gives a value or declares: these stay variables wherever they appear.
    let declaredNames =
        let names = Collections.Generic.HashSet<string>()
        let target expr =
            match withoutArgumentSeparator expr with
            | Identifier(_, _, name) | PostfixName(_, _, name, _) -> names.Add(normalizeIdentifier name) |> ignore
            | _ -> ()
        let rec stmt node =
            match node with
            | Assignment(_, lhs, _) -> target lhs
            | ProcedureDef(_, _, parameters, body, _, _)
            | FunctionDef(_, _, parameters, body, _, _) ->
                for name in parameters do names.Add(normalizeIdentifier name) |> ignore
                lines body
            | DimStmt(_, items) -> for name, _ in items do names.Add(normalizeIdentifier name) |> ignore
            | LocalStmt(_, items) -> for name, _ in items do names.Add(normalizeIdentifier name) |> ignore
            | ManifestStmt(_, items) -> for name, _ in items do names.Add(normalizeIdentifier name) |> ignore
            | ReadStmt(_, targets) -> List.iter target targets
            | ForStmt(_, name, _, _, _, _, _, body, _) ->
                names.Add(normalizeIdentifier name) |> ignore
                block body
            | RepeatStmt(_, _, body, _) -> block body
            | IfStmt(_, _, thenBlock, elseBlock) ->
                block thenBlock
                Option.iter block elseBlock
            | SelectStmt(_, _, clauses) -> for SelectClause(_, _, _, body) in clauses do Option.iter block body
            | WhenStmt(_, _, body, _) -> lines body
            | ProcedureCall(_, name, args)
            | ChannelProcedureCall(_, name, _, args)
            | ImplicitChannelProcedureCall(_, name, _, args) when normalizeIdentifier name = "INPUT" -> List.iter target args
            | _ -> ()
        and block body =
            match body with
            | StatementBlock stmts -> List.iter stmt stmts
            | LineBlock body -> lines body
        and lines body = for Line(_, _, stmts) in body do List.iter stmt stmts
        let (Program(_, programLines)) = ast
        lines programLines
        names
    let residentArguments name args =
        match normalizeIdentifier name with
        | "PRINT" | "INPUT" -> args
        | _ ->
            let rec deviceName arg =
                match arg with
                | FollowedBySeparator(inner, separator) -> UnaryExpr(nodeIdOfExpr arg, exprPosition arg, separator, deviceName inner)
                | SliceRange(id, pos, start, finish) -> SliceRange(id, pos, deviceName start, deviceName finish)
                | GroupedExpr(id, pos, inner) -> GroupedExpr(id, pos, deviceName inner)
                | Identifier(_, pos, value) when looksLikeDeviceName value && not (declaredNames.Contains(normalizeIdentifier value)) ->
                    mkStringLiteral pos ("\"" + value + "\"")
                | other -> other
            List.map deviceName args

    let rec normalizeStmt stmt =
        let normalizeBlock = function
            | StatementBlock stmts -> StatementBlock(List.map normalizeStmt stmts)
            | LineBlock lines -> LineBlock(normalizeLines lines)

        match stmt with
        | ProcedureDef(pos, name, parameters, body, closingName, endLine) ->
            ProcedureDef(pos, name, parameters, normalizeLines body, closingName, endLine)
        | FunctionDef(pos, name, parameters, body, closingName, endLine) ->
            FunctionDef(pos, name, parameters, normalizeLines body, closingName, endLine)
        | ForStmt(pos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, body, closingName) ->
            ForStmt(pos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, normalizeBlock body, closingName)
        | RepeatStmt(pos, name, body, closingName) ->
            RepeatStmt(pos, name, normalizeBlock body, closingName)
        | IfStmt(pos, condition, thenBlock, elseBlock) ->
            IfStmt(pos, condition, normalizeBlock thenBlock, elseBlock |> Option.map normalizeBlock)
        | SelectStmt(pos, selector, clauses) ->
            let normalizedClauses =
                clauses
                |> List.map (fun (SelectClause(clausePos, clauseSelector, rangeExpr, body)) ->
                    SelectClause(clausePos, clauseSelector, rangeExpr, body |> Option.map normalizeBlock))
            SelectStmt(pos, selector, normalizedClauses)
        | WhenStmt(pos, condition, body, trapLevel) ->
            WhenStmt(pos, condition, normalizeLines body, trapLevel)
        | ProcedureCall(pos, name, args) when isRoutine name ->
            ProcedureCall(pos, name, routineArguments args)
        // The program's own routine takes a channel number like any other argument: setcol #4, 7.
        | ChannelProcedureCall(pos, name, channel, args) when isRoutine name ->
            ProcedureCall(pos, name, routineArguments (channel :: args))
        | ImplicitChannelProcedureCall(pos, name, channel, args) when isRoutine name ->
            ImplicitChannelProcedureCall(pos, name, withoutArgumentSeparator channel, args |> List.map withoutArgumentSeparator)
        | ProcedureCall(pos, name, args) -> ProcedureCall(pos, name, residentArguments name args)
        | ChannelProcedureCall(pos, name, channel, args) -> ChannelProcedureCall(pos, name, channel, residentArguments name args)
        | ImplicitChannelProcedureCall(pos, name, channel, args) ->
            ImplicitChannelProcedureCall(pos, name, channel, residentArguments name args)
        | other -> other

    and normalizeLine (Line(pos, lineNumber, stmts)) =
        Line(pos, lineNumber, List.map normalizeStmt stmts)

    // A loop with statements after it on its line repeats those, and a later NEXT finds it finished. But of
    // two such loops on a line, only the inner one ends there on the QL: the other goes on to its NEXT.
    and tryExtractFlatLoop stmts =
        match List.tryLast stmts with
        | Some(ForStmt(pos, name, _, _, _, _, _, StatementBlock inlineStmts, _) as stmt)
        | Some(RepeatStmt(pos, name, StatementBlock inlineStmts, _) as stmt) when holdsLoop inlineStmts ->
            Some(pos, name, inlineStmts, List.take (stmts.Length - 1) stmts, stmt)
        | _ -> None

    /// The statements of a line before and after the NEXT of a loop.
    and tryMatchClosingNext loopName stmts =
        let closes stmt =
            match stmt with
            | NextStmt(_, nextName) -> String.IsNullOrWhiteSpace nextName || normalizeIdentifier nextName = normalizeIdentifier loopName
            | _ -> false
        match List.tryFindIndex closes stmts with
        | Some index -> Some(List.take index stmts, List.skip (index + 1) stmts)
        | None -> None

    /// Whether a line has a statement of one of two kinds about a loop in it: a NEXT outside other loops of that
    /// name, or another loop of that name.
    and mentionsLoop asNext loopName (Line(_, _, stmts)) =
        let isLoop name = normalizeIdentifier name = normalizeIdentifier loopName
        let rec inBlock block =
            match block with
            | StatementBlock stmts -> List.exists inStmt stmts
            | LineBlock lines -> List.exists (mentionsLoop asNext loopName) lines
        and inStmt stmt =
            match stmt with
            | NextStmt(_, name) -> asNext && isLoop name
            | ForStmt(_, name, _, _, _, _, _, body, _)
            | RepeatStmt(_, name, body, _) -> if isLoop name then not asNext else inBlock body
            | IfStmt(_, _, thenBlock, elseBlock) -> inBlock thenBlock || Option.exists inBlock elseBlock
            | SelectStmt(_, _, clauses) -> clauses |> List.exists (fun (SelectClause(_, _, _, body)) -> Option.exists inBlock body)
            | _ -> false
        List.exists inStmt stmts

    /// The rest of the body of a loop that goes on to its NEXT, and the lines after it. There can be more than
    /// one: when there is no further pass, the program goes on after the NEXT.
    and tryTakeToLastNext loopName lines =
        let endsSearch (Line(_, _, stmts) as line) =
            stmts |> List.exists (function ProcedureDef _ | FunctionDef _ -> true | _ -> false) || mentionsLoop false loopName line
        let candidates = lines |> List.takeWhile (endsSearch >> not)
        candidates
        |> List.tryFindIndexBack (mentionsLoop true loopName)
        |> Option.map (fun last ->
            let (Line(pos, lineNumber, stmts)) = candidates[last]
            let before, after = List.take last lines, List.skip (last + 1) lines
            match List.tryFindIndexBack (function NextStmt(_, name) -> normalizeIdentifier name = normalizeIdentifier loopName | _ -> false) stmts with
            | Some index ->
                // A GO TO the line of the NEXT goes to the end of the loop's body.
                let trailing = List.skip (index + 1) stmts
                before @ [ Line(pos, lineNumber, List.take index stmts) ],
                (if trailing.IsEmpty then after else Line(pos, None, trailing) :: after)
            | None ->
                // The NEXT is inside another block, and the end of that block leaves the loop.
                before @ [ candidates[last]; Line(pos, None, [ ExitStmt(pos, loopName) ]) ], after)

    and withLines body stmt =
        match stmt with
        | ForStmt(pos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, _, closingName) ->
            ForStmt(pos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, LineBlock body, closingName)
        | RepeatStmt(pos, name, _, closingName) -> RepeatStmt(pos, name, LineBlock body, closingName)
        | other -> other

    /// Whether a FOR can have no value at all to go through.
    and canBeEmpty stmt =
        let isRange item = match item with SliceRange _ | BinaryExpr(_, _, _, SliceRange _, _) -> true | _ -> false
        // A bound like $FF is not read here, and the loop is then taken as one that can be empty.
        let number (text: string) =
            match Double.TryParse(text, Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture) with
            | true, value -> Some value
            | _ -> None
        match stmt with
        | ForStmt(_, _, [], NumberLiteral(_, _, first), NumberLiteral(_, _, last), _, None, _, _) when Option.isSome (number first) && Option.isSome (number last) ->
            number first > number last
        | ForStmt(_, _, [], _, _, laterItems, _, _, _) -> List.forall isRange laterItems
        | _ -> false

    /// A loop that goes on to its NEXT after a line it shares with another loop. When it has no pass at all, the QL
    /// skips only that line and runs the lines up to the NEXT once, which then finds the loop finished.
    and withLinesOfEmptyLoop pos linesAfter loopStmt =
        let isEmptyLine (Line(_, _, stmts)) = stmts |> List.forall (function Remark _ -> true | _ -> false)
        match linesAfter |> List.tryPick (fun (Line(_, number, _)) -> number), loopStmt with
        | Some target, ForStmt(_, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, LineBlock body, closingName)
            when canBeEmpty loopStmt && not (List.forall isEmptyLine linesAfter) ->
            let number text = NumberLiteral(freshNodeId (), pos, text)
            let hadPass () = Identifier(freshNodeId (), pos, $"for_{target}_had_pass%%")
            let setPass value = Assignment(pos, hadPass (), number value)
            let loop =
                ForStmt(pos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr,
                        LineBlock(Line(pos, None, [ setPass "1" ]) :: body), closingName)
            let runLines = StatementBlock [ setPass "1"; GotoStmt(pos, number (string target)) ]
            [ setPass "0"; loop; IfStmt(pos, BinaryExpr(freshNodeId (), pos, "=", hadPass (), number "0"), runLines, None) ]
        | _ -> [ loopStmt ]

    and normalizeLines lines =
        let rec consumeFlatLoop loopName depth collected remaining =
            match remaining with
            | [] -> None
            | (Line(_, _, stmts) as line) :: tail ->
                match tryMatchClosingNext loopName stmts with
                | Some(leadingStmts, trailingStmts) when depth = 0 ->
                    // A GO TO the line of the NEXT goes to the end of the loop's body.
                    let (Line(pos, lineNumber, _)) = line
                    let remainingLines = if trailingStmts.IsEmpty then tail else Line(pos, None, trailingStmts) :: tail
                    Some(List.rev (Line(pos, lineNumber, leadingStmts) :: collected), remainingLines)
                | _ ->
                    let nextDepth =
                        match tryExtractFlatLoop stmts, stmts with
                        | Some _, _ -> depth + 1
                        | None, NextStmt _ :: _ when depth > 0 -> depth - 1
                        | _ -> depth
                    consumeFlatLoop loopName nextDepth (line :: collected) tail

        let rec loop acc remaining =
            match remaining with
            | [] -> List.rev acc
            | (Line(linePos, lineNumber, stmts) as line) :: tail ->
                match tryExtractFlatLoop stmts with
                | Some(loopPos, name, inlineStmts, leadingStmts, loopStmt) ->
                    match tryTakeToLastNext name tail |> Option.orElseWith (fun () -> consumeFlatLoop name 0 [] tail) with
                    | Some(bodyLines, rest) ->
                        // An inner loop on the line may have its own NEXT later, too.
                        let body = normalizeLines (Line(loopPos, None, inlineStmts) :: bodyLines)
                        let normalizedLoop = loopStmt |> withLines [] |> normalizeStmt |> withLines body |> withLinesOfEmptyLoop loopPos bodyLines
                        loop (Line(linePos, lineNumber, List.map normalizeStmt leadingStmts @ normalizedLoop) :: acc) rest
                    | None ->
                        loop (normalizeLine line :: acc) tail
                | None ->
                    loop (normalizeLine line :: acc) tail

        loop [] lines

    match ast with
    | Program(pos, lines) -> Program(pos, normalizeLines (moveReferencesIntoRoutines lines))

let private processAst lineMap continuations ((tree: IParseTree), _inputStream) verbose : Ast =
    // The parser visitor returns a list, but the grammar is rooted at a single
    // Program node, so the pipeline extracts the first AST root.
    let astNodes = convertTreeWithLineMap lineMap continuations tree
    let astRoot = normalizeAst (List.head astNodes)
    if verbose then Console.WriteLine(prettyPrintAst astRoot)
    astRoot

let processToAST input verbose = processAst [||] Set.empty input verbose

// In relaxed mode a parse with syntax errors still gets here, as the tree ANTLR built while recovering.
// The visitor assumes a well-formed tree, so when it fails on a recovered one, the parser's messages are
// the real explanation: report them as a parse error instead of crashing. A failure on a clean parse is
// a visitor bug and is left to surface.
let private processRecoveredParseToAST (source: PreparedSource) (parseWarnings: string list) (tree, inputStream) verbose =
    try
        Ok(processAst source.LineMap source.ContinuationLines (tree, inputStream) verbose)
    with ex when not parseWarnings.IsEmpty ->
        let details = parseWarnings @ [ $"The program could not be read after these syntax errors: {ex.Message}" ]
        Result.Error(ParseError(String.concat Environment.NewLine details))

let private validateLineSequence ast =
    let rec collectNestedLines contextName stmts =
        stmts
        |> List.collect (function
            | ProcedureDef(_, name, _, body, _, _)
            | FunctionDef(_, name, _, body, _, _) ->
                collectLines $"routine '{name}'" body
            | _ -> [])

    and collectLines contextName lines =
        lines
        |> List.collect (fun (Line(pos, lineNumber, stmts)) ->
            let currentEntry =
                match lineNumber with
                | Some value -> [ value, pos, contextName ]
                | None -> []

            currentEntry @ collectNestedLines contextName stmts)

    match ast with
    | Program(_, lines) ->
        let numberedLines = collectLines "program" lines

        let rec loop previous errors remaining =
            match remaining with
            | [] -> List.rev errors
            | (current, pos, contextName) :: tail ->
                let nextErrors =
                    match previous with
                    | Some(prevNumber, _, _) when current <= prevNumber ->
                        $"line {current} ({pos.EditorLineNo}:{pos.Column}): Out-of-sequence line number {current} after {prevNumber} in {contextName}" :: errors
                    | _ -> errors
                loop (Some(current, pos, contextName)) nextErrors tail

        loop None [] numberedLines

// Semantic analysis is modeled as a state pipeline so symbol-table mutations stay explicit.
let private semanticAnalysisState extensions : State<ProcessingState, ProcessingState> =
    monad {
        let! currentState = State.get
        let prePopulatedState = prePopulateSymbolTable currentState
        let stateWithExtensions =
            (prePopulatedState, ExtensionNames.usedBy extensions currentState.Ast)
            ||> Set.fold (fun state name ->
                { state with SymTab = addSymbolToNamedScope Skip (BuiltIns.extensionSymbol name) globalScope state.SymTab })
        do! State.put stateWithExtensions
        do! addToTable Overwrite currentState.Ast currentState
        let! stateWithSymbols = State.get
        // With --extensions=*, each name taken as a toolkit keyword that SB does not know and the
        // user did not name gets a warning where it is first used, as it may be a misspelling. So
        // does each name left as a variable, because it is passed to routines, that could be a function.
        let unnamed (name, _) = not (ExtensionNames.toolkitNames.Contains name || extensions.Contains name)
        let assumed, possibleFunctions =
            if extensions |> Set.contains ExtensionNames.anyUndefined then
                ExtensionNames.undefinedIn currentState.Ast |> List.filter unnamed,
                ExtensionNames.possibleFunctionsIn currentState.Ast |> List.filter unnamed
            else
                [], []
        let warnAssumed state =
            let state =
                (state, assumed)
                ||> List.fold (fun state (name, position) ->
                    appendWarning SemanticDiagnosticCode.AssumedToolkitKeyword (Some name) (Some position)
                        $"'{name}' is not defined in the program, so it is taken as a toolkit keyword (--extensions=*)" state)
            (state, possibleFunctions)
            ||> List.fold (fun state (name, position) ->
                appendWarning SemanticDiagnosticCode.AssumedVariable (Some name) (Some position)
                    $"'{name}' is never set here but is passed to routines, so it is taken as a variable they may set. If it is a toolkit function, name it with --extensions" state)
        let finalState = fillImplicitTypesAndModifyNamesInState stateWithSymbols
        do! State.put finalState
        return warnAssumed stateWithSymbols
    }

/// Analyses a program; extensions are the keywords of resident toolkits it may call, besides
/// those ExtensionNames knows.
let runSemanticAnalysisWithExtensions extensions (astRoot: Ast) =
    let normalizedAst = normalizeAst astRoot
    let initialState =
        { Ast = normalizedAst
          SymTab = emptySymbolTable
          CurrentScope = globalScope
          InParameterList = false
          ImplicitTyping = Map.empty
          Facts = []
          ExpressionFacts = []
          Diagnostics = []
          Errors = []
          ExprTypes = Map.empty
          TargetTypes = Map.empty
          ResolvedSymbols = Map.empty
          RoutineSymbols = Map.empty
          ParameterSymbols = Map.empty
          ActiveLoops = []
          InClause = false
          WholeArrayArguments = Set.empty }

    let (finalState: ProcessingState, _) = State.run (semanticAnalysisState extensions) initialState
    finalState

let runSemanticAnalysis astRoot =
    runSemanticAnalysisWithExtensions Set.empty astRoot

let runHirLowering (state: ProcessingState) =
    lowerToHir state
    |> Result.mapError (List.map (fun error ->
        { Message = error.Message
          Scope = error.Scope
          Position = error.Position }))

let generateCSharpFromHir state className =
    runHirLowering state
    |> Result.map (HirCSharpBackend.generateCSharpFromHir className)

let generateCSharpFromLoweredHir className hirProgram =
    HirCSharpBackend.generateCSharpFromHir className hirProgram

let generateCFromLoweredHir programName hirProgram =
    HirCBackend.generateCFromHir programName hirProgram

/// Turbo IR options from semantic analysis: the global IMPLICIT rule and MANIFEST values, which
/// Turbo storage types and constant folding need but HIR does not carry.
let turboIrOptionsFromState (state: ProcessingState) =
    let rule = state.ImplicitTyping |> Map.tryFind globalScope

    let manifestValue (valueText: string) =
        match Int32.TryParse(valueText, Globalization.NumberStyles.Integer, Globalization.CultureInfo.InvariantCulture) with
        | true, value -> Some(HIR.ConstInt value)
        | _ ->
            match Double.TryParse(valueText, Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture) with
            | true, _ -> SBRuntime.RuntimeValues.tryParseNumber valueText |> Option.map HIR.ConstFloat
            | _ -> None

    let manifests =
        match Map.tryFind globalScope state.SymTab with
        | Some scope ->
            scope.Symbols
            |> Map.toList
            |> List.choose (fun (name, symbol) ->
                match symbol with
                | ConstantSym constant ->
                    constant.ValueText
                    |> Option.bind manifestValue
                    |> Option.map (fun value -> normalizeIdentifier name, value)
                | _ -> None)
            |> Map.ofList
        | None -> Map.empty

    { HirTurboIrBackend.defaultOptions with
        ImplicitIntegers = rule |> Option.map _.Integers |> Option.defaultValue Set.empty
        ImplicitReals = rule |> Option.map _.Reals |> Option.defaultValue Set.empty
        ImplicitStrings = rule |> Option.map _.Strings |> Option.defaultValue Set.empty
        ManifestConstants = manifests }

/// Turbo IR from lowered HIR, with the backend options derived from the program and then
/// adjusted by configure (the CLI's --turbo-arguments, for example).
let generateTurboIrWithTarget configure optimization nativeRegions (state: ProcessingState) hirProgram =
    let target = configure (turboIrOptionsFromState state)
    match HirTurboOptimizer.optimize optimization target hirProgram with
    | Result.Error errors -> Result.Error errors
    | Result.Ok optimized ->
        let analysis =
            if nativeRegions || optimization.DumpPrefix.IsSome then Some(HirAnalysis.analyze target optimized)
            else None
        match optimization.DumpPrefix with
        | Some prefix ->
            let directory = Path.GetDirectoryName(Path.GetFullPath prefix)
            Directory.CreateDirectory directory |> ignore
            File.WriteAllText(prefix + ".before.hir", HIRPrettyPrinter.prettyPrintHir hirProgram)
            File.WriteAllText(prefix + ".after.hir", HIRPrettyPrinter.prettyPrintHir optimized)
            analysis |> Option.iter (fun facts -> File.WriteAllText(prefix + ".analysis.txt", HirAnalysis.format facts))
        | None -> ()
        let target =
            match nativeRegions,analysis with
            | true,Some facts -> {target with SafeIntegerExpressions=facts.SafeIntegerExpressions;SafeArrayAccesses=facts.SafeArrayAccesses;OneDimensionalIntegerAccesses=facts.OneDimensionalIntegerAccesses;TwoDimensionalIntegerAccesses=facts.TwoDimensionalIntegerAccesses;CertifiedNativeForLoops=facts.CertifiedNativeForLoops;CertifiedMemoryForLoops=facts.CertifiedMemoryForLoops;AllocatedStringSites=facts.AllocatedStringSites}
            | _ -> target
        HirTurboIrBackend.generateTurboIrFromHir target optimized
        |> Result.bind (TurboNativeTemplateLoops.select nativeRegions)
        |> Result.bind (TurboNativeRegions.select nativeRegions)
        |> Result.bind (TurboNativeStringOperands.select nativeRegions)
        |> Result.bind (TurboNativeRomMaths.select nativeRegions)

let generateTurboIrFromLoweredHirWithNativeRegions optimization nativeRegions state hirProgram =
    generateTurboIrWithTarget id optimization nativeRegions state hirProgram

// Keep the existing programmatic entry points byte compatible. The CLI passes
// the independent native-region setting explicitly through the new entry point.
let generateTurboIrFromLoweredHirWithOptions optimization state hirProgram =
    generateTurboIrFromLoweredHirWithNativeRegions optimization false state hirProgram

let generateTurboIrFromLoweredHir state hirProgram =
    generateTurboIrFromLoweredHirWithOptions HirTurboOptimizer.defaultOptions state hirProgram

/// A Turbo task name from an output file name: its printable ASCII stem, at most 12 characters.
let turboTaskName (outputFileName: string) =
    let stem =
        Path.GetFileNameWithoutExtension(outputFileName)
        |> String.filter (fun ch -> ch >= ' ' && ch <= '~')
    if stem.Length > 12 then stem.Substring(0, 12) else stem

/// The Turbo IR stream and the QDOS executable Turbo's code generator makes from it.
let generateTurboExecutableWithTarget configure optimization nativeRegions registerAllocation (state: ProcessingState) (taskName: string) hirProgram =
    match generateTurboIrWithTarget configure optimization nativeRegions state hirProgram with
    | Result.Error errors -> Result.Error errors
    | Result.Ok ir ->
        let intercom = HirTurboIrBackend.intercomDirectives hirProgram
        let options =
            { TurboCodegen.defaultCodegenOptions with
                TaskName = taskName
                DataspaceKiB = intercom.DataspaceKiB |> Option.defaultValue TurboCodegen.defaultCodegenOptions.DataspaceKiB
                StackSize = intercom.StackSize
                LocalRegisterAllocation = nativeRegions && registerAllocation; NativeIntegerForLoops = nativeRegions && registerAllocation; NativeForLoopProofs=ir.NativeForLoopProofs
                CorrectLibrary = true }
        match TurboCodegen.generateFromIr options ir.Bytes with
        | Result.Ok executable ->
            match optimization.DumpPrefix with
            | Some prefix ->
                let text=(executable.NativeAllocation |> Option.map TurboNativeIr.format |> Option.defaultValue "Local register allocation disabled.\n") +
                         (executable.NativeLoops |> Option.map TurboNativeLoops.format |> Option.defaultValue "Native integer FOR loops disabled.\n") +
                         (executable.NativeConditions |> Option.map TurboNativeConditions.format |> Option.defaultValue "Fused native conditions disabled.\n")
                File.WriteAllText(prefix + ".native-ir.txt",text + TurboNativeTemplateLoops.format ir.Items + TurboNativeStringOperands.format ir.Items + TurboNativeRomMaths.format ir.Items)
            | None -> ()
            Result.Ok(ir, executable)
        | Result.Error errors -> Result.Error errors

let generateTurboExecutableFromLoweredHirWithRegisterAllocation optimization nativeRegions registerAllocation state taskName hirProgram =
    generateTurboExecutableWithTarget id optimization nativeRegions registerAllocation state taskName hirProgram

let generateTurboExecutableFromLoweredHirWithNativeRegions optimization nativeRegions state taskName hirProgram =
    generateTurboExecutableFromLoweredHirWithRegisterAllocation optimization nativeRegions false state taskName hirProgram

let generateTurboExecutableFromLoweredHirWithOptions optimization state taskName hirProgram =
    generateTurboExecutableFromLoweredHirWithNativeRegions optimization false state taskName hirProgram

let generateTurboExecutableFromLoweredHir state taskName hirProgram =
    generateTurboExecutableFromLoweredHirWithOptions HirTurboOptimizer.defaultOptions state taskName hirProgram

let private formatHirLoweringErrorForRuntime (error: HirLoweringError) =
    let location =
        match error.Position with
        | Some pos -> $" at {describeSourcePosition pos}"
        | None -> String.Empty

    $"[{error.Scope}] {error.Message}{location}"

let private sanitizeManagedAssemblyName (value: string) =
    let chars =
        value
        |> Seq.map (fun ch -> if Char.IsLetterOrDigit ch || ch = '_' then ch else '_')
        |> Seq.toArray
        |> System.String

    if String.IsNullOrWhiteSpace chars then "GeneratedProgram"
    elif Char.IsDigit chars[0] then "_" + chars
    else chars

let private runProcess (fileName: string) (arguments: string list) (workingDirectory: string) =
    let startInfo = ProcessStartInfo()
    startInfo.FileName <- fileName
    startInfo.WorkingDirectory <- workingDirectory
    startInfo.RedirectStandardOutput <- true
    startInfo.RedirectStandardError <- true
    startInfo.UseShellExecute <- false

    arguments |> List.iter startInfo.ArgumentList.Add

    use childProcess = new Process()
    childProcess.StartInfo <- startInfo

    let output = Text.StringBuilder()
    let errors = Text.StringBuilder()

    childProcess.OutputDataReceived.Add(fun args ->
        if not (isNull args.Data) then
            output.AppendLine(args.Data) |> ignore)

    childProcess.ErrorDataReceived.Add(fun args ->
        if not (isNull args.Data) then
            errors.AppendLine(args.Data) |> ignore)

    if not (childProcess.Start()) then
        Result.Error $"Failed to start process '{fileName}'."
    else
        childProcess.BeginOutputReadLine()
        childProcess.BeginErrorReadLine()
        childProcess.WaitForExit()

        let stdout = output.ToString().Trim()
        let stderr = errors.ToString().Trim()

        if childProcess.ExitCode = 0 then
            Result.Ok stdout
        else
            let details =
                [ if not (String.IsNullOrWhiteSpace stdout) then yield stdout
                  if not (String.IsNullOrWhiteSpace stderr) then yield stderr ]
                |> String.concat Environment.NewLine

            Result.Error $"Process '{fileName}' failed with exit code {childProcess.ExitCode}.{if String.IsNullOrWhiteSpace details then String.Empty else Environment.NewLine + details}"

let generateDotNetExeFromLoweredHir appName outputPath hirProgram =
    let outputFullPath = Path.GetFullPath(outputPath)
    let outputDirectory =
        match Path.GetDirectoryName(outputFullPath) with
        | null
        | "" -> Directory.GetCurrentDirectory()
        | directory -> directory

    let requestedBaseName = Path.GetFileNameWithoutExtension(outputFullPath)
    let assemblyName = sanitizeManagedAssemblyName requestedBaseName
    let className =
        if String.IsNullOrWhiteSpace appName then assemblyName else sanitizeManagedAssemblyName appName

    let generatedSource = HirCSharpBackend.generateCSharpFromHir className hirProgram
    let tempDirectory = Path.Combine(Path.GetTempPath(), "sb-dotnetexe", Guid.NewGuid().ToString("N"))
    let publishDirectory = Path.Combine(tempDirectory, "publish")
    let projectPath = Path.Combine(tempDirectory, $"{assemblyName}.csproj")
    let sourcePath = Path.Combine(tempDirectory, "Program.cs")
    let runtimePath = Path.Combine(tempDirectory, HirCSharpBackend.cSharpRuntimeFileName)
    let sbruntimeAssemblyPath = Path.Combine(AppContext.BaseDirectory, "SBRuntime.dll")
    let fsharpCoreAssemblyPath = typeof<Microsoft.FSharp.Core.Unit>.Assembly.Location
    let runtimeIdentifier = RuntimeInformation.RuntimeIdentifier

    let projectText =
        $"""<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net10.0</TargetFramework>
    <ImplicitUsings>disable</ImplicitUsings>
    <Nullable>enable</Nullable>
    <AssemblyName>{assemblyName}</AssemblyName>
    <RootNamespace>{assemblyName}</RootNamespace>
    <PublishSingleFile>true</PublishSingleFile>
    <SelfContained>true</SelfContained>
    <DebugType>none</DebugType>
    <DebugSymbols>false</DebugSymbols>
    <EnableCompressionInSingleFile>true</EnableCompressionInSingleFile>
  </PropertyGroup>
  <ItemGroup>
    <Reference Include="SBRuntime">
      <HintPath>{sbruntimeAssemblyPath}</HintPath>
      <Private>true</Private>
    </Reference>
    <Reference Include="FSharp.Core">
      <HintPath>{fsharpCoreAssemblyPath}</HintPath>
      <Private>true</Private>
    </Reference>
  </ItemGroup>
</Project>
"""

    try
        monad' {
            Directory.CreateDirectory(tempDirectory) |> ignore
            Directory.CreateDirectory(outputDirectory) |> ignore
            File.WriteAllText(projectPath, projectText)
            File.WriteAllText(sourcePath, generatedSource)
            File.Copy(
                Path.Combine(AppContext.BaseDirectory, "CSharpRuntime", HirCSharpBackend.cSharpRuntimeFileName),
                runtimePath,
                true)

            let! _ =
                runProcess
                    "dotnet"
                    [ "publish"
                      projectPath
                      "-c"
                      "Release"
                      "-r"
                      runtimeIdentifier
                      "-o"
                      publishDirectory
                      "--nologo" ]
                    tempDirectory
            let publishedExe = Path.Combine(publishDirectory, $"{assemblyName}.exe")

            if not (File.Exists(publishedExe)) then
                return! Result.Error $"dotnet publish completed but did not produce '{publishedExe}'."
            else
                File.Copy(publishedExe, outputFullPath, true)
                return outputFullPath
        }
    finally
        if Directory.Exists(tempDirectory) then
            Directory.Delete(tempDirectory, true)

let generateAstOutput (config: Configuration) (ast: Ast) =
    File.Delete config.OutputFile
    use writer = new StreamWriter(config.OutputFile)
    writer.WriteLine(prettyPrintAst ast)

let logDiagnostics (config: Configuration) (parseTree, _) (ast: Ast) =
    if config.Verbose then
        Console.WriteLine("ANTLR Parse Tree:")
        Console.WriteLine(parseTree.ToString())
        Console.WriteLine("\nInitial AST:")
        prettyPrintAst ast
        |> fun text -> text.Replace("\n", Environment.NewLine + "  ")
        |> printf "%s%s" "  "
        Console.WriteLine("\nTransformed AST:")

let private parseSourceFile settings =
    monad' {
        let! prepared = prepareSource settings.InputFileName
        let! (parseTree, inputStream, parseWarnings), preparedSource =
            parseWithBlockRepair settings.SyntaxChecking prepared
        if parseWarnings.IsEmpty then
            for warning in preparedSource.Warnings do Console.Error.WriteLine warning

        if settings.Verbose then
            if preparedSource.Kind = Ssb.SourceKind.Ssb then
                Console.WriteLine("Preprocessed SuperBASIC:")
                Console.WriteLine(preparedSource.EffectiveText)
            printfn $"Parsing succeeded. Source kind: %A{preparedSource.Kind}"

        let! ast = processRecoveredParseToAST preparedSource parseWarnings (parseTree, inputStream) settings.Verbose
        match validateLineSequence ast with
        | [] -> return (parseTree, preparedSource, ast), parseWarnings
        // A tree recovered from syntax errors can have line numbers out of order because of them,
        // so only the syntax errors are reported then.
        | errors ->
            let reported = if parseWarnings.IsEmpty then errors else parseWarnings
            return! Result.Error(ParseError(String.concat Environment.NewLine reported))
    }

/// Parses a source file. With relaxed syntax checking, a program with lines that SB cannot read still
/// gives the tree built while recovering from them, and each is logged as a warning. That tree may
/// lack statements or misplace them, so it is for looking at: see loadProgramFromInput.
let loadAstFromInput settings =
    parseSourceFile settings
    |> Result.map (fun (parsed, warnings) ->
        for (warning: string) in warnings do
            settings.Logger.Warning("Parser recovery warning: {Warning}", warning)
        parsed)

/// Parses a source file that is to be compiled or run: any line that SB cannot read is an error,
/// whatever the syntax-checking setting, since the rest would be a different program.
let loadProgramFromInput settings =
    parseSourceFile settings
    |> Result.bind (fun (parsed, warnings) ->
        match warnings with
        | [] -> Ok parsed
        | _ -> Result.Error(ParseError(String.concat Environment.NewLine warnings)))

let lowerAstForRuntime (ast: Ast) =
    let state = runSemanticAnalysis ast

    if not state.Errors.IsEmpty then
        let messages =
            if state.Diagnostics.IsEmpty then
                state.Errors
            else
                state.Diagnostics |> List.map formatDiagnostic

        Result.Error(String.concat Environment.NewLine messages)
    else
        runHirLowering state
        |> Result.mapError (fun errors ->
            errors
            |> List.map formatHirLoweringErrorForRuntime
            |> String.concat Environment.NewLine)

let mergeRuntimeAst currentAst incomingAst =
    let mergeLines currentLines incomingLines =
        let incomingByLine =
            incomingLines
            |> List.choose (fun (Line(_, lineNumber, _) as line) -> lineNumber |> Option.map (fun value -> value, line))
            |> Map.ofList

        let mergedExisting =
            currentLines
            |> List.choose (fun (Line(_, lineNumber, _) as line) ->
                match lineNumber with
                | Some value ->
                    match incomingByLine.TryFind value with
                    | Some replacement -> Some replacement
                    | None -> Some line
                | None -> Some line)

        let existingNumbered =
            currentLines
            |> List.choose (fun (Line(_, lineNumber, _)) -> lineNumber)
            |> Set.ofList

        let appendedIncoming =
            incomingLines
            |> List.choose (fun (Line(_, lineNumber, _) as line) ->
                match lineNumber with
                | Some value when not (existingNumbered.Contains value) -> Some(value, line)
                | _ -> None)
            |> List.sortBy fst
            |> List.map snd

        mergedExisting @ appendedIncoming

    match currentAst, incomingAst with
    | Program(pos, currentLines), Program(_, incomingLines) -> Program(pos, mergeLines currentLines incomingLines)

let loadRuntimeProgram syntaxChecking verbose logger inputFileName : Result<RuntimeLoadedProgram, string> =
    let settings =
        { InputFileName = inputFileName
          OutputFileName = String.Empty
          Verbose = verbose
          Backend = "interpret"
          RuntimeHost = "console"
          ExecutionThrottleEnabled = false
          ExecutionThrottleTargetStatementsPerSecond = 10000
          ExecutionThrottleMaxRunAheadMilliseconds = 2
          SyntaxChecking = syntaxChecking
          TurboHirOptimization = HirTurboOptimizer.defaultOptions
          TurboNativeRegions = true
          TurboLocalRegisterAllocation = true
          TurboArguments = false
          Extensions = Set.empty
          AppName = "SB"
          Logger = logger }

    monad' {
        let! (_, _, ast) =
            loadProgramFromInput settings
            |> Result.mapError (function
                | FileNotFound path -> $"File '{path}' not found."
                | ParseError message -> message)
        let! hir = lowerAstForRuntime ast
        return { Ast = ast; Hir = hir }
    }
