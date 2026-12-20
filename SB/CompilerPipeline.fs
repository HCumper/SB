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

type HirLoweringError = {
    Message: string
    Scope: string
    Position: SourcePosition option
}

type PreparedSource = {
    OriginalPath: string
    EffectiveText: string
    ContinuationLines: Set<int>
    Kind: Ssb.SourceKind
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

let getSettings argv : RuntimeSettings =
    let configSettings = buildConfig ()
    let mutable turboNativeRegions = configSettings.GetValue<bool>("AppSettings:TurboNativeRegions", true)
    let mutable turboLocalRegisterAllocation = configSettings.GetValue<bool>("AppSettings:TurboLocalRegisterAllocation", true)
    let mutable turboArguments = configSettings.GetValue<bool>("AppSettings:TurboArguments", false)
    let mutable extensions = ExtensionNames.parse (configSettings.GetValue<string>("AppSettings:Extensions", ""))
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
                extensions <- Set.union extensions (ExtensionNames.parse (arg.Substring("--extensions=".Length)))
                false
            | arg when arg.StartsWith("--dump-hir=", StringComparison.Ordinal) ->
                let prefix = arg.Substring("--dump-hir=".Length)
                if String.IsNullOrWhiteSpace prefix then invalidArg "argv" "--dump-hir needs a nonempty output prefix."
                turboHirOptimization <- { turboHirOptimization with DumpPrefix = Some prefix }
                false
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

    match argv with
    | [| input; output |] ->
        let resolvedInput = resolveInputFileName input
        let resolvedOutput = resolveSiblingOutputPath resolvedInput output
        match tryInferBackendFromOutput resolvedOutput with
        | Some inferredBackend ->
            { InputFileName = resolvedInput
              OutputFileName = resolvedOutput
              Verbose = verbosityLevel
              Backend = inferredBackend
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
        | None ->
            { InputFileName = resolvedInput
              OutputFileName = resolvedOutput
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
    | [| input; output; verbose; backendName; runtimeHostName |] ->
        { InputFileName = resolveInputFileName input
          OutputFileName = output
          Verbose = Boolean.Parse(verbose)
          Backend = backendName
          RuntimeHost = runtimeHostName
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
    | [| input; output; verbose; backendName |] ->
        { InputFileName = resolveInputFileName input
          OutputFileName = output
          Verbose = Boolean.Parse(verbose)
          Backend = backendName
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
    | [| input; output; verbose |] ->
        { InputFileName = resolveInputFileName input
          OutputFileName = output
          Verbose = Boolean.Parse(verbose)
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
    | [| input |] ->
        { InputFileName = resolveInputFileName input
          OutputFileName = outputFileName
          Verbose = verbosityLevel
          Backend = "interpret"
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
    | _ ->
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

/// SuperBASIC allows ELSE as a statement anywhere in a long-form IF's lines, as in
/// "wk$ = "0" : ELSE" or "a : ELSE : b". Each such line becomes the statements before
/// the ELSE, an ELSE line and the statements after it, all with the same line number.
/// An ELSE after a short-form IF on the same line belongs to that IF and stays.
let private splitMidLineElse (line: string) =
    let keyword word (statement: string) =
        Text.RegularExpressions.Regex.IsMatch(statement, $@"^\s*{word}\b", Text.RegularExpressions.RegexOptions.IgnoreCase)
    let rec tryExpand (lineNumber: string) (body: string) =
        let statements = splitStatements body
        match statements |> List.tryFindIndex (fun s -> s.Trim().Equals("ELSE", StringComparison.OrdinalIgnoreCase)) with
        | Some k when k > 0 && not (statements |> List.take k |> List.exists (fun s -> keyword "IF" s || keyword "REM(ARK)?" s)) ->
            let before = statements |> List.take k |> String.concat ":"
            let after = statements |> List.skip (k + 1) |> String.concat ":"
            [ yield $"{lineNumber} {before.Trim()}"
              yield $"{lineNumber} ELSE"
              if not (String.IsNullOrWhiteSpace after) then
                  yield! tryExpand lineNumber (after.Trim()) |> Option.defaultValue [ $"{lineNumber} {after.Trim()}" ] ]
            |> Some
        | _ -> None
    let trimmed = line.TrimStart()
    let digitCount = trimmed |> Seq.takeWhile Char.IsDigit |> Seq.length
    if digitCount = 0 then [line]
    else tryExpand (trimmed.Substring(0, digitCount)) (trimmed.Substring(digitCount)) |> Option.defaultValue [line]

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

let private splitInlineElseBodies (sourceText: string) =
    let normalizeNewlines (text: string) = text.Replace("\r\n", "\n")

    let tryExpandLine (line: string) =
        let trimmed = line.TrimStart()
        let digitCount = trimmed |> Seq.takeWhile Char.IsDigit |> Seq.length

        if digitCount = 0 then
            None
        else
            let lineNumber = trimmed.Substring(0, digitCount)
            let remainder = trimmed.Substring(digitCount).TrimStart()

            if remainder.StartsWith("ELSE", StringComparison.OrdinalIgnoreCase) then
                let afterElse = remainder.Substring(4).TrimStart()

                if afterElse.StartsWith(":") then
                    let body = afterElse.Substring(1).TrimStart()

                    Some [
                        $"{lineNumber} ELSE"
                        $"{lineNumber} {body}"
                    ]
                else
                    None
            else
                None

    normalizeNewlines sourceText
    |> fun text -> text.Split('\n')
    |> Array.toList
    |> List.collect (fun line ->
        match tryExpandLine line with
        | Some expanded -> expanded
        | None -> [ line ])
    |> String.concat "\n"

let private splitInlineEndIfClosers (sourceText: string) =
    let normalizeNewlines (text: string) = text.Replace("\r\n", "\n")

    let tryExpandLine (line: string) =
        let trimmed = line.TrimStart()
        let digitCount = trimmed |> Seq.takeWhile Char.IsDigit |> Seq.length

        if digitCount = 0 then
            None
        else
            let lineNumber = trimmed.Substring(0, digitCount)
            let remainder = trimmed.Substring(digitCount).TrimStart()

            if String.IsNullOrWhiteSpace remainder then
                None
            else
                let segments = remainder.Split(':') |> Array.toList
                let trimmedSegments = segments |> List.map (fun segment -> segment.Trim())

                let rec trailingEndIfCount count remaining =
                    match remaining with
                    | [] -> count
                    | head :: tail when String.Equals(head, "END IF", StringComparison.OrdinalIgnoreCase) ->
                        trailingEndIfCount (count + 1) tail
                    | _ -> count

                let endIfCount =
                    trimmedSegments
                    |> List.rev
                    |> trailingEndIfCount 0

                if endIfCount < 2 then
                    None
                else
                    let prefixCount = segments.Length - endIfCount
                    let prefixSegments = segments |> List.take prefixCount
                    let firstLineBody =
                        if prefixSegments.IsEmpty then
                            "END IF"
                        else
                            String.concat ":" (prefixSegments @ [ " END IF" ])

                    Some(
                        [ yield $"{lineNumber} {firstLineBody}"
                          for _ in 2 .. endIfCount do
                              yield $"{lineNumber} END IF" ])

    normalizeNewlines sourceText
    |> fun text -> text.Split('\n')
    |> Array.toList
    |> List.collect (fun line ->
        match tryExpandLine line with
        | Some expanded -> expanded
        | None -> [ line ])
    |> String.concat "\n"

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
            let expanded = ResizeArray<string>()
            let mutable continuations = Set.empty
            for original in numberedText.Replace("\r\n", "\n").Split('\n') do
                for part, text in splitMidLineElse original |> List.indexed do
                    let lines = text |> splitInlineElseBodies |> splitInlineEndIfClosers
                    for line in lines.Split('\n') do
                        expanded.Add line
                        // Keep the BASIC number on every piece for diagnostics, but only
                        // the statements before the mid-line ELSE own the branch target.
                        if part > 0 then continuations <- Set.add expanded.Count continuations
            Ok {
                OriginalPath = inputFileName
                EffectiveText = String.concat "\n" expanded
                ContinuationLines = continuations
                Kind = kind
            }
    with
    | ex -> Result.Error(ParseError ex.Message)

type private CollectingErrorListener() =
    inherit BaseErrorListener()

    let mutable errors : string list = []
    
    let isIgnorableEofError (msg: string) =
        let normalized = if isNull msg then String.Empty else msg.Trim()
        normalized = "missing Newline at '<EOF>'"

    member _.Messages = List.rev errors

    override _.SyntaxError(_output, _recognizer, _offendingSymbol, line, charPositionInLine, msg, _e) =
        if not (isIgnorableEofError msg) then
            errors <- $"line {line}:{charPositionInLine} {msg}" :: errors

let parsePreparedSource syntaxChecking (preparedSource: PreparedSource) : Result<IParseTree * AntlrInputStream * string list, ParseError> =
    try
        let inputStream = AntlrInputStream(preparedSource.EffectiveText)
        let lexer = createLexer inputStream
        let tokenStream = CommonTokenStream(lexer)
        let parser = SBParser(tokenStream)
        let errorListener = CollectingErrorListener()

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
        | WhenStmt(pos, condition, body) ->
            WhenStmt(pos, condition, normalizeLines body)
        | ProcedureCall(pos, name, args) when isRoutine name ->
            ProcedureCall(pos, name, withoutArgumentSeparators args)
        | ChannelProcedureCall(pos, name, channel, args) when isRoutine name ->
            ChannelProcedureCall(pos, name, withoutArgumentSeparator channel, args |> List.map withoutArgumentSeparator)
        | ImplicitChannelProcedureCall(pos, name, channel, args) when isRoutine name ->
            ImplicitChannelProcedureCall(pos, name, withoutArgumentSeparator channel, args |> List.map withoutArgumentSeparator)
        | other -> other

    and normalizeLine (Line(pos, lineNumber, stmts)) =
        Line(pos, lineNumber, List.map normalizeStmt stmts)

    and tryExtractFlatFor stmts =
        match stmts with
        | [ ForStmt(pos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, StatementBlock inlineStmts, closingName) ] ->
            Some(pos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, inlineStmts, closingName)
        | _ -> None

    and tryMatchClosingNext loopName stmts =
        let normalizedLoopName = normalizeIdentifier loopName
        match stmts with
        | NextStmt(_, nextName) :: trailing ->
            let normalizedNext =
                if String.IsNullOrWhiteSpace nextName then ""
                else normalizeIdentifier nextName
            if normalizedNext = "" || normalizedNext = normalizedLoopName then
                Some trailing
            else
                None
        | _ -> None

    and normalizeLines lines =
        let rec consumeFlatFor loopName depth collected remaining =
            match remaining with
            | [] -> None
            | (Line(_, _, stmts) as line) :: tail ->
                match tryMatchClosingNext loopName stmts with
                | Some trailingStmts when depth = 0 ->
                    let remainingLines =
                        match trailingStmts with
                        | [] -> tail
                        | _ ->
                            match line with
                            | Line(pos, lineNumber, _) -> Line(pos, lineNumber, trailingStmts) :: tail
                    Some(List.rev collected, remainingLines)
                | _ ->
                    let nextDepth =
                        match tryExtractFlatFor stmts, stmts with
                        | Some _, _ -> depth + 1
                        | None, NextStmt _ :: _ when depth > 0 -> depth - 1
                        | _ -> depth
                    consumeFlatFor loopName nextDepth (line :: collected) tail

        let rec loop acc remaining =
            match remaining with
            | [] -> List.rev acc
            | (Line(linePos, lineNumber, stmts) as line) :: tail ->
                match tryExtractFlatFor stmts with
                | Some(forPos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, inlineStmts, closingName) ->
                    match consumeFlatFor name 0 [] tail with
                    | Some(bodyLines, rest) ->
                        let normalizedBodyLines = normalizeLines bodyLines
                        let bodyBlock =
                            match inlineStmts, normalizedBodyLines with
                            | [], bodyOnly -> LineBlock(bodyOnly)
                            | inlineOnly, [] -> StatementBlock(List.map normalizeStmt inlineOnly)
                            | inlineOnly, bodyOnly ->
                                LineBlock(Line(forPos, forPos.BasicLineNo, List.map normalizeStmt inlineOnly) :: bodyOnly)
                        let normalizedFor =
                            ForStmt(forPos, name, prefixExprs, startExpr, endExpr, suffixExprs, stepExpr, bodyBlock, closingName)
                        loop (Line(linePos, lineNumber, [ normalizedFor ]) :: acc) rest
                    | None ->
                        loop (normalizeLine line :: acc) tail
                | None ->
                    loop (normalizeLine line :: acc) tail

        loop [] lines

    match ast with
    | Program(pos, lines) -> Program(pos, normalizeLines (moveReferencesIntoRoutines lines))

let private processAst continuations ((tree: IParseTree), _inputStream) verbose : Ast =
    // The parser visitor returns a list, but the grammar is rooted at a single
    // Program node, so the pipeline extracts the first AST root.
    let astNodes = convertTreeWithContinuations continuations tree
    let astRoot = normalizeAst (List.head astNodes)
    if verbose then Console.WriteLine(prettyPrintAst astRoot)
    astRoot

let processToAST input verbose = processAst Set.empty input verbose

// In relaxed mode a parse with syntax errors still gets here, as the tree ANTLR built while recovering.
// The visitor assumes a well-formed tree, so when it fails on a recovered one, the parser's messages are
// the real explanation: report them as a parse error instead of crashing. A failure on a clean parse is
// a visitor bug and is left to surface.
let private processRecoveredParseToAST continuations (parseWarnings: string list) (tree, inputStream) verbose =
    try
        Ok(processAst continuations (tree, inputStream) verbose)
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
                        $"Out-of-sequence line number {current} after {prevNumber} in {contextName} at {pos.EditorLineNo}:{pos.Column}" :: errors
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
        let finalState = fillImplicitTypesAndModifyNamesInState stateWithSymbols
        do! State.put finalState
        return stateWithSymbols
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
            | true, value -> Some(HIR.ConstFloat value)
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
                LocalRegisterAllocation = nativeRegions && registerAllocation; NativeIntegerForLoops = nativeRegions && registerAllocation; NativeForLoopProofs=ir.NativeForLoopProofs }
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
        | Some pos -> $" at %d{pos.EditorLineNo}:%d{pos.Column}"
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

let loadAstFromInput settings =
    // This is the shared parse entry point used by both tests and the CLI.
    monad' {
        let! preparedSource = prepareSource settings.InputFileName
        let! (parseTree, inputStream, parseWarnings) =
            parsePreparedSource settings.SyntaxChecking preparedSource

        for (warning: string) in parseWarnings do
            settings.Logger.Warning("Parser recovery warning: {Warning}", warning)

        if settings.Verbose then
            if preparedSource.Kind = Ssb.SourceKind.Ssb then
                Console.WriteLine("Preprocessed SuperBASIC:")
                Console.WriteLine(preparedSource.EffectiveText)
            printfn $"Parsing succeeded. Source kind: %A{preparedSource.Kind}"

        let! ast = processRecoveredParseToAST preparedSource.ContinuationLines parseWarnings (parseTree, inputStream) settings.Verbose
        match validateLineSequence ast with
        | [] -> return (parseTree, inputStream, ast)
        | errors -> return! Result.Error(ParseError(String.concat Environment.NewLine errors))
    }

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
            loadAstFromInput settings
            |> Result.mapError (function
                | FileNotFound path -> $"File '{path}' not found."
                | ParseError message -> message)
        let! hir = lowerAstForRuntime ast
        return { Ast = ast; Hir = hir }
    }
