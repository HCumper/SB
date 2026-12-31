module Program

open System
open System.IO
open System.Reflection

open CompilerPipeline
open HIRPrettyPrinter
open Interpreter
open SymbolTableManager
open SemanticAnalysisFacts
open SBAvaloniaHost

let private copyBundledCRuntime (outputFileName: string) =
    let outputDirectory =
        let directory = Path.GetDirectoryName(outputFileName)
        if String.IsNullOrWhiteSpace directory then Directory.GetCurrentDirectory() else directory

    let runtimeDirectory = Path.Combine(AppContext.BaseDirectory, "CRuntime")
    let headerSourcePath = Path.Combine(runtimeDirectory, HirCBackend.cRuntimeHeaderFileName)
    let sourceSourcePath = Path.Combine(runtimeDirectory, HirCBackend.cRuntimeSourceFileName)
    let headerTargetPath = Path.Combine(outputDirectory, HirCBackend.cRuntimeHeaderFileName)
    let sourceTargetPath = Path.Combine(outputDirectory, HirCBackend.cRuntimeSourceFileName)

    if not (File.Exists(headerSourcePath)) then
        failwith $"Bundled C runtime header not found: {headerSourcePath}"

    if not (File.Exists(sourceSourcePath)) then
        failwith $"Bundled C runtime source not found: {sourceSourcePath}"

    File.Copy(headerSourcePath, headerTargetPath, true)
    File.Copy(sourceSourcePath, sourceTargetPath, true)
    headerTargetPath, sourceTargetPath

let private copyBundledCSharpRuntime (outputFileName: string) =
    let outputDirectory =
        let directory = Path.GetDirectoryName(outputFileName)
        if String.IsNullOrWhiteSpace directory then Directory.GetCurrentDirectory() else directory

    let runtimeDirectory = Path.Combine(AppContext.BaseDirectory, "CSharpRuntime")
    let sourcePath = Path.Combine(runtimeDirectory, HirCSharpBackend.cSharpRuntimeFileName)
    let targetPath = Path.Combine(outputDirectory, HirCSharpBackend.cSharpRuntimeFileName)
    let sbruntimeSourcePath = Path.Combine(AppContext.BaseDirectory, "SBRuntime.dll")
    let sbruntimeTargetPath = Path.Combine(outputDirectory, "SBRuntime.dll")
    let fsharpCoreSourcePath = typeof<Microsoft.FSharp.Core.Unit>.Assembly.Location
    let fsharpCoreTargetPath = Path.Combine(outputDirectory, "FSharp.Core.dll")

    if not (File.Exists(sourcePath)) then
        failwith $"Bundled C# runtime source not found: {sourcePath}"

    if not (File.Exists(sbruntimeSourcePath)) then
        failwith $"Bundled SBRuntime assembly not found: {sbruntimeSourcePath}"

    if not (File.Exists(fsharpCoreSourcePath)) then
        failwith $"Bundled FSharp.Core assembly not found: {fsharpCoreSourcePath}"

    File.Copy(sourcePath, targetPath, true)
    File.Copy(sbruntimeSourcePath, sbruntimeTargetPath, true)
    File.Copy(fsharpCoreSourcePath, fsharpCoreTargetPath, true)
    targetPath

// Program is the thin CLI shell over the compiler pipeline.
//
// It parses runtime settings, runs the pipeline, prints diagnostics or generated
// output, and sets the process exit code. All real compiler work is delegated to
// the stage modules.
//
// Thin CLI entry point over the main compiler pipeline.
let private printParseError error =
    match error with
    | FileNotFound fileName ->
        eprintfn $"Error: File '%s{fileName}' not found."
        1
    | ParseError errorMsg ->
        eprintfn $"Parsing failed with error: %s{errorMsg}"
        1

let private formatHirLoweringError (error: HirLoweringError) =
    let location =
        match error.Position with
        | Some pos -> $" at {Types.describeSourcePosition pos}"
        | None -> String.Empty

    $"[{error.Scope}] {error.Message}{location}"

let private formatRuntimeError (error: RuntimeError) =
    // The interpreter's messages already name their line (Interpreter.runtimeError).
    match error.Position with
    | Some pos when not (error.Message.Contains(Types.describeSourcePosition pos)) ->
        $"{error.Message} at {Types.describeSourcePosition pos}"
    | _ -> error.Message

let private normalizeBackendName (backend: string) =
    if String.IsNullOrWhiteSpace backend then
        "interpret"
    else
        backend.Trim().ToLowerInvariant()

/// Only the turbo and turboir backends can call a resident toolkit routine, so only they take
/// --extensions=* to mean every undefined name; for the others, such a name stays an error.
let private callsToolkits backend =
    match normalizeBackendName backend with
    | "turboir" | "turbo-ir" | "ir" | "turbo" | "turboexe" | "turbo-exe" -> true
    | _ -> false

let private isBackend backend =
    match normalizeBackendName backend with
    | "interpret" | "csharp" | "c" | "dotnetexe" | "dotnet-exe" | "exe" -> true
    | _ -> callsToolkits backend

let private normalizeRuntimeHostName (runtimeHost: string) =
    if String.IsNullOrWhiteSpace runtimeHost then
        "console"
    else
        runtimeHost.Trim().ToLowerInvariant()

let private waitForAvaloniaContinue (handle: AvaloniaHostHandle) =
    match handle.Host.Channels.Get(SBRuntime.ChannelId 0) with
    | Result.Ok channel ->
        channel.WriteText("Press Enter to continue")
        match channel with
        | :? SBRuntime.IScreenChannel as screenChannel -> screenChannel.NewLine()
        | _ -> ()
    | Result.Error _ -> ()

    let rec waitLoop () =
        match handle.Host.Input.ReadLine() with
        | Some _ -> ()
        | None ->
            System.Threading.Thread.Sleep(50)
            waitLoop ()

    waitLoop ()

let rec private blockContainsInput (block: HIR.HirBlock) =
    block
    |> List.exists (fun (stmt: HIR.HirStmt) ->
        match stmt with
        | HIR.HirStmt.Input(_, _, _, _) -> true
        | HIR.HirStmt.WhenError(_, body, _) -> blockContainsInput body
        | HIR.HirStmt.If(_, thenBlock, elseBlock, _) ->
            blockContainsInput thenBlock
            || (elseBlock |> Option.exists blockContainsInput)
        | HIR.HirStmt.For(_, _, _, _, _, body, _) -> blockContainsInput body
        | HIR.HirStmt.ForSequence(_, _, _, body, _) -> blockContainsInput body
        | HIR.HirStmt.Repeat(_, _, body, _) -> blockContainsInput body
        | _ -> false)

let private programContainsInput (program: HIR.HirProgram) =
    blockContainsInput program.Main
    || (program.Routines |> List.exists (fun routine -> blockContainsInput routine.Body))

let private watchAvaloniaHostExit (handle: AvaloniaHostHandle) =
    let shuttingDown = ref false

    let watcher =
        System.Threading.Thread(System.Threading.ThreadStart(fun () ->
            handle.WaitForExit()
            if not !shuttingDown then
                Environment.Exit(0)))

    watcher.IsBackground <- true
    watcher.Start()

    fun () -> shuttingDown := true

let private executionThrottleFromSettings settings =
    if settings.ExecutionThrottleEnabled then
        Some {
            TargetStatementsPerSecond = settings.ExecutionThrottleTargetStatementsPerSecond
            MaxRunAheadMilliseconds = settings.ExecutionThrottleMaxRunAheadMilliseconds
        }
    else
        None

/// Whether the output would take the place of the program that is being compiled.
let private outputReplacesInput settings =
    let fullPath (path: string) = Path.GetFullPath path
    let comparison = if OperatingSystem.IsLinux() then StringComparison.Ordinal else StringComparison.OrdinalIgnoreCase
    // The interpreter writes only the reports that verbose output asks for.
    (settings.Verbose || normalizeBackendName settings.Backend <> "interpret")
    && not (String.IsNullOrWhiteSpace settings.InputFileName || String.IsNullOrWhiteSpace settings.OutputFileName)
    && String.Equals(fullPath settings.InputFileName, fullPath settings.OutputFileName, comparison)

/// The folder of the output file, if there is to be one and it does not exist.
let private missingOutputFolder settings =
    if normalizeBackendName settings.Backend = "interpret" || String.IsNullOrWhiteSpace settings.OutputFileName then None
    else
        match Path.GetDirectoryName(Path.GetFullPath settings.OutputFileName) with
        | null -> None
        | folder when Directory.Exists folder -> None
        | folder -> Some folder

let private run settings =
    let outputFolder = missingOutputFolder settings
    if outputReplacesInput settings then
        Console.Error.WriteLine($"The output file '{settings.OutputFileName}' is the program itself. Give the output another name.")
        1
    elif not (isBackend settings.Backend) then
        Console.Error.WriteLine($"Unknown backend '{settings.Backend}'. Supported backends: interpret, csharp, c, dotnetexe, turboir, turbo.")
        1
    elif outputFolder.IsSome then
        Console.Error.WriteLine($"The folder '{outputFolder.Value}' for the output does not exist.")
        1
    else

    match loadProgramFromInput settings with
    | Error parseError ->
        printParseError parseError
    | Ok(parseTree, source, ast) ->
        // A REMark %% line names a file of extensions to build into a program for the QL.
        let embedded, embeddingWarnings, embeddingErrors =
            if callsToolkits settings.Backend then
                EmbeddedExtensions.load (Path.GetDirectoryName(Path.GetFullPath settings.InputFileName)) (remarksIn source)
            else [], [], []
        embeddingWarnings @ embeddingErrors |> List.iter Console.Error.WriteLine
        if not embeddingErrors.IsEmpty then 1
        else

        if settings.Verbose then
            for extension in embedded do
                let keywords = String.Join(", ", extension.Keywords)
                Console.WriteLine($"Building in {extension.Path} ({extension.Code.Length} bytes): {keywords}")
        let extensions =
            if callsToolkits settings.Backend then
                embedded |> List.collect _.Keywords |> List.map Types.normalizeIdentifier |> Set.ofList |> Set.union settings.Extensions
            else Set.remove ExtensionNames.anyUndefined settings.Extensions
        let state = runSemanticAnalysisWithExtensions extensions ast
        logDiagnostics { InputFile = settings.InputFileName; OutputFile = settings.OutputFileName; Verbose = settings.Verbose } (parseTree, source) ast
        if settings.Verbose then
            printSymbolTable state.SymTab
        if not state.Errors.IsEmpty then
            Console.Error.WriteLine("Semantic analysis failed:")
            if state.Diagnostics.IsEmpty then
                state.Errors |> List.iter (Console.Error.WriteLine)
            else
                state.Diagnostics |> List.iter (formatDiagnostic >> Console.Error.WriteLine)
            if state.Diagnostics |> List.exists (fun d -> d.Code = Types.SemanticDiagnosticCode.UnresolvedCall || d.Code = Types.SemanticDiagnosticCode.UnresolvedReference) then
                Console.Error.WriteLine("If an unresolved name is a keyword of a resident toolkit, declare it with --extensions=<names|file>.")
                if callsToolkits settings.Backend then
                    Console.Error.WriteLine("Or use --extensions=* to take every undefined procedure or function as one.")
            1
        else
            // Warnings, such as a call that leaves out arguments, do not stop compilation.
            for diagnostic in state.Diagnostics do
                Console.Error.WriteLine(formatDiagnostic diagnostic)
            match runHirLowering state with
            | Error loweringErrors ->
                Console.Error.WriteLine("HIR lowering failed:")
                loweringErrors
                |> List.iter (formatHirLoweringError >> Console.Error.WriteLine)
                1
            | Ok hirProgram ->
                if settings.Verbose then
                    Console.WriteLine("HIR:")
                    Console.WriteLine(prettyPrintHir hirProgram)
                    Console.WriteLine($"HIR lowering succeeded. Globals={hirProgram.Globals.Length}, Routines={hirProgram.Routines.Length}, DataEntries={hirProgram.DataEntries.Length}, MainStatements={hirProgram.Main.Length}")
                match normalizeBackendName settings.Backend with
                | "interpret" ->
                    let hostHandle =
                        match normalizeRuntimeHostName settings.RuntimeHost with
                        | "avalonia"
                        | "gui" -> Some(AvaloniaHostService().Start())
                        | _ -> None

                    let markHostShutdown =
                        hostHandle
                        |> Option.map watchAvaloniaHostExit

                    let exitCode =
                        let options =
                            match hostHandle with
                            | Some handle ->
                                { defaultRuntimeOptions with
                                    Host = handle.Host
                                    Sleeper = fun milliseconds -> System.Threading.Thread.Sleep(milliseconds)
                                    ExecutionThrottle = executionThrottleFromSettings settings
                                    InitialSourceProgram = Some ast
                                    KeepOutput = false
                                    LoadProgram = loadRuntimeProgram settings.SyntaxChecking settings.Verbose settings.Logger
                                    MergeProgram =
                                        fun (currentAst, path) ->
                                            loadRuntimeProgram settings.SyntaxChecking settings.Verbose settings.Logger path
                                            |> Result.bind (fun loaded ->
                                                let mergedAst = mergeRuntimeAst currentAst loaded.Ast
                                                lowerAstForRuntime mergedAst
                                                |> Result.map (fun hir -> { Ast = mergedAst; Hir = hir })) }
                            | None ->
                                { defaultRuntimeOptions with
                                    // A terminal shows the text of every window, #1 and #2 included.
                                    Host = SBRuntime.DefaultHost.createConsole consoleHostOptions (fun text -> Console.Out.Write text)
                                    ExecutionThrottle = executionThrottleFromSettings settings
                                    InitialSourceProgram = Some ast
                                    KeepOutput = false
                                    LoadProgram = loadRuntimeProgram settings.SyntaxChecking settings.Verbose settings.Logger
                                    MergeProgram =
                                        fun (currentAst, path) ->
                                            loadRuntimeProgram settings.SyntaxChecking settings.Verbose settings.Logger path
                                            |> Result.bind (fun loaded ->
                                                let mergedAst = mergeRuntimeAst currentAst loaded.Ast
                                                lowerAstForRuntime mergedAst
                                                |> Result.map (fun hir -> { Ast = mergedAst; Hir = hir })) }

                        match interpretProgramWithOptions options hirProgram with
                        | Ok _ -> 0
                        | Error runtimeError ->
                            Console.Error.WriteLine("Runtime failed:")
                            Console.Error.WriteLine(formatRuntimeError runtimeError)
                            1

                    hostHandle
                    |> Option.iter (fun handle ->
                        if not (programContainsInput hirProgram) then
                            waitForAvaloniaContinue handle
                        markHostShutdown |> Option.iter (fun mark -> mark ())
                        (handle :> IDisposable).Dispose())
                    exitCode
                | "csharp" ->
                    let generated = generateCSharpFromLoweredHir settings.AppName hirProgram
                    File.WriteAllText(settings.OutputFileName, generated)
                    let runtimePath = copyBundledCSharpRuntime settings.OutputFileName
                    if settings.Verbose then
                        Console.WriteLine($"Generated C# written to {settings.OutputFileName}")
                        Console.WriteLine($"Shared C# runtime written to {runtimePath}")
                    0
                | "c" ->
                    let generated = generateCFromLoweredHir settings.AppName hirProgram
                    File.WriteAllText(settings.OutputFileName, generated)
                    let headerPath, sourcePath = copyBundledCRuntime settings.OutputFileName
                    if settings.Verbose then
                        Console.WriteLine($"Generated C written to {settings.OutputFileName}")
                        Console.WriteLine($"Shared C runtime written to {headerPath} and {sourcePath}")
                    0
                | "turboir"
                | "turbo-ir"
                | "ir" ->
                    match generateTurboIrWithTarget (fun target -> { target with TurboArguments = settings.TurboArguments; EmbeddedExtensions = embedded }) settings.TurboHirOptimization settings.TurboNativeRegions state hirProgram with
                    | Result.Ok output ->
                        for warning in output.Warnings do
                            Console.Error.WriteLine($"Turbo IR warning: {warning}")
                        File.WriteAllBytes(settings.OutputFileName, output.Bytes)
                        let listingPath = HirTurboIrBackend.listingFileName settings.OutputFileName
                        File.WriteAllText(listingPath, output.Listing)
                        if settings.Verbose then
                            Console.WriteLine($"Turbo IR written to {settings.OutputFileName} ({output.Bytes.Length} bytes)")
                            Console.WriteLine($"Turbo IR listing written to {listingPath}")
                        0
                    | Result.Error errors ->
                        Console.Error.WriteLine("Turbo IR generation failed:")
                        errors |> List.iter (fun (error: string) -> Console.Error.WriteLine(error))
                        1
                | "turbo"
                | "turboexe"
                | "turbo-exe" ->
                    let taskName = turboTaskName settings.OutputFileName
                    match generateTurboExecutableWithTarget (fun target -> { target with TurboArguments = settings.TurboArguments; EmbeddedExtensions = embedded }) settings.TurboHirOptimization settings.TurboNativeRegions settings.TurboLocalRegisterAllocation state taskName hirProgram with
                    | Result.Ok(ir, executable) ->
                        for warning in ir.Warnings do
                            Console.Error.WriteLine($"Turbo IR warning: {warning}")
                        File.WriteAllBytes(settings.OutputFileName, TurboCodegen.executableFile executable)
                        if settings.Verbose then
                            let listingPath = HirTurboIrBackend.listingFileName settings.OutputFileName
                            File.WriteAllText(listingPath, ir.Listing)
                            Console.WriteLine($"QDOS executable written to {settings.OutputFileName} ({executable.Code.Length} bytes, dataspace {executable.Dataspace})")
                            Console.WriteLine($"Turbo IR listing written to {listingPath}")
                        0
                    | Result.Error errors ->
                        Console.Error.WriteLine("Turbo code generation failed:")
                        errors |> List.iter (fun (error: string) -> Console.Error.WriteLine(error))
                        1
                | "dotnetexe"
                | "dotnet-exe"
                | "exe" ->
                    match generateDotNetExeFromLoweredHir settings.AppName settings.OutputFileName hirProgram with
                    | Result.Ok generatedPath ->
                        if settings.Verbose then
                            Console.WriteLine($".NET executable written to {generatedPath}")
                        0
                    | Result.Error message ->
                        Console.Error.WriteLine("Failed to generate .NET executable:")
                        Console.Error.WriteLine(message : string)
                        1
                | backend -> failwith $"Backend '{backend}' has no generator."

let private showHelp () =
    printfn """SB compiles and interprets SuperBASIC and Structured SuperBASIC.

Usage
  SB <input>                                    Interpret a program
  SB <input> <output.c|output.cs|output.ir>     Infer the output format
  SB <input> <output> <true|false> <backend> [console|avalonia] [options]
  SB --help                                     Show this help
  SB --version                                  Show the compiler version

Backends
  interpret, c, csharp, dotnetexe, turboir, turbo
  turbo writes a QDOS executable. The true|false argument enables verbose output.

Turbo options
  --hir-opt / --no-hir-opt                  Optimize the intermediate program
  --native-regions / --no-native-regions    Use native regions or threaded code
  --regalloc / --no-regalloc                Allocate registers in native regions
  --turbo-arguments / --no-turbo-arguments  Select Turbo or SB parameter rules
  --extensions=<names|file>                 Accept these resident toolkit keywords too
  --extensions=*                            Take every undefined procedure or function as one
  A line REMark %%%%file,a,b builds an extension file into the program, as in Turbo
  --dump-hir=<prefix>                       Write HIR optimization diagnostics

Example
  SB hello.bas hello_exe false turbo"""
    0

[<EntryPoint>]
let main argv =
    match argv with
    | _ when Array.contains "--help" argv -> showHelp ()
    | [| "--version" |] ->
        let version = typeof<RuntimeSettings>.Assembly.GetCustomAttribute<AssemblyInformationalVersionAttribute>()
        printfn "SB %s" version.InformationalVersion
        0
    | _ ->
        try
            let settings = getSettings argv
            if String.IsNullOrWhiteSpace settings.InputFileName then showHelp ()
            else run settings
        with
        | CommandLineError message ->
            Console.Error.WriteLine message
            1
        // A file that cannot be read or written, such as an output file that another program has open.
        | :? IOException
        | :? UnauthorizedAccessException as error ->
            Console.Error.WriteLine error.Message
            1
