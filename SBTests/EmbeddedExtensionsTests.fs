module SBTests.EmbeddedExtensionsTests

open System
open System.IO
open System.Text
open NUnit.Framework
open Types
open SBTests.TurboExecutionHarness
open SBTests.GeneratedTurboExecutionTests

// REMark %%file,a,b builds a file of extensions into a program for the QL, as Turbo does. These
// tests compile programs with such lines and run them on a machine without the keywords.

let private code (words: string) = Convert.FromHexString(words.Replace(" ", ""))
let private word value = [| byte (value >>> 8); byte value |]

/// An extension file as LRESPR loads it: 10 bytes that link it, the table of keywords, and the code.
let private extensionFile (procedures: (string * byte[]) list) (functions: (string * byte[]) list) =
    let entryLength (name: string) = 2 + (name.Length + 2) / 2 * 2
    let tableLength = 8 + List.sumBy (fst >> entryLength) (procedures @ functions)
    let file = ResizeArray<byte>(code "43FA0008 34780110 4ED2")
    let routines = ResizeArray<byte>()
    let table entries =
        file.AddRange(word (List.length entries))
        for name: string, body: byte[] in entries do
            file.AddRange(word (10 + tableLength + routines.Count - file.Count))
            file.Add(byte name.Length)
            file.AddRange(Encoding.ASCII.GetBytes name)
            if name.Length % 2 = 0 then file.Add 0uy
            routines.AddRange body
        file.AddRange(word 0)
    table procedures
    table functions
    file.AddRange routines
    file.ToArray()

/// Adds 1 to each integer variable it is given.
let private bump = code "BBCB 6710 2076B804 D1EE0028 52768800 508B 60EC 7000 4E75"
/// Adds 2 to each.
let private bumpTwo = code "BBCB 6710 2076B804 D1EE0028 54768800 508B 60EC 7000 4E75"
/// Adds the word at offset 28, which is 0 until the code at 30 makes it 5.
let private bumpSet = code "BBCB 6714 2076B804 D1EE0028 303A000E D1768800 508B 60E8 7000 4E75 0000 41FAFFFC 30BC0005 4E75"
/// A function that returns the word at offset 30.
let private seven = code "7202 3478011A 4E92 226E0058 5589 2D490058 3DBA000A 9800 7803 7000 4E75 0007"

let private bumpFile = extensionFile [ "BUMP", bump ] []

let private withFolder (files: (string * byte[]) list) action =
    let folder = Path.Combine(Path.GetTempPath(), $"embedded-extensions-{Guid.NewGuid():N}")
    Directory.CreateDirectory folder |> ignore
    try
        for name, contents in files do
            let path = Path.Combine(folder, name)
            Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
            File.WriteAllBytes(path, contents)
        action folder
    finally
        Directory.Delete(folder, true)

let private place = { BasicLineNo = Some 250; EditorLineNo = 3; Column = 4 }

/// What load gives for remarks in a folder with these files.
let private loadWith files remarks =
    withFolder files (fun folder -> EmbeddedExtensions.load folder (remarks |> List.map (fun remark -> remark, place)))

let private runsWith files arguments source (expected: string) =
    compileWithFiles files arguments ".bas" source (fun exitCode diagnostics executable ->
        Assert.That(exitCode, Is.Zero, diagnostics)
        Assert.That(diagnostics, Is.Empty)
        let result = run 2000000L executable.Value
        Assert.That(result.Output, Is.EqualTo expected)
        Assert.That(result.ExitCode, Is.Zero))

[<TestCase("REMark %%win1_bump_cde,0,10")>]
[<TestCase("REMark%%win1_bump_cde,0,10")>]
[<TestCase("REMARK   %%bump_cde , 0 , 10  ")>]
[<TestCase("rem %%flp1_BUMP_CDE,0,10")>]
let ``a remark names a file and two offsets in it`` (remark: string) =
    let extensions, warnings, errors = loadWith [ "bump_cde", bumpFile ] [ remark ]
    Assert.That(warnings @ errors, Is.Empty)
    Assert.That((extensions |> List.map _.Keywords) = [ [ "BUMP" ] ], Is.True)
    Assert.That(extensions[0].Initialisation, Is.Zero)
    Assert.That(extensions[0].Definitions, Is.EqualTo 10)

[<TestCase("REMark the usual kind")>]
[<TestCase("REMark 100%% sure, 0, 10")>]
[<TestCase("REMark %win1_bump_cde,0,10")>]
[<TestCase("REMark %%%%%%%%%%%%")>]
[<TestCase("REMark %% 1, 2, 3")>]
let ``other remarks are only remarks`` (remark: string) =
    let extensions, warnings, errors = loadWith [ "bump_cde", bumpFile ] [ remark ]
    Assert.That(extensions, Is.Empty)
    Assert.That(warnings @ errors, Is.Empty)

[<TestCase("REMark %%win1_bump_cde")>]
[<TestCase("REMark %%win1_bump_cde,10")>]
[<TestCase("REMark %%win1_bump_cde,0,1O")>]
[<TestCase("REMark %%win1_bump_cde,0,-10")>]
let ``a request without two offsets is a warning`` (remark: string) =
    let extensions, warnings, errors = loadWith [ "bump_cde", bumpFile ] [ remark ]
    Assert.That(extensions, Is.Empty)
    Assert.That(errors, Is.Empty)
    Assert.That(warnings.Length, Is.EqualTo 1)
    Assert.That(warnings[0], Does.StartWith("Warning EmbeddedExtension [win1_bump_cde"))
    Assert.That(warnings[0], Does.Contain("line 250 (3:4)"))

// The name on the QL, the files, and the one that it stands for.
let private searches = [|
    "win1_Dev_QStar_movemem_cde", [ "movemem_cde" ], "movemem_cde"
    "win1_Dev_QStar_movemem_cde", [ "movemem.cde" ], "movemem.cde"
    "win1_Dev_QStar_movemem_cde", [ @"QStar\movemem_cde" ], @"QStar\movemem_cde"
    "win1_Dev_QStar_movemem_cde", [ @"dev\qstar\MOVEMEM.CDE" ], @"dev\qstar\MOVEMEM.CDE"
    // The longest part of the name wins, and the name itself before one with a full stop.
    "win1_Dev_QStar_movemem_cde", [ "movemem_cde"; "qstar_movemem_cde" ], "qstar_movemem_cde"
    "win1_Dev_QStar_movemem_cde", [ "movemem_cde"; @"QStar\movemem_cde" ], @"QStar\movemem_cde"
    "win1_movemem_cde", [ "movemem.cde"; "movemem_cde" ], "movemem_cde"
    @"code\movemem_cde", [ "movemem_cde"; @"code\movemem_cde" ], @"code\movemem_cde" |]

let private searchCases = [| for index in 0 .. searches.Length - 1 -> TestCaseData(index).SetName($"Extension file search {index}") |]

[<TestCaseSource(nameof searchCases)>]
let ``a QL file name finds the file in the folder of the program`` (index: int) =
    let name, files, expected = searches[index]
    withFolder (files |> List.map (fun file -> file, bumpFile)) (fun folder ->
        let extensions, warnings, errors = EmbeddedExtensions.load folder [ $"REMark %%%%{name},0,10", place ]
        Assert.That(warnings @ errors, Is.Empty)
        Assert.That(extensions |> List.map _.Path, Is.EqualTo<string list>([ Path.Combine(folder, expected) ]).IgnoreCase))

[<Test>]
let ``a missing file and a configuration file are left out with a warning`` () =
    let extensions, warnings, errors =
        loadWith [ "bump_cde", bumpFile; "prog_ins", [| 1uy .. 40uy |] ]
            [ "REMark %%win1_other_cde,0,10"; "REMark %%win1_prog_ins,1,0"; "REMark %%win1_bump_cde,0,10" ]
    Assert.That(extensions |> List.map (fun extension -> Path.GetFileName extension.Path), Is.EqualTo<string list>([ "bump_cde" ]))
    Assert.That(errors, Is.Empty)
    Assert.That(warnings.Length, Is.EqualTo 2)
    Assert.That(warnings[0], Does.Contain("[win1_other_cde] line 250 (3:4): The extension file is not in the program's folder"))
    Assert.That(warnings[1], Does.Contain("[win1_prog_ins] line 250 (3:4): The offset 1 marks a configuration file"))

[<TestCase(0, 0, "no table of keywords at offset 0")>]
[<TestCase(0, 8, "no table of keywords at offset 8")>]
[<TestCase(0, 11, "no table of keywords at offset 11")>]
[<TestCase(0, 12, "no table of keywords at offset 12")>]
[<TestCase(0, 4000, "no table of keywords at offset 4000")>]
[<TestCase(0, 70000, "no table of keywords at offset 70000")>]
[<TestCase(27, 10, "no start-up code at offset 27")>]
[<TestCase(4000, 10, "no start-up code at offset 4000")>]
let ``an offset that would crash the program is an error`` (initialisation: int) (definitions: int) (expected: string) =
    let extensions, warnings, errors = loadWith [ "bump_cde", bumpFile ] [ $"REMark %%%%win1_bump_cde,{initialisation},{definitions}" ]
    Assert.That(extensions, Is.Empty)
    Assert.That(warnings, Is.Empty)
    Assert.That(errors.Length, Is.EqualTo 1)
    Assert.That(errors[0], Does.Contain expected)

[<Test>]
let ``a file cut short in its table is an error`` () =
    // BUMP's entry is at 12, its code at 26.
    for length in 11 .. 26 do
        let extensions, _, errors = loadWith [ "bump_cde", bumpFile[.. length - 1] ] [ "REMark %%win1_bump_cde,0,10" ]
        Assert.That(extensions, Is.Empty, $"{length} bytes")
        Assert.That(errors.Length, Is.EqualTo 1, $"{length} bytes")

[<Test>]
let ``a program can have eight files and no more`` () =
    let request = "REMark %%win1_bump_cde,0,10"
    let extensions, warnings, errors = loadWith [ "bump_cde", bumpFile ] (List.replicate 8 request)
    Assert.That(extensions.Length, Is.EqualTo 8)
    Assert.That(warnings @ errors, Is.Empty)
    let _, _, errors = loadWith [ "bump_cde", bumpFile ] (List.replicate 10 request)
    Assert.That(errors.Length, Is.EqualTo 1)
    Assert.That(errors[0], Does.Contain "at most 8 extension files")

[<Test>]
let ``the header an emulator puts before a file is left out`` () =
    let header = Array.concat [ "]!QDOS File Header"B; [| 0uy; 15uy |]; Array.zeroCreate 10 ]
    let extensions, warnings, errors = loadWith [ "bump_cde", Array.append header bumpFile ] [ "REMark %%win1_bump_cde,0,10" ]
    Assert.That(warnings @ errors, Is.Empty)
    Assert.That(extensions[0].Code, Is.EqualTo<byte[]> bumpFile)

[<Test>]
let ``a file with the runtime's marker in it is an error`` () =
    let _, _, errors = loadWith [ "bump_cde", Array.append bumpFile "((TZ>>"B ] [ "REMark %%win1_bump_cde,0,10" ]
    Assert.That(errors.Length, Is.EqualTo 1)
    Assert.That(errors[0], Does.Contain "contains the marker")

[<Test>]
let ``the program data has the layout Turbo's runtime reads`` () =
    let extension name initialisation contents : EmbeddedExtensions.EmbeddedExtension =
        { Path = name; Initialisation = initialisation; Definitions = 10; Code = contents; Keywords = [] }
    let data = EmbeddedExtensions.programData [ extension "odd" 0 [| 1uy; 2uy; 3uy |]; extension "long" 258 (Array.create 0x12000 9uy) ]
    Assert.That(data[.. 27], Is.EqualTo<byte[]>(Array.append "((TZ>>"B (code "0000000C 0000 000A 01020300 00012008 0102 000A 0909")))
    Assert.That(data.Length, Is.EqualTo(6 + 12 + 0x12008 + 2))
    Assert.That(data[data.Length - 3 ..], Is.EqualTo<byte[]>(code "09FFFF"))

let private modes = [|
    [ "--no-hir-opt"; "--no-native-regions"; "--no-regalloc" ]
    [ "--hir-opt"; "--no-native-regions"; "--no-regalloc" ]
    [ "--hir-opt"; "--native-regions"; "--regalloc" ]
    [ "--hir-opt"; "--native-regions"; "--regalloc"; "--turbo-arguments" ] |]

// The files, the program and what it prints on a machine that has none of the keywords.
let private programs = [|
    [ "bump_cde", bumpFile ], "10 REMark %%win1_bump_cde,0,10\n20 n%=5:BUMP n%:PRINT n%", "6\n"
    // The line can be anywhere, even at the end of a loop's first line.
    [ "bump_cde", bumpFile ], "10 n%=5:FOR i%=1 TO 3:REMark %%win1_bump_cde,0,10\n20 BUMP n%\n30 END FOR i%\n40 PRINT n%", "8\n"
    [ "bump_cde", bumpFile ], "10 n%=5:step_on:PRINT n%\n20 STOP\n30 DEFine PROCedure step_on\n40 REMark %%win1_bump_cde,0,10\n50 BUMP n%\n60 END DEFine", "6\n"
    // The runtime compares names byte for byte, so the program has the file's own spelling.
    [ "bump_cde", extensionFile [ "Bump_It", bump ] [] ], "10 REMark %%win1_bump_cde,0,10\n20 n%=5:bump_it n%:PRINT n%", "6\n"
    // Functions, and an even and an odd length of name in one table.
    [ "seven_cde", extensionFile [ "BUMP", bump; "BUMP2", bumpTwo ] [ "SEVEN%", seven; "SEVENS%", seven ] ],
    "10 REMark %%win1_seven_cde,0,10\n20 n%=SEVEN%:BUMP2 n%:PRINT n%;\" \";SEVENS%:BUMP n%:PRINT n%", "9 7\n10\n"
    // Start-up code runs before the program.
    [ "set_cde", extensionFile [ "BUMP", bumpSet ] [] ], "10 REMark %%win1_set_cde,0,10\n20 n%=5:BUMP n%:PRINT n%", "5\n"
    [ "set_cde", extensionFile [ "BUMP", bumpSet ] [] ], "10 REMark %%win1_set_cde,56,10\n20 n%=5:BUMP n%:PRINT n%", "10\n"
    // Several files, one of an odd length. A keyword in two of them is taken from the first.
    [ "one_cde", Array.append bumpFile [| 9uy |]; "two_cde", extensionFile [ "BUMP", bumpTwo; "BUMP2", bumpTwo ] [] ],
    "10 REMark %%win1_one_cde,0,10\n20 REMark %%win1_two_cde,0,10\n30 n%=5:BUMP n%:PRINT n%:BUMP2 n%:PRINT n%", "6\n8\n"
    // More than 64K of extensions, with the program's data on both sides of them.
    [ "one_cde", Array.append bumpFile (Array.create 40000 9uy); "two_cde", Array.append (extensionFile [ "BUMP2", bumpTwo ] []) (Array.create 40000 9uy) ],
    "10 REMark %%win1_one_cde,0,10\n20 REMark %%win1_two_cde,0,10\n30 RESTORE :READ n%:DIM a$(5):a$=\"n=\":BUMP n%:PRINT a$;n%:BUMP2 n%:PRINT a$;n%\n40 DATA 5", "n=6\nn=8\n" |]

let private programCases =
    [| for index in 0 .. programs.Length - 1 do
        for mode in 0 .. modes.Length - 1 do
            yield TestCaseData(index, mode).SetName($"Program with extension files {index} (mode {mode})") |]

[<TestCaseSource(nameof programCases)>]
let ``a program has the keywords of the files its remarks name`` (index: int) (mode: int) =
    let files, source, expected = programs[index]
    runsWith files modes[mode] source expected

[<Test>]
let ``a keyword in the program goes before one of the same name in SuperBASIC`` () =
    let source = "10 REMark %%win1_bump_cde,0,10\n20 n%=5:BUMP n%:PRINT n%"
    compileWithFiles [ "bump_cde", bumpFile ] [] ".bas" source (fun exitCode diagnostics executable ->
        Assert.That(exitCode, Is.Zero, diagnostics)
        let result = runWithToolkit [ { Name = "BUMP"; Code = bumpTwo } ] 2000000L executable.Value
        Assert.That(result.Output, Is.EqualTo "6\n"))

[<Test>]
let ``Structured SuperBASIC can name extension files`` () =
    compileWithFiles [ "bump_cde", bumpFile ] [] ".ssb" "** %%win1_bump_cde,0,10\nn%=5\nBUMP n%\nPRINT n%" (fun exitCode diagnostics executable ->
        Assert.That(exitCode, Is.Zero, diagnostics)
        Assert.That((run 2000000L executable.Value).Output, Is.EqualTo "6\n"))

[<Test>]
let ``a file that is not found leaves its keywords to be loaded before the program runs`` () =
    let source = "10 REMark %%win1_bump_cde,0,10\n20 n%=5:BUMP n%:PRINT n%"
    compileWithFiles [] [] ".bas" source (fun exitCode diagnostics _ ->
        Assert.That(exitCode, Is.Not.Zero)
        Assert.That(diagnostics, Does.Contain "Warning EmbeddedExtension [win1_bump_cde] line 10 (1:3): The extension file is not in the program's folder"))
    compileWithFiles [] [ "--extensions=BUMP" ] ".bas" source (fun exitCode diagnostics executable ->
        Assert.That(exitCode, Is.Zero, diagnostics)
        let result = runWithToolkit [ { Name = "BUMP"; Code = bumpTwo } ] 2000000L executable.Value
        Assert.That(result.Output, Is.EqualTo "7\n"))

[<Test>]
let ``a wrong offset stops the compile at the line it is on`` () =
    compileWithFiles [ "bump_cde", bumpFile ] [] ".bas" "10 PRINT 1\n20 PRINT 2:REMark %%win1_bump_cde,0,12" (fun exitCode diagnostics executable ->
        Assert.That(exitCode, Is.Not.Zero)
        Assert.That(diagnostics, Does.Contain "Error EmbeddedExtension [win1_bump_cde] line 20 (2:11): ")
        Assert.That(diagnostics, Does.Contain "has no table of keywords at offset 12")
        Assert.That(executable.IsNone, Is.True))
