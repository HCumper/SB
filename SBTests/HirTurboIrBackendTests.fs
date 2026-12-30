module SBTests.HirTurboIrBackendTests

// Turbo IR backend tests. Each source case is a small SB program and the exact IR its program
// body (or the named section) must lower to; listings are compared line by line. The spec's
// own examples (TURBO-IR-SPECIFICATION.md section 10) are reproduced byte for byte, and every
// stream produced here is decoded and validated against the specification's operand catalogue.

open System
open System.IO
open NUnit.Framework
open Serilog

open Types
open HIR
open CompilerPipeline
open HirTurboIrBackend

let private pos =
    { BasicLineNo = None
      EditorLineNo = 1
      Column = 0 }

let private literalInt value = Literal(ConstInt value, HirType.Int, pos)

let private storage symbol name hirType storageClass =
    { Symbol = symbol
      Slot = StorageSlotId 0
      Name = name
      Type = hirType
      Dimensions = None
      Class = storageClass
      Position = pos }

let private arrayStorage symbol name elementType dims =
    { storage symbol name (HirType.Array elementType) GlobalStorage with Dimensions = Some dims }

let private parameter symbol routineName name hirType binding =
    { Storage = storage symbol name hirType (RoutineParameterStorage routineName)
      Binding = binding }

let private procedure symbol name parameters body =
    { Name = name
      Symbol = symbol
      Parameters = parameters
      Locals = []
      Body = body
      ReturnType = None
      EndLineNumber = None
      Position = pos }

let private emptyProgram =
    { SymbolNames = Map.empty
      Globals = []
      Routines = []
      DataEntries = []
      RestorePoints = []
      Main = [] }

let private noWindows = { defaultOptions with WindowCount = 0 }

let private newline = string (char 10)

/// TURBO-IR-EXAMPLE.hex: the specification's 108-byte stream for n% = 42 + 1 (spec 10.1).
let private specExampleHex = """
    03 E7 00 02 00 FF 00 F2 27 11 00 FE 27 10 00 FB
    00 FF 27 11 00 F2 27 15 00 FF 27 12 01 46 01 5A
    00 6A 00 2A 00 6A 00 01 00 05 00 76 00 01 00 DC
    00 F2 27 17 00 FE 27 16 01 05 FF FF 00 00 00 FF
    27 17 00 FF 27 15 00 72 00 01 01 0B 00 ED 27 10
    00 F2 27 12 00 FE 27 13 01 05 FF FF 00 00 00 F3
    27 13 01 66 00 00 00 F3 27 16 00 00
"""

let private hexBytes (text: string) =
    text.Split([| ' '; char 10; char 13 |], StringSplitOptions.RemoveEmptyEntries)
    |> Array.map (fun pair -> Convert.ToByte(pair, 16))

let private toHex (bytes: byte[]) =
    bytes |> Array.map (fun b -> b.ToString("X2")) |> String.concat " "

let private lines (text: string) =
    text.Split(char 10)
    |> Array.map (fun line -> line.Trim())
    |> Array.filter (fun line -> line <> "")
    |> List.ofArray

/// SB source from an indented literal: one numbered line per row.
let private source (text: string) = String.concat newline (lines text) + newline

let private assertLines (expected: string) (actual: string list) =
    Assert.That(String.concat newline actual, Is.EqualTo(String.concat newline (lines expected)))

let private listingLines (output: TurboIrOutput) = lines output.Listing

/// The program body: the records after 10002's two retry checkpoints, up to the branch around
/// the linkage list. Routines are included.
let private body output =
    let all = listingLines output
    let start = all |> List.findIndex (fun line -> line.StartsWith "10002:")
    let finish = all |> List.findIndex (fun line -> line = "242 10007")
    all[start + 3 .. finish - 1]

/// The lines from the first starting with first to the next starting with last, inclusive.
let private section (first: string) (last: string) output =
    let all = listingLines output
    let start = all |> List.findIndex (fun line -> line.StartsWith first)
    let finish = start + (all |> List.skip start |> List.findIndex (fun line -> line.StartsWith last))
    all[start..finish]

let private testSettings inputFile =
    { InputFileName = inputFile
      OutputFileName = Path.GetTempFileName()
      Verbose = false
      Backend = "turboir"
      RuntimeHost = "console"
      ExecutionThrottleEnabled = false
      ExecutionThrottleTargetStatementsPerSecond = 10000
      ExecutionThrottleMaxRunAheadMilliseconds = 2
      SyntaxChecking = Relaxed
      TurboLocalRegisterAllocation = false; TurboArguments = false; Extensions = Set.empty; TurboNativeRegions = false; TurboHirOptimization = HirTurboOptimizer.defaultOptions; AppName = "Test"
      Logger = LoggerConfiguration().CreateLogger() }

let private lowerFile (bytes: byte[]) =
    let path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.bas")
    File.WriteAllBytes(path, bytes)
    try
        match loadAstFromInput (testSettings path) with
        | Result.Error error -> failwith $"Parsing failed: %A{error}"
        | Result.Ok(_, _, ast) ->
            let state = runSemanticAnalysis ast
            if not state.Errors.IsEmpty then
                failwith ("Semantic analysis failed: " + String.concat "; " state.Errors)
            match runHirLowering state with
            | Result.Error errors -> failwith $"HIR lowering failed: %A{errors}"
            | Result.Ok hir -> state, hir
    finally
        File.Delete path

let private lowerSource (text: string) = lowerFile (Text.Encoding.UTF8.GetBytes text)

let private expectOk result =
    match result with
    | Result.Ok output ->
        Assert.That(validate output.Bytes, Is.Empty)
        Assert.That(decode output.Bytes, Is.EqualTo(Result<IrItem list, string>.Ok(output.Items |> List.map normalizeItem)))
        output
    | Result.Error errors -> failwith ("Turbo IR generation failed: " + String.concat "; " errors)

let private expectErrors result =
    match result with
    | Result.Ok _ -> failwith "Expected Turbo IR generation to fail."
    | Result.Error errors -> errors

let private compileWith configure text =
    let state, hir = lowerSource text
    generateTurboIrFromHir (configure (turboIrOptionsFromState state)) hir

let private compile text = compileWith id text |> expectOk

[<Test>]
let ``direct string append emits only the suffix and Turbo 374`` () =
    let output = compile (source """
        10 DIM a$(8),b$(8)
        20 a$="AB":b$="CD"
        30 a$=a$ & b$
        40 STOP
    """)
    assertLines """
        106 8
        253 1 ; A$
        106 8
        253 2 ; B$
        169 "AB"
        264 1 ; A$
        169 "CD"
        264 2 ; B$
        265 2 ; B$
        374 1 ; A$
        220
        220
    """ (body output)

[<TestCase("a$=a$ & a$", 1)>]
[<TestCase("a$=a$ & CHR$(65)", 1)>]
[<TestCase("a$=a$ & a$(2 TO 3)", 1)>]
[<TestCase("a$=a$ & a$(2 TO)", 1)>]
[<TestCase("a$=a$ & (b$ & \"!\")", 1)>]
[<TestCase("a$=a$ & LEN(a$)", 1)>]
[<TestCase("a$=b$ & a$", 0)>]
[<TestCase("a$(1)=a$ & b$", 0)>]
[<TestCase("a$=a$ & STR$(1)", 0)>]
[<TestCase("a$=a$ & b$ & \"!\"", 0)>]
let ``direct string append selects only a stable suffix and a whole destination`` (assignment:string, expected:int) =
    let output = compile (source ($"10 DIM a$(8),b$(8)\n20 a$=\"AB\":b$=\"CD\"\n30 {assignment}\n40 STOP"))
    let appends = output.Items |> List.filter (function Instruction(374,_,_) -> true | _ -> false)
    Assert.That(appends.Length, Is.EqualTo(expected))

[<Test>]
let ``direct string append keeps a prefix snapshot across a mutating function`` () =
    let output = compile (source """
        10 a$="before"
        20 a$=a$ & change$()
        30 STOP
        100 DEFine FuNction change$
        110 a$="after"
        120 RETurn "!"
        130 END DEFine
    """)
    Assert.That(output.Items |> List.exists (function Instruction(374,_,_) -> true | _ -> false), Is.False)
    Assert.That(String.concat "\n" (body output), Does.Contain("265 1 ; A$\n236"))

[<Test>]
let ``direct string append does not treat a user-defined CHR function as pure`` () =
    let output = compile (source """
        10 a$="before"
        20 a$=a$ & CHR$(65)
        30 STOP
        100 DEFine FuNction CHR$(n%)
        110 a$="after"
        120 RETurn "!"
        130 END DEFine
    """)
    Assert.That(output.Items |> List.exists (function Instruction(374,_,_) -> true | _ -> false), Is.False)

[<Test>]
let ``direct string append follows implicit string typing`` () =
    let output = compile (source "10 IMPLICIT$ a,b\n20 a=\"A\":b=\"B\":a=a & b\n30 STOP")
    Assert.That(output.Items |> List.exists (function Instruction(374,_,"A") -> true | _ -> false), Is.True)

// ---------------------------------------------------------------------------
// The specification's examples (section 10)
// ---------------------------------------------------------------------------

let private specExampleProgram =
    let n = SymbolId 0
    { emptyProgram with
        SymbolNames = Map.ofList [ n, "N%" ]
        Globals = [ storage n "N%" HirType.Int GlobalStorage ]
        Main = [ Assign(WriteVar(n, HirType.Int, pos), Binary(Add, literalInt 42, literalInt 1, HirType.Int, pos), pos) ] }

[<Test>]
let ``spec 10.1 integer example produces the reference 108-byte stream`` () =
    let output = generateTurboIrFromHir noWindows specExampleProgram |> expectOk

    Assert.That(toHex output.Bytes, Is.EqualTo(toHex (hexBytes specExampleHex)))
    assertLines """
        999 2 ; vector table
        255
        242 10001
        254
        10000: ; DATA
        251
        255
        10001: ; first initialisation: windows, arrays, strings
        242 10005
        255
        10002: ; program body
        326
        346
        106 42
        106 1
        5
        118 1 ; N%
        220
        242 10007
        254
        10006: ; GLOBAL/EXTERNAL linkage list (empty)
        261 -1 "" ; end of list
        255
        10007:
        255
        10005: ; second initialisation: scalars
        114 1 ; N%
        267
        237 10000
        242 10002
        254
        10003: ; resident routine names
        261 -1 "" ; end of list
        243 10003 ; startup trailer
        358 0 ; own module number
        243 10006
        0
    """ (listingLines output)

[<Test>]
let ``spec 10.1 example compiled from source matches the reference stream`` () =
    let output = compile (source """
        10 TURBO_windo 0
        20 n% = 42 + 1
    """)

    Assert.That(toHex output.Bytes, Is.EqualTo(toHex (hexBytes specExampleHex)))
    Assert.That(output.Warnings, Is.Empty)

[<Test>]
let ``spec 10.2 comparison yields a float condition for 239`` () =
    let output = compile (source """
        10 n% = 11
        20 IF n% > 10 THEN
        30   PRINT "big"
        40 ELSE
        50   PRINT "small"
        60 END IF
    """)

    assertLines """
        106 11
        118 1 ; N%
        109 1 ; N%
        106 10
        10
        239 2000
        106 1
        281
        169 "big"
        186
        203
        242 2001
        2000: ; ELSE
        106 1
        281
        169 "small"
        186
        203
        2001: ; END IF
        220
    """ (body output)

[<Test>]
let ``spec 10.2 integer array element assignment pushes subscripts then value`` () =
    // IDs 2, 3, 4 and 5 for A%, I%, J% and X%, as in the specification.
    let n, a, i, j, x = SymbolId 0, SymbolId 1, SymbolId 2, SymbolId 3, SymbolId 4
    let program =
        { emptyProgram with
            Globals =
                [ storage n "N%" HirType.Int GlobalStorage
                  arrayStorage a "A%" HirType.Int [ 3; 3 ]
                  storage i "I%" HirType.Int GlobalStorage
                  storage j "J%" HirType.Int GlobalStorage
                  storage x "X%" HirType.Int GlobalStorage ]
            Main =
                [ Assign(
                    WriteArrayElem(a, [ ReadVar(i, HirType.Int, pos); ReadVar(j, HirType.Int, pos) ], HirType.Int, pos),
                    ReadVar(x, HirType.Int, pos),
                    pos) ] }

    let output = generateTurboIrFromHir noWindows program |> expectOk

    assertLines """
        106 3
        106 3
        126 1 2 ; A%
        109 3 ; I%
        109 4 ; J%
        109 5 ; X%
        112 2 ; A%
        220
    """ (body output)
    assertLines """
        10001: ; first initialisation: windows, arrays, strings
        234 2 2 ; A%
        242 10005
    """ (section "10001:" "242 10005" output)

[<Test>]
let ``spec 10.3 string literal record is word length text and a pad byte`` () =
    let output = compile (source """
        10 PRINT "Hi!"
    """)

    assertLines """
        106 1
        281
        169 "Hi!"
        186
        203
        220
    """ (body output)
    Assert.That(toHex output.Bytes, Does.Contain("00 A9 00 03 48 69 21 00"))

[<Test>]
let ``spec 10.3 resident procedure call marks the stack and describes its arguments`` () =
    let output = compile (source """
        10 TURBO_windo 0
        20 BEEP 7, 2.0
    """)

    assertLines """
        250
        106 7
        377 2050 16384 ; 2
        227 1 [13 02] ; BEEP
        220
    """ (body output)
    // 227 W(vector) B(2) B(0x13) B(0x02) B(0): integer then comma, float then end, pad.
    Assert.That(toHex output.Bytes, Does.Contain("00 E3 00 01 02 13 02 00"))
    // The resident name list entry: 261 W(1) B(4) "BEEP" and a pad byte.
    Assert.That(toHex output.Bytes, Does.Contain("01 05 00 01 04 42 45 45 50 00"))

// ---------------------------------------------------------------------------
// Constructs
// ---------------------------------------------------------------------------

[<Test>]
let ``arithmetic follows Turbo types, conversions and logical operators`` () =
    let output = compile (source """
        10 a% = 7 : b = 2.5 : s$ = "x"
        20 c = a% + b
        30 d% = a% * 3 - 1
        40 e = a% / 2
        50 f% = a% DIV 2 + a% MOD 3
        60 g = 2 ^ a%
        70 h% = -a%
        80 i = -b
        90 j = NOT a%
        100 k = a% > 1 AND b <= 3 OR s$ = "y" XOR b <> 0
        110 t$ = s$ & a% & b
        120 p% = "lo" INSTR "hello"
        130 q% = b
        140 r = "12"
    """)

    assertLines """
        106 7
        118 1 ; A%
        377 2050 20480 ; 2.5
        150 2 ; B
        169 "x"
        264 15 ; S$
        109 1 ; A%
        320
        141 2 ; B
        37
        150 3 ; C
        109 1 ; A%
        106 3
        7
        106 1
        6
        118 4 ; D%
        109 1 ; A%
        320
        377 2050 16384 ; 2
        40
        150 5 ; E
        109 1 ; A%
        106 2
        8
        109 1 ; A%
        106 3
        20
        5
        118 6 ; F%
        377 2050 16384 ; 2
        109 1 ; A%
        320
        51
        150 7 ; G
        109 1 ; A%
        1
        118 8 ; H%
        141 2 ; B
        33
        150 9 ; I
        109 1 ; A%
        4
        320
        150 10 ; J
        109 1 ; A%
        106 1
        10
        141 2 ; B
        377 2050 24576 ; 3
        46
        54
        265 15 ; S$
        169 "y"
        76
        53
        141 2 ; B
        377 0 0 ; 0
        45
        55
        150 11 ; K
        265 15 ; S$
        109 1 ; A%
        312
        84
        141 2 ; B
        310
        84
        264 16 ; T$
        169 "lo"
        169 "hello"
        90
        118 12 ; P%
        141 2 ; B
        334
        118 13 ; Q%
        169 "12"
        317
        150 14 ; R
        220
    """ (body output)

[<Test>]
let ``string slices, character stores and LEN lower to 175, 176, 375 and 270`` () =
    let output = compile (source """
        10 x$ = "abcdef"
        20 c$ = x$(3)
        30 d$ = x$(2 TO 4)
        40 x$(1) = "Z"
        50 n% = LEN(x$) + LEN(c$ & d$)
    """)

    assertLines """
        169 "abcdef"
        264 4 ; X$
        106 3
        268
        175 4 ; X$
        264 1 ; C$
        106 2
        106 4
        175 4 ; X$
        264 2 ; D$
        106 1
        268
        169 "Z"
        176 4 ; X$
        375 4 ; X$
        265 1 ; C$
        265 2 ; D$
        84
        270
        5
        118 3 ; N%
        220
    """ (body output)

[<Test>]
let ``open-ended slices and slices of array elements lower to 175`` () =
    // x$(3 TO), c$(i)(a TO b), c$(i, a TO b) and c$(i)(a TO), in the program and in a routine.
    let output = compile (source """
        10 DIM c$(3,10)
        20 c$(1) = "Hello"
        30 x$ = "abcdef"
        40 PRINT x$(3 TO), c$(1)(2 TO 4), c$(1, 1 TO 2), c$(1)(3 TO)
        50 show
        60 DEFine PROCedure show
        70 PRINT c$(1)(2 TO 3)
        80 END DEFine
    """)

    assertLines """
        106 3
        106 10
        190 0 1 ; C$
        106 1
        169 "Hello"
        182 1 ; C$
        169 "abcdef"
        264 2 ; X$
        106 1
        281
        106 3
        263
        175 2 ; X$
        186
        201
        106 1
        106 2
        106 4
        175 1 ; C$
        186
        201
        106 1
        106 1
        106 2
        175 1 ; C$
        186
        201
        106 1
        106 3
        263
        175 1 ; C$
        186
        203
        236 65533 ; SHOW
        220
        65533: ; DEFine PROCedure SHOW
        106 1
        281
        106 1
        106 2
        106 3
        175 1 ; C$
        186
        203
        244
    """ (body output)

[<Test>]
let ``arrays are DIMmed at program start and indexed with typed templates`` () =
    let output = compile (source """
        10 DIM a%(5), m(2,3), n$(4,12)
        20 a%(2) = 9
        30 m(1,2) = a%(2) / 4
        40 n$(3) = "name"
        50 n$(1,2) = "q"
        60 PRINT n$(3), n$(1,2)
    """)

    assertLines """
        106 5
        126 0 1 ; A%
        106 2
        106 3
        158 1 2 ; M
        106 4
        106 12
        190 0 3 ; N$
        106 2
        106 9
        112 1 ; A%
        106 1
        106 2
        106 2
        111 1 ; A%
        320
        377 2051 16384 ; 4
        40
        144 2 ; M
        106 3
        169 "name"
        182 3 ; N$
        106 1
        106 2
        268
        169 "q"
        176 3 ; N$
        106 1
        281
        106 3
        263
        263
        175 3 ; N$
        186
        201
        106 1
        106 2
        268
        175 3 ; N$
        186
        203
        220
    """ (body output)
    assertLines """
        10001: ; first initialisation: windows, arrays, strings
        247 1 0 0 2 7 256 202 256 0 ; window #1
        247 2 0 0 7 2 256 202 0 0 ; window #2
        247 0 0 0 0 4 512 50 0 206 ; window #0
        234 1 1 ; A%
        234 2 2 ; M
        234 2 3 ; N$
        242 10005
    """ (section "10001:" "242 10005" output)

[<Test>]
let ``DIM runs where it stands, with computed bounds and string lengths`` () =
    // Parse_key_Decl (P 24146-24254): each bound is an integer expression; DIM c$(20) is
    // 253 with a one-bound descriptor, LOCal s$(12) is 249, LOCal t(k) is 147.
    let output = compile (source """
        10 n = 5
        20 DIM a(n), c$(20)
        30 show 4
        40 DEFine PROCedure show(k)
        50   LOCal t(k), s$(12)
        60   t(1) = k : s$ = "x"
        70 END DEFine
    """)

    assertLines """
        377 2051 20480 ; 5
        150 3 ; N
        141 3 ; N
        334
        158 0 1 ; A
        106 20
        253 2 ; C$
        377 2051 16384 ; 4
        236 65532 ; SHOW
        220
        65532: ; DEFine PROCedure SHOW
        142 5 ; K
        150 5 ; K
        141 5 ; K
        334
        147 0 7 ; T
        106 12
        249 6 ; S$
        106 1
        141 5 ; K
        144 7 ; T
        169 "x"
        264 6 ; S$
        244
    """ (body output)
    assertLines """
        234 1 1 ; A
        234 1 2 ; C$
        262 6 ; S$
        234 1 7 ; T
        242 10005
    """ (section "234 1 1" "242 10005" output)

[<Test>]
let ``PRINT lowers items, commas, channels and a kept cursor`` () =
    let output = compile (source """
        10 PRINT
        20 PRINT "a", 1; 2.5
        30 PRINT #2, "x";
        40 PRINT "p",
        50 PRINT #0, "y"
    """)

    assertLines """
        106 1
        281
        203
        106 1
        281
        169 "a"
        186
        201
        106 1
        312
        186
        377 2050 20480 ; 2.5
        310
        186
        203
        106 2
        281
        169 "x"
        186
        106 1
        281
        169 "p"
        186
        201
        263
        281
        169 "y"
        186
        203
        220
    """ (body output)

[<Test>]
let ``PRINT keeps '!' and TO as 204 and 205`` () =
    // As Decode_Print_Input (P 21798-21810): TO takes the column then 205 and swallows the
    // separator after it; a trailing '!' emits nothing but still keeps the cursor.
    let output = compile (source """
        10 PRINT "a"!"b"
        20 PRINT "ab" TO 6;"x"
        30 PRINT TO 3,"y"
        40 PRINT "p"!
        50 PRINT "z" TO 4
    """)

    assertLines """
        106 1
        281
        169 "a"
        186
        204
        169 "b"
        186
        203
        106 1
        281
        169 "ab"
        186
        106 6
        205
        169 "x"
        186
        203
        106 1
        281
        106 3
        205
        169 "y"
        186
        203
        106 1
        281
        169 "p"
        186
        106 1
        281
        169 "z"
        186
        106 4
        205
        220
    """ (body output)

[<Test>]
let ``== lowers to the almost-equal comparisons 75 and 43, and to 12 for integers`` () =
    let output = compile (source """
        10 a$ = "abc" : b = 1.00000001 : i% = 3
        20 PRINT a$ == "ABC"
        30 PRINT b == 1
        40 PRINT i% == 3
    """)

    assertLines """
        169 "abc"
        264 1 ; A$
        138 2049 16384 11 ; 1.0000000102445483
        150 2 ; B
        106 3
        118 3 ; I%
        106 1
        281
        265 1 ; A$
        169 "ABC"
        75
        310
        186
        203
        106 1
        281
        141 2 ; B
        377 2049 16384 ; 1
        43
        310
        186
        203
        106 1
        281
        109 3 ; I%
        106 3
        12
        310
        186
        203
        220
    """ (body output)

[<Test>]
let ``whole arrays pass by reference and an omitted argument gets the empty value`` () =
    // An indexed formal is a reference (294) and the array actual pushes its vector (246); the
    // omitted middle argument is the float formal's empty value, 376 0 (P 21302-21322).
    let output = compile (source """
        10 DIM a(3)
        20 fill a
        30 PRINT DIMN(a)
        40 test 1,,3
        50 DEFine PROCedure fill(x)
        60   x(1) = 7
        70 END DEFine
        80 DEFine PROCedure test(p,q,r)
        90 END DEFine
    """)

    assertLines """
        106 3
        158 0 1 ; A
        246 1 ; A
        236 65534 ; FILL
        106 1
        281
        106 1
        266 1 1 ; A
        312
        186
        203
        377 2049 16384 ; 1
        376 0
        377 2050 24576 ; 3
        236 65532 ; TEST
        220
        65534: ; DEFine PROCedure FILL
        294 3 ; X
        106 1
        377 2051 28672 ; 7
        144 3 ; X
        244
        65532: ; DEFine PROCedure TEST
        142 7 ; R
        150 7 ; R
        142 6 ; Q
        150 6 ; Q
        142 5 ; P
        150 5 ; P
        244
    """ (body output)

[<Test>]
let ``INPUT reads into variables and array elements on a channel`` () =
    let output = compile (source """
        10 DIM v(3)
        20 INPUT "name"; n$
        30 INPUT #0, v(1), k%
    """)

    assertLines """
        106 3
        158 0 3 ; V
        106 1
        282
        169 "name"
        186
        180
        264 2 ; N$
        203
        263
        282
        106 1
        148
        144 3 ; V
        116
        118 1 ; K%
        203
        220
    """ (body output)

[<Test>]
let ``FOR loops use the range, instance, NEXT and EXIT protocol`` () =
    let output = compile (source """
        10 FOR i% = 1 TO 10 STEP 2
        20 IF i% = 5 THEN NEXT i%
        30 IF i% = 9 THEN EXIT i%
        40 PRINT i%
        50 END FOR i%
        60 FOR x = 0 TO 1 STEP 0.25 : PRINT x : END FOR x
        70 FOR y = 1 TO 3 : PRINT y : END FOR y
        80 FOR k = 1, 3 TO 5, 9 : PRINT k : END FOR k
    """)

    assertLines """
        106 1
        106 10
        106 2
        357 2001
        26 1 2000 ; I%
        355
        2000: ; FOR I%
        109 1 ; I%
        106 5
        12
        239 2002
        230 1 ; I%
        2002: ; END IF
        109 1 ; I%
        106 9
        12
        239 2003
        381 2001
        2003: ; END IF
        106 1
        281
        109 1 ; I%
        312
        186
        203
        230 1 ; I%
        378 2001
        377 0 0 ; 0
        377 2049 16384 ; 1
        377 2047 16384 ; 0.25
        357 2005
        58 3 2004 ; X
        355
        2004: ; FOR X
        106 1
        281
        141 3 ; X
        310
        186
        203
        232 3 ; X
        378 2005
        377 2049 16384 ; 1
        377 2050 24576 ; 3
        357 2007
        360 4 2006 ; Y
        355
        2006: ; FOR Y
        106 1
        281
        141 4 ; Y
        310
        186
        203
        232 4 ; Y
        378 2007
        377 2049 16384 ; 1
        56 2 2008 ; K
        377 2050 24576 ; 3
        377 2051 20480 ; 5
        357 2009
        360 2 2008 ; K
        377 2052 18432 ; 9
        56 2 2008 ; K
        355
        2008: ; FOR K
        106 1
        281
        141 2 ; K
        310
        186
        203
        232 2 ; K
        378 2009
        220
    """ (body output)
    assertLines """
        10005: ; second initialisation: scalars
        101 1 ; I%
        133 2 ; K
        133 3 ; X
        133 4 ; Y
        267
    """ (section "10005:" "267" output)

[<Test>]
let ``REPeat loops jump back with 242 and use 238 for NEXT and 381 for EXIT`` () =
    let output = compile (source """
        10 n% = 0
        20 REPeat loop
        30 n% = n% + 1
        40 IF n% < 3 THEN NEXT loop
        50 IF n% > 5 THEN EXIT loop
        60 END REPeat loop
    """)

    assertLines """
        263
        118 1 ; N%
        2000: ; REPeat
        109 1 ; N%
        106 1
        5
        118 1 ; N%
        109 1 ; N%
        106 3
        15
        239 2002
        238 2000
        2002: ; END IF
        109 1 ; N%
        106 5
        10
        239 2003
        381 2001
        2003: ; END IF
        242 2000
        2001: ; END REPeat
        220
    """ (body output)

[<Test>]
let ``GO TO, GO SUB, RETurn and ON tables branch to line labels`` () =
    let output = compile (source """
        5 n% = 1
        10 GO TO 40
        20 PRINT "skipped"
        40 GO SUB 100
        50 ON n% GO TO 20, 40
        60 ON n% GO SUB 100, 110
        70 STOP
        100 PRINT "a"
        110 RETurn
    """)

    assertLines """
        106 1
        118 1 ; N%
        242 20040
        20020: ; line 20
        106 1
        281
        169 "skipped"
        186
        203
        20040: ; line 40
        236 20100
        109 1 ; N%
        240 2
        254
        243 20020
        243 20040
        255
        109 1 ; N%
        241 2 2000
        254
        243 20100
        243 20110
        255
        2000: ; after ON GO SUB
        220
        20100: ; line 100
        106 1
        281
        169 "a"
        186
        203
        20110: ; line 110
        244
        220
    """ (body output)

[<Test>]
let ``procedures and functions bind formals in reverse and declare locals`` () =
    let output = compile (source """
        10 c = 0 : w$ = "hi"
        30 bump c, w$
        50 PRINT greet$(w$), half(7)
        60 DEFine PROCedure bump(n, s$)
        70 REFERENCE n
        80 LOCal k%, m$, z(2)
        90 n = n + 1 : z(1) = n : k% = LEN(s$) : m$ = s$
        100 END DEFine
        110 DEFine FuNction greet$(who$)
        120 RETurn "Hi " & who$
        130 END DEFine
        140 DEFine FuNction half(v)
        150 RETurn v / 2
        160 END DEFine
    """)

    assertLines """
        999 13 ; vector table
        255
        242 10001
        254
        10000: ; DATA
        251
        255
        10001: ; first initialisation: windows, arrays, strings
        247 1 0 0 2 7 256 202 256 0 ; window #1
        247 2 0 0 7 2 256 202 0 0 ; window #2
        247 0 0 0 0 4 512 50 0 206 ; window #0
        262 2 ; W$
        262 5 ; S$
        262 7 ; M$
        234 1 8 ; Z
        262 10 ; WHO$
        242 10005
        255
        10002: ; program body
        326
        346
        377 0 0 ; 0
        150 1 ; C
        169 "hi"
        264 2 ; W$
        246 1 ; C
        246 2 ; W$
        236 65533 ; BUMP
        106 1
        281
        246 2 ; W$
        356 65527 ; GREET$
        260
        186
        201
        377 2051 28672 ; 7
        356 65525 ; HALF
        310
        186
        203
        220
        65533: ; DEFine PROCedure BUMP
        294 5 ; S$
        294 4 ; N
        110 6 ; K%
        106 128
        249 7 ; M$
        106 2
        147 0 8 ; Z
        141 4 ; N
        377 2049 16384 ; 1
        37
        150 4 ; N
        106 1
        141 4 ; N
        144 8 ; Z
        375 5 ; S$
        118 6 ; K%
        265 5 ; S$
        264 7 ; M$
        244
        65527: ; DEFine FuNction GREET$
        294 10 ; WHO$
        169 "Hi "
        265 10 ; WHO$
        84
        259
        244
        244
        65525: ; DEFine FuNction HALF
        142 12 ; V
        150 12 ; V
        141 12 ; V
        377 2050 16384 ; 2
        40
        244
        244
        242 10007
        254
        10006: ; GLOBAL/EXTERNAL linkage list (empty)
        261 -1 "" ; end of list
        255
        10007:
        255
        10005: ; second initialisation: scalars
        146 1 ; C
        146 4 ; N
        114 6 ; K%
        146 12 ; V
        267
        237 10000
        242 10002
        254
        10003: ; resident routine names
        261 -1 "" ; end of list
        243 10003 ; startup trailer
        358 0 ; own module number
        243 10006
        0
    """ (listingLines output)

[<Test>]
let ``DATA uses compressed, plain and float records and RESTORE labels`` () =
    let output = compile (source """
        10 RESTORE 100
        20 READ a, b$, c%
        30 RESTORE
        40 DATA 0, 25670, 25671, -2998, -2999, 1.5, 3.0, 100000
        100 DATA 7, "seven", -1
    """)

    assertLines """
        237 2000
        145
        150 1 ; A
        177
        264 2 ; B$
        113
        118 3 ; C%
        237 10000
        220
    """ (body output)
    assertLines """
        10000: ; DATA
        358 -7096 ; 0
        358 -32766 ; 25670
        107 25671
        358 -4098 ; -2998
        107 -2999
        139 2049 24576 0 ; 1.5
        358 -7099 ; 3
        139 2065 25000 0 ; 100000
        2000: ; DATA line 100
        358 -7103 ; 7
        171 "seven"
        358 -7095 ; -1
        251
    """ (section "10000:" "251" output)

[<Test>]
let ``WHEN ERROR installs a threaded handler with RETRY and CONTINUE`` () =
    let output = compile (source """
        10 WHEN ERROR
        20 PRINT ERNUM, ERLIN
        30 IF ERNUM = -7 THEN RETRY
        40 CONTINUE
        50 END WHEN
        60 OPEN #3, "nofile"
    """)

    assertLines """
        255
        327 2000
        106 1
        281
        383
        312
        186
        201
        384
        312
        186
        203
        383
        106 -7
        12
        239 2001
        255
        325
        2001: ; END IF
        364
        364
        2000: ; END WHEN
        250
        106 3
        169 "nofile"
        227 1 [93 01] ; OPEN
        220
    """ (body output)

[<Test>]
let ``built-ins use their templates and other routines go through the resident list`` () =
    let output = compile (source """
        10 a$ = CHR$(65) & FILL$("-", 3)
        20 c% = CODE(a$)
        30 POKE 131072, 255 : p% = PEEK(131072) : q = PEEK_L(131072)
        40 r = RESPR(100)
        50 e = EOF(#3) : d = PI
        60 x = RND(1 TO 6) : y = SIN(1)
        70 INK #2, 7 : CLS : AT 1, 2
        80 z$ = INKEY$
    """)

    assertLines """
        106 65
        273
        169 "-"
        106 3
        274
        84
        264 1 ; A$
        265 1 ; A$
        269
        118 2 ; C%
        377 2066 16384 ; 131072
        377 2056 32640 ; 255
        278
        377 2066 16384 ; 131072
        271
        118 5 ; P%
        377 2066 16384 ; 131072
        276
        150 6 ; Q
        377 2055 25600 ; 100
        275
        150 7 ; R
        106 3
        222
        150 4 ; E
        138 2050 25735 60753 ; PI
        150 3 ; D
        106 1
        106 6
        224 2 11 [53 03] ; RND
        150 8 ; X
        377 2049 16384 ; 1
        224 2 12 [02] ; SIN
        150 9 ; Y
        250
        106 2
        106 7
        227 13 [93 03] ; INK
        250
        227 14 [] ; CLS
        250
        106 1
        106 2
        227 15 [13 03] ; AT
        224 1 16 [] ; INKEY$
        264 10 ; Z$
        220
    """ (body output)
    assertLines """
        10003: ; resident routine names
        261 11 "RND" ; RND
        261 12 "SIN" ; SIN
        261 13 "INK" ; INK
        261 14 "CLS" ; CLS
        261 15 "AT" ; AT
        261 16 "INKEY$" ; INKEY$
        261 -1 "" ; end of list
        243 10003 ; startup trailer
        358 0 ; own module number
        243 10006
        0
    """ (section "10003:" "0" output)

[<Test>]
let ``resident names keep Turbo Toolkit's mixed-case spelling`` () =
    // Turbo's runtime matches names in SuperBASIC's name list byte for byte, and Turbo Toolkit
    // defines GetHEAD and SetHEAD in mixed case, so GETHEAD would not be found.
    let output = compile (source """
        10 gethead #3,1000
        20 SETHEAD #3,1000
        30 Print_Using #1,"#",1
    """)
    let names =
        listingLines output
        |> List.filter (fun line -> line.StartsWith "261 " && not (line.StartsWith "261 -1"))
        |> List.map (fun line -> line.Split('"').[1])
    Assert.That(String.concat " " names, Is.EqualTo("GetHEAD SetHEAD PRINT_USING"))

[<Test>]
let ``MANIFEST constants are folded and IMPLICIT% types storage`` () =
    let output = compile (source """
        10 MANIFEST limit = 10
        20 IMPLICIT% count
        30 count = limit * 2
        40 PRINT count
    """)

    assertLines """
        106 10
        106 2
        7
        118 1 ; COUNT
        106 1
        281
        109 1 ; COUNT
        312
        186
        203
        220
    """ (body output)
    assertLines """
        10005: ; second initialisation: scalars
        114 1 ; COUNT
        267
    """ (section "10005:" "267" output)

[<Test>]
let ``missing arguments get empty values and a whole array passes by REFERENCE`` () =
    let table, routine, arr, value, count, text = SymbolId 0, SymbolId 1, SymbolId 2, SymbolId 3, SymbolId 4, SymbolId 5
    let program =
        { emptyProgram with
            Globals = [ arrayStorage table "T" HirType.Float [ 4 ] ]
            Routines =
                [ procedure routine "FILL"
                    [ parameter arr "FILL" "ARR" (HirType.Array HirType.Float) ReferenceBinding
                      parameter value "FILL" "V" HirType.Float FlexibleBinding
                      parameter count "FILL" "K%" HirType.Int FlexibleBinding
                      parameter text "FILL" "S$" HirType.String FlexibleBinding ]
                    [ Assign(WriteArrayElem(arr, [ literalInt 1 ], HirType.Float, pos), ReadVar(value, HirType.Float, pos), pos) ] ]
            Main = [ ProcCall(routine, None, [ ValueArg(ReadVar(table, HirType.Array HirType.Float, pos)) ], pos) ] }

    let output = generateTurboIrFromHir noWindows program |> expectOk

    assertLines """
        106 4
        158 0 1 ; T
        246 1 ; T
        376 0
        263
        169 ""
        259
        236 65534 ; FILL
        220
        65534: ; DEFine PROCedure FILL
        293 6 ; S$
        110 5 ; K%
        118 5 ; K%
        142 4 ; V
        150 4 ; V
        294 3 ; ARR
        106 1
        141 4 ; V
        144 3 ; ARR
        244
    """ (body output)
    assertLines """
        10001: ; first initialisation: windows, arrays, strings
        234 1 1 ; T
        262 6 ; S$
        242 10005
    """ (section "10001:" "242 10005" output)

[<Test>]
let ``DIMN takes the requested dimension on the stack and the declared bound count`` () =
    let m, d, dimn = SymbolId 0, SymbolId 1, SymbolId 2
    let program =
        { emptyProgram with
            SymbolNames = Map.ofList [ dimn, "DIMN" ]
            Globals = [ arrayStorage m "M" HirType.Float [ 2; 3 ]; storage d "D" HirType.Float GlobalStorage ]
            Main =
                [ Assign(
                    WriteVar(d, HirType.Float, pos),
                    CallFunc(dimn, [ ValueArg(ReadVar(m, HirType.Array HirType.Float, pos)); ValueArg(literalInt 2) ], HirType.Int, pos),
                    pos) ] }

    let output = generateTurboIrFromHir noWindows program |> expectOk

    assertLines """
        106 2
        106 3
        158 1 1 ; M
        106 2
        266 1 2 ; M
        320
        150 2 ; D
        220
    """ (body output)

[<Test>]
let ``line numbers option emits 248 at each numbered line`` () =
    let text = source """
        10 PRINT 1
        20 GO TO 10
    """
    let withLineNumbers options = { options with LineNumbers = true }
    let output = compileWith withLineNumbers text |> expectOk

    assertLines """
        20010: ; line 10
        248 10
        106 1
        281
        106 1
        312
        186
        203
        248 20
        242 20010
        220
    """ (body output)

[<Test>]
let ``a source file saved in the QL character set keeps its accented letters`` () =
    // 10 PRINT "Se<0x96>or <0x60>" is not valid UTF-8, so it is read as QL text: o-acute and pound.
    let ascii (text: string) = Text.Encoding.ASCII.GetBytes text
    let bytes =
        Array.concat [ ascii "10 PRINT \"Se"; [| 0x96uy |]; ascii "or "; [| 0x60uy |]; ascii "\"\n" ]
    let state, hir = lowerFile bytes
    let output = generateTurboIrFromHir (turboIrOptionsFromState state) hir |> expectOk

    Assert.That(toHex output.Bytes, Does.Contain("00 A9 00 07 53 65 96 6F 72 20 60 00"))

[<Test>]
let ``string literals are written in the QL character set`` () =
    let output = compile (source "10 PRINT \"ó£é\"")

    // o-acute is 0x96, the pound sign 0x60 and e-acute 0x83 in the QL character set.
    Assert.That(toHex output.Bytes, Does.Contain("00 A9 00 03 96 60 83 00"))

[<Test>]
let ``warnings name directives and extensions`` () =
    let output = compile (source """
        10 TURBO_taskn "demo"
        20 a$ = LEFT$("abc", 2)
    """)

    assertLines """
        169 "abc"
        106 2
        224 1 2 [11 03] ; LEFT$
        264 1 ; A$
        220
    """ (body output)
    Assert.That(output.Warnings.Length, Is.EqualTo(2))
    Assert.That(output.Warnings[0], Does.Contain("TURBO_taskn"))
    Assert.That(output.Warnings[1], Does.Contain("'LEFT$' is not a QL ROM keyword"))

// Turbo compiles OPTION_CMD$, PEEK$ and POKE$ to library templates 291, 379 and 380, not
// resident calls (its name table, P 11666, 11882, 11902): the Toolkit's resident OPTION_CMD$
// cannot see a compiled job's command string. A '#' on a resident function's argument is
// marked in the argument's descriptor, as on a procedure's.
[<Test>]
let ``OPTION_CMD$, PEEK$ and POKE$ are library templates and a function's '#' is kept`` () =
    let output = compile (source """
        10 a$ = OPTION_CMD$
        20 b$ = PEEK$(131072, 5)
        30 POKE$ 131072, "abc"
        40 c$ = INKEY$(#1)
    """)

    assertLines """
        291
        264 1 ; A$
        377 2066 16384 ; 131072
        106 5
        379
        264 2 ; B$
        377 2066 16384 ; 131072
        169 "abc"
        380
        106 1
        224 1 4 [83] ; INKEY$
        264 3 ; C$
        220
    """ (body output)
    let residents = listingLines output |> List.filter (fun line -> line.StartsWith "261 " && not (line.StartsWith "261 -1"))
    Assert.That(residents, Is.EqualTo<string list>([ "261 4 \"INKEY$\" ; INKEY$" ]))

// Turbo passes these to its code generator in the intercom block, not in the IR
// (P 14102-14106): the last of each wins, and Stk_Set% and Ev adjust the stack.
[<Test>]
let ``TURBO_objdat and TURBO_objstk give the job's dataspace and stack`` () =
    let intercom text = intercomDirectives (snd (lowerSource (source text)))
    Assert.That(intercom "10 PRINT 1", Is.EqualTo({ DataspaceKiB = None; StackSize = None }))
    Assert.That(intercom "10 TURBO_objdat 100\n20 TURBO_objstk 351", Is.EqualTo({ DataspaceKiB = Some 100; StackSize = Some 352 }))
    Assert.That(intercom "10 TURBO_objstk 400\n20 TURBO_objstk 200\n30 TURBO_objdat 5\n40 TURBO_objdat 7", Is.EqualTo({ DataspaceKiB = Some 7; StackSize = Some 348 }))
    Assert.That(intercom "10 TURBO_objstk 40000", Is.EqualTo({ DataspaceKiB = None; StackSize = Some 32000 }))

// DATA_AREA is the Turbo Toolkit's name for TURBO_objdat (P 14066).
[<Test>]
let ``DATA_AREA gives the job's dataspace as TURBO_objdat does`` () =
    let intercom text = intercomDirectives (snd (lowerSource (source text)))
    Assert.That(intercom "10 DATA_AREA 37\n20 PRINT 1", Is.EqualTo({ DataspaceKiB = Some 37; StackSize = None }))

// Byte 0x7F, the QL's copyright sign, reaches the program unchanged.
[<Test>]
let ``a string holding byte 0x7F keeps that byte`` () =
    let state, hir = lowerFile [| yield! "10 a$=\""B |> Seq.map byte; 0x7Fuy; yield! "\":PRINT a$\n"B |> Seq.map byte |]
    match generateTurboExecutableFromLoweredHirWithRegisterAllocation HirTurboOptimizer.defaultOptions false false state "t" hir with
    | Result.Ok(_, executable) ->
        let bytes = TurboCodegen.executableFile executable
        Assert.That(bytes |> Array.windowed 3 |> Array.exists (fun w -> w = [| 0uy; 1uy; 0x7Fuy |]), Is.True)
    | Result.Error errors -> failwith (String.concat "; " errors)

[<Test>]
let ``TURBO_objdat sizes the executable's dataspace`` () =
    let state, hir = lowerSource (source "10 TURBO_objdat 100\n20 PRINT 1")
    match generateTurboExecutableFromLoweredHirWithRegisterAllocation HirTurboOptimizer.defaultOptions false false state "t" hir with
    | Result.Ok(_, executable) -> Assert.That(executable.Dataspace, Is.EqualTo(100 * 1024))
    | Result.Error errors -> failwith (String.concat "; " errors)

[<Test>]
let ``Turbo settings follow source order across main and routine bodies`` () =
    let state, hir = lowerSource (source """
        100 TURBO_objstk 600
        110 DEFine PROCedure unused
        120 TURBO_objdat 1
        130 TURBO_windo 3
        140 TURBO_objstk 702
        150 END DEFine
        160 TURBO_objdat 50:TURBO_objdat 100
        170 TURBO_windo 0
        180 STOP
    """)
    Assert.That(intercomDirectives hir, Is.EqualTo({ DataspaceKiB = Some 100; StackSize = Some 702 }))
    match generateTurboExecutableFromLoweredHirWithRegisterAllocation HirTurboOptimizer.defaultOptions false false state "t" hir with
    | Result.Ok(ir, executable) ->
        Assert.That(executable.Dataspace, Is.EqualTo(100 * 1024))
        Assert.That(ir.Items |> List.exists (function Instruction(247, _, _) -> true | _ -> false), Is.False)
    | Result.Error errors -> Assert.Fail(String.concat "; " errors)

[<Test>]
let ``TURBO_objdat without a constant is an error`` () =
    let errors = compileWith id (source "10 TURBO_objdat size%\n20 PRINT 1") |> expectErrors
    Assert.That(errors, Has.Some.Contains("TURBO_objdat needs a constant integer"))

[<Test>]
let ``resident routine arguments keep TO, a leading TO and a later '#'`` () =
    // Ad_Hoc_Para_List (P 21494-21566): each descriptor is separator * 16 + type, bit 7 for '#';
    // the empty argument before a leading TO has type 0 and pushes nothing.
    let output = compile (source """
        10 LINE 0,0 TO 10,10
        20 LINE TO 20,5
        30 ARC TO 10,20,1.5
        40 LINE #2,1,2 TO 3,4 TO 5,6
        50 CLOSE #3,#4
    """)

    assertLines """
        250
        263
        263
        106 10
        106 10
        227 1 [13 53 13 03] ; LINE
        250
        106 20
        106 5
        227 1 [50 13 03] ; LINE
        250
        106 10
        106 20
        377 2049 24576 ; 1.5
        227 2 [50 13 13 02] ; ARC
        250
        106 2
        106 1
        106 2
        106 3
        106 4
        106 5
        106 6
        227 1 [93 13 53 13 53 13 03] ; LINE
        250
        106 3
        106 4
        227 3 [93 83] ; CLOSE
        220
    """ (body output)
    Assert.That(output.Warnings, Is.Empty)

// ---------------------------------------------------------------------------
// Constructs with no IR form are errors
// ---------------------------------------------------------------------------

[<Test>]
let ``RUN jumps to the program body and RUN n to line n`` () =
    let output = compile (source "10 PRINT 1\n20 RUN 10\n30 RUN")

    Assert.That(listingLines output, Does.Contain("20010: ; line 10"))
    Assert.That(body output, Does.Contain("242 20010"))
    Assert.That(body output, Does.Contain("242 10002"))

[<Test>]
let ``characters outside the QL character set are rejected`` () =
    let errors = compileWith id (source "10 PRINT \"☃\"") |> expectErrors

    Assert.That(errors[0], Does.Contain("U+2603"))

[<Test>]
let ``a computed GO TO is rejected`` () =
    let n = SymbolId 0
    let program =
        { emptyProgram with
            Globals = [ storage n "N%" HirType.Int GlobalStorage ]
            Main = [ LineNumber(10, pos); Goto(ReadVar(n, HirType.Int, pos), pos) ] }

    let errors = generateTurboIrFromHir noWindows program |> expectErrors

    Assert.That(errors[0], Does.Contain("GO TO needs a constant line number"))

[<Test>]
let ``a by-reference parameter rejects an expression argument`` () =
    let routine, formal = SymbolId 0, SymbolId 1
    let program =
        { emptyProgram with
            Routines = [ procedure routine "R" [ parameter formal "R" "N" HirType.Float ReferenceBinding ] [] ]
            Main = [ ProcCall(routine, None, [ ValueArg(literalInt 3) ], pos) ] }

    let errors = generateTurboIrFromHir noWindows program |> expectErrors

    Assert.That(errors[0], Does.Contain("by-reference parameter 'N' of 'R' needs a variable or array name"))

[<Test>]
let ``an array passed to a parameter that is assigned as a variable is rejected`` () =
    let table, routine, formal = SymbolId 0, SymbolId 1, SymbolId 2
    let body = [ Assign(WriteVar(formal, HirType.Float, pos), literalInt 1, pos) ]
    let program =
        { emptyProgram with
            Globals = [ arrayStorage table "T" HirType.Float [ 4 ] ]
            Routines = [ procedure routine "Q" [ parameter formal "Q" "X" HirType.Float FlexibleBinding ] body ]
            Main = [ ProcCall(routine, None, [ ValueArg(ReadVar(table, HirType.Array HirType.Float, pos)) ], pos) ] }

    let errors = generateTurboIrFromHir noWindows program |> expectErrors

    Assert.That(errors[0], Does.Contain("'X' is an array and cannot be assigned as a simple variable"))

// ---------------------------------------------------------------------------
// A whole program
// ---------------------------------------------------------------------------

[<Test>]
let ``a whole program lowers to the exact stream`` () =
    let output = compile (source """
        100 REMark Scores: read, sort and report a table
        110 TURBO_windo 1
        120 DIM score%(5), name$(5,10)
        130 count% = 0
        140 REPeat read_loop
        150   READ who$, pts%
        160   IF who$ = "end" THEN EXIT read_loop
        170   count% = count% + 1
        180   name$(count%) = who$ : score%(count%) = pts%
        190 END REPeat read_loop
        200 sort count%
        210 CLS
        220 FOR i% = 1 TO count%
        230   PRINT rank$(i%); " "; name$(i%), score%(i%)
        240 END FOR i%
        250 PRINT "Average: "; average(count%)
        260 STOP
        270 DEFine PROCedure sort(n%)
        280   LOCal i%, j%, t%, t$
        290   FOR i% = 1 TO n% - 1
        300     FOR j% = i% + 1 TO n%
        310       IF score%(j%) > score%(i%) THEN
        320         t% = score%(i%) : score%(i%) = score%(j%) : score%(j%) = t%
        330         t$ = name$(i%) : name$(i%) = name$(j%) : name$(j%) = t$
        340       END IF
        350     END FOR j%
        360   END FOR i%
        370 END DEFine
        380 DEFine FuNction rank$(r%)
        390   IF r% = 1 THEN RETurn "1st"
        400   RETurn r% & "th"
        410 END DEFine
        420 DEFine FuNction average(n%)
        430   LOCal k%, total
        440   total = 0
        450   FOR k% = 1 TO n% : total = total + score%(k%) : END FOR k%
        460   RETurn total / n%
        470 END DEFine
        480 DATA "Ann", 72, "Bob", 65, "Cy", 91
        490 DATA "end", 0
    """)

    assertLines """
        999 18 ; vector table
        255
        242 10001
        254
        10000: ; DATA
        171 "Ann"
        358 -7168 ; 72
        171 "Bob"
        358 -7161 ; 65
        171 "Cy"
        358 -7187 ; 91
        171 "end"
        358 -7096 ; 0
        251
        255
        10001: ; first initialisation: windows, arrays, strings
        247 1 0 0 2 7 256 202 256 0 ; window #1
        234 2 3 ; NAME$
        234 1 5 ; SCORE%
        262 6 ; WHO$
        262 10 ; T$
        242 10005
        255
        10002: ; program body
        326
        346
        106 5
        126 0 5 ; SCORE%
        106 5
        106 10
        190 0 3 ; NAME$
        263
        118 1 ; COUNT%
        2000: ; REPeat
        177
        264 6 ; WHO$
        113
        118 4 ; PTS%
        265 6 ; WHO$
        169 "end"
        76
        239 2002
        381 2001
        2002: ; END IF
        109 1 ; COUNT%
        106 1
        5
        118 1 ; COUNT%
        109 1 ; COUNT%
        265 6 ; WHO$
        182 3 ; NAME$
        109 1 ; COUNT%
        109 4 ; PTS%
        112 5 ; SCORE%
        242 2000
        2001: ; END REPeat
        246 1 ; COUNT%
        236 65529 ; SORT
        250
        227 17 [] ; CLS
        106 1
        109 1 ; COUNT%
        106 1
        357 2004
        26 2 2003 ; I%
        355
        2003: ; FOR I%
        106 1
        281
        246 2 ; I%
        356 65524 ; RANK$
        260
        186
        169 " "
        186
        109 2 ; I%
        263
        263
        175 3 ; NAME$
        186
        201
        109 2 ; I%
        111 5 ; SCORE%
        312
        186
        203
        230 2 ; I%
        378 2004
        106 1
        281
        169 "Average: "
        186
        246 1 ; COUNT%
        356 65522 ; AVERAGE
        310
        186
        203
        220
        220
        65529: ; DEFine PROCedure SORT
        294 8 ; N%
        102 2 ; I%
        102 9 ; J%
        106 128
        249 10 ; T$
        110 11 ; T%
        106 1
        109 8 ; N%
        106 1
        6
        106 1
        357 2006
        26 2 2005 ; I%
        355
        2005: ; FOR I%
        109 2 ; I%
        106 1
        5
        109 8 ; N%
        106 1
        357 2008
        26 9 2007 ; J%
        355
        2007: ; FOR J%
        109 9 ; J%
        111 5 ; SCORE%
        109 2 ; I%
        111 5 ; SCORE%
        10
        239 2009
        109 2 ; I%
        111 5 ; SCORE%
        118 11 ; T%
        109 2 ; I%
        109 9 ; J%
        111 5 ; SCORE%
        112 5 ; SCORE%
        109 9 ; J%
        109 11 ; T%
        112 5 ; SCORE%
        109 2 ; I%
        263
        263
        175 3 ; NAME$
        264 10 ; T$
        109 2 ; I%
        109 9 ; J%
        263
        263
        175 3 ; NAME$
        182 3 ; NAME$
        109 9 ; J%
        265 10 ; T$
        182 3 ; NAME$
        2009: ; END IF
        230 9 ; J%
        378 2008
        230 2 ; I%
        378 2006
        244
        65524: ; DEFine FuNction RANK$
        294 13 ; R%
        109 13 ; R%
        106 1
        12
        239 2010
        169 "1st"
        259
        244
        2010: ; END IF
        109 13 ; R%
        312
        169 "th"
        84
        259
        244
        244
        65522: ; DEFine FuNction AVERAGE
        294 8 ; N%
        102 15 ; K%
        142 16 ; TOTAL
        377 0 0 ; 0
        150 16 ; TOTAL
        106 1
        109 8 ; N%
        106 1
        357 2012
        26 15 2011 ; K%
        355
        2011: ; FOR K%
        141 16 ; TOTAL
        109 15 ; K%
        111 5 ; SCORE%
        320
        37
        150 16 ; TOTAL
        230 15 ; K%
        378 2012
        141 16 ; TOTAL
        109 8 ; N%
        320
        40
        244
        244
        242 10007
        254
        10006: ; GLOBAL/EXTERNAL linkage list (empty)
        261 -1 "" ; end of list
        255
        10007:
        255
        10005: ; second initialisation: scalars
        114 1 ; COUNT%
        101 2 ; I%
        114 4 ; PTS%
        114 8 ; N%
        114 9 ; J%
        114 11 ; T%
        114 13 ; R%
        114 15 ; K%
        146 16 ; TOTAL
        267
        237 10000
        242 10002
        254
        10003: ; resident routine names
        261 17 "CLS" ; CLS
        261 -1 "" ; end of list
        243 10003 ; startup trailer
        358 0 ; own module number
        243 10006
        0
    """ (listingLines output)
    Assert.That(output.Warnings, Is.Empty)
    Assert.That(output.Bytes.Length % 2, Is.EqualTo(0))

// ---------------------------------------------------------------------------
// Regression coverage for call bindings, scope and routine boundaries.
// These checks exercise the ABI consumed by the unmodified Turbo runtime.

[<TestCase("x%", "n", "float storage")>]
[<TestCase("x", "n%", "integer storage")>]
let ``reference calls reject incompatible numeric storage`` (actual: string) (formal: string) (message: string) =
    let result = compileWith id (source $"""
        10 {actual} = 7
        20 overwrite {actual}
        30 DEFine PROCedure overwrite({formal})
        40 REFERENCE {formal}
        50 {formal} = 2
        60 END DEFine
    """)
    let errors = expectErrors result
    Assert.That(String.concat "; " errors, Does.Contain(message))

[<TestCase(false)>]
[<TestCase(true)>]
let ``reference calls reject scalar and array mismatches`` (actualIsArray: bool) =
    let declaration = if actualIsArray then "DIM x%(2)" else "x% = 7"
    let assignment = if actualIsArray then "n% = 99" else "n%(1) = 99"
    let result = compileWith id (source $"""
        10 {declaration}
        20 overwrite x%%
        30 DEFine PROCedure overwrite(n%%)
        40 REFERENCE n%%
        50 {assignment}
        60 END DEFine
    """)
    let expected =
        if actualIsArray then "'N%' is an array and cannot be assigned as a simple variable" else "by-reference parameter 'N%' of 'overwrite' needs an array"
    Assert.That(expectErrors result |> String.concat "; ", Does.Contain expected)

[<Test>]
let ``reference calls reject incompatible declared array ranks`` () =
    let result = compileWith id (source """
        10 DIM x%(2)
        20 overwrite x%
        30 DEFine PROCedure overwrite(n%)
        40 REFERENCE n%
        50 n%(1,1) = 99
        60 END DEFine
    """)
    let errors = expectErrors result
    Assert.That(String.concat "; " errors, Does.Contain("needs 2 bounds"))

[<Test>]
let ``array parameter ranks are scoped even when names share a vector`` () =
    let output = compile (source """
        10 DIM a%(2), b%(2,2)
        20 one a%
        30 two b%
        100 DEFine PROCedure one(x%)
        110 x%(1) = 1
        120 END DEFine
        200 DEFine PROCedure two(x%)
        210 x%(1,1) = 2
        220 END DEFine
    """)
    Assert.That(output.Warnings, Is.Empty)

[<Test>]
let ``flexible variable arguments retain their reference binding`` () =
    let text = source """
        10 a% = 1
        20 bump a%
        30 PRINT a%
        100 DEFine PROCedure bump(n%)
        110 n% = n% + 1
        120 END DEFine
    """
    let _, hir = lowerSource text
    Assert.That((Interpreter.interpretProgram hir |> Result.toOption).Value.Output, Is.EqualTo<string list>([ "2" ]))
    let output = compile text
    Assert.That(body output, Does.Contain("246 1 ; A%"))
    Assert.That(body output, Does.Contain("294 3 ; N%"))
    Assert.That(body output, Does.Not.Contain("110 3 ; N%"))

[<TestCase(false)>]
[<TestCase(true)>]
let ``flexible formals support both value and reference calls`` (valueFirst: bool) =
    // Parentheses deliberately force a value argument even though the expression
    // is just a variable read. The other call must continue to alias the variable.
    let first, second = if valueFirst then "bump (a%)", "bump a%" else "bump a%", "bump (a%)"
    let text = source $"""
        10 a%% = 1
        20 {first}
        30 {second}
        40 PRINT a%%
        100 DEFine PROCedure bump(n%%)
        110 n%% = n%% + 1
        120 END DEFine
    """
    let _, hir = lowerSource text
    Assert.That((Interpreter.interpretProgram hir |> Result.toOption).Value.Output, Is.EqualTo<string list>([ "2" ]))
    let output = compile text
    let targets = output.Items |> List.choose (function Instruction(236, [ LabelRef label ], _) -> Some label | _ -> None)
    Assert.That(targets |> List.distinct |> List.length, Is.EqualTo(2))
    Assert.That(body output, Does.Contain("294 3 ; N%"))
    Assert.That(body output, Does.Contain("110 3 ; N%"))

[<Test>]
let ``recursive flexible calls reuse a finite set of argument bindings`` () =
    let output = compile (source """
        10 PRINT count%(3)
        100 DEFine FuNction count%(n%)
        110 IF n% = 0 THEN RETurn 0
        120 n% = n% - 1
        130 RETurn 1 + count%(n%)
        140 END DEFine
    """)
    let entries = output.Items |> List.filter (function LabelDef(_, text) when text.StartsWith("DEFine") -> true | _ -> false)
    Assert.That(entries.Length, Is.EqualTo(2))

[<TestCase("f%", "263")>]
[<TestCase("f", "377 0 0 ; 0")>]
[<TestCase("f$", "263\n312\n259")>]
let ``function fallthrough supplies a typed zero result`` (name: string) (expected: string) =
    let returned = if name.EndsWith "$" then "\"7\"" else "7"
    let text = source $"""
        10 PRINT {name}(0)
        100 DEFine FuNction {name}(x%%)
        110 IF x%% > 0 THEN RETurn {returned}
        120 END DEFine
    """
    let _, hir = lowerSource text
    Assert.That((Interpreter.interpretProgram hir |> Result.toOption).Value.Output, Is.EqualTo<string list>([ "0" ]))
    let output = compile text
    let ending = body output |> List.rev |> List.truncate ((lines expected).Length + 1) |> List.rev
    assertLines (expected + "\n244") ending

[<Test>]
let ``a parameter shadowing MANIFEST is read from its own storage`` () =
    let output = compile (source """
        10 MANIFEST : n = 3
        20 PRINT f(7)
        100 DEFine FuNction f(n)
        110 RETurn n
        120 END DEFine
    """)
    Assert.That(body output, Does.Contain("141 2 ; N"))
    Assert.That(body output, Does.Not.Contain("377 2050 24576 ; 3"))

[<Test>]
let ``a local shadowing MANIFEST remains writable`` () =
    let output = compile (source """
        10 MANIFEST : n = 3
        20 show
        100 DEFine PROCedure show
        110 LOCal n
        120 n = 7
        130 PRINT n
        140 END DEFine
    """)
    Assert.That(body output, Does.Contain("150 2 ; N"))
    Assert.That(body output, Does.Contain("141 2 ; N"))

[<TestCase(false)>]
[<TestCase(true)>]
let ``GO TO the END DEFine line returns rather than selecting a later line`` (laterLine: bool) =
    let prefix = source """
        10 p
        20 PRINT "done" : STOP
        100 DEFine PROCedure p
        110 GO TO 130
        120 PRINT "not reached"
        130 END DEFine
    """
    let text = prefix + (if laterLine then "200 PRINT \"wrong destination\" : STOP\n" else "")
    let output = compile text
    Assert.That(body output, Does.Contain("242 20130"))
    Assert.That(body output, Does.Contain("20130: ; line 130"))
    Assert.That(body output, Does.Not.Contain("242 20200"))

[<Test>]
let ``alternate routine entries have private source line anchors`` () =
    let output = compile (source """
        10 a% = 1
        20 p a%
        30 p (5)
        100 DEFine PROCedure p(n%)
        110 IF n% > 0 THEN GO TO 130
        120 n% = 99
        130 END DEFine
    """)
    let anchors = output.Items |> List.choose (function LabelDef(label, "line 130") -> Some label | _ -> None)
    Assert.That(anchors.Length, Is.EqualTo(2))
    Assert.That(anchors |> List.distinct |> List.length, Is.EqualTo(2))

// Encodings, decoding and validation
// ---------------------------------------------------------------------------

[<Test>]
let ``QDOS floats match the specification's examples`` () =
    let encode value =
        match encodeQdosFloat value with
        | Result.Ok(exponent, high, low) -> sprintf "%04X %04X %04X" exponent high low
        | Result.Error message -> message

    Assert.That(encode 1.0, Is.EqualTo("0801 4000 0000"))
    Assert.That(encode 2.0, Is.EqualTo("0802 4000 0000"))
    Assert.That(encode Math.PI, Is.EqualTo("0802 6487 ED51"))
    Assert.That(encode 0.0, Is.EqualTo("0000 0000 0000"))
    Assert.That(encode 0.5, Is.EqualTo("0800 4000 0000"))
    // Negative powers of two normalize to 0x80000000 with the exponent one lower.
    Assert.That(encode -1.0, Is.EqualTo("0800 8000 0000"))
    Assert.That(encode -3.0, Is.EqualTo("0802 A000 0000"))
    Assert.That(encode 100000.0, Is.EqualTo("0811 61A8 0000"))

[<Test>]
let ``validate reports undefined labels, wrong modes and a missing trailer`` () =
    let bytes =
        serialize
            [ Instruction(999, [ Word 2 ], "")
              Instruction(254, [], "")
              Instruction(114, [ Word 1 ], "")
              Instruction(242, [ LabelRef 3000 ], "")
              Instruction(0, [], "") ]

    let problems = validate bytes

    Assert.That(problems, Has.Some.Contains("Opcode 114 has only a threaded implementation"))
    Assert.That(problems, Has.Some.Contains("Label 3000 is referenced"))
    Assert.That(problems, Has.Some.Contains("startup trailer"))

[<Test>]
let ``decode rejects a stream that does not start with 999`` () =
    match decode (hexBytes "00 FF 00 00") with
    | Result.Error message -> Assert.That(message, Does.Contain("999"))
    | Result.Ok _ -> Assert.Fail("Expected the decode to fail.")

// ---------------------------------------------------------------------------
// Command-line selection
// ---------------------------------------------------------------------------

let private exampleSource = source """
    10 TURBO_windo 0
    20 n% = 42 + 1
"""

let private withTempDirectory action =
    let path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}")
    Directory.CreateDirectory(path) |> ignore
    try
        action path
    finally
        if Directory.Exists(path) then
            Directory.Delete(path, true)

[<Test>]
let ``an .ir output selects the Turbo IR backend and writes a listing`` () =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, "example.bas")
        let outputPath = Path.Combine(dir, "example.ir")
        File.WriteAllText(sourcePath, exampleSource)

        let exitCode = Program.main [| sourcePath; outputPath |]

        Assert.That(exitCode, Is.EqualTo(0))
        let expected = (toHex (hexBytes specExampleHex)).Replace("00 6A 00 2A 00 6A 00 01 00 05", "00 6A 00 2B")
        Assert.That(toHex (File.ReadAllBytes outputPath), Is.EqualTo(expected))
        Assert.That(File.ReadAllText(listingFileName outputPath), Does.StartWith("999 2 ; vector table")))

[<Test>]
let ``the turboir backend name selects the Turbo IR backend`` () =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, "example.bas")
        let outputPath = Path.Combine(dir, "example_temp")
        File.WriteAllText(sourcePath, exampleSource)

        let exitCode = Program.main [| sourcePath; outputPath; "false"; "turboir" |]

        Assert.That(exitCode, Is.EqualTo(0))
        let expected = (toHex (hexBytes specExampleHex)).Replace("00 6A 00 2A 00 6A 00 01 00 05", "00 6A 00 2B")
        Assert.That(toHex (File.ReadAllBytes outputPath), Is.EqualTo(expected)))

[<Test>]
let ``disabling HIR optimization preserves the original specification stream`` () =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, "example.bas")
        let outputPath = Path.Combine(dir, "example.ir")
        File.WriteAllText(sourcePath, exampleSource)
        Assert.That(Program.main [|sourcePath; outputPath; "--no-hir-opt"; "--no-native-regions"|], Is.Zero)
        Assert.That(toHex (File.ReadAllBytes outputPath), Is.EqualTo(toHex (hexBytes specExampleHex))))

[<Test>]
let ``a program the backend rejects fails the command`` () =
    withTempDirectory (fun dir ->
        let sourcePath = Path.Combine(dir, "run.bas")
        let outputPath = Path.Combine(dir, "run.ir")
        File.WriteAllText(sourcePath, source "10 n=20\n20 GO TO n")

        let exitCode = Program.main [| sourcePath; outputPath |]

        Assert.That(exitCode, Is.EqualTo(1))
        Assert.That(File.Exists outputPath, Is.False))

// ---------------------------------------------------------------------------
// Resident toolkit routines
// ---------------------------------------------------------------------------

/// The resident calls in the body, as their descriptors and names.
let private residentCalls output =
    body output
    |> List.filter (fun line -> line.StartsWith "227 " || line.StartsWith "224 ")
    |> List.map (fun line -> line.Substring(line.IndexOf '[').Replace(" ; ", " "))

let private residentCallsOf statement =
    compile (source $"10 n%%=1:m=2:f$=\"a\":DIM a$(3,4),c%%(3),c(2,3)\n20 {statement}") |> residentCalls

[<TestCase("SET_FUPDT \\f$,m", "[30 11 0A] SET_FUPDT")>]
[<TestCase("SET_FUPDT \\\"ram1_x\",5", "[30 11 03] SET_FUPDT")>]
[<TestCase("SET_FUPDT #n%\\f$", "[BB 01] SET_FUPDT")>]
[<TestCase("SET_FUPDT #3;5", "[A3 03] SET_FUPDT")>]
[<TestCase("SET_FUPDT #3", "[83] SET_FUPDT")>]
[<TestCase("WSTAT 1;2!3\\4", "[23 43 33 03] WSTAT")>]
[<TestCase("WSTAT 1,2;", "[13 23] WSTAT")>]
[<TestCase("WSTAT 1,", "[13] WSTAT")>]
[<TestCase("WSTAT ,1", "[10 03] WSTAT")>]
[<TestCase("WSTAT 1,;2", "[13 20 03] WSTAT")>]
[<TestCase("WSTAT 1 TO 2;3", "[53 23 03] WSTAT")>]
[<TestCase("PRINT FLEN(\\f$)", "[30 01] FLEN")>]
[<TestCase("PRINT FLEN(#n%\\f$,2)", "[BB 11 03] FLEN")>]
[<TestCase("PRINT HEX$(n%;8)", "[2B 03] HEX$")>]
let ``a resident routine is told the separators of its arguments`` (statement: string) (expected: string) =
    // Ad_Hoc_Para_List, P 21494-21566: the separator after an argument is in bits 4-6 of its
    // descriptor, and a leading one follows an omitted argument.
    Assert.That(residentCallsOf statement, Is.EqualTo<string list>([ expected ]))

[<TestCase("WSTAT n%,m", "[1B 0A] WSTAT")>]
[<TestCase("WSTAT (n%)", "[0B] WSTAT")>]
[<TestCase("WSTAT +n%,n%+0,n%*1,-m", "[13 13 13 02] WSTAT")>]
[<TestCase("WSTAT f$,a$(1),a$(1,2 TO 3)", "[11 11 01] WSTAT")>]
[<TestCase("INK n%", "[0B] INK")>]
[<TestCase("CLOSE #n%", "[8B] CLOSE")>]
[<TestCase("OPEN #n%,f$", "[93 01] OPEN")>]
[<TestCase("LBYTES f$,m", "[11 02] LBYTES")>]
[<TestCase("PRINT SIN(m)", "[02] SIN")>]
[<TestCase("PRINT ATAN(m)", "[02] ATAN")>]
[<TestCase("PRINT BIN$(n%,m)", "[1B 0A] BIN$")>]
[<TestCase("WSTAT c%(1),c(2,n%)", "[1F 0E] WSTAT")>]
[<TestCase("WSTAT #c%(1);+c%(1),c(1,1)*1", "[AF 13 02] WSTAT")>]
[<TestCase("PRINT BIN$(c%(1),8)", "[1F 03] BIN$")>]
[<TestCase("LBYTES f$,c(1,1)", "[11 02] LBYTES")>]
let ``only a routine without typed parameters gets numeric variables by reference`` (statement: string) (expected: string) =
    // Set_ref1, P 27478; the typed lists are in the parser's name table, P 11610-12448.
    Assert.That(residentCallsOf statement, Is.EqualTo<string list>([ expected ]))

[<TestCase("OPEN_OVER #3,\"ram1_x\"", "[93 01] OPEN_OVER")>]
[<TestCase("OPEN_OVER #3,ram1_x", "[93 01] OPEN_OVER")>]
[<TestCase("OPEN_DIR #3,flp1_", "[93 01] OPEN_DIR")>]
[<TestCase("OPEN_DIR #3,f$", "[93 01] OPEN_DIR")>]
[<TestCase("NET n%", "[03] NET")>]
[<TestCase("QUIT", "[] QUIT")>]
[<TestCase("WIN_USE \"flp\"", "[01] WIN_USE")>]
[<TestCase("EXEP f$;\"x\"", "[21 01] EXEP")>]
[<TestCase("PRINT MACHINE", "[] MACHINE")>]
[<TestCase("PRINT DMEDIUM_NAME$(\\f$)", "[30 01] DMEDIUM_NAME$")>]
let ``Toolkit II and SMSQ/E keywords need no declaration`` (statement: string) (expected: string) =
    Assert.That(residentCallsOf statement, Is.EqualTo<string list>([ expected ]))

[<Test>]
let ``OPEN_OVER takes an unquoted device name as OPEN does`` () =
    let opened name = body (compile (source $"10 OPEN_OVER #3,{name}"))
    Assert.That(opened "ram1_x", Is.EqualTo<string list>(opened "\"ram1_x\""))

[<Test>]
let ``an array element goes to a toolkit routine as its vector offset and subscripts`` () =
    // Parsed_Subscr_Type, P 17894-17902: minus the number of subscripts marks one element.
    let output = compile (source "10 DIM c(2,3)\n20 n%=1\n30 WSTAT c(2,n%)")
    assertLines """
        250
        108 1 ; C
        106 2
        109 2 ; N%
        106 -2
        227 3 [0E] ; WSTAT
    """ (body output |> List.skipWhile (fun line -> line <> "250") |> List.takeWhile (fun line -> not (line.StartsWith "220")) |> List.truncate 6)

[<Test>]
let ``a variable goes to a toolkit routine as its vector offset`` () =
    let output = compile (source """
        10 n% = 1
        20 WSTAT n%, +n%
    """)

    assertLines """
        106 1
        118 1 ; N%
        250
        108 1 ; N%
        109 1 ; N%
        227 2 [1B 03] ; WSTAT
        220
    """ (body output)

[<Test>]
let ``a MANIFEST constant is not a variable`` () =
    let output = compile (source "10 MANIFEST : size% = 7\n20 WSTAT size%")
    Assert.That(residentCalls output, Is.EqualTo<string list>([ "[03] WSTAT" ]))

[<Test>]
let ``a program's own names win over toolkit keywords`` () =
    let output = compile (source """
        10 view = 3 : DIM stat(4) : stat(1) = view
        20 wstat view, stat(1)
        30 DEFine PROCedure wstat(get, put)
        40 LOCal hex$
        50 hex$ = "a" : PRINT get; put; hex$
        60 END DEFine
    """)
    Assert.That(residentCalls output, Is.Empty)
    Assert.That(listingLines output |> List.exists (fun line -> line.StartsWith "261 " && not (line.StartsWith "261 -1")), Is.False)
    Assert.That(output.Warnings, Is.Empty)

[<Test>]
let ``separators to a compiled procedure make no difference`` () =
    let program call = source $"10 {call}\n20 DEFine PROCedure p(a,b,c)\n30 PRINT a;b;c\n40 END DEFine"
    Assert.That(body (compile (program "p 1;2\\3")), Is.EqualTo<string list>(body (compile (program "p 1,2,3"))))

[<TestCase("PRINT TURBO_V(WSTAT)")>]
[<TestCase("PRINT TURBO_V(\"wstat\")")>]
let ``TURBO_V takes a name without evaluating it`` (statement: string) =
    let output = compile (source $"10 WSTAT\n20 {statement}")
    Assert.That(body output |> List.filter (fun line -> line.Contains "WSTAT"), Is.EqualTo<string list>([ "227 1 [] ; WSTAT"; "125 1 ; WSTAT" ]))

[<Test>]
let ``TURBO_V accepts variables arrays and routines`` () =
    let output = compile (source """
        10 n% = 1 : DIM t(3)
        20 PRINT TURBO_V(n%) : PRINT TURBO_V("t") : PRINT TURBO_V("p")
        30 DEFine PROCedure p
        40 END DEFine
    """)
    Assert.That(body output |> List.filter (fun line -> line.StartsWith "125 ") |> List.map (fun line -> line.Substring(line.IndexOf ';')), Is.EqualTo<string list>([ "; N%"; "; T"; "; P" ]))

[<Test>]
let ``only Turbo's own directives are left out of the program`` () =
    let state =
        let path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.bas")
        File.WriteAllText(path, source "10 TURBO_optim \"brief\"\n20 TURBO_dummyp 1,2")
        try
            match loadAstFromInput (testSettings path) with
            | Result.Ok(_, _, ast) -> runSemanticAnalysisWithExtensions (Set.ofList [ "TURBO_DUMMYP" ]) ast
            | Result.Error error -> failwith $"Parsing failed: %A{error}"
        finally
            File.Delete path
    Assert.That(state.Errors, Is.Empty)
    match runHirLowering state with
    | Result.Ok hir -> Assert.That(generateTurboIrFromHir (turboIrOptionsFromState state) hir |> expectOk |> residentCalls, Is.EqualTo<string list>([ "[13 03] TURBO_DUMMYP" ]))
    | Result.Error errors -> failwith $"HIR lowering failed: %A{errors}"

/// Semantic analysis of a program with the names given with --extensions.
let private analyseWithExtensions extensions text =
    let path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.bas")
    File.WriteAllText(path, source text)
    try
        match loadAstFromInput (testSettings path) with
        | Result.Ok(_, _, ast) -> runSemanticAnalysisWithExtensions (Set.ofList extensions) ast
        | Result.Error error -> failwith $"Parsing failed: %A{error}"
    finally
        File.Delete path

/// The names of the warnings with this code, in order.
let private warnedNames code (state: ProcessingTypes.ProcessingState) =
    state.Diagnostics |> List.filter (fun diagnostic -> diagnostic.Code = code) |> List.choose (fun diagnostic -> diagnostic.SymbolName)

let private extensionTestProgram = """
    10 DIM a(5)
    20 MYPROC 3,x
    30 PRINT x; RAMTOP; FREEMEM(2); a(1)
    40 GET #3,y : PRINT y
    50 PRINT_USING #1,"##.#",TOPMEM
    60 MORE=5 : PRINT MORE
    70 sh
    80 DEFine PROCedure sh
    90 PRINT MYFN$(1)
    100 END DEFine
"""

[<Test>]
let ``--extensions=* takes every undefined procedure and function as a toolkit keyword`` () =
    let state = analyseWithExtensions [ "*" ] extensionTestProgram
    Assert.That(state.Errors, Is.Empty)
    // A name the program assigns stays its own; x and y, passed whole to routines that may set
    // them, stay variables. GET and PRINT_USING are Toolkit II's, so they need no warning.
    Assert.That(warnedNames SemanticDiagnosticCode.AssumedToolkitKeyword state, Is.EqualTo<string list>([ "MYPROC"; "RAMTOP"; "FREEMEM"; "MYFN$" ]))
    Assert.That(warnedNames SemanticDiagnosticCode.AssumedVariable state, Is.EqualTo<string list>([ "TOPMEM" ]))
    match runHirLowering state with
    | Result.Ok hir ->
        let calls = generateTurboIrFromHir (turboIrOptionsFromState state) hir |> expectOk |> residentCalls |> List.map (fun call -> call.Substring(call.IndexOf ']' + 2))
        Assert.That(calls, Is.EqualTo<string list>([ "MYPROC"; "RAMTOP"; "FREEMEM"; "GET"; "PRINT_USING"; "MYFN$" ]))
    | Result.Error errors -> failwith $"HIR lowering failed: %A{errors}"

[<Test>]
let ``a name given with --extensions=* is not warned about, and without the star SB stays strict`` () =
    let named = analyseWithExtensions [ "*"; "MYPROC"; "TOPMEM" ] extensionTestProgram
    Assert.That(named.Errors, Is.Empty)
    Assert.That(warnedNames SemanticDiagnosticCode.AssumedToolkitKeyword named, Is.EqualTo<string list>([ "RAMTOP"; "FREEMEM"; "MYFN$" ]))
    Assert.That(warnedNames SemanticDiagnosticCode.AssumedVariable named, Is.Empty)
    let strict = analyseWithExtensions [] extensionTestProgram
    Assert.That(warnedNames SemanticDiagnosticCode.UnresolvedCall strict, Is.EqualTo<string list>([ "MYPROC" ]))
    Assert.That(warnedNames SemanticDiagnosticCode.UnresolvedReference strict, Does.Contain "RAMTOP")

[<Test>]
let ``--extensions=* takes a string that a routine sets and the program slices as a variable`` () =
    let state =
        analyseWithExtensions [ "*" ] """
            10 GET #3,a$,b$ : PRINT a$(2); a$(1 TO k); b$
            20 PRINT f$(3) : MYPROC g$ : PRINT g$(1,2) : MYPROC h(2),h
        """
    Assert.That(state.Errors, Is.Empty)
    // a$ could still be a function, so it is reported; f$ is never passed, and g$ and h take
    // arguments that no simple string has. k is an index of a$, which cannot set it.
    Assert.That(warnedNames SemanticDiagnosticCode.AssumedVariable state, Is.EqualTo<string list>([ "A$" ]))
    Assert.That(warnedNames SemanticDiagnosticCode.AssumedToolkitKeyword state, Is.EqualTo<string list>([ "K"; "F$"; "MYPROC"; "G$"; "H" ]))
    match runHirLowering state with
    | Result.Ok hir -> generateTurboIrFromHir (turboIrOptionsFromState state) hir |> expectOk |> ignore
    | Result.Error errors -> failwith $"HIR lowering failed: %A{errors}"

[<Test>]
let ``--extensions=* does not take REMAINDER as a toolkit keyword`` () =
    let state =
        analyseWithExtensions [ "*" ] """
            10 n=2
            20 SELect ON n
            30 =1 : PRINT "one"
            40 =REMAINDER : PRINT "other"
            50 END SELect
            60 SELect ON n=1 : PRINT 1 : =REMAINDER : PRINT 2
        """
    Assert.That(state.Errors, Is.Empty)
    Assert.That(warnedNames SemanticDiagnosticCode.AssumedToolkitKeyword state, Is.Empty)

[<Test>]
let ``a name that nothing sets is reported once`` () =
    let output = compile (source """
        10 p
        20 DEFine PROCedure p
        30 PRINT upper$("a"); free_memory_left; UPPER$("b")
        40 q% = 1 : PRINT q%
        50 END DEFine
    """)
    let unset = output.Warnings |> List.filter (fun warning -> warning.Contains "never given a value")
    Assert.That(unset |> List.map (fun warning -> warning.Substring(0, warning.IndexOf " is")), Is.EqualTo<string list>([ "'UPPER$'"; "'FREE_MEMORY_LEFT'" ]))
    Assert.That(unset[0], Does.Contain "--extensions")

[<Test>]
let ``an assigned slice stores its bounds before the value`` () =
    let output = compile (source """
        10 DIM a$(8), b$(3,8)
        20 a$(2 TO 3) = "x" : a$(4 TO) = "y"
        30 b$(1, 2 TO) = "z"
    """)

    assertLines """
        106 2
        106 3
        169 "x"
        176 1 ; A$
        106 4
        263
        169 "y"
        176 1 ; A$
        106 1
        106 2
        263
        169 "z"
        176 2 ; B$
    """ (body output |> List.filter (fun line -> not (line.StartsWith "254" || line.StartsWith "255")) |> List.skipWhile (fun line -> not (line.StartsWith "190")) |> List.skip 1 |> List.filter (fun line -> line <> "220"))

[<Test>]
let ``REFERENCE before the DEFine is the same as inside it`` () =
    let program before inside =
        source $"10 DIM d$(2,8):n%%=1\n20 p n%%,d$\n30 STOP\n{before}\n40 REMark the next routine\n50 DEFine PROCedure p(c%%,v$)\n{inside}\n70 c%%=2:PRINT v$(1,2 TO 4)\n80 END DEFine"
    let outside = compile (program "35 REFERENCE c%,v$(0,0)" "")
    let within = compile (program "" "60 REFERENCE c%,v$(0,0)")
    Assert.That(body outside, Is.EqualTo<string list>(body within))
    Assert.That(body outside |> List.exists (fun line -> line.StartsWith "246 "), Is.True)

[<Test>]
let ``INPUT lays out its prompts as PRINT does`` () =
    let output = compile (source "10 INPUT \"n?\"\\\"m?\";m$")

    assertLines """
        106 1
        282
        169 "n?"
        186
        203
        169 "m?"
        186
        180
        264 1 ; M$
        203
        220
    """ (body output)

[<Test>]
let ``INPUT takes a prompt after a variable and ends the line once`` () =
    let output = compile (source "10 INPUT \"a\";x;\" b\";y")
    let lines = body output

    // One INPUT context for each run of prompts and variables; only the last ends the line.
    Assert.That(lines |> List.filter ((=) "282") |> List.length, Is.EqualTo(2))
    Assert.That(lines |> List.filter ((=) "203") |> List.length, Is.EqualTo(1))
    Assert.That(lines, Does.Contain("169 \" b\""))
    Assert.That(String.concat " " lines[lines.Length - 2 ..], Is.EqualTo("203 220"))

[<Test>]
let ``INPUT moves to a column with TO`` () =
    let output = compile (source "10 INPUT TO 8;\"Have \";yn$")

    assertLines """
        106 1
        282
        106 8
        205
        169 "Have "
        186
        180
        264 1 ; YN$
        203
        220
    """ (body output)

[<Test>]
let ``INPUT lays out what follows a variable with its separator`` () =
    let output = compile (source "10 INPUT x\\y!z")
    let lines = body output

    // '\' after x starts a new line before y, and '!' after y gives a space before z.
    Assert.That(lines |> List.filter ((=) "282") |> List.length, Is.EqualTo(3))
    Assert.That(lines |> List.filter ((=) "203") |> List.length, Is.EqualTo(2))
    Assert.That(lines, Does.Contain("204"))
