# How SB turns SuperBASIC into a QL executable

SB runs on the development machine. When you choose the `turbo` backend, SB reads your SuperBASIC program, generates Motorola 68000 code, and writes an executable that QDOS can load. The Windows package includes the code generator and its Turbo runtime templates. Q-emuLator enters the picture when you want to **run** the resulting QL program. This guide follows SB 1.3.0. For installation and the first example, see the [Windows quick start](quickstart.md).

## One front end, several outputs

The front end gives every backend the same description of the program. For Structured SuperBASIC (`.ssb`), SB first translates the structured source into numbered SuperBASIC. For example, this is where a record declaration and dotted field access acquire a representation the rest of the compiler can process. The ANTLR parser reads the resulting source, and an F# visitor turns the parse tree into an abstract syntax tree (AST) of assignments, expressions, routines, loops, and other language constructs. [Structured SuperBASIC support](ssb280.md) · [Parser grammar](../SBLib/SB.g4)

Semantic analysis resolves names and scopes, determines types, and records conversions and diagnostics. Lowering then creates a **high-level intermediate representation** (HIR). At this point an assignment identifies a storage location and the type of its value. A loop identifies its counter, limits, and body. Numbered lines retain their identity so that a `GO TO` can still reach the intended statement. [Semantic analysis](../SB/SemanticAnalyzer.fs) · [HIR definitions](../SB/HIR.fs) · [AST-to-HIR lowering](../SB/AstToHir.fs)

```mermaid
flowchart TD
    A["SuperBASIC source"] --> P["Parse, resolve names and types, lower to HIR"]
    S["Structured SuperBASIC"] --> T["Translate to numbered SuperBASIC"] --> P
    P --> I["Interpret on the host"]
    P --> H["Generate C, C#, or a .NET executable"]
    P --> O["Optimize and analyze HIR for the QL"]
    O --> R["Emit Turbo IR and select native regions"]
    R --> L["turboir: binary stream and readable listing"]
    R --> G["SB generates 68000 code (turbo backend)"]
    G --> Q["QDOS executable"]
```

In `interpret` mode, SB executes HIR using managed runtime services and the selected console or Avalonia host. The `c` and `csharp` backends emit source and copy their supporting runtime files. The `dotnetexe` backend generates C# internally and publishes a .NET executable. The QDOS target runs with its own runtime on the QL, so host interpreter behavior alone cannot establish how a QL device, resident extension, or ROM call will behave. [Backend dispatch](../SB/Program.fs)

## Follow one loop through the compiler

Save this as `sum.bas` in the extracted package directory. The `%` suffix declares an integer. The program starts at five, adds the loop counter four times, and prints `15`.

```basic
100 total% = 2 + 3
110 FOR i% = 1 TO 4
120   total% = total% + i%
130 END FOR i%
140 PRINT total%
150 STOP
```

Run these commands in PowerShell in that directory.

```powershell
.\SB.exe .\sum.bas .\sum_exe false turbo --dump-hir=sum
.\SB.exe .\sum.bas .\sum.ir
```

The first command creates the QDOS executable and diagnostic files. With the directory mounted as microdrive 1, `EXEC_W mdv1_sum_exe` runs it. The second command infers `turboir` from the output extension and writes both `sum.ir` and a text listing, `sum.ir.lst`. These files let you see different decisions made about the same source.

| File | What it shows for this program |
|---|---|
| `sum.before.hir` | The assignment to `TOTAL%` still contains the typed expression `(2 + 3):Int`. The `FOR` has an explicit start of 1, end of 4, and step of 1. |
| `sum.after.hir` | The assignment now stores the constant `5`. The loop body still adds two variables. |
| `sum.analysis.txt` | The facts SB inferred about control flow, values, and storage. These guide decisions about where checks can be removed. |
| `sum.ir.lst` | The body loads `TOTAL%` and `I%`, performs a checked integer addition, and stores the result. The listing labels the native region. |
| `sum.native-ir.txt` | The machine-code generator selected one native integer `FOR`. It keeps the counter in `D2`, captures the end and step in `D3` and `D4`, and retains a check on the addition. |

## How SB chooses what to optimize

The Turbo HIR pass returns a new HIR program. It can fold `2 + 3` because the result is known and fits a QL integer. It preserves branch targets and argument bindings when it rewrites the program. A later analysis follows control flow, computes possible integer ranges, and tracks which variables and arrays a routine can read or change. For example, knowing an array's declared bound helps eliminate a bounds check only if the index is also in range and the relevant array binding remains valid at that access. A call that can change that binding limits what SB can assume afterward. [HIR optimizer](../SB/Optimization/HirTurboOptimizer.fs) · [Control flow, ranges, effects, and aliases](../SB/Optimization/HIR-ANALYSIS.md)

The next stage lowers HIR into **Turbo IR**, a stream of numbered records for operations, operands, labels, and startup information. SB selects sequences with a supported native implementation. In a **native region**, the 68000 runs instructions emitted for that sequence. In **threaded code**, a small dispatcher reads a word from the instruction stream and transfers control to a shared implementation of the operation. One QDOS job can use both forms. A tight loop can keep its counter in a register, while an operation outside it can use the shared runtime implementation. [Turbo IR emitter](../SB/HirTurboIrBackend.fs) · [Native region selection](../SB/Optimization/TURBO-NATIVE-REGIONS.md)

The three optimization switches control different work. Their positive forms are enabled by default for Turbo executable output.

| Switch | What changes |
|---|---|
| `--no-hir-opt` | Skips the HIR rewrite. Native-region selection can still request analysis, and the machine-code generator retains its existing peephole pass. |
| `--no-native-regions` | Selects the threaded form of the program body. This is the fallback used in the quick-start concordance comparison. |
| `--no-regalloc` | Keeps eligible native regions and disables local register allocation. With native regions disabled there is no local native allocation to perform. |

The separate `--turbo-arguments` switch changes program semantics. In Turbo mode, ordinary scalar arguments are passed by value. Arrays and parameters named by a `REFERENCE` directive retain reference behavior. This matters, for example, when a procedure assigns to a parameter and the caller later reads its own variable. [Turbo parameter rules](turbo-dialect.md) · [Register allocation](../SB/Optimization/TURBO-REGISTER-ALLOCATION.md)

## From Turbo IR to a QDOS job

SB's Windows-side machine-code generator is an F# port of Turbo's code generator. It uses the original version 5.37 template library, `lib537`, embedded in the compiler, and corrects four faults in it. Building a QDOS executable with SB therefore runs both compiler stages on the development machine. [Machine-code generator](../SB/TurboCodegen.fs) · [Embedded library](../SB/SB.fsproj)

1. A peephole pass recognizes short instruction patterns, such as fetching an integer variable, adding a small constant, and storing it back. Where eligible, the generator also builds a register-aware description of the calculation, reuses values, and chooses registers before it lays out the code.
2. The generator sizes the records, determines label addresses, and lays out the threaded routines the program uses. Its emission pass writes the native instructions, shared routine references, and operands at their final locations.
3. SB writes the executable with a 30-byte QDOS file header carrying file type and dataspace information. Dataspace is the working memory the loader must reserve for the job. This is why the quick start tells you to preserve the header when moving the file.

The Turbo parser benchmark uses one extra step that is easy to confuse with normal compilation. SB first builds **the parser itself** as a QDOS program. When that parser runs on the QL, it reads BASIC source and leaves Turbo IR in memory. The benchmark then runs the original Turbo `codegen_task` to turn that IR into an executable. Using the same second stage for each parser build lets the benchmark time the parsers separately. [Parser benchmark harness](../Benchmarks/QemuLator/Results/2026-11-25-parser-self-compile/prepare-self-compile.py)

## How the QL output is checked

The test suite checks several boundaries. HIR tests can catch a binding or lowering error before code generation. The code-generator oracle uses the original Turbo generator in a 68000 emulator for byte comparisons on compatible cases. Execution tests run generated programs and examine observable results such as output and error behavior. [HIR tests](../SBTests/AstToHirTests.fs) · [Turbo code-generator oracle](../SBTests/TurboCodegenOracle.fs) · [Execution harness](../SBTests/TurboExecutionHarness.fs)

For 1.0.0, the release check also exercised the download as a user would. A fresh Windows ZIP extraction compiled the supplied concordance in native and threaded modes. Both jobs displayed `concordance:7936` in Q-emuLator at GoldCard speed. That checks the packaged executable, the QDOS file it writes, and the guest-visible result together. [Release and Windows ZIP](https://github.com/HCumper/SB/releases/tag/v1.0.0)
