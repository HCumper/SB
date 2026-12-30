# Testing a SELect variable directly: SB's parser now parses in 69.48 s

The [parser profile](../2026-11-27-parser-profile/README.md) found that SB copied every
`SELect` selector that is not a literal into a variable of its own, even a plain variable.
Inside a routine that copy is declared LOCal on every call and unwound by `RETurn`. SB now
tests a plain variable itself, as SuperBASIC's `SELect ON` and Turbo do. Its build of Turbo's
parser parses 3.98 s (5.4%) faster, and its gap to Turbo FAST falls from 16.7 s to 12.7 s.

| Parser, built from 5.09 + 5.07's header | Size, bytes | Estimated cycles | Parse, s |
|---|---:|---:|---:|
| SB before ([26 November](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/sb-header)) | 139,410 | 1,030,829,016 | 73.46 |
| SB now ([run 1](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-select-selectors/sb-header), [run 2](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-select-selectors/sb-header-2)) | 138,500 | 972,805,354 | **69.48**, 69.48 |
| Turbo FAST ([26 November](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/turbo-fast-header)) | 334,146 | 798,577,044 | 56.78 |

SB's build is now 22% slower than Turbo FAST's, against 29% before. The estimated cycles
predicted 69.33 s. Both runs made Turbo's genuine object file, as every earlier run did
(354,960 bytes, SHA-256 `8271D831…`). The report is unchanged apart from its rate line,
11,196 statements per minute against 10,694. Host CPU had a median of 21% during run 1.

## Where the 58.0 M cycles went

| SB, M cycles | Before | Now | Change |
|---|---:|---:|---:|
| `SELect` selector copies declared LOCal | 48.5 | 0 | −48.5 |
| Threaded dispatch | 84.4 | 79.2 | −5.2 |
| Straight-line work: the stores to the copies | 320.4 | 316.1 | −4.3 |
| Switching, conditions, calls, strings and other | 577.5 | 577.5 | 0 |
| **Total** | **1,030.8** | **972.8** | **−58.0** |

The threaded dispatches fell by 233,690, about one for each of the 233,343 declarations.
GETSYM, the lexer, went from 276.7 M cycles to 226.1 M; Turbo FAST's takes 167.9 M.

The remaining gap, 174.2 M cycles, is almost all switching between native and threaded code
(100.3 M, 7.0 s) and threaded dispatch (79.2 M, 5.5 s). Native `IF`, which the profile
describes, is the next step ([done the same day](../2026-11-27-native-if/README.md)). The
full attribution is in [comparison.txt](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-select-selectors/comparison.txt).

The profile's first table gave the copies 53.7 M cycles (3.7 s). It counted each
declaration's dispatch twice: in the copies' row and again in the dispatch row. Corrected,
they cost 48.5 M (3.4 s), and the calls row is 8.1 M cycles above Turbo's rather than 3.0 M.
[`compare-profiles.py`](../2026-11-27-parser-profile/compare-profiles.py) and that README are
corrected. The new build's calls row, 279.9 M, equals the corrected one.

## The change

`captureSelector` in [AstToHir.fs](../../../../SB/AstToHir.fs) no longer copies a selector
that is a plain variable, whether static or read through dynamic scope, unless a clause value
calls a function. A `SELect` lowers to a chain of `IF`s, one per clause, so each clause test
reads the variable again. Between two of those reads only clause values run; without a
function call none of them can assign the variable. With one, the selector is still copied
first, so every clause tests the value the `SELect` started with, as before. Any other
selector, such as a function call, an array element or an expression, is still evaluated once
into a copy.

In the parser all 51 copies, in 38 routines, are gone: none of its clause values calls a
function. GETSYM had three. In the emulator the parser still leaves the same IR, byte for byte.

Tests in `AstToHirTests.fs` and `GeneratedTurboExecutionTests.fs` cover:
- a global selected inside a routine, as GETSYM selects on `token`, in all six compiler modes;
- a function call in a clause value, alone, negated, at either end of a range, in an array
  index and in a string index, inside and outside a routine;
- a Turbo-compiled `SELect` whose clause value calls a function that assigns the selector, in
  all six modes;
- selectors that are not plain variables.

Each of the ten guards was disabled in turn, and each time its own tests failed. All 4,514
SBTests and 248 SBRuntimeTests pass.

The nine benchmark programs do not use `SELect`. They compile to the same executables as with
the previous compiler, byte for byte.

## Limits

- The C# and C backends look a dynamically scoped variable up by name on each read. A
  `SELect` on a global inside a routine now makes that lookup once per clause tested, instead
  of once. Turbo fetches the variable directly.
- Where a clause value calls a function that assigns the selector, SB keeps its earlier
  behaviour and tests the starting value. Turbo reads the variable at each clause, so it may
  differ there. No clause value in Turbo's parser calls a function.

## Reproduce

SB compiled the 26 November source, [`header.bas`](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-select-selectors/sb-header/header.bas) in front of
`parser509`, with `--hir-opt --native-regions --regalloc --turbo-arguments`
([log](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-select-selectors/sb-header/compile.log)). The parser was configured with the 25 November
[`configure-parser.py`](../2026-11-25-parser-self-compile/configure-parser.py), then timed in
Q-emuLator with
[`prepare-self-compile.py`](../2026-11-25-parser-self-compile/prepare-self-compile.py) and
[`Run-Self-Compile.ps1`](../2026-11-25-parser-self-compile/Run-Self-Compile.ps1).

The cycles come from the parser profile's tools:
1. Map the new build with `Profile-Parser.fsx map-sb`; the result is in [maps](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-select-selectors/maps).
2. Profile it on the bare source's snapshot with `Profile-Parser.fsx run`; the result is in
   [mapped](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-select-selectors/mapped).
3. Compare it with Turbo FAST's profile, copied here unchanged:

```
python ../2026-11-27-parser-profile/compare-profiles.py ../2026-11-27-parser-profile/runs mapped maps ../../../Profiling/runtime-map.json 69.48
```
