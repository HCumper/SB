# Native IF: SB's parser parses in 57.29 s, 0.5 s behind Turbo FAST

The [parser profile](../2026-11-27-parser-profile/README.md) found SB's native regions
leaving native code about a million times for an `IF`. The condition was computed natively,
then `slow` switched to threaded code for `if_false_p`, and `fast` switched back. Native
regions now run through `IF`, `ELSE`, jumps and the labels only they name. Most conditions
then compile to one compare and branch.

SB's build of Turbo's parser now parses `parser509` 12.19 s (17.5%) faster than this
morning. Its gap to Turbo FAST falls from 12.7 s to 0.51 s: SB is 0.9% slower. On the
[nine benchmarks](#the-nine-benchmarks) SB stays faster than Turbo FAST on all nine, and the
route planner and concordance gain 9% and 5%.

| Parser, built from 5.09 + 5.07's header | Size, bytes | Estimated cycles | Parse, s |
|---|---:|---:|---:|
| SB, `SELect` fix ([this morning](../2026-11-27-select-selectors/README.md)) | 138,500 | 972,805,354 | 69.48 |
| SB, native IF, fused only to native labels | 141,256 | 798,416,306 | 58.21, 58.21 |
| SB, native IF ([run 1](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/sb-header), [run 2](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/sb-header-2)) | 135,880 | 783,628,220 | **57.29**, 57.29 |
| Turbo FAST ([26 November](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/turbo-fast-header)) | 334,146 | 798,577,044 | 56.78 |

Every run made Turbo's genuine object file (354,960 bytes, SHA-256 `8271D831…`). The
report is unchanged apart from its rate line, 14,049 statements per minute against 11,196.
In the profiler the parser left the same IR, byte for byte. Host CPU had medians of 16% and
13% during the two runs.

## The estimate no longer predicts the time

By the cycle estimate, SB's parser is now 1.9% faster than Turbo FAST's; measured, it is
0.9% slower. Each build's estimated cycles per measured second:

| Build | M cycles per s |
|---|---:|
| SB, threaded (25 November) | 14.67 |
| SB, header (26 November) | 14.03 |
| SB, `SELect` fix | 14.00 |
| SB, native IF, fused only to native labels | 13.72 |
| SB, native IF | 13.68 |
| Turbo FAST, header | 14.06 |

The more of SB's threaded code native IF replaced, the lower its rate fell. Q-emuLator
therefore charges something SB's code now does more than the 68000 timing tables do, or
charges threaded dispatch less. Fitting all eleven timed builds to estimated cycles and
instructions does not explain it: that fit is still 2.1 s fast for this build. Until the
cause is found, the estimate flatters SB by about 3% against Turbo FAST.

## Where the 189.2 M cycles went

| SB, M cycles | `SELect` fix | Native IF | Change | Turbo FAST |
|---|---:|---:|---:|---:|
| Switching between native and threaded code | 100.3 | 40.3 | −60.0 | 0 |
| Threaded dispatch | 79.2 | 41.9 | −37.3 | 0 |
| Conditions and branches | 189.4 | 89.3 | −100.1 | 176.3 |
| Calls, returns, LOCal and resident routines | 279.9 | 279.7 | −0.2 | 271.8 |
| Straight-line work | 316.1 | 324.6 | +8.5 | 339.9 |
| Strings, startup and other | 7.9 | 7.9 | 0 | 10.5 |
| **Total** | **972.8** | **783.6** | **−189.2** | **798.6** |

- Fused conditions ran 799,421 times. Native `IF` templates ran 380,743 times: those test a
  float, or a condition the planner does not fuse. Threaded `if_false_p` ran 64,102 times,
  for conditions that end in threaded code, such as a function call.
- A branch from native code to a threaded label goes through lib537's `native_to_p`.
  Those switches, 16.1 M cycles, are counted with conditions and branches, not switching.
- GETSYM, the lexer, went from 226.1 M cycles to 159.7 M. Turbo FAST's takes 167.9 M.

Switching and threaded dispatch still cost 82.2 M cycles. SB leaves native code 555,453
times, most often before `return` (24%), a loop's `exit` (15%), `gosub` (14%),
`next_repeat` (8%) and `PEEK`/`POKE` (20%). The full attribution is in
[comparison.txt](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/comparison.txt). [Native calls](../2026-11-27-native-calls/README.md), the
same day, removed most of these exits: SB's parser then parsed in 50.86 s.

## The change

In `TurboNativeRegions.fs`, a native run continues through IF FALSE (239), IF TRUE (245) and
jumps (242). These are the native templates Turbo FAST compiles every branch with. A run
also continues through a label that no other record names. That label is then defined in
native code, so the branches to it stay native. A label that a GO SUB, FOR, REPeat's NEXT or
EXIT, ON, RESTORE or WHEN ERROR record names stays threaded: those P templates cannot enter
native code. The startup's jumps, and the body's jump to the linkage, stay threaded too.

The existing fused-condition planner then finds these IFs in straight-line code. It now also
fuses an IF whose label is threaded: the branch is an inverted `Bcc.S` over lib537's
`JSR native_to_p` and the label, a 12-byte slot taken from the start. The parser's fused
conditions went from 253 to 413, which saved 0.92 s.

Branches between the modes use lib537's own mixed-mode forms, which Turbo's code generator
already writes. One of them was wrong. A threaded IF that jumps to a native label enters
`if_false_p` or `if_true_p` at its second test. codegen410 puts that entry at byte 14
(`if_p_to_n_offset`), but lib537 starts the test at byte 12: "Entry point 2 earlier than
with S/Charge" (lib537 L8172). From byte 14 the branch skipped its `TST.W (A1)` and tested
the dispatcher's flags, so IF FALSE never jumped and IF TRUE always did. Turbo's own builds
never branch from threaded code to a native label, so the bug never showed. The first build
of this change did, and its parser tried to write its report to a file named `*`. SB's code
generator now uses byte 12. Byte-for-byte comparisons with the genuine generator hold only
for streams without such branches; none of the reference test programs has one.

[Native regions](../../../../SB/Optimization/TURBO-NATIVE-REGIONS.md#if-jumps-and-labels)
and [fused conditions](../../../../SB/Optimization/TURBO-NATIVE-CONDITIONS.md) describe both.

## Tests

New tests in `GeneratedTurboExecutionTests.fs` run in all six compiler modes: HIR
optimization on and off, with threaded code, native regions, and native regions with
register allocation. They cover:
- a threaded IF FALSE and a threaded IF TRUE whose labels are native, each of which must
  jump only when its condition says so;
- labels named by a GO SUB, a FOR, a REPeat's NEXT and EXIT, and an ON, each followed by
  native code, which must stay threaded;
- straight-line IFs outside any loop, as a new fused-condition fixture: both conditions fuse,
  one of them to a threaded label;
- 300 fused conditions to threaded labels in one program (one mode).

`TurboNativeRegionsTests.fs` checks that an IF, its ELSE and both labels form one native
run. It also checks that the body's jump to the linkage stays threaded after native code.
Two older tests now expect more native code: in the loop test, the IF and its GO TO join
the native run, and two fused-condition fixtures each fuse the IF before their loop.

Each guard was disabled in turn, and each time its own tests failed:

| Guard | Tests that failed |
|---|---|
| A label any other record names stays threaded | 47, including the label test in its four native modes |
| Only labels inside the body join a run | 23 |
| The body's jump to the linkage stays threaded | 1 |
| A threaded IF to a native label enters at byte 12 | 8: the threaded-IF test and this morning's `SELect` test with a call in a clause value, each in its four native modes |
| A fused branch to a threaded label takes the long slot at once | 1. Without it, code generation is retried once for each such branch; the recursion overflows the stack, as compiling the parser did. |

All 4,535 SBTests and 248 SBRuntimeTests pass, the runtime tests with HOME unset.

## The nine benchmarks

Native IF changes the nine benchmark executables too, so the whole collection was timed
again at GoldCard speed, as on
[24 November](../2026-11-24-goldcard-whole-collection/README.md): the same verified Turbo
FAST captures, SB's jobs rebuilt by this compiler, one warm-up and three measured trials per
compiler in each of two runs. Times are seconds, median (minimum–maximum) of the six
measured trials.

| Benchmark | Turbo FAST | SB, 24 November | SB now | SB speed-up |
|---|---:|---:|---:|---:|
| integer_arithmetic | 0.81 (0.80–0.82) | 0.30 (0.30–0.30) | 0.30 (0.30–0.30) | 2.70× |
| sieve | 0.52 (0.52–0.54) | 0.18 (0.18–0.20) | 0.18 (0.18–0.20) | 2.89× |
| matrix_multiply | 0.46 (0.46–0.46) | 0.28 (0.28–0.28) | 0.28 (0.28–0.28) | 1.64× |
| string_operations | 0.62 (0.60–0.62) | 0.59 (0.58–0.60) | 0.60 (0.58–0.60) | 1.03× |
| float_polynomial | 2.08 (2.08–2.08) | 2.06 (2.06–2.06) | 2.06 (2.06–2.06) | 1.01× |
| float_transcendentals | 3.12 (3.12–3.12) | 2.74 (2.74–2.76) | 2.74 (2.74–2.76) | 1.14× |
| eight_queens | 2.55 (2.54–2.56) | 0.94 (0.92–0.94) | 0.92 (0.92–0.92) | 2.77× |
| route_planner | 4.60 (4.60–4.62) | 2.09 (2.08–2.10) | **1.90** (1.90–1.90) | 2.42× |
| concordance | 7.81 (7.80–7.82) | 5.30 (5.30–5.32) | **5.04** (5.04–5.04) | 1.55× |

SB is still faster than Turbo FAST on all nine. The route planner is 9.1% faster than on
24 November and the concordance 4.9%. The other changes are one 0.02 s tick, within the
earlier ranges.

- All 144 jobs printed their exact checksums. No sample fell behind real time: host minus
  emulated job time was −0.012 to +0.028 s ([run A](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/timings/run-a/summary.csv),
  [run B](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/timings/run-b/summary.csv)). Host CPU had medians of 16% and 17%.
- `Collect-Results.py --complete` accepted run A. It rejected run B on calibration alone: the
  100-tick `PAUSE` ended after 0 ticks, as it did in both 24 November runs with power
  throttling disabled. Every other check passed ([state](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/timings/run-b/result-state.json)).
- SB's jobs were rebuilt with the normal CLI and required identical to an ordinary build
  ([SB verification](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/sb-verification.json), [build](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/sb-build.json)). The Turbo FAST captures
  were re-verified ([native IR](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/native-verification.json),
  [provenance](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/turbo-provenance.json)).

[`Prepare-Run.ps1`](Prepare-Run.ps1) and [`Run-Timing.ps1`](Run-Timing.ps1) are the
24 November scripts with the run directory as a parameter. They hold this machine's paths.

## Reproduce

SB compiled the 26 November source, [`header.bas`](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/sb-header/header.bas) in front of
`parser509`, with `--hir-opt --native-regions --regalloc --turbo-arguments`
([log](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/sb-header/compile.log)). The parser was configured with the 25 November
[`configure-parser.py`](../2026-11-25-parser-self-compile/configure-parser.py), then timed in
Q-emuLator with
[`prepare-self-compile.py`](../2026-11-25-parser-self-compile/prepare-self-compile.py) and
[`Run-Self-Compile.ps1`](../2026-11-25-parser-self-compile/Run-Self-Compile.ps1).

The cycles come from the parser profile's tools. `prepare-parser-profiler.py` makes new
diagnostic copies from the current sources; the old copies no longer rebuild SB's parser.
1. Map the new build with `Profile-Parser.fsx map-sb`; the result is in [maps](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/maps).
2. Profile it on the bare source's snapshot with `Profile-Parser.fsx run`; the result is in
   [mapped](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-if/mapped).
3. Compare it with Turbo FAST's profile, copied here unchanged:

```
python ../2026-11-27-parser-profile/compare-profiles.py ../2026-11-27-parser-profile/runs mapped maps ../../../Profiling/runtime-map.json 57.29
```
