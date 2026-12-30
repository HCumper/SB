# Native calls: SB's parser parses in 50.86 s, 10.4% faster than Turbo FAST

After [native IF](../2026-11-27-native-if/README.md), SB's build of Turbo's parser still
left native code 555,453 times. Most exits came before a call, a RETurn, an EXIT, a REPeat's
NEXT, or PEEK and POKE, which all stayed threaded. Native regions now run through calls,
returns, LOCal declarations, EXIT, a REPeat's NEXT, PEEK, POKE and the bitwise operators,
with the native templates Turbo FAST uses.

SB's parser now parses `parser509` in **50.86 s**, 6.43 s faster than this afternoon.
Turbo FAST's build takes 56.78 s, so **SB is 5.92 s (10.4%) faster than Turbo FAST.** On the
[nine benchmarks](#the-nine-benchmarks) SB is faster on eight and ties on string_operations,
within one 0.02 s tick.

| Parser, built from 5.09 + 5.07's header | Size, bytes | Estimated cycles | Parse, s |
|---|---:|---:|---:|
| SB, native IF ([this afternoon](../2026-11-27-native-if/README.md)) | 135,880 | 783,628,220 | 57.29 |
| SB, native calls ([run 1](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/sb-header), [run 2](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/sb-header-2)) | 256,790 | 679,157,144 | **50.86**, 50.84 |
| Turbo FAST ([26 November](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/turbo-fast-header)) | 334,146 | 798,577,044 | 56.78 |

Both runs made Turbo's genuine object file (354,960 bytes, SHA-256 `8271D831…`). Their
reports are the earlier report apart from the rate line, 16,285 and 15,923 statements per
minute: the parser times itself with the QL's one-second clock, and the two parses took
about 50 and 51 s by it. In the profiler the parser left the same IR, byte for byte. Host CPU
had medians of 14% and 12%.

The cycle estimate puts SB 15.0% below Turbo FAST; the measured lead is 10.4%. SB's builds
again ran at fewer estimated cycles per measured second, 13.35 M against Turbo FAST's 14.06 M
([why the estimate drifts](../2026-11-27-native-if/README.md#the-estimate-no-longer-predicts-the-time)).

## Where the 104.4 M cycles went

| SB, M cycles | Native IF | Native calls | Change | Turbo FAST |
|---|---:|---:|---:|---:|
| Switching between native and threaded code | 40.3 | 3.3 | −37.0 | 0 |
| Threaded dispatch | 41.9 | 2.6 | −39.3 | 0 |
| Conditions and branches | 89.3 | 78.3 | −11.0 | 176.3 |
| Calls, returns, LOCal and resident routines | 279.7 | 270.2 | −9.5 | 271.8 |
| Straight-line work | 324.6 | 314.6 | −10.0 | 339.9 |
| Strings, startup and other | 7.9 | 10.2 | +2.3 | 10.5 |
| **Total** | **783.6** | **679.2** | **−104.4** | **798.6** |

- SB leaves native code 45,866 times, against 555,453. Most exits are now before a
  variable or constant pushed for a threaded record, such as a resident function or a string
  operation.
- Calls now cost what Turbo FAST's do. `gosub` and `return` run the same native code, 386,302
  and 386,305 times in both builds: 71.2 M and 80.2 M cycles in SB, 71.1 M and 80.2 M in
  Turbo FAST. SB calls resident functions 2,445 times fewer.
- Startup grew by 2.3 M cycles. lib537 scans the whole compiled program for its `((TZ>>`
  marker, and the program is 121 KB larger.
- SB is faster than Turbo FAST in 121 of the 191 routines that ran. GETSYM, the lexer,
  takes 145.3 M cycles against 167.9 M; LITGEN, 4.9 M against 1.7 M, has the largest gap the
  other way.

The full attribution is in [comparison.txt](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/comparison.txt).

## The change

In `TurboNativeRegions.fs` a native run now also continues through:

- **GO SUB and calls (236).** Native `gosub` records its own end as the return point, where
  `gosub_p` records the thread address plus one. Both test bit 0 of the target's typed label
  and enter it in its mode, and both build the same frame on the data stack.
- **RETurn (244).** `return` and `return_p` unwind that frame and both test the return
  point's bit 0, so each returns to a caller in either mode.
- **A REPeat's NEXT (238).** Both templates test their typed label's bit 0.
- **EXIT.** lib537's `exit` and `exit_p` are the code of `jump` and `jump_p`, kept for labels a
  378 record may define again, such as a FOR's end. The code generator resolves both to the
  label's last definition, but neither EXIT template tests the label's mode. Every EXIT now
  becomes a jump, which reaches its label in either mode.
- **LOCal integers and floats (110, 142).** `local_int` and `local_float` are their P
  templates with the vector slot patched in. LOCal FOR variables stay threaded: their two
  templates store different default NEXT addresses.
- **PEEK, POKE and the bitwise operators.** One template serves both modes and reads nothing
  from the thread.

Labels that only these records and the branches name may now be native too, routine entries
among them: calls inside PRINT (356) stay threaded, but `print_gosub` also tests its label's
bit 0. A label that a FOR, ON, RESTORE or WHEN ERROR record names stays threaded.

Native templates are larger than thread words: `gosub` is 62 bytes and `return` 58, against
6 and 2. The parser has 1,532 calls and 476 RETurns, and grew from 135,880 to 256,790 bytes,
still 77 KB smaller than Turbo FAST's build.

[Native regions](../../../../SB/Optimization/TURBO-NATIVE-REGIONS.md#calls-returns-and-local)
describes the rules.

## Tests

A new test in `GeneratedTurboExecutionTests.fs` runs in all six compiler modes. It combines:
- procedures with LOCal integers, a function returning a LOCal float, and integer recursion;
- a REPeat with NEXT and EXIT;
- POKE_W, PEEK_W and PEEK at free memory, and `&&`;
- calls inside PRINT, which stay threaded and reach callees that may be native.

The label test from this afternoon now checks only the labels that FOR and ON name, since
GO SUB, NEXT and EXIT reach theirs in either mode. With every label allowed into native code,
it fails in its four native modes.

The first version of this change rewrote only a REPeat's EXIT, whose label a LabelDef
defines. Rewriting every EXIT instead failed no test. The code generator gives exit and jump
the same label definition, so the restriction protected nothing and was removed. The parser
compiles to the same bytes either way.

All 4,541 SBTests and 248 SBRuntimeTests pass, the runtime tests with HOME unset.

## The nine benchmarks

Timed again at GoldCard speed, as [this afternoon](../2026-11-27-native-if/README.md#the-nine-benchmarks):
the same verified Turbo FAST captures, SB's jobs rebuilt by this compiler, one warm-up and
three measured trials per compiler in each of two runs. Times are seconds, median
(minimum–maximum) of the six measured trials.

| Benchmark | Turbo FAST | SB, native IF | SB, native calls | SB speed-up |
|---|---:|---:|---:|---:|
| integer_arithmetic | 0.82 (0.80–0.82) | 0.30 (0.30–0.30) | 0.30 (0.30–0.30) | 2.73× |
| sieve | 0.52 (0.52–0.52) | 0.18 (0.18–0.20) | 0.18 (0.18–0.18) | 2.89× |
| matrix_multiply | 0.46 (0.46–0.46) | 0.28 (0.28–0.28) | 0.28 (0.28–0.28) | 1.64× |
| string_operations | 0.60 (0.60–0.60) | 0.60 (0.58–0.60) | 0.60 (0.58–0.60) | 1.00× |
| float_polynomial | 2.08 (2.08–2.08) | 2.06 (2.06–2.06) | 2.06 (2.06–2.06) | 1.01× |
| float_transcendentals | 3.12 (3.10–3.12) | 2.74 (2.74–2.76) | 2.74 (2.74–2.74) | 1.14× |
| eight_queens | 2.56 (2.54–2.56) | 0.92 (0.92–0.92) | 0.90 (0.90–0.92) | 2.84× |
| route_planner | 4.60 (4.60–4.60) | 1.90 (1.90–1.90) | 1.90 (1.88–1.90) | 2.42× |
| concordance | 7.80 (7.80–7.82) | 5.04 (5.04–5.04) | 5.02 (5.02–5.02) | 1.55× |

Only the eight_queens, route_planner and concordance executables changed; the other six are
byte-identical to this afternoon's. eight_queens and
concordance gained one 0.02 s tick. string_operations ties in these runs: SB's executable is
unchanged, and Turbo FAST's unchanged one measured 0.60–0.62 s this afternoon and 0.62 s on
24 November, so the two are within a tick of each other. SB is faster than Turbo FAST on the
other eight.

- All 144 jobs printed their exact checksums. No sample fell behind real time: host minus
  emulated job time was −0.002 to +0.039 s ([run A](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/timings/run-a/summary.csv),
  [run B](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/timings/run-b/summary.csv)). Host CPU had medians of 14% and 13%.
- `Collect-Results.py --complete` accepted both runs, calibration included.
- SB's jobs were rebuilt with the normal CLI and required identical to an ordinary build
  ([SB verification](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/sb-verification.json), [build](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/sb-build.json)). The Turbo FAST captures
  were re-verified ([native IR](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/native-verification.json),
  [provenance](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/turbo-provenance.json)).

The runs used this afternoon's
[`Prepare-Run.ps1`](../2026-11-27-native-if/Prepare-Run.ps1) and
[`Run-Timing.ps1`](../2026-11-27-native-if/Run-Timing.ps1).

## Reproduce

SB compiled the 26 November source, [`header.bas`](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/sb-header/header.bas) in front of
`parser509`, with `--hir-opt --native-regions --regalloc --turbo-arguments`
([log](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/sb-header/compile.log)). The parser was configured with the 25 November
[`configure-parser.py`](../2026-11-25-parser-self-compile/configure-parser.py), then timed in
Q-emuLator with
[`prepare-self-compile.py`](../2026-11-25-parser-self-compile/prepare-self-compile.py) and
[`Run-Self-Compile.ps1`](../2026-11-25-parser-self-compile/Run-Self-Compile.ps1).

The cycles come from the parser profile's tools, with diagnostic copies made from the
current sources by `prepare-parser-profiler.py`: `Profile-Parser.fsx map-sb` ([maps](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/maps)),
then `Profile-Parser.fsx run` on the bare source's snapshot ([mapped](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/mapped)), then

```
python ../2026-11-27-parser-profile/compare-profiles.py ../2026-11-27-parser-profile/runs mapped maps ../../../Profiling/runtime-map.json 50.86
```
