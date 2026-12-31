# SB versus Turbo FAST on the Sinclair QL

On Q-emuLator at GoldCard speed, **SB 1.0.0 cut the running time of eight queens by 65%, route planning by 59%, and a text concordance by 36%** compared with Turbo 5.09 FAST. The advantage depended on the work. String rotation took the same time with either compiler, and a floating-point polynomial finished just one timer tick earlier with SB.

## Running times

Each time is the median of six measured executions of the compiled program. The speed ratio is Turbo time divided by SB time, so 2.00× means SB took half as long. [Benchmark programs](../Benchmarks/QemuLator/Programs) · [First timing series](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/timings/run-a/summary.csv) · [Second timing series](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/timings/run-b/summary.csv)

| Program | Turbo FAST | SB | Speed ratio |
|---|---:|---:|---:|
| Eight queens, all 92 solutions | 2.56 s | 0.90 s | 2.84× |
| Route planner, all shortest paths | 4.60 s | 1.90 s | 2.42× |
| Concordance, count and sort words | 7.80 s | 5.02 s | 1.55× |
| Integer arithmetic and MOD | 0.82 s | 0.30 s | 2.73× |
| Sieve of Eratosthenes | 0.52 s | 0.18 s | 2.89× |
| Integer matrix multiplication | 0.46 s | 0.28 s | 1.64× |
| String concatenation and rotation | 0.60 s | 0.60 s | 1.00× |
| Floating-point polynomial | 2.08 s | 2.06 s | 1.01× |
| SIN, COS and SQRT | 3.12 s | 2.74 s | 1.14× |

Eight queens shows where SB can save time on real code. Its recursive search repeatedly indexes integer arrays and branches on comparisons. SB can carry array information into the recursive call, branch directly on an integer comparison, and evaluate integer `ABS` without a round trip through the ROM floating-point routine. The two string results illustrate a different distinction. Concordance repeatedly compares dictionary entries and moves them during insertion sort, where SB can avoid temporary string copies. The rotation benchmark still has to build the rotated string on each iteration. [Eight-queens profile](../Benchmarks/QemuLator/Results/2026-11-24-fused-conditions-abs-ranges/README.md) · [Concordance and string profiles](../Benchmarks/QemuLator/Results/2026-11-24-in-place-string-stores/README.md)

## Turbo’s own parser

For a larger program, both compilers built the same Turbo 5.09 parser source with the same integer declarations. Each resulting parser then processed the same 4,380-line input. **The SB-built parser took 50.84 s against 56.78 s for Turbo FAST**, saving 5.94 s, or **10.5%**. These are parse times alone. The common Turbo code generator subsequently took 20.10 s in each case, and all six runs produced byte-identical 354,960-byte executables.

The three SB parse times were 50.840, 50.841 and 50.835 s. Turbo FAST took 56.780, 56.779 and 56.780 s. For readers familiar with the supplied `parser_task`, that BRIEF build took 74.73 s in an earlier run of the same workload. The 56.78 s figure is for the parser rebuilt with FAST. [Parser timing harness](../Benchmarks/QemuLator/Results/2026-11-25-parser-self-compile/prepare-self-compile.py) · [Parser profiles](../Benchmarks/QemuLator/Results/2026-11-27-native-calls/README.md) · [Supplied parser timing](../Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/README.md)

## Test conditions

The nine-program comparison used the JS ROM, 640 KiB of RAM, Turbo FAST (`TURBO_optim 2`), and SB with HIR optimization, native regions, and register allocation enabled. A separate QDOS runner timed each executable from launch to return on the 50 Hz clock. Compilation and warm-ups were excluded, and every program’s output checksum was checked. The parser comparison used 1,920 KiB at the same GoldCard speed, separate external timing markers, and Turbo argument-passing rules for SB. All ten SB executables were rebuilt with the 1.0.0 release compiler and matched the timed binaries byte for byte. SB 1.3.0 builds the nine benchmark executables with changes only in two places of Turbo’s library, a check of array subscripts and a short way to add 1, 2 or 4. None of them runs either, so their times apply to it too. Its parser executable differs, because calls to toolkit routines now pass the argument separators Turbo passes, and it has not been timed. [Benchmark configuration](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/timings/run-a/configuration-before-run.json) · [Build verification](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-native-calls/sb-verification.json)
