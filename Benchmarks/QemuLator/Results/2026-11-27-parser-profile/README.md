# Where SB's parser loses to Turbo FAST: a cycle profile

With Turbo 5.07's directive header, Turbo's FAST build of its parser parses `parser509` in
56.8 s and SB's build in 73.5 s ([26 November](../2026-11-26-parser-task-origin/README.md)).
This profile accounts for SB's extra 16.7 s. SB's straight-line native code is already faster
than Turbo FAST's. **The gap is the threaded code between SB's native regions, plus copies SB
makes of `SELect` selectors:**

| Where SB's extra cycles go | SB, M cycles | FAST, M cycles | Gap | Seconds |
|---|---:|---:|---:|---:|
| Switching between native and threaded code | 100.3 | 0 | +100.3 | +7.0 |
| Threaded dispatch after each template | 84.4 | 0 | +84.3 | +5.9 |
| `SELect` selector copies declared LOCal | 48.5 | 0 | +48.5 | +3.4 |
| Conditions and branches | 189.4 | 176.3 | +13.1 | +0.9 |
| Calls, returns, LOCal and resident routines | 279.9 | 271.8 | +8.1 | +0.6 |
| Straight-line work (variables, arrays, arithmetic) | 320.4 | 339.9 | −19.5 | −1.4 |
| Strings, startup and other | 7.9 | 10.5 | −2.6 | −0.2 |
| **Total** | **1,030.8** | **798.6** | **+232.3** | **+16.2** |

Seconds use the median measured rate, 14.36 M estimated cycles per second. The measured gap
is 16.7 s. The full output is in [comparison.txt](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-parser-profile/comparison.txt).

## How it was measured

The parser reads its source from SuperBASIC's memory, so it cannot run without a QL around it.
In Q-emuLator, SuperBASIC loaded the Turbo Toolkit and `parser509` exactly as the timed runs
do. It then saved the ROMs and all 1,920 KiB of RAM with `SBYTES` ([boot](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-parser-profile/snapshot/boot)).
[`Profile-Parser.fsx`](Profile-Parser.fsx) loads that snapshot into SB's 68000 interpreter and
places the parser at $400068, with a job header and a job table entry. It starts the parser
with the command string `*`, as `EXECUTE_W` does.

The QL ROM, Toolkit II, the Turbo Toolkit and SuperBASIC's program and name table are the
real ones, and they execute. The host answers QDOS traps: memory allocation, the clock, the
console (kept as text) and files. Trap time, interrupts and the scheduler are not counted.

- **The emulation is faithful.** All nine parsers timed on 25 and 26 November ran to
  completion. Each wrote the same report as in Q-emuLator, except for its rate line, and left
  the IR that Q-emuLator captured on 25 November, byte for byte. SB's code generator turns that
  IR into Turbo's genuine 354,960-byte object.
- **Cycles are estimated** from the MC68000 timing tables: 4 for every byte or word bus access
  the interpreter makes, plus each instruction's internal cycles. Taken branches, shift counts
  and `DBcc` outcomes are read as they execute. Across the nine parsers, estimated cycles per
  measured second are 14.03 M to 14.67 M. The model predicts SB's time over Turbo FAST's as
  1.291; the measured ratio is 1.294.

| Parser | Instructions | Estimated cycles | Measured parse, s | M cycles per s |
|---|---:|---:|---:|---:|
| Turbo BRIEF | 147,337,392 | 1,541,892,312 | 107.97 | 14.28 |
| SB, threaded | 128,084,786 | 1,387,929,392 | 94.60 | 14.67 |
| Turbo FAST | 119,391,478 | 1,246,336,576 | 88.61 | 14.06 |
| SB, full optimization | 117,461,983 | 1,255,928,468 | 87.27 | 14.39 |
| SB, `IMPLICIT% ii,jj` | 110,732,369 | 1,187,021,450 | 82.66 | 14.36 |
| Turbo BRIEF, header | 99,462,573 | 1,074,265,620 | 74.82 | 14.36 |
| `parser_task` | 99,312,705 | 1,072,843,778 | 74.73 | 14.36 |
| SB, header | 97,358,436 | 1,030,829,016 | 73.46 | 14.03 |
| Turbo FAST, header | 73,297,180 | 798,577,044 | 56.78 | 14.06 |

For attribution, [`prepare-parser-profiler.py`](prepare-parser-profiler.py) makes a
diagnostic copy of SB's code generator that records what wrote every byte of its output:
- the runtime library;
- a shared threaded template, or its dispatcher;
- a threaded stream word;
- a native template;
- one of SB's native blocks.

Each record also carries the IR offset it came from. The copy rebuilds both header builds byte
for byte: SB's from its source, and Turbo FAST's from the IR that Turbo's own parser makes in
the emulator.

Each instruction is charged to the template or native block that last ran in the parser's own
code, so runtime library, ROM and Toolkit time goes to its caller. A shared threaded template
is charged to the IR record whose stream word dispatched it. The two IRs call the same 255
routines in the same order, which names Turbo's routines too.

## What it shows

**SB leaves native code 1,432,233 times; 70% of those exits are for an `IF`.** SB's native
regions cover straight-line work
([native regions](../../../../SB/Optimization/TURBO-NATIVE-REGIONS.md)). An `IF` therefore runs
in three steps:
1. The condition is computed natively.
2. `slow` (`JSR go_slow(A6)`, which pops the stream pointer and dispatches) switches to
   threaded code, taking 62 cycles.
3. The threaded `if_false_p` branches, and `fast` (`JMP (A5)`, 8 cycles) re-enters native code.

That round trip costs 70 cycles. Fused native conditions, which test and branch in one native
step, apply only inside native `FOR` bodies. After `if_false` (1,002,971 exits), the next most
common records after an exit are:

| Record after the exit | Exits |
|---|---:|
| `return` | 124,775 |
| `fch_float_var` | 68,784 |
| `gosub` | 44,396 |
| `PEEK`, `PEEK_W` and `POKE_W` | 111,058 |

**3,775,026 threaded templates each end with the dispatcher.** The dispatcher is
`MOVE.W (A5)+,D0 / JMP 0(A6,D0.W)`, 22 cycles each. Turbo FAST has neither switches nor
dispatches.

**SB copies every `SELect` selector that is not a literal into a variable of its own, even a
plain variable** (`captureSelector`, [AstToHir.fs](../../../../SB/AstToHir.fs)). In a routine,
that variable is declared LOCal on every call and unwound again by `RETurn`. The parser has 51
such declarations in 38 routines. They ran 233,343 times, at 122 cycles to declare (threaded
`local_int_p`) and 86 to unwind.

GETSYM, the lexer, declares three on each of its 70,122 calls: its return costs 430 cycles
there against Turbo's 150. Turbo tests the variable itself (`fch_int_var TOKEN` then
`mosteq_int`), and SuperBASIC's `SELect ON` names a variable.

**The rest nearly cancels:**
- Conditions cost 13 M cycles more:
  - SB evaluates a clause's list of values as a full `OR` chain (`l_or_float`, 172,607 runs
    against Turbo's 57,186), where Turbo branches on the first match (`if_true`).
  - The threaded `if_false_p` costs 47.5 cycles against FAST's 42.3.
- Calls and returns, apart from the `SELect` copies, cost 8 M cycles more, mostly in threaded
  `return`.
- Straight-line work is 19.5 M cycles cheaper in SB:
  - Register allocation leaves 1,216,544 integer variable fetches against Turbo's 1,936,432.
  - Array reads go through SB's helpers (43.9 M cycles with their callers) instead of
    `extract_int` (59.9 M).

**By routine, GETSYM alone is 47% of the gap:** 276.7 M cycles against 167.9 M, +108.8 M.
The next largest gaps are:

| Routine | Gap, M cycles |
|---|---:|
| SKIP_SPACES | +18.9 |
| PRE_SCAN | +16.7 |
| EXPRESSION | +12.9 |
| PARSE | +8.1 |
| CODEGEN2 | +6.3 |

## What would close it

Not done here; estimates from the counts above:

- **Not copying a plain-variable selector** would remove the 48.5 M cycles (3.4 s) of LOCal
  declarations and unwinding, their dispatches and the stores to the copies.
  [Done the same day](../2026-11-27-select-selectors/README.md): 58.0 M cycles fewer.
- **Native `IF`.** Comparing and branching in native code without leaving the region, as fused
  conditions already do inside native loops, would save most of 70 cycles on each of about a
  million `if_false` exits. It would also save the 66-cycle float Boolean (`eq_int`) that each
  comparison now builds for the threaded test.
  [Done the same day](../2026-11-27-native-if/README.md): 189.2 M cycles fewer, and SB's parser
  0.5 s behind Turbo FAST's.
- **More native control flow** (`return`, `gosub`, `jump`, `PEEK`/`POKE`) would cut both the
  remaining switches and the 84 M cycles of dispatch.

The first two together exceed half the gap.

## Limits

- Cycle counts are an estimate. Q-emuLator's own timing model is not known, and the
  interpreter's fetch count is not the 68000's prefetch.
- Host-answered traps, the 50 Hz interrupt and the scheduler cost real time in Q-emuLator, but
  are not counted. That cost is about the same in every build: SB's and Turbo FAST's header
  builds made the same QDOS calls, including 25,200 `MT.INF` calls from the Toolkit.
- Converting cycles to seconds uses the median rate, which gives 16.2 s against the measured
  16.7 s. The two header builds' own rates, 14.03 M and 14.06 M, are within 0.3% of each other.

## Reproduce

1. Make the two snapshots. Each needs a Q-emuLator run directory, prepared as for the
   [self-compile runs](../2026-11-25-parser-self-compile/README.md):
   - `drive` holds `ttk`, the source as `p509_bas` and [snapshot/boot](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-parser-profile/snapshot/boot);
   - `turbo.QCF` sets 1,920 KiB at GoldCard speed.

   One run uses the bare source; the other uses the source with the header, as compiled on
   26 November. Run each with [`Run-Snapshot.ps1`](Run-Snapshot.ps1). The snapshots contain the
   QL ROMs, so they are not kept here.
2. Run [`Run-Parser-Profiles.ps1`](Run-Parser-Profiles.ps1) with `-Output <new directory>`.
   It does the rest:
   - prepares the diagnostic copies;
   - captures Turbo's IR of the header source;
   - maps both header builds;
   - profiles the nine parsers;
   - checks the bare IR against Turbo's genuine object;
   - writes `comparison.txt`.

   It takes about two minutes. [`compare-profiles.py`](compare-profiles.py) reproduces
   `comparison.txt` from the files kept here:
   - [`runs`](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-parser-profile/runs): every parser's summary and console;
   - [`mapped`](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-parser-profile/mapped): the two attributed runs, with per-address counts;
   - [`maps`](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-27-parser-profile/maps): both header builds' IR, code maps and record listings.

The scripts hold this machine's paths. The production sources are read and never edited:
`prepare-parser-profiler.py` refuses a source whose anchors have changed. A wrong executable
is refused too, because a code map must reproduce its executable exactly. Both refusals were
checked by passing the wrong executable.
