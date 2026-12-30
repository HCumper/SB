# Why Turbo's own parser_task is faster: its source header

Turbo 5.09's distributed `parser_task` parsed `parser509` in 74.7 s, faster than any build of
the source compiled [the day before](../2026-11-25-parser-self-compile/README.md), FAST or
threaded, by Turbo or SB. The reason is the source, not the compiler. `parser_task` is a BRIEF
build of `parser509` with a block of directives the 5.09 source on hand no longer has. Six
`IMPLICIT%` lines make 27 names integer, the lexer's `token` and `tokval` among them; without
them those are floats.

Turbo's 5.07 parser source still has the block (P 10130-10190). Compiled with it, Turbo's
BRIEF build of 5.09 parses in 74.82 s and uses the same templates as `parser_task`, as often
to within one or two uses.
With the same block for every compiler, **Turbo's FAST build parses in 56.78 s and SB's in
73.46 s**. Without it, SB was 1.5% faster than Turbo FAST; with it, SB is 29% slower.

| Source | Built by | Size, bytes | Parse, s |
|---|---|---:|---:|
| 5.09 as found | Turbo BRIEF ([run](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/turbo-brief)) | 83,818 | 107.97 |
| 5.09 as found | SB, threaded ([run](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/sb-threaded)) | 83,194 | 94.60 |
| 5.09 as found | Turbo FAST | 354,960 | 88.62 |
| 5.09 as found | SB, full optimization | 148,712 | 87.27 |
| 5.09 + `IMPLICIT% ii,jj` | SB, full optimization ([run](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/sb-ii-jj)) | 145,746 | 82.66 |
| 5.09 + 5.07's header | Turbo BRIEF ([run](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/turbo-brief-header)) | 82,142 | 74.82 |
| distributed `parser_task` | Turbo BRIEF, with the header | 82,212 | 74.73 |
| 5.09 + 5.07's header | SB, full optimization ([run](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/sb-header)) | 139,410 | **73.46** |
| 5.09 + 5.07's header | Turbo FAST ([run](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/turbo-fast-header)) | 334,146 | **56.78** |

The Turbo FAST, SB full and `parser_task` rows of the bare source are the 25 November runs;
the rest are runs from 26 November, one each, in this folder. Each parser was configured as
`parser_task` is, then compiled the same `parser509` (without the header) in Q-emuLator at
GoldCard speed, followed by Turbo's genuine code generator (20.1 s every time). Every run made
exactly the object file Turbo made on 24 November (354,960 bytes, SHA-256 `8271D831…`). Times
are emulated real time, measured as before; host CPU medians were 9-20%. SB's full
optimization is `--hir-opt --native-regions --regalloc --turbo-arguments`, and threaded is
`--hir-opt --no-native-regions --no-regalloc --turbo-arguments`. The Turbo builds' compile
runs are the folders ending `-compile`.

## The header

`I:\QL\Turbo\turbo source\parser509.bas` starts at line 10230. The 5.07 source
(`trbos18\parser507.bas`) starts with its version history at 10000, then these directives:

```
10130 TURBO_objfil 'ram1_parser507'
10134 TURBO_taskn  'Turbo 5.07'
10138 TURBO_objdat 200
10142 TURBO_repfil 'ram1_err' : TURBO_buffersz 200
10146 TURBO_diags  'o' : TURBO_struct 1 : TURBO_model  0
10150 TURBO_optim  0 : TURBO_windo  0 : TURBO_locstr 0
10154 TURBO_objstk 600:TURBO_list 0
10162 REMark %%win1_turbo_test_parser_ins,1,0
10170 IMPLICIT% token, tokval, ii, jj, keynum, here, _where, monop
10174 IMPLICIT% optimise_flag, diagnose_flag, string_flag, restart_flag
10178 IMPLICIT% param_type, p_type, end_type, con_type, template_no
10182 IMPLICIT% gotype, grp_module
10186 IMPLICIT% lenf, level, maxval, ref_pointer, suffix
10190 IMPLICIT% sym_num, debug_top, debug_now
```

Turbo 5.02's source has the same block. The 5.09 body is the 5.07 body with 60 lines changed
(the version string, `TURBO_CH` and so on), and every name above still occurs in it.
`parser_task`'s header agrees: 200 KiB dataspace, a 600-byte stack, task name "Turbo 5.09", and
the `_INS` file `win3_turbo_test_parser_ins`, where 5.07's P 10162 names `win1_`. The builds
here used the block with the run's own object and report names and no `_INS` line, as
[`header.bas`](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/turbo-brief-header-compile/header.bas) shows, so they are not byte for byte
`parser_task`. The `_INS` file holds `parser_task`'s configuration block, and probably
accounts for the one template only `parser_task` uses, `ext_string_p` (once). Besides that
block, many operands differ: the loop variables' vector slots here are one entry (4 bytes)
from `parser_task`'s.

## How it was found

In a BRIEF object the code generator copies each library template the program uses once,
followed by the in-line interpreter `MOVE.W (A5)+,D0 / JMP 0(A6,D0.W)`. The program itself is
a stream of 2-byte template addresses and operands.
[`compare-threaded-builds.py`](compare-threaded-builds.py) finds every lib537 P template in an
object and counts its uses in the stream ([output](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/comparison.txt)).

- `parser_task` is threaded throughout, like the BRIEF build: it repeats no more code than
  that build does, and it is a large-model build like it (about 140 copies of the in-line
  interpreter each).
- A LOCal or global declaration of a FOR-loop variable compiles to `loc_for_*` or
  `global_for_*`, integer or float by the variable's type, with its vector slot as operand
  (P 24250). The source declares its three loop variables 47 times: `ii` 30 times (29 LOCal,
  one global), `jj` 12 and `x` 5. In the BRIEF build all 47 are float. In `parser_task` the
  42 of `ii` and `jj` are integer and the 5 of `x` float.
- A `SELect` clause compiles to `eq_int` or `mosteq_float` for a value and `range_int` or
  `range_float` for a range, by the selected variable's type (P 24362-24386). The source
  selects on float `token`, `tokval`, `keynum`, `here` and others, so the BRIEF build has 202
  `mosteq_float` and 12 `range_float`; `parser_task` has 15 and none. Turbo's 5.02 and 5.07
  sources declare exactly those names `IMPLICIT%`.
- With `IMPLICIT% ii,jj` alone, Turbo's BRIEF build declares the loop variables as
  `parser_task` does but keeps `range_float`. With the full header, its template use matches
  `parser_task`'s to within one or two counts per template, which the count method's noise
  allows. Against the bare source's BRIEF build, `int_to_float` conversions fall from 833 to
  336, float variable fetches from 1,121 to 536 and `mosteq_float` from 202 to 15.

Dataspace and threading had already been ruled out. With 200 KiB patched into their QDOS file
headers, Turbo's FAST and BRIEF builds and SB's parsed in 88.59 s, 107.95 s and 87.27 s
([FAST](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/dataspace-200k-turbo-fast), [BRIEF](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/dataspace-200k-turbo-brief),
[SB](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/dataspace-200k-sb)), within 0.03 s of their 100 KiB times. And threaded builds of the
bare source were 8-22% slower than native ones, not faster.

## What it means for SB

The 25 November comparison used the bare source, so floats dominated every parser's time:
software floating point runs in the same library routines whatever compiles the program, and
SB's lead was small. With the integer declarations, Turbo FAST gains 36% and SB 16%. SB's
native regions cover straight-line arithmetic, comparisons and array access; jumps, calls,
loops, strings and ROM routines stay threaded
([native regions](../../../../SB/Optimization/TURBO-NATIVE-REGIONS.md)), while FAST compiles
everything in line. In a parser that is mostly branches and calls on integers, those threaded
parts are the difference. The [27 November profile](../2026-11-27-parser-profile/README.md)
confirms this: switching in and out of native code, mostly around `IF`, and threaded dispatch
account for 12.9 s of the 16.7 s, and copies SB makes of `SELect` selectors for 3.4 s.

Turbo's BRIEF build of `IMPLICIT% ii,jj` alone compiled ([run](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/turbo-brief-ii-jj-compile))
but was not timed.

## Reproduce

[`prepare-turbo-variant.py`](../2026-11-25-parser-self-compile/prepare-turbo-variant.py) makes
a Turbo compile run with chosen directives; the header builds used

```
python prepare-turbo-variant.py <run> TURBO_optim=0 TURBO_objdat=200 TURBO_objstk=600 TURBO_buffersz=200 "TURBO_taskn=\"Turbo 5.09\"" TURBO_locstr=0 "IMPLICIT%=token, tokval, ii, jj, keynum, here, _where, monop" "IMPLICIT%=optimise_flag, diagnose_flag, string_flag, restart_flag" "IMPLICIT%=param_type, p_type, end_type, con_type, template_no" "IMPLICIT%=gotype, grp_module" "IMPLICIT%=lenf, level, maxval, ref_pointer, suffix" "IMPLICIT%=sym_num, debug_top, debug_now"
```

with `TURBO_optim=2` for FAST, run by the 24 November
[`Run-Turbo-Compile.ps1`](../2026-11-24-turbo-parser-compile/Run-Turbo-Compile.ps1). SB compiled
the same 19 lines, with `TURBO_optim 2`, in front of the source it compiled before
([`header.bas`](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/sb-header/header.bas), [log](https://github.com/HCumper/SB/blob/v1.1.0/Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/sb-header/compile.log)). Each parser was then
configured and timed with the 25 November `configure-parser.py`, `prepare-self-compile.py` and
`Run-Self-Compile.ps1`. Both prepare scripts now resolve the run directory: given a relative
one, `prepare-self-compile.py` had written a relative `Slot1` that Q-emuLator cannot find, and
the emulator idled.
Each run folder holds the result, the boot file, the emulator configuration and launch record,
host load and the report. The scripts hold this machine's paths.
