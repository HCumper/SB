# Turbo's parser, built by Turbo and by SB, compiling itself

Turbo 5.09's parser (`parser509`) was compiled twice: by Turbo with its fastest settings, and by
SB with full optimization. Each new parser then compiled `parser509` again in Q-emuLator at
GoldCard speed, followed by Turbo's genuine code generator. Both made exactly the object file
Turbo made on 24 November (354,960 bytes, SHA-256 `8271D831…`), and the same report apart from
its parse rate. **SB's parser parsed in 87.3 s, Turbo's in 88.6 s.**

| Parser | Built by | Size, bytes | Parse, s | Code generation, s | Total, s |
|---|---|---:|---:|---:|---:|
| SB's build | SB, `--hir-opt --native-regions --regalloc --turbo-arguments` | 148,712 | **87.27**, 87.28 | 20.11, 20.11 | 107.39, 107.39 |
| Turbo's FAST build | Turbo 5.09, `TURBO_optim 2` | 354,960 | **88.62**, 88.60 | 20.11, 20.11 | 108.73, 108.71 |
| Turbo's distributed `parser_task` | Turbo, settings unknown | 82,212 | 74.73 | 20.11 | 94.85 |

Two runs each for the new parsers, one for `parser_task` (a control). Times are emulated real
time in a hidden, unthrottled, pinned and raised Q-emuLator, as in the
[GoldCard whole-collection runs](../2026-11-24-goldcard-whole-collection/README.md): host file
times of markers `s` (before the parser), `m` (between parser and code generator) and `e`
(after it). Runs agree to 0.03 s; the control matches the 24 November run (94.87 s) to 0.03 s.
Host CPU medians were 7–30%.

- SB's parser is 1.5% faster than Turbo's own FAST build of the same source, and 58% smaller.
- Turbo's distributed `parser_task` is faster than both. It is a BRIEF build of the same
  source with a block of directives the source as found lacks; its `IMPLICIT%` lines make the
  lexer's `token`, `tokval` and 25 other names integer
  ([26 November](../2026-11-26-parser-task-origin/README.md)). With that block for every
  compiler, Turbo's FAST build parses in 56.8 s and SB's in 73.5 s: SB's lead here holds only
  for the source without it.
- Code generation is the same genuine `codegen_task` in every run, so its 20.11 s is equal.

## Turbo's fastest settings

`TURBO_optim 2` selects FAST: native in-line code for the whole program (P 20110), rather than
compact threaded code (0, BRIEF) or threaded code with marked native regions (1, REMs).
`TURBO_diags 0` omits line-number records, `TURBO_windo 0` copies no windows at startup and
`TURBO_list 0` writes no listing. `TURBO_model ">"` is required: the parser is far over 64 KiB.
`TURBO_locstr` decides how strings that exist only as LOCal are handled, not speed. Turbo's
FAST build is the 24 November run 3 output, which two runs produced byte for byte.

## Configuring a parser built from the source

The source is a configuration template (P 11030-11118): twenty `DATA -4444` placeholders
follow a marker string, then the default object and report names. Turbo's configuration step
fills them in the compiled program; `parser_task` holds the result (windows 3, buffer 2 KiB,
stack 348 and so on). Unconfigured, Turbo's FAST build started and waited for ever
([run](https://github.com/HCumper/SB/tree/v1.1.0/Benchmarks/QemuLator/Results/2026-11-25-parser-self-compile/turbo-fast-unconfigured)). [`configure-parser.py`](configure-parser.py) copies the 176
configured bytes from `parser_task` into a new build after checking the placeholders; SB lays
out this DATA exactly as Turbo does. Both new parsers were configured this way.

## What SB needed

SB's parser first hung, then stopped with errors, then produced slightly different IR. Each
cause was found in the emulator by marker files, screen captures and comparing the IR each
parser leaves in memory, and fixed in SB:

- `TURBO_objdat` and `TURBO_objstk` now size the job's dataspace and stack; SB had given every
  job 20 KiB.
- A `MANIFEST` is now a program-wide constant wherever it is written. The parser declares its
  constants in a procedure, so SB had left them as zero: "overflow" from a division by zero.
- A `#` on a resident function's argument is now kept: `INKEY$(#1)` had failed with "bad
  parameter".
- `OPTION_CMD$`, `PEEK$` and `POKE$` now compile to library templates 291, 379 and 380 as in
  Turbo. The Toolkit's resident `OPTION_CMD$` cannot see a compiled job's command string, so the
  parser had ignored `"*"` and waited for a key.
- String literals are no longer folded into `((TZ>>`, the marker Turbo's runtime looks for at
  startup to initialise in-built extensions. The parser writes it as `"((T"&"Z>>"`; folding it
  planted a false marker, and the job hung before its first statement.
- With the new `--turbo-arguments` option, arguments are passed by value unless `REFERENCE`
  names the formal, as genuine Turbo does (checked by compiling `b%=3 : p b%` with Turbo). SB
  binds plain variables by reference by default, like the interpreter, so in the parser a
  routine assigning `var%` changed its caller's `id%`: "out of range". The default is
  unchanged, and the parser is built with the option.
- A `SELect` clause with no statements now matches. SB had dropped it, so its values reached
  `REMAINDER`, and every variable argument to a ROM routine lost its by-name flag in the IR.
- The separator after `PRINT #n` now only ends the channel, so the report's warnings have one
  blank line each, as Turbo's do.

These rules are in [Turbo's SuperBASIC dialect](../../../../docs/turbo-dialect.md). Each fix has
a test that fails with the fix disabled; all 4,492 SBTests and 248 SBRuntimeTests pass. The nine benchmark programs still compile to the
executables timed in the GoldCard whole-collection run, byte for byte, with or without
`--turbo-arguments`.

One SB bug found on the way is not fixed here: `DIMN` returns 0 in compiled code for a
one-dimensional array, because SB passes record 266 a dimension operand of 0, which the runtime
rejects. The parser does not use `DIMN`.

## Reproduce

[`prepare-self-compile.py`](prepare-self-compile.py) makes a run directory from a parser and
the prepared `parser509` source of the [24 November runs](../2026-11-24-turbo-parser-compile/README.md);
[`Run-Self-Compile.ps1`](Run-Self-Compile.ps1) runs it and writes `result.json`. Each run
folder here holds that result, the boot file, the emulator configuration and launch record,
host load and the parser's report. The scripts hold this machine's paths.
