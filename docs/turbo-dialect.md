# Turbo's SuperBASIC dialect

SB compiles Turbo 5.09's own parser (`parser509`, 4,369 lines) as Turbo compiles it, and the
parser SB builds compiles `parser509` again into the same object file as Turbo's own build.
That program uses most of the dialect Turbo and its Toolkit accept. This page lists the rules
SB follows for it; "P" numbers are lines of Turbo's parser source.

## Operators

- `&&`, `||` and `^^` are bitwise AND, OR and XOR of their operands converted to integers
  (Turbo IR 17, 16, 18). `~~` is bitwise NOT (IR 3). They are not the logical `AND`, `OR`,
  `XOR` and `NOT`, which give 0 or 1: `12 && 10` is 8, while `12 AND 10` is 1.
- `&&` has `AND`'s priority, `||` and `^^` have `OR`'s, and `~~` has `NOT`'s, as in Turbo's
  priority table (P 11242-11250).
- Unary `+` and `-` accept a value whose type is known only at run time, such as an untyped
  parameter, as the binary operators do.

## Statements and lines

- `ELSE` may stand anywhere in a long-form IF's lines: `a : ELSE : b` and `a : ELSE` both
  split the line there. An `ELSE` after a short-form `IF` on the same line belongs to that IF.
- A short-form IF may end with `: END IF` on its own line; the line's later statements then
  run whatever the condition: `IF a : b : ELSE c : END IF : d` always runs `d`.
- A line closes the enclosing block IF only when it holds more `: END IF` closers than
  same-line IF openers. A line ending `: END REPeat loop` ends its loop after the line's own
  statements.
- A `SELect` clause with no statements still matches: `=1,2` on a line of its own does nothing
  for 1 and 2 rather than letting them reach a later clause or `REMAINDER` (P 27406-27438).
- `SELect ON` a plain variable tests the variable itself at each clause, as Turbo does, rather
  than a copy declared LOCal on every call of the routine (Getsym, P 24858). The selector is
  copied only when it is not a plain variable or a clause value calls a function.
- In `PRINT`, a leading `\` is the newline separator: `PRINT \"text"`. After a channel, the
  first separator only ends the channel, whatever it is: `PRINT #1\\"text"` starts one new line
  and `PRINT #1,"text"` does not move to a zone (P 21758-21762).
- `DEBUG n` and `DEBUG_LEVEL m` compile lines conditionally (P 17582-17750, 26970): after
  `DEBUG n`, lines are left out while n is nonzero and above the level (0 unless given; only
  the first `DEBUG_LEVEL` counts). A program defining its own `DEBUG` keeps every line.
- `RETRY_HERE` sets the points where WHEN ERROR's `RETRY` resumes (IR 326 and 346);
  `RETRY_HERE 0` or `1` sets just one (P 17042, 23370).
- `DIM` bounds may use `MANIFEST` names. A DIM whose bounds are not all constants when the
  declaration is read keeps its full rank; its sizes are found at run time.
- `TURBO_objdat n` sets the compiled job's dataspace to n KiB and `TURBO_objstk n` its stack, as
  Turbo passes them to its code generator (P 14102-14106, 20454-20478): the last of each wins,
  and a stack below 350 bytes becomes 348.

## Names, types and parameters

- A `MANIFEST` is a constant of the whole program wherever it is written: Turbo's parser
  declares its constants inside a procedure (P 10286-10426) and uses them everywhere.
- The Turbo Toolkit procedures and functions in Turbo's own name table (P 11662-11898), such
  as `BASIC_L`, `EDIT%` and `SET_PRIORITY`, are resident routines. `OPTION_CMD$`, `PEEK$` and
  `POKE$` compile to the library's templates instead (IR 291, 379 and 380), as the table says:
  the Toolkit's resident `OPTION_CMD$` cannot see a compiled job's command string. `COMPILED` is
  the constant 1 in compiled code (P 19442-19454).
- A `#` on a resident function's argument, as in `INKEY$(#1)`, is marked in the argument's
  descriptor, as on a procedure's (P 21514).
- A routine may index an array that a caller declares with `LOCal`: SuperBASIC's LOCal names
  are visible to the routines a routine calls. A routine's own scalar still cannot be indexed.
- `LEN` takes any value; a number is measured as its string form, so `LEN(123)` is 3.
- `RETurn` converts its value to the function's type, as an assignment would.
- Compile with `--turbo-arguments` to pass arguments as Turbo does. Only a formal that a
  `REFERENCE` directive names, or an array, is then passed by reference, and its argument must
  be a variable of the same type and kind. Every other argument, a plain variable included, is
  a value in the formal's type (P 21082-21086, 21386-21486, 24046): a routine assigning its
  formal never changes the caller's variable. Genuine Turbo 5.09 compiles `b%=3 : p b%` so
  that `b%` stays 3 when `p` doubles its formal. Turbo's parser relies on this: while
  `Parsed_Subscript_Type%(id%,1)` runs, routines it calls assign `var%`, the name of its
  formal, and must not change the caller's `id%`. SB builds the parser with this option.
- Without the option (the default; `AppSettings:TurboArguments` in `appsettings.json`), a
  plain variable whose storage has the formal's type and kind is bound by reference instead,
  as the interpreter binds it. Array elements and expressions are values either way.
- String literals are never folded into `((TZ>>`. Turbo's runtime scans the compiled program
  for that marker of in-built extensions at startup (lib537 L952-L961), which is why the parser
  writes it as `"((T"&"Z>>"` (P 27234).

## Running a parser built from the source

The source is a configuration template: its settings are `DATA -4444` placeholders after a
marker string (P 11030-11118), which Turbo's configuration step fills in the compiled program.
A parser compiled from the source must be configured the same way before it runs.

The 5.09 source on hand starts at P 10230, without the directives the 5.07 source has at
P 10130-10190: BRIEF mode, a 200 KiB dataspace, a 600-byte stack, and six `IMPLICIT%` lines
that make `token`, `tokval`, `ii`, `jj` and 23 other names integer. Turbo's own `parser_task`
was built with them, and they decide its speed: see the
[parser_task results](../Benchmarks/QemuLator/Results/2026-11-26-parser-task-origin/README.md).

## Limits

- `$hex` literals are accepted, but the JS ROM's SuperBASIC does not load them; Minerva and
  SMSQ/E do.
