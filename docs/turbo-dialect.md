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
- The other operators bind as in Turbo's table (P 11246), tightest first: `&`, `INSTR`, `^`,
  `*` `/` `MOD` `DIV`, `+` `-`, the comparisons, `NOT`, `AND`, then `OR` and `XOR`. So
  `"n="&1+1` is `("n="&1)+1`, an error as on the QL: write `"n="&(1+1)`. `NOT a=b` is
  `NOT (a=b)`.
- A string literal can be sliced, and either end of a slice left out: `"JanFebMar"(4 TO 6)` is
  `Feb`, `"abcdef"(3)` is `c`, `a$( TO 3)` and `a$(5 TO )` take the start and the rest.
- `REM` is short for `REMark` when no letter, digit, `_`, `$` or `%` follows it.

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
- `IF a THEN` or `IF a :` with nothing after it starts a long-form IF; anything after the
  `THEN` or colon, a `REMark` included, makes it short-form (P 22298). The THEN part may be
  empty: `IF a THEN : ELSE b`, `IF a : ELSE b` and `IF a THEN ELSE b`.
- `FOR` takes a list of values and ranges, run in order: `FOR i = 1 TO 3, 7, 10 TO 6 STEP -2, 20`
  gives 1, 2, 3, 7, 10, 8, 6, 20.
- `SELect` can test on its own line: `SELect ON j=0,8,32 : PRINT "hit"`, or `SELect ON j :
  =1 : a : =8 : b`. Several `=` clauses may share a line; the lines after it belong to the last.
- A routine can be defined on one line: `DEFine PROCedure p(x) : PRINT x : END DEFine`. It
  may also be defined among a block's lines, as SuperBASIC skips over a definition when it runs
  the block.
  `END DEFine`'s name is ignored, as Turbo ignores it (P 22886); SB warns when it differs.
- A call gives the program's own routine the arguments it lists. Missing ones are empty and
  extra ones are ignored, with a warning, as Turbo's "Missing parameter(s) assumed" and "Excess
  parameter(s) ignored" (P 21254-21318). A channel is the first argument: `p #2,x` passes 2 and
  x. `TO` separates arguments as a comma does: `CopyRec f$,i% TO f$,i%+1` passes four, and
  `COPY a$ TO b$` two.
- A name that looks like a device or file, such as `ram1_x`, `flp1_`, `win1_dir_f`, `ser1` or
  `con_512x256a0x0`, is passed to a resident routine as its own name when the program never
  assigns or declares it, as SuperBASIC passes an unset name: `OPEN #3,ser1`, `DELETE ram1_x`.
- `INPUT` lays out its prompts with PRINT's separators, and a prompt may follow a variable:
  `INPUT "Name";n$,"Age";a`. Turbo compiles one INPUT context (IR 282) for the statement; SB
  compiles one for each run of prompts and the variables after them, which looks the same on
  screen.
- `RUN` goes back to the start of the program without clearing its variables, and `RUN n` to
  line n, as `GO TO n` (P 21606-21634).
- `SDATE` takes the seconds since 1961, or the year, month, day, hours, minutes and seconds.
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
  and a stack below 350 bytes becomes 348. `DATA_AREA n` is the Turbo Toolkit's name for
  `TURBO_objdat n` (P 14066).
- `WHEN_ERROR 1` ... `END_WHEN` is Turbo's second error trap (IR 328, P 23282). An error goes to
  it first. Unless it RETRYs or STOPs, the error then passes to the `WHEN ERROR` (level 0)
  handler: at `END_WHEN`, at `CONTINUE`, or when the handler fails, when that error passes
  instead. Every back end follows this. In compiled code `RETRY` resumes after the last
  `RETRY_HERE` for its level, as in Turbo; SB's other back ends retry the statement.
- Lines out of number order are put in order, as LOAD puts them, with a warning; a later line
  with the same number replaces an earlier one. This applies when every line is numbered.
- A block left unfinished is closed where Turbo's parser closes it, with a warning
  (P 22842-23058, 23466, 23602-23714). A `DEFine`, an `END DEFine` or the end of the program
  closes the blocks open in a routine. An `END IF`, `END SELect` or `END WHEN` closes the
  blocks opened inside the one it ends. An `END FOR` or `END REPeat` reached through an open
  IF or SELect is taken as `NEXT`: the loop's pass ends there and the loop is left after the
  block. An `ELSE` closes the blocks opened inside its IF. A spare `END` or `ELSE`, with no
  block of its kind open, is ignored, as Turbo's "Spare END or ELSE ignored": the statements
  after a spare `ELSE` run whatever the condition.
- In `INPUT`, a leading `\` is the newline separator before the prompt, as in PRINT:
  `INPUT\"Name? ";n$`. It is not Toolkit II's `\file` form.
- `FuNction` and `LOCal` may be shortened to their capitals: `DEF FN sq(x)`, `LOC a$`.

## Names, types and parameters

- A name with no `$` or `%` holds a floating point value, unless `IMPLICIT` says otherwise: after
  `n=1:n=n/2`, `n` is 0.5. A parameter takes its argument's type.
- A string is converted where a number is expected, as Turbo's Coerce converts it (P 19182):
  `ABS("-7")` is 7 and `FOR i=1 TO "3"` runs three times. A constant that is not a number is
  still an error.
- A variable that first gets its value as an argument, as in `p e` where `p` sets its parameter,
  is created there: SuperBASIC passes a variable by reference.
- A slice, such as `d$(1 TO 4)` or `a$(2,3 TO)`, is passed to a routine as a value, converted to
  the parameter's type as Turbo's Resolve_Param converts it (P 21358, 18510): `word d$(1 TO 4)`
  gives `word`'s parameter `n` the number 2026. `+` always adds numbers; `&` joins strings.
- `LOCal x` in a routine whose parameter is `x` keeps the parameter and the value passed: Turbo's
  LOCal saves a simple name's value for the return (P 24250), as it does a parameter's.
- Byte `$7F`, the QL's copyright sign, is kept in strings and remarks.
- A `MANIFEST` is a constant of the whole program wherever it is written: Turbo's parser
  declares its constants inside a procedure (P 10286-10426) and uses them everywhere.
- The Turbo Toolkit procedures and functions in Turbo's own name table (P 11662-11898), such
  as `BASIC_L`, `EDIT%` and `SET_PRIORITY`, are resident routines. `OPTION_CMD$`, `PEEK$` and
  `POKE$` compile to the library's templates instead (IR 291, 379 and 380), as the table says:
  the Toolkit's resident `OPTION_CMD$` cannot see a compiled job's command string. `COMPILED` is
  the constant 1 in compiled code (P 19442-19454).
- A `#` on a resident function's argument, as in `INKEY$(#1)`, is marked in the argument's
  descriptor, as on a procedure's (P 21514).
- The separators `,` `;` `\` `!` and `TO` between a resident routine's arguments, before the
  first and after the last, go into the descriptors as Turbo writes them (Ad_Hoc_Para_List,
  P 21494-21566): `FLEN(\f$)`, `SET_FUPDT \f$,date`, `SEXEC_O a$ TO b$`. A compiled procedure
  takes no notice of them. Subscripts accept a comma only.
- A numeric variable that stands alone as an argument goes to a resident routine by reference
  (IR 108), so a toolkit procedure can change it. So does a whole array: its vector (IR 108) and
  the array marker 0 (IR 263) give the routine the array itself (P 18754-18766), which it reads
  through the BASIC array descriptor the runtime builds. An expression is a value, `+n%` and `n%+0`
  included; parentheses alone do not make one. Routines with typed parameters in Turbo's name
  table, such as `OPEN`, `LBYTES` and `SIN`, take values (Set_ref1, P 27478). Strings are values
  too, as Turbo passes a DIMensioned one.
- `TURBO_V(name)` is the address of a name's vector (IR 125, P 19578). Its argument is the name
  itself or a string holding it.
- A slice can be assigned: `a$(2 TO 3)="XY"`, `b$(i,4 TO)=c$` (IR 176).
- `REFERENCE` may stand before the `DEFine` it describes, as Turbo has it (P 15754), or inside
  the routine. `REFERENCE v$(0,0)` gives an array's rank, so `DIMN(v$,2)` gives the bounds of
  the array passed.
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

## Toolkit keywords

Turbo takes the keywords of every toolkit loaded in the machine it runs on. SB knows those of the
ROM, the Turbo Toolkit, Toolkit II and SMSQ/E, with its Pointer Environment, Hotkey System, Window
Manager and device drivers. They are listed in [ExtensionNames.fs](../SB/ExtensionNames.fs). Name
any others when compiling, either in the option or in a file of names; `AppSettings:Extensions` in
`appsettings.json` takes the same:

```powershell
SB program.bas program_exe false turbo --extensions=MORE,UPPER$,RAMTOP
SB program.bas program_exe false turbo --extensions=toolkit-names.txt
```

A name that the program declares or assigns anywhere stays its own. SB rejects an unknown
procedure, and an unknown function outside a routine. Inside a routine the function's name could be
a variable that a caller declares, so SB compiles one that nothing in the program sets as an unset
variable, with a warning: `PRINT UPPER$(a$)`. The compiled program needs the toolkit when it runs,
and a keyword known to SB is no sign that the QL has it. SB's other back ends cannot call one.

When the program starts, Turbo's runtime looks each keyword up in SuperBASIC's name list, matching
upper and lower case exactly, and reports `GETHEAD is not loaded.` for one it cannot find. SB writes
the names in upper case, as nearly every toolkit defines them, except `GetHEAD` and `SetHEAD`, which
the Turbo Toolkit defines in mixed case (P 11874, 11878).

Only Turbo's 15 compiler directives (P 11790-11846), such as `TURBO_taskn` and `TURBO_optim`, are
left out of the program. Any other `TURBO_` name is a call.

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

- An element or slice of a string array cannot be passed to a resident routine by reference as
  Turbo does. SB passes it as a value, so a routine that changes one changes a copy.
- Only the `turbo` and `turboir` back ends can assign a slice.
- `$hex` literals are accepted, but the JS ROM's SuperBASIC does not load them; Minerva and
  SMSQ/E do.
