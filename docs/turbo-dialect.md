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
- `REMark` starts a remark when no letter, digit or `_` follows it. A longer name, such as
  `remark_1` or `remarkLoop`, is an ordinary name, as on the QL.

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
- A clause's values are worked out in order, as on the QL, up to the first that matches. A range's
  upper bound is left out when its lower one already rules a match out. An error in a value, as in
  `=1/z`, is not reported, and the clause does not match. One inside a function of the program
  that a value calls is reported.
- A single value in a clause matches when `==` would say so: numbers that are nearly equal, and
  strings without regard to case.
- `IF a THEN` or `IF a :` with nothing after it starts a long-form IF; anything after the
  `THEN` or colon, a `REMark` included, makes it short-form (P 22298). The THEN part may be
  empty: `IF a THEN : ELSE b`, `IF a : ELSE b` and `IF a THEN ELSE b`.
- Colons at the end of a line do nothing, as on the QL. `FOR i=1 TO 3:` starts a block, and so do
  `REPeat a:`, `ELSE:` and `SELect ON x:`.
- A loop with statements after it on its line ends with that line, as on the QL: `FOR i=1 TO 3 :
  PRINT i`. A `NEXT i` or `END FOR i` on a later line does nothing, and SB gives a warning. When the
  line holds another loop inside the first, a later `NEXT`, `END FOR` or `END REPeat` for the outer
  one ends the outer loop there, as on the QL. If such an outer `FOR` has nothing to go through, as
  in `FOR i=1 TO 0`, the QL and SB skip only its own line and run the lines up to its end once.
- `NEXT` goes on with the loop when there is another pass. When there is none, the program goes on
  with the statement after the `NEXT`, as on the QL and in Turbo, and not after the loop: with
  `FOR i=1 TO 5`, `IF t(i)=5 THEN EXIT i`, `NEXT i`, `PRINT "not found"` and `END FOR i`, the
  message comes only when no `EXIT` was made. An `END FOR` under a short-form IF does the same.
  One case differs in code for the QL: when only a range with nothing in it is left of a list, as in
  `FOR i=3,7 TO 6`, such a `NEXT` leaves the loop.
- `FOR` takes a list of values and ranges, run in order: `FOR i = 1 TO 3, 7, 10 TO 6 STEP -2, 20`
  gives 1, 2, 3, 7, 10, 8, 6, 20. As on the QL, FOR sets its variable to 0 before it works out
  the values, and to a range's start before that range's end and step: `FOR n=n TO 5` starts at 0,
  and `FOR n=1 TO n+2` ends at 3. A parameter that stands for the variable changes with it: after
  `DEFine PROCedure p(last)`, `FOR n=1 TO last` makes one pass when `p n` is called.
- A variable belongs to the last `FOR` loop that it was in, as on the QL. So a loop ends early when it
  calls a procedure that runs a `FOR` on the same variable to its end. Make the variable `LOCal` in the
  procedure to keep them apart.
- `FOR` in a routine uses the variable that its name means there, as an assignment does and as on the QL: the
  routine's own if it is `LOCal` or a parameter, otherwise that of a routine that called it, otherwise the global
  one. So other routines see the loop's value afterwards, and a routine that calls itself inside the loop shares
  the variable with the inner call unless it is `LOCal`.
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
- `OPEN_NEW`, `COPY` and `RENAME` never replace a file: when there is one with the new name they
  report "already exists" (error -8), as the ROM does. `DELETE` it first; that is no error when there
  is no such file. A file that is open for writing is in use (error -9) for anything else that
  would open, copy, rename or delete it. Several channels can have a file open for reading.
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
  instead. Every back end follows this. In compiled code and in the interpreter, `RETRY`
  resumes after the last `RETRY_HERE` for its level, as in Turbo, even when the error
  happened inside a procedure or function. Before the first `RETRY_HERE`, compiled code
  resumes at the start of the program, and the interpreter retries the statement that
  failed, as SuperBASIC does. The interpreter stops with "not found" when the routine
  that ran `RETRY_HERE` has finished, where Turbo would resume there. The C and C# back ends
  always retry the statement, and their programs stop at `RETRY_HERE` with a "not
  supported" error.
- A `WHEN ERRor` clause that reaches its `END WHEN` goes on after the statement that failed, as
  `CONTINUE` does. A clause with statements on the line of its `WHEN ERRor`, and no `END WHEN`
  later, ends with that line, with a warning.
- A `WHEN ERRor` clause in the main program can use the names that only procedures and functions
  declare. While such a routine runs, they are its variables, as on the QL.
- Lines out of number order are put in order, as LOAD puts them, with a warning; a later line
  with the same number replaces an earlier one. This applies when every line is numbered.
- A `GO TO` or `GO SUB` to a line that does not exist goes to the next one that does, as on the
  QL, and after the last line the program ends. The line of an `END FOR` or `END REPeat` goes on
  with the loop's next pass. That of an `ELSE`, `END IF`, `ON` or `END SELect` goes on after the
  block, and that of a routine's own `END DEFine` returns from it.
- A line number worked out above 32767, as in `GO TO 32768`, is an overflow error (-18), as on the
  QL. This is so for `GO SUB`, `RESTORE`, `RETRY` and `CONTINUE` too.
- `ON n GO TO` and `ON n GO SUB` round `n` to a whole number. When their list has no such line
  that is error -4, "out of range", as on the QL.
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
  through the BASIC array descriptor the runtime builds. An element of a numeric array goes by
  reference as well, as in `GET #3,n(1)`: the vector, the subscripts, and minus their number
  (P 17894-17902). An expression is a value, `+n%` and `n%+0` included; parentheses alone do not
  make one. Routines with typed parameters in Turbo's name table, such as `OPEN`, `LBYTES` and
  `SIN`, take values (Set_ref1, P 27478). Strings are values too, as Turbo passes a DIMensioned
  one, and so are the elements of a string array, of which Turbo's runtime gives the routine a
  copy. So `GET #3,a$` leaves `a$` as it was, in a program compiled by Turbo too.
- `TURBO_V(name)` is the address of a name's vector (IR 125, P 19578). Its argument is the name
  itself or a string holding it.
- A slice can be assigned: `a$(2 TO 3)="XY"`, `b$(i,4 TO)=c$` (IR 176).
- `REFERENCE` may stand before the `DEFine` it describes, as Turbo has it (P 15754), or inside
  the routine. `REFERENCE v$(0,0)` gives an array's rank, so `DIMN(v$,2)` gives the bounds of
  the array passed. Each name must be a formal parameter. Multiple shaped declarations of the
  same parameter must agree on its rank.
- A routine may index an array that a caller declares with `LOCal`: SuperBASIC's LOCal names
  are visible to the routines a routine calls. Such a name can also be passed on to another
  routine, where it is the caller's variable even if a global one has the same name. A
  routine's own scalar still cannot be indexed.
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

## Corrections to Turbo's library

SB corrects four faults in Turbo's own runtime library, `lib537`, in the programs it compiles. The
`turboir` output holds no library code, so Turbo's code generator still builds them in.

- A FOR loop with a floating point variable could run past its end, never end, or make no pass. It
  could happen in a loop that follows another or is inside one, and in the second range of a loop,
  when `STEP` is not 1 and the loop ends at 0 or counts down to a power of 2 such as 16, 1 or .5.
  After `FOR i=20 TO 60 STEP 8`, a loop `20 TO 0 STEP -8` never ended, `20 TO 16 STEP -1` went on
  down to 8, and `-20 TO 0 STEP 4` made no pass. The library rounds the end by whatever an earlier
  calculation left in a register (templates 58 and 1058). Programs compiled by Turbo 5.09 go wrong
  when the end is a variable, as in `a TO e STEP d`, but not when it is a whole-number constant, as
  Turbo pushes one in a way that clears the register.
- A negative subscript in an array element passed to a resident routine by reference reached memory
  outside the array. It now stops the program with "out of range".
- `x+1` gave 1 when `x` was 2^31 or more. So did `x+2` from 2^32 and `x+4` from 2^33. The library has
  a short way to add these constants, and took it for a number below 1 when `x` was that large.
- A power of 2 usually lost a fraction of .25, .5 or .75: `2^.5` gave 1, `2^1.5` gave 2 and `2^2.75`
  gave 4. `2^2047` and more did not stop with an overflow. Both came from the library's short way for
  whole powers of 2.

## Where compiled programs differ from SuperBASIC

QDOS programs compiled by SB run on Turbo's own runtime, so they do what a program compiled by
Turbo does. In most cases that is what SuperBASIC does too. These are the known differences from
the JS ROM; the interpreter and the C and C# back ends follow the ROM in all of them.

- The sum, difference or product of two integers is an integer, so `i%+1` stops with an overflow
  when `i%` is 32767. SuperBASIC gives 32768, and stops only if that is stored in an integer.
- A value from 32767.5 up to 32768 stored in an integer becomes -32768, without an error.
- A FOR loop with a fractional step does not end exactly at its last value, and can make one pass
  fewer: `FOR i=1 TO 0 STEP -.1` makes 10 passes, not 11.
- `STEP 0` repeats until something leaves the loop. SuperBASIC makes one pass, or none when the
  start is not below the end.
- Assigning outside a string's text, as in `a$(9)="x"` when `a$` has 6 characters, is ignored.
  SuperBASIC stops with "out of range".
- A character between the end of a string's text and the size DIM gave it is whatever was in
  memory. In SuperBASIC it is a space.
- After `CONTINUE` in a level 0 handler, or at its `END WHEN`, the program stops with the error.
  SuperBASIC goes on with the next statement. Use `RETRY_HERE` and `RETRY`.
- An error in a value of a `SELect` clause, as in `=1/z`, stops the program or goes to its handler.
  SuperBASIC passes over the clause, though Minerva reports the error too.
- A string variable with no `DIM` or `LOCal` size holds 100 characters, and what is longer is cut off
  without an error. SuperBASIC strings grow up to 32767. Give the variable a size: `DIM a$(500)`.
- `PRINT` writes numbers with 9 digits, where SuperBASIC writes 7: `1/3` is `.333333333`.
- `!` followed at once by `,` or `TO` in a `PRINT` does nothing. In SuperBASIC its space counts.
- `PRINT` works out and prints its items one after the other. SuperBASIC works out all of them first,
  and reads the variables among them last. So when `f` changes `x`, `PRINT x;f(1)` prints the old `x`
  in a compiled program and the new one in SuperBASIC, which also prints nothing when an item has an
  error. Call the function first to get the same: `y=f(1):PRINT x;y`.

In one way they are closer to the JS ROM than Turbo's own programs. The ROM clears a FOR variable first,
so `FOR i=6-i TO 5` starts at 6, and SB does the same in every back end. Turbo and the Minerva ROM keep
the variable's old value until the loop's values are worked out. A program written for Minerva can depend
on that: copy the value to another variable first, as in `j=i:FOR i=6-j TO 5`.

One difference is SB's own, in every back end. When a line has one FOR inside another, as in
`FOR i=1 TO 2:FOR j=1 TO 2:PRINT i;j;`, SB runs both loops in full. The JS ROM finishes the inner
loop once and goes on to the next line. With a `NEXT i` or `END FOR i` on a later line, both do the
same.

## Where programs on a PC differ from SuperBASIC

The interpreter and the C and C# back ends calculate, convert and print as the JS ROM does. They
cannot follow it in these:

- Numbers are a PC's: they go up to about 1.8E308, where the QL's go up to 1.6E616. A larger result
  is an overflow error, and one smaller than about 1E-308 is 0. A number written in the program that
  is too large, such as `1E400`, is an error when SB reads the program, whatever it is compiled for.
- `INPUT` from a file reads a last line that does not end in a line feed, as PC programs often leave
  it. The QL reports the end of the file instead.
- When a loop calls a procedure that leaves a `FOR` loop on the same variable before its end, the QL goes
  on in that loop at the outer loop's `END FOR` or `NEXT`, even though the procedure has returned. On a PC
  the program stops there with "not found" (error -7).
- When a procedure runs a variable's first `FOR` loop, a parameter that stands for the variable still does.
  On the QL the parameter is left with memory that is no longer the variable's, and can have any value.
- In `PRINT a$(1);f(1)`, where `f` changes `a$`, the character is the old one. The QL can print the new
  one, when the new text happens to fit where the old one was.
- A simple variable that has no value yet is 0, or an empty string. The ROM prints `*` for it.
- A file such as `win1_data` is `RuntimeDevices/win1/DATA` in the current folder for the interpreter,
  and `win1_data` in the current folder for a program compiled with the C or C# back end. So an
  interpreted program and a compiled one do not see each other's files on QL devices.
- `!` in a `PRINT` starts a new line when the next item does not fit in the window. The interpreter
  counts 80 columns for a terminal, and compiled programs leave long lines to the terminal.
- `BEEP` plays the duration and the first pitch. The six numbers after them are read and left out.
- A program compiled with the C back end draws only where its console library can. The Windows
  one that SB comes with cannot, and stops at a drawing statement with a message.
- [BuiltInStatus.md](../BuiltInStatus.md) lists what each of them supports.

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

`--extensions=*`, or `*` in `AppSettings:Extensions`, takes every procedure and function that the
program uses without defining it as a keyword, so no list is needed. A name the program calls, as
a procedure or with arguments, is a keyword, and so is a name it reads as a value and never sets:
`PRINT RAMTOP`. A name passed whole to a routine stays a variable, which the routine may set, as in
`GET #3,x : PRINT x`. So does a string name that is passed whole and also sliced, as in
`FETCH a$ : PRINT a$(1 TO 4)`. That name gets a warning, as does one that is only ever passed, as
it may be a function: `PRINT_USING #1,"##.#",RAMTOP`. Name such a function too:
`--extensions=* --extensions=RAMTOP`.
Each name taken as a keyword gets a warning where it is first used, unless it is named as well,
since a misspelling is no longer an error when compiling. On the QL the program then stops as it
starts, with `PRNIT is not loaded.` Only the `turbo` and `turboir` back ends take `*`: for the
others an undefined name stays an error. The corrected QL Commander 2.4.0 decompilation compiles
to the same executable with `--extensions=* --extensions=RAMTOP` as with its list of 17 names.
Use the explicit list for the original `qlcv240.bas`, where the wildcard also imports the
undeclared names `WCH%` and `FALSE%`.

Save this list as `qlc-extensions.txt` for QL Commander 2.4.0.

```text
MORE TURBO_DUMMYP TURBO_DUMMYF TURBO_DUMMY$ CHAN_W% LONGINTEGER LONGINTEGER$
MDFREE MDGOOD MDALLOC MDFSIZE MDNAME$ UPPER$ LOWER$ QDOS$ RAMTOP FSINFO$
```

```powershell
SB qlcv240.bas qlc240_exe false turbo --turbo-arguments --extensions=qlc-extensions.txt
```

When the program starts, Turbo's runtime looks each keyword up in SuperBASIC's name list, matching
upper and lower case exactly, and reports `GETHEAD is not loaded.` for one it cannot find. SB writes
the names in upper case, as nearly every toolkit defines them, except `GetHEAD` and `SetHEAD`, which
the Turbo Toolkit defines in mixed case (P 11874, 11878).

Only Turbo's 15 compiler directives (P 11790-11846), such as `TURBO_taskn` and `TURBO_optim`, are
left out of the program. Any other `TURBO_` name is a call.

### Extension files in the program

`REMark %%win1_movemem_cde,0,12` builds a file of extensions into the program, as Turbo does
(P 22094-22178). The first number is the offset in the file of code to call when the program starts,
or 0 for none. The second is the offset of its keyword definitions, the table for `BP.INIT`. Such a
keyword goes before one of the same name in SuperBASIC's name list. The README describes
[how SB finds the file](../README.md#extensions-built-into-the-program).

- SB reads the keywords from the file and writes each one as the file spells it, since the runtime
  compares them byte for byte.
- A file that SB cannot find, or a line that it cannot read, gives a warning and is left out, as in
  Turbo. So is a ninth file in Turbo, but SB makes that an error.
- Turbo checks only that both offsets lie inside the file. SB checks the whole table of keywords, and
  a wrong offset is an error.
- With a first number of 1 the file is one of Turbo's `_INS` configuration files. SB does not build
  these in and gives a warning.
- The header that some emulators put before a file on the PC is left out.

The `turboir` output holds the files too, in the record that Turbo's parser writes (P 27126-27274).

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

- A row of an array, or a range of its elements as in `SORT a$(1 TO 5)`, cannot be passed to a
  resident routine, as Turbo passes it. SB reports an error. In a program compiled for the QL, a
  row cannot be passed to the program's own routines either.
- In a program compiled for the QL, `GO TO`, `GO SUB` and `RESTORE` need a line number that is a
  constant: `GO TO x` does not compile. `ON x GO TO` with a list of lines does. The interpreter
  and the C and C# back ends take any line number.
- In a program compiled for the QL a name is an array or a simple variable, and not both. A
  parameter `z` that takes an array in one routine cannot take a number in another.
- `$hex` literals are accepted, but the JS ROM's SuperBASIC does not load them; Minerva and
  SMSQ/E do.
