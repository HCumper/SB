# Built-In Status

Current status of recognized SuperBASIC and project-specific built-ins.

Primary references:

- [SB/BuiltIns.fs](SB/BuiltIns.fs)
- [SB/Interpreter.fs](SB/Interpreter.fs)
- [SB/CSharpRuntime/GeneratedRuntime.cs](SB/CSharpRuntime/GeneratedRuntime.cs)
- [SB/CRuntime/sbruntime_c.c](SB/CRuntime/sbruntime_c.c)
- [SBRuntime/BuiltInFunctions.fs](SBRuntime/BuiltInFunctions.fs)
- [SBRuntime/BuiltInStatements.fs](SBRuntime/BuiltInStatements.fs)
- [SBRuntime/ManagedBuiltInBridge.fs](SBRuntime/ManagedBuiltInBridge.fs)

Status markers:

- `[x]` implemented for the named runtime/backend.
- `[~]` implemented with simplified or host-specific behavior.
- `[ ]` recognized but unsupported.
- `n/a` handled by syntax/lowering rather than as a callable runtime built-in.

## Summary

The interpreter has the broadest built-in coverage. The reference for what a program should print is the QL ROM's own SuperBASIC, not the interpreter: `SBTests/SuperBasicConformanceTests.fs` runs the snippets in `SBTests/Fixtures/ql-rom-answers.txt` through every backend and compares the results with answers recorded on a JS ROM.

What the interpreter draws is checked in the same way. `SBRuntimeTests/QlPictureTests.fs` draws the pictures in `SBRuntimeTests/Fixtures/ql-rom-pictures.txt` and compares all 32 KiB of screen memory with what the JS ROM drew. In modes 4 and 8 the two are equal to the last pixel, except for the shapes of the letters: SB has its own, of the same size and in the same places.

Generated C# has meaningful runtime support and delegates a growing subset to `SBRuntime.ManagedBuiltInBridge`, but it still uses its own generated runtime for storage, channels, screen state, graphics projection, and error control.

Generated C has a smaller runtime surface. It supports core output, some file/channel operations, and a subset of screen/graphics calls, but many higher-level or host-specific operations remain unsupported.

`SBRuntime` currently owns shared expression built-ins, PRINT/INPUT formatting/parsing helpers, and bridge helpers for generated C# screen, graphics, and file/channel statements. It is not yet the single runtime for all interpreter and generated backend behavior.

## Shared SBRuntime Functions

Implemented in `SBRuntime/BuiltInFunctions.fs` and usable by the interpreter and generated C# bridge:

- `[x] ABS`
- `[x] ACOS`
- `[x] ACOT`
- `[x] ADATE`
- `[x] ASC`
- `[x] ASIN`
- `[x] ATAN`
- `[x] CHR$`
- `[x] CODE`
- `[x] COS`
- `[x] COT`
- `[x] DATE`
- `[x] DATE$`
- `[x] DAY$`
- `[x] DEG`
- `[x] EOF`
- `[x] EXP`
- `[x] FILL$`
- `[x] GETENV$`
- `[x] INKEY`
- `[x] INKEY$`, with the QL's codes for ENTER (10) and the cursor keys (192, 200, 208 and 216: left, right, up and down)
- `[x] INSTR`
- `[x] INT`
- `[x] KEYROW`
- `[x] LEFT$`
- `[x] LEN`
- `[x] LN`
- `[x] LOG`
- `[x] LOG10`
- `[x] MID$`
- `[x] PI`
- `[x] RAD`
- `[x] REPL$`
- `[x] RIGHT$`
- `[x] RND`
- `[x] ROUND`
- `[x] SGN`
- `[x] SIN`
- `[x] SQRT`
- `[x] STR$`
- `[x] TAN`
- `[x] TIME`
- `[x] VAL`

Shared statement helpers in `SBRuntime/BuiltInStatements.fs`:

- `[x] PRINT` formatting, including comma zones and trailing semicolon continuation markers. Items after `;` are written with nothing between them, as on the QL.
- `[x]` Number text, as the QL ROM writes it: 7 significant digits, no leading zero (`.5`), and E form below .1 and from one million (`1E-2`, `1E6`), from `RuntimeValues.formatNumber`. The generated C runtime follows the same rule.
- `[x] INPUT` typed value parsing. Each variable takes a line of its own: a string the whole of it, a number the one it starts with (`7.5x` is 7.5). A line that starts with no number is error -17, and the end of a file is error -10, as on the QL.

## Interpreter

Interpreter-only or interpreter-reference support in `SB/Interpreter.fs`:

- `[x] PRINT`
- `[x] INPUT`. From a file it works out its prompts but does not write them, as on the QL.
- `[x] REFERENCE`
- `[x] RANDOMISE`
- `[x] STOP`
- `[x] GOTO`
- `[x] GOSUB`
- `[x] RETURN`
- `[x] ON-GOTO`
- `[x] ON-GOSUB`
- `[x] WHEN ERROR` and `WHEN_ERROR 1` runtime state, including `REPORT`, `CONTINUE`, `RETRY`, `ERLIN`, `ERNUM`, and `ERR_*` predicates.
- `[x] RETRY_HERE`, with `RETRY_HERE 0` and `1`: `RETRY` resumes after it, also from inside a procedure or function.
- `[x] DATA`
- `[x] READ`
- `[x] RESTORE`

Interpreter file, channel, and program-management built-ins:

- `[~] OPEN`
- `[~] OPEN_IN`
- `[~] OPEN_NEW`
- `[~] APPEND`
- `[~] CLOSE`
- `[~] EOF`
- `[~] DIR`
- `[~] DELETE`
- `[~] COPY`
- `[~] COPY_N`
- `[~] MOVE`
- `[~] RENAME`
- `[~] SET_POSITION`
- `[~] TRUNCATE`
- `[x] FPOS`
- `[x] GET`, `PUT`, `BGET` and `BPUT`, with the QL's format of the numbers and strings in the file. A float variable that gives the place to start, as in `GET #7\n,x`, is given the place after the last item, unless a FOR loop has used it, as in Toolkit II.
- `[~] LOAD`
- `[~] LRUN`
- `[~] MERGE`
- `[~] MRUN`
- `[~] NEW`
- `[~] RUN`

Interpreter screen/window/control built-ins:

- `[~] AT`
- `[~] BORDER`
- `[~] CHAR_USE`
- `[~] CLEAR`
- `[x] CLS`
- `[~] CSIZE`
- `[~] CURSOR`
- `[~] FLASH`
- `[x] INK`
- `[~] MODE`
- `[x] OVER`
- `[~] PALETTE`
- `[x] PAN`
- `[x] PAPER`
- `[x] RECOL`
- `[~] S_FONT`
- `[x] SCROLL`
- `[x] STRIP`
- `[x] UNDER`
- `[~] WIDTH`
- `[~] WINDOW`

Interpreter graphics built-ins:

- `[~] ARC`
- `[~] ARC_R`
- `[~] BLOCK`
- `[x] CIRCLE`
- `[x] CIRCLE_R`
- `[~] DLINE`
- `[~] DRAW`
- `[x] ELLIPSE`
- `[x] ELLIPSE_R`
- `[x] FILL`
- `[x] LINE`
- `[x] LINE_R`
- `[~] PENDOWN`
- `[~] PENUP`
- `[~] PLOT`
- `[x] POINT`
- `[x] POINT_R`
- `[x] SCALE`
- `[~] TURN`
- `[~] TURNTO`

Where the interpreter differs from the QL in these:

- A window, border, block or cursor place that does not fit is cut off or moved inside. The QL stops with "out of range".
- `ARC` with an angle of 2π or more is an error. The QL draws nothing.
- `CURSOR` takes two values, not four.
- `CHAR_USE` and `S_FONT` are accepted, but do not change the letters.
- `PENDOWN`, `PENUP`, `TURN` and `TURNTO` are accepted, but draw nothing.
- The screen starts with SB's own windows: #1 across the whole width, #0 below it, and #2 over the left half of #1. #2 is not shown until a program uses it.

Interpreter host/time/memory built-ins:

- `[~] BEEP`
- `[~] BEEPING`
- `[~] FLUSH`
- `[x] PAUSE`
- `[~] PEEK`
- `[~] PEEK_W`
- `[~] PEEK_L`
- `[~] POKE`
- `[~] POKE_W`
- `[~] POKE_L`
- `[~] SDATE`
- `[~] SLUG`
- `[~] WAIT`

Interpreter no-op compatibility placeholders:

- `[~] TURBO_BUFFERSZ`
- `[~] TURBO_DIAGS`
- `[~] TURBO_LOCSTR`
- `[~] TURBO_OBJDAT`
- `[~] TURBO_OBJFIL`
- `[~] TURBO_OPTIM`
- `[~] TURBO_REPFIL`
- `[~] TURBO_STRUCT`
- `[~] TURBO_TASKN`
- `[~] TURBO_WINDO`

## Generated C# Backend

Generated C# has direct runtime support for:

- `[x] PRINT`
- `[x] INPUT`. From a file it works out its prompts but does not write them, as on the QL.
- `[x] REFERENCE`
- `[x] RANDOMISE`
- `[x] STOP`
- `[x] RETRY`
- `[x] CONTINUE`
- `[x] REPORT`
- `[x] ERLIN`
- `[x] ERNUM`
- `[x] ERR_*`
- `[x] DATE`
- `[x] EOF`
- `[x] DIMN`
- `[x] BEEP`
- `[x] BEEPING`
- `[x] FLUSH`
- `[x] MODE`
- `[x] PAUSE`
- `[x] WAIT`
- `[x] SDATE`
- `[x] SLUG`
- `[x] PEEK`
- `[x] PEEK_W`
- `[x] PEEK_L`
- `[x] POKE`
- `[x] POKE_W`
- `[x] POKE_L`

Generated C# delegates these statement families through `ManagedBuiltInBridge` or generated runtime state:

- `[~] OPEN`
- `[~] OPEN_IN`
- `[~] OPEN_NEW`
- `[~] APPEND`
- `[~] CLOSE`
- `[~] DELETE`
- `[~] COPY`
- `[~] COPY_N`
- `[~] MOVE`
- `[~] RENAME`
- `[~] SET_POSITION`
- `[~] TRUNCATE`
- `[~] SET_CHANNEL`
- `[x] FPOS`
- `[x] GET`, `PUT`, `BGET` and `BPUT`, with the QL's format of the numbers and strings in the file. A float variable that gives the place to start, as in `GET #7\n,x`, is given the place after the last item, unless a FOR loop has used it, as in Toolkit II.
- `[~] DIR`
- `[~] CLS`
- `[~] WINDOW`
- `[~] AT`
- `[~] CURSOR`
- `[~] CSIZE`
- `[~] CHAR_USE`
- `[~] S_FONT`
- `[~] INK`
- `[~] PAPER`
- `[~] STRIP`
- `[~] BORDER`
- `[~] CLEAR`
- `[~] SCROLL`
- `[~] WIDTH`
- `[~] PAN`
- `[~] RECOL`
- `[~] PALETTE`
- `[~] PLOT`
- `[~] DRAW`
- `[~] DLINE`
- `[~] LINE`
- `[~] LINE_R`
- `[~] CIRCLE`
- `[~] CIRCLE_R`
- `[~] ELLIPSE`
- `[~] ELLIPSE_R`
- `[~] ARC`
- `[~] ARC_R`
- `[~] BLOCK`
- `[~] FILL`
- `[~] SCALE`
- `[~] OVER`
- `[~] UNDER`
- `[~] FLASH`
- `[~] PENDOWN`
- `[~] PENUP`
- `[~] TURN`
- `[~] TURNTO`

Generated C# explicitly rejects these host/program-management built-ins:

- `[ ] RUN`
- `[ ] LOAD`
- `[ ] LRUN`
- `[ ] MERGE`
- `[ ] MRUN`
- `[ ] SAVE`
- `[ ] NEW`
- `[ ] SEXEC`
- `[ ] SBYTES`
- `[ ] CALL`
- `[ ] RESPR`
- `[ ] LOADMEM`
- `[ ] SAVEMEM`
- `[ ] SYSVAR`

## Generated C Backend

Generated C supports core value/runtime operations, but the runtime surface is narrower than C#.

Generated C function support includes:

- `[x] ABS`
- `[x] ACOS`
- `[x] ACOT`
- `[x] ADATE`
- `[x] ASC`
- `[x] ASIN`
- `[x] ATAN`
- `[x] BEEPING`
- `[x] CHR$`
- `[x] CODE`
- `[x] COS`
- `[x] COT`
- `[x] DATE`
- `[x] DATE$`
- `[x] DAY$`
- `[x] DEG`
- `[x] DIMN`
- `[x] EOF`
- `[x] ERLIN`
- `[x] ERNUM`
- `[x] ERR_*`
- `[x] EXP`
- `[x] FILL$`
- `[x] GETENV$`
- `[x] INKEY`
- `[x] INKEY$`
- `[x] INT`
- `[x] KEYROW`
- `[x] LEFT$`
- `[x] LEN`
- `[x] LN`
- `[x] LOG`
- `[x] LOG10`
- `[x] MID$`
- `[x] PEEK`
- `[x] PEEK_W`
- `[x] PEEK_L`
- `[x] PI`
- `[x] RAD`
- `[x] REPL$`
- `[x] RIGHT$`
- `[x] RND`
- `[x] ROUND`
- `[x] SGN`
- `[x] SIN`
- `[x] SQRT`
- `[x] STR$`
- `[x] TAN`
- `[x] TIME`
- `[x] VAL`

Generated C statement support includes:

- `[x] PRINT`
- `[x] INPUT`. From a file it works out its prompts but does not write them, as on the QL.
- `[x] REFERENCE`
- `[x] RANDOMISE`
- `[x] STOP`
- `[x] RETRY`
- `[x] CONTINUE`
- `[x] REPORT`
- `[x] BEEP`
- `[x] FLUSH`
- `[x] MODE`
- `[x] PAUSE`
- `[x] POKE`
- `[x] POKE_W`
- `[x] POKE_L`
- `[~] OPEN`
- `[~] OPEN_IN`
- `[~] OPEN_NEW`
- `[~] APPEND`
- `[~] CLOSE`
- `[~] DIR`
- `[~] DELETE`
- `[~] COPY`
- `[~] COPY_N`
- `[~] RENAME`
- `[x] FPOS`
- `[x] GET`, `PUT`, `BGET` and `BPUT`, with the QL's format of the numbers and strings in the file. A float variable that gives the place to start, as in `GET #7\n,x`, is given the place after the last item, unless a FOR loop has used it, as in Toolkit II.
- `[~] CLS`
- `[~] WINDOW`
- `[~] AT`
- `[~] CURSOR`
- `[~] CSIZE`
- `[~] CHAR_USE`
- `[~] S_FONT`
- `[~] INK`
- `[~] PAPER`
- `[~] STRIP`
- `[~] BORDER`
- `[~] LINE`
- `[~] CIRCLE`
- `[~] BLOCK`
- `[~] OVER`
- `[~] UNDER`
- `[~] FLASH`
- `[~] SCROLL`
- `[~] RECOL`
- `[~] SCALE`
- `[~] ARC`
- `[~] ELLIPSE`
- `[~] TRUNCATE`
- `[~] SET_POSITION`
- `[~] SET_CHANNEL`

Generated C explicitly rejects:

- `[ ] RUN`
- `[ ] LOAD`
- `[ ] LRUN`
- `[ ] MERGE`
- `[ ] MRUN`
- `[ ] SAVE`
- `[ ] NEW`
- `[ ] SEXEC`
- `[ ] SBYTES`
- `[ ] CALL`
- `[ ] MOVE`
- `[ ] RESPR`
- `[ ] LOADMEM`
- `[ ] SAVEMEM`
- `[ ] SYSVAR`

Generated C still reports many graphics/environment names as unsupported, including relative graphics variants and host-interactive functions that do not have a C runtime implementation.

## Recognized But Unsupported Or Out Of Scope

These names are recognized by the semantic/built-in registry but are not meaningfully implemented in the current runtime model:

- `[ ] ALLOCATE`
- `[ ] AUTO`
- `[ ] BACKUP`
- `[ ] BAUD`
- `[ ] CALL`
- `[ ] DEALLOCATE`
- `[ ] EDIT`
- `[ ] EXEC`
- `[ ] EXEC_W`
- `[ ] FORMAT`
- `[ ] LBYTES`
- `[ ] LIST`
- `[ ] LOADMEM`
- `[ ] LPRINT`
- `[ ] NET`
- `[ ] RENUM`
- `[ ] RESPR`
- `[ ] SAVE`
- `[ ] SAVEMEM`
- `[ ] SBYTES`
- `[ ] SEXEC`
- `[ ] SHELL`
- `[ ] SYSVAR`
- `[ ] TRON`
- `[ ] TROFF`

Language keywords handled by parser/lowering rather than callable built-ins:

- `DATA`
- `DEFine FuNction`
- `DEFine PROCedure`
- `DIM`
- `ELSE`
- `END DEFine`
- `END FOR`
- `END IF`
- `END REPeat`
- `END SELect`
- `EXIT`
- `FOR`
- `IF`
- `LET`
- `LOCAL`
- `MOD`
- `NEXT`
- `READ`
- `REMark`
- `REPEAT`
- `RESTORE`
- `RETurn`
- `SELect`
- `THEN`

## Important Gaps

- Host/channel behavior is pragmatic and file-system based, not full QL device semantics.
- Only the interpreter draws as the QL does. Generated C# and C do not share its screen: they do not produce the picture, and their `LINE` joins points that have no `TO` between them.
- Generated C# has better parity than generated C, but neither generated backend should be treated as fully equivalent to the interpreter: both support fewer built-ins. Arithmetic, comparisons, loops, arrays and strings follow the QL ROM in all three.
- `BEEP` takes the QL's duration, in units of 72 millionths of a second, and pitch, and the program goes on while it sounds. The interpreter's console host is silent, though `BEEPING` tells when the sound would end. Generated C# plays the pitch, and generated C the console's bell.
- `PAUSE` counts 50 units a second and ends with a key, as on the QL. Without a value, or with a negative one, it waits for a key as long as it takes. When the input comes from a file, generated C# and C end such a `PAUSE` when the file does, but the interpreter's console host has no keys then and goes on waiting.
- `WAIT`, which is SB's own, counts milliseconds.
- Generated C# and C programs stop at `RETRY_HERE` with a "not supported" error, and their `RETRY` always retries the statement that failed.
- Low-level memory, machine-code, shell, editor, serial, network, and QL firmware features are intentionally unsupported unless a host-neutral abstraction is added later.
