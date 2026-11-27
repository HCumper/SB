# Audited native regions

Turbo output enables audited native regions by default in the CLI. Use
`--no-native-regions` for the previous threaded executable body, or
`--native-regions` to enable selection explicitly. `AppSettings:TurboNativeRegions`
provides the default. These switches are independent of `--hir-opt` and
`--no-hir-opt`, and apply to both `turbo` and `turboir` output.

```powershell
dotnet run --project .\SB\SB.fsproj -- program.bas program_exe false turbo --native-regions
dotnet run --project .\SB\SB.fsproj -- program.bas threaded_exe false turbo --no-native-regions
```

The pass runs after HIR optimization and HIR-to-Turbo-IR lowering, before machine
code generation. It inserts Turbo FAST (254) and SLOW (255) records and explicit
checked arithmetic records described below. The `.lst` output marks each selected
run. The runtime library binary is unchanged.

The first audit covers numeric scalar loads and stores, numeric literals,
integer logical NOT, integer comparisons, integer DIV/MOD, numeric duplicates,
and integer-to-float conversion. Scalar accesses reload the vector entry each
time, preserving flexible parameter bindings. Comparisons retain Turbo's float
Boolean representation. DIV/MOD use the same checked template in both modes,
including signed rounding, zero divisors and quotient overflow.

Integer add, subtract, multiply and negate run natively with overflow checks.
The HIR control-flow, range, effect and alias analyses may remove checks only
when every occurrence provably fits a signed QL word. Unproven operations become
explicit checked records 1001/1005/1006/1007; these select the existing checked
library bodies even in native mode. The improver preserves them as checked
increments 1339/1340, whose native expansion commits the wrapped destination
before trapping, matching the original threaded increment's observable behavior.
Numeric array loads and stores use shared checked native helpers (1111/1112
and 1143/1144), with eight-byte call sites. See
[compact numeric arrays](TURBO-NATIVE-ARRAYS.md) for bounds, alias, stack and error
semantics. String operations, floating arithmetic, allocation, ROM routines,
FOR loops, handlers and retry markers also remain threaded pending separate
audits. IF TRUE, IF FALSE and jumps join a run, as do the labels only branches
name; see [IF, jumps and labels](#if-jumps-and-labels). So do calls, returns,
LOCal declarations, a REPeat's NEXT, EXIT, and PEEK and POKE; see
[calls, returns and LOCal](#calls-returns-and-local). Every other label stays
threaded, and every selected run returns to threaded execution before an
unsupported instruction. Startup, DATA, linkage and resident-name records are
unchanged.

## IF, jumps and labels

A run continues through IF FALSE (239), IF TRUE (245) and jumps (242), using
the native templates Turbo FAST compiles every branch with. It also continues
through a label that only branches name: these three, and the calls and NEXT
[below](#calls-returns-and-local). Such a label is
then defined in native code, so the branches to it from the run stay native,
and [fused conditions](TURBO-NATIVE-CONDITIONS.md) test and branch in one step.
Branches between the modes use lib537's own mixed-mode forms, which Turbo's
code generator already emits:

| Branch | Label | Form |
|---|---|---|
| native IF or jump | native | `MOVE.L #label,D0; JMP 0(A6,D0.L)` |
| native IF or jump | threaded | `JSR native_to_p(A6)` followed by the label |
| threaded IF | native | `if_false_p` or `if_true_p` entered at its second test, which jumps natively |
| threaded jump | native | the thread word for `p_to_native`, followed by the label |

A label that a FOR, ON, RESTORE or WHEN ERROR record names stays threaded,
because those P templates cannot enter native code. A run that ends at a label,
before threaded code, leaves the label
threaded too, as it leaves a trailing operand. The startup's jumps, and the
body's last jump to the linkage, stay threaded.

**A Turbo code generator bug.** codegen410 enters a threaded IF that jumps to
a native label at byte 14 of `if_false_p` or `if_true_p` (`if_p_to_n_offset`).
lib537 starts that second test at byte 12, two bytes earlier than SuperCharge's
library did (lib537 L8172). Byte 14 skips the test's `TST.W (A1)`, so the
branch tests the flags left by the dispatcher's `MOVE.W (A5)+,D0`: IF FALSE never
jumps and IF TRUE always does. Turbo's own builds never branch from threaded
code to a native label, so this never showed. SB's code generator uses byte 12.
Byte-for-byte comparisons with the genuine generator therefore hold only for
streams without such branches.

## Calls, returns and LOCal

A run also continues through these records, each with the native template
Turbo FAST uses:

- **GO SUB and calls (236).** Native `gosub` records its own end as the return
  point; `gosub_p` records the thread address plus one. Both test bit 0 of the
  target's typed label and enter it in its own mode, and both build the same
  frame on the data stack. A routine's entry may therefore be in either mode,
  whichever mode its callers are in.
- **RETurn (244).** `return` and `return_p` unwind the same frame and both test
  bit 0 of the return point, so either returns to a caller in either mode.
- **A REPeat's NEXT (238).** `next_repeat` and `next_repeat_p` also test their
  typed label's bit 0.
- **EXIT (381).** lib537's `exit` and `exit_p` are the code of `jump` and
  `jump_p`, kept for labels that a 378 record may define again, such as a FOR's
  end. The code generator resolves both to the label's last definition, but
  neither EXIT template tests the label's mode. Every EXIT therefore becomes a
  jump (242) when native regions are selected, and the code generator's jump
  reaches the label in either mode.
- **LOCal integers and floats (110, 142).** `local_int` and `local_float` are
  `local_int_p` and `local_float_p` with the vector slot patched in. LOCal FOR
  variables (102, 134) stay threaded: their native and P templates store
  different default NEXT addresses.
- **PEEK, PEEK_W, PEEK_L, POKE, POKE_W, POKE_L and the bitwise integer
  operators (271, 272, 276, 278, 279, 280, 3, 16, 17, 18).** Each has one
  template for both modes, which reads nothing from the thread.

Calls inside PRINT and INPUT (356) stay threaded, but `print_gosub` tests its
label's bit 0 too, so the labels of every call may be native. Native leaves,
fused conditions and register-pinned FOR loops never span a call: a call ends
a leaf like any other unsupported record.

Native templates are larger than thread words. A native `gosub` is 62 bytes
and `return` 58, against 6 and 2, so programs with many calls grow: SB's build
of Turbo's parser went from 135,880 to 256,790 bytes. lib537 scans the whole
compiled program for its `((TZ>>` marker at startup, so startup takes longer
in proportion.

## Floating arithmetic and ROM maths functions

Straight regions also admit floating negate, NOT, add/subtract/multiply/divide,
comparisons, Boolean AND/OR/XOR and float-to-int (33, 36, 37-47, 53-55, 334).
These N templates call the same runtime routines as P mode, on the maths stack
in place, and memory-counter loops already used them. A call (224) to a vector
bound by exactly one link record to a one-argument ROM maths resident (ABS,
ACOS, ACOT, ASIN, ATAN, COS, COT, DEG, EXP, INT, LN, LOG10, RAD, SIN, SQRT, TAN)
with a float or integer argument uses lib537's native `rom_fn`, which shares
`rom_fn_p`'s parameter, result and error protocol; Turbo FAST compiles every ROM
function this way. All but DEG, RAD and INT then become
[direct RI.EXEC calls](#direct-rom-maths-calls). RND and every other resident
keep their threaded calls.
Memory-counter loops accept the same calls. The HIR analysis treats these
residents as nonmutating, so they no longer raise a program-wide barrier.

`divide_float` keeps a one-entry result cache inside its own code. Threaded
code shares one copy, so consecutive divisions with matching mantissas at
different sites can reuse a cached quotient (exactly rescaled by a power of
two); native code inlines a copy, and cache, per site, as Turbo FAST does.
Results are identical, but such code can perform more ROM divisions natively.

### Direct ROM maths calls

`rom_fn` calls a BASIC function the way the interpreter would. It builds a
one-entry parameter name table on the heap, saves the interpreter's state,
and afterwards reconciles the result type: about 78 library instructions a
call, before the ROM does any work. In the JS ROM, ABS, ACOS, ACOT, ASIN,
ATAN, COS, COT, EXP, LN, LOG10, SIN, SQRT and TAN then do no more than fetch
their one argument as a float (`CA.GTFP`, which rejects any other count),
reserve 48 bytes of maths stack and call the routine `RI.EXEC` dispatches that
operation to.

`TurboNativeRomMaths.fs` runs last among the IR passes. A native float-valued
call (224) of one of these functions, with one float or integer argument and
a vector linked exactly once to that name, becomes the SB-only record
**1539 `[operation; argument type]`**, which calls `RI.EXEC` with that
operation:

- `rom_fn`'s out-of-memory test comes first: `no_memory` unless
  `A1 - 128 >= even(A4) + 8`, which for the always-even A1 is
  `A1 >= A4 + 136`.
- An integer argument is converted by `RI.FLOAT`, which cannot fail. Every
  function except ATAN declares a float parameter, so only ATAN's integer
  arguments reach the call unconverted.
- A returned error, such as -18 for `SQRT(-1)`, goes to `qdos_error`, as
  `rom_fn`'s does. D7 is left zero, as `rom_fn` leaves it.

The routine sees the same float at the same address, so the result is the
same. The routines read nothing else: with every other register set at
random, 2,006 arguments per operation gave identical results, errors and
stack positions, and `RI.EXEC` preserved every register except D0 and A1. A
function no longer called through `rom_fn` loses its link record, as ABS
already does. DEG and RAD scale by a constant and INT rounds, so they keep
`rom_fn`, as do calls in threaded code. `rom_fn` also sets the break flag
`bv.brk` before every ROM call; only ROM code reads it, and every remaining
ROM call still sets it.

This is verified against the JS ROM only. On another ROM the record calls
that system's `RI.EXEC` operation rather than its BASIC function, and SB has
not compared the two there. As for ABS, a resident extension that later
redefines one of these names is not called.

## Strings

Straight regions admit string literals (169, 170), concatenation (84),
comparisons (73-79), number/string conversions (310, 312, 317, 333), CODE,
LEN of a string value and CHR$ (269, 270, 273), plus whole-string fetch/store
of a rank-one (DIMmed) string (264, 265) and string-array element fetch/store
(175, 176, 182) of a vector with one known rank. These are the N templates, and
the conditions, memory-counter loops already used. A rank is known when every
DIM (234) or string allocation (262) record for the vector agrees.

Append (374) and simple LEN (375) are the exception: lib537's N templates omit
the P-mode test for a missing string (`xtend_str_1d_p` and `str_len_1d_p` jump
to `not_found`). They run natively only when the HIR analysis proves the string
DIMmed at that record (`AllocatedStringSites`; see
[HIR analysis](HIR-ANALYSIS.md#allocated-strings)): the backend then gives the
record the listing comment `allocated string`. Unproven records stay threaded
in straight regions, and memory-counter loops bridge them with SLOW/FAST.

### In-place string operands

Every string fetch copies its text to the string heap: `fch_string_1d` (265)
for a DIMmed string and `extr_string` (175) for an array element. A comparison
(73-79) then calls `compare_string`, which resets the heap to the left copy and
copies both texts again to the maths stack so that `UT.CSTR` can compare them.
`TurboNativeStringOperands.fs` runs after region selection. Where both operands
of a native comparison are a DIMmed string (265) or a whole element
(`263 263 175`, empty slice bounds), it substitutes three SB-only records:

- **1532 `[vector; pending]`** pushes the 6-byte descriptor `fch_string_1d`
  would push, pointing at the stored text instead of a copy.
- **1531 `[vector; pending]`** pops the indices with `extr_string`'s own
  checks (negative or beyond a bound: `range_error`) and pushes a descriptor
  for the element's stored text.
- **1533 `[comparison]`** keeps the comparison template's `MOVEQ` type and its
  true/false tail. In place of the `JSR compare_string` it gives the same
  results for empty strings and otherwise calls `UT.CSTR` on the stored strings
  (each length word, relative to A6). Nothing was allocated, so the heap
  pointer is left as `compare_string` would have reset it.

Each operand record stands where its fetch stood, so the checks keep their
order. The out-of-memory test of the copy is replayed too: `mega_check`'s
`maths - 128 - length < data` for every non-empty `fch_string_1d`, and for
`extr_string` only above `mega_switch` (14 bytes). The right operand's test
uses the heap the left copy would have taken (`pending`: the left descriptor's
length is added to A4). After each operand record the maths stack is as deep as
after the original fetch, so these tests see the same A1. Only integer
constants, fetches and arithmetic may stand between the
two operands, so nothing can change the left string before it is read.
Stored strings are word-aligned, as `fch_string_1d` and `extr_string` already
require when they read the length word. Validation rejects these records in
threaded code.

### In-place stores, CODE and LEN

The consumers of a single string release its heap copy: the stores
`st_string_var` (182) and `st_str_var_1d` (264) subtract its length from A4,
and `code` (269) and `len` (270) reset A4 to its address. Where such a
consumer directly follows its operand in native code, the operand is read in
place and the consumer is an SB-only record that releases nothing:

- **1534 `[vector]`** and **1538 `[vector]`** are the two store templates
  without their `SUBA.L`; truncation to the destination's DIM, the
  string-not-DIMmed exit and the index checks are unchanged.
- **1535** and **1536** give `code`'s and `len`'s results.
- The operand is 1532 or 1531 as above, or **1537 `[vector; pending]`** for
  any other `extr_string`: the same slice checks (a negative bound, an end
  beyond the DIM, or an end before the start less one give `range_error`),
  then a descriptor for the stored slice. Its copy's out-of-memory test above
  `mega_switch` is replayed.

A store's source may be a slice of its own destination. The text always starts
at or after the destination's text, and both the byte loop and `mega_move`
copy forward, so the overlap is safe; the length word written first lies
before the source text. Slices lowered to `MID$` calls instead of
`extr_string`, such as some with constant bounds, keep that path.

## Integer ABS

`x%=ABS(word)` compiles to int-to-float (320), the one-float-argument ROM ABS
resident (224) and float-to-int (334). Inside a selected native run, that exact
triple becomes the SB-only record 1334, a checked integer ABS. It is chosen only
when the 224 vector is bound solely to the resident named ABS, so a program's
own ABS function keeps its call. Any other ABS use, such as a floating result,
keeps the ROM call, and a triple left in threaded code keeps its three records.

The result is exact: every word except -32768 has an exact float magnitude and
converts back unchanged. For -32768 the ROM returns 32768.0, which
`fast_float_to_int` pops and then rejects with overflow (ERNUM -18). The native
form raises the same error through the same library handler, with the operand
consumed and the pending words below it intact. It can no longer fail for lack
of memory inside the ROM call, which needed none for a valid argument.
Without register allocation, 1334 expands inline to `TST.W (A1)`, `BPL.S`,
`NEG.W (A1)`, `BVC.S`, then the overflow exit. With allocation it is a
register `TST.W/BPL.S/NEG.W` followed by the usual checked-arithmetic `BVC.W`.
Validation rejects 1334 in threaded code.

This assumes compiled programs use the QL ROM's ABS, as the effect analysis
already does: a resident extension that later redefines ABS would no longer
be called for these integer assignments.

[Direct string append](TURBO-STRING-APPEND.md) uses Turbo's append operation
for safe self-concatenating assignments, avoiding a copy of the old prefix. It
stays the checked threaded operation unless its string is proven allocated.

Selection requires estimated instruction savings to exceed the six instructions
in the two mode bridges. This is a conservative dispatch instruction count, not
a cycle model or a guarantee of elapsed-time improvement on a physical MC68008.
The estimate accounts for the improver's existing checked increments, retaining
threaded output for isolated increments whose native bridges would cost more.
Trailing operand loads remain threaded to avoid incomplete regions. Checked
increment peepholes remain together within a selected region. Large native
array/string templates are excluded; numeric accesses use compact helpers.

The explicit checked records use existing library IDs with an SB-defined native
meaning. Streams containing them require SB's code generator: the original Turbo
generator normalizes away the +1000 distinction. Use `--no-native-regions` when
exporting IR to that original generator. Existing raw native opcodes 1/5/6/7 keep
their unchecked semantics; checks are never silently added or removed there.

Analysis runs on the optimized HIR, before IR emission. `--dump-hir=<prefix>`
also writes `<prefix>.analysis.txt` with CFG edges, dominators, natural loops,
liveness, ranges, effects and proof decisions. See [HIR analysis](HIR-ANALYSIS.md)
for the assumptions and conservative continuation/alias rules.

Executable generation can then lower leaf integer sequences into a
register-aware native IR and allocate D0/D1 locally. This defaults on in the CLI;
`--no-regalloc` retains native templates. See
[local register allocation](TURBO-REGISTER-ALLOCATION.md) for spill, alias and
runtime-boundary guarantees. Native integer IF conditions additionally become
one leaf and one branch; see [fused native conditions](TURBO-NATIVE-CONDITIONS.md).

Checked integer DIV/MOD now participate in register allocation rather than
splitting leaf blocks. Both operand clobbers and the original failure maths-stack
state are explicit in the native IR; QL signed corrections and existing runtime
errors are preserved. They are also eligible in simple native integer FOR bodies.

With register allocation enabled, a later machine-code plan also selects
[simple native integer FOR loops](TURBO-NATIVE-LOOPS.md). It keeps the runtime
initializer and threaded entry/exit labels, retains counter/END/STEP in registers,
and replaces per-iteration bridges and NEXT dispatch with a native backedge.
Unsupported bodies keep the straight-line region behavior described above.

Existing programmatic `generateTurbo*WithOptions` helpers keep their threaded
behavior for compatibility. Call `generateTurbo*WithNativeRegions` with the HIR
options and an independent Boolean to select native runs. The low-level pass is
`TurboNativeRegions.select`; disabling it returns the original IR unchanged.

Validation includes all four combinations of HIR optimization and native
selection, checked failures and signed DIV/MOD, routine bindings and recursion,
arrays and branches, plus byte comparisons with the original Turbo generator.
