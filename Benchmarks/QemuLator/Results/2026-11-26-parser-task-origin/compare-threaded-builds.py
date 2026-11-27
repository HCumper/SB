"""Compare the P-mode (threaded) templates of Turbo-compiled objects and their variable types.

Usage: python compare-threaded-builds.py <lib537.bin> <TURBO-IR-CATALOG.json> NAME=OBJECT...

In a BRIEF (P-mode) object the code generator copies each library template the program uses
once, followed by the in-line interpreter MOVE.W (A5)+,D0 / JMP 0(A6,D0.W), and the program is
a stream of 2-byte A6-relative template addresses and their operands. A6 is the task start +
$7FF8; the task starts after the 30-byte QDOS file header. This finds each P template of the
library in each object, then reports, per object: the templates present and how often each is
used, and the declarations of FOR-loop variables. A LOCal or global declaration of a name some
FOR loop controls compiles to loc_for_* or global_for_*, integer or float by the name's type
(P 24250), with the name's vector-table slot as operand, so these show each loop variable's
type. Template words are matched in the stream at even offsets, so an operand equal to a
template address is miscounted as a use; counts are approximate.
"""
import collections, json, pathlib, struct, sys

INTERPRETER = bytes.fromhex("301d4ef60000")
FOR_KINDS = {"global_for_int_p": "Gi", "loc_for_int_p": "Li",
             "global_for_float_p": "Gf", "loc_for_float_p": "Lf"}

library = pathlib.Path(sys.argv[1]).read_bytes()
names = {r["number"]: r["name"] for r in json.load(open(sys.argv[2]))["records"]}
templates = []
for index in range(288):
    number, length, offset, _ = struct.unpack(">HHhH", library[10 + 8 * index:18 + 8 * index])
    code = library[10 + offset:10 + offset + (length & ~1)]
    if number != 999 and len(code) >= 4:
        templates.append((number, code))


def analyse(path):
    data = pathlib.Path(path).read_bytes()
    address, stream_start = {}, 0
    for number, code in templates:
        at = data.find(code + INTERPRETER, 0, 32768)
        if at >= 0:
            address[number] = struct.pack(">h", (at - 30) - 0x7FF8)
            stream_start = max(stream_start, at + len(code) + len(INTERPRETER))
    by_word = {word: names[number] for number, word in address.items()}
    uses, declarations = collections.Counter(), []
    for at in range(stream_start, len(data) - 3, 2):
        name = by_word.get(data[at:at + 2])
        if name:
            uses[name] += 1
            if name in FOR_KINDS:
                declarations.append((FOR_KINDS[name], struct.unpack(">h", data[at + 2:at + 4])[0]))
    return len(data), {names[n] for n in address}, uses, declarations


objects = [argument.split("=", 1) for argument in sys.argv[3:]]
results = {label: analyse(path) for label, path in objects}
for label, (size, present, uses, declarations) in results.items():
    kinds = collections.Counter(kind for kind, _ in declarations)
    slots = collections.Counter(slot for _, slot in declarations)
    print(f"{label}: {size} bytes, {len(present)} P templates, "
          f"{len(declarations)} FOR-variable declarations {dict(kinds)}")
    print(f"  declarations per vector slot: {dict(slots)}")
first, *others = results
for other in others:
    a, b = results[first][1], results[other][1]
    print(f"templates only in {first}: {sorted(a - b)}")
    print(f"templates only in {other}: {sorted(b - a)}")
    ua, ub = results[first][2], results[other][2]
    changed = {k: (ua[k], ub[k]) for k in set(ua) | set(ub) if ua[k] != ub[k]}
    print(f"use counts that differ ({first}, {other}): {dict(sorted(changed.items()))}")
