"""Configure a parser compiled from parser509 with the genuine parser_task's settings.

Usage: python configure-parser.py <configured parser_task> <unconfigured parser> <output>

Turbo's parser source is a configuration template (P 11030-11118). After a marker DATA string
("$`#*", then 1270 characters) come twenty DATA integers, all -4444, and two pairs of DATA
strings for the default object and report names. Turbo's configuration step overwrites these
in the compiled program; the distributed parser_task holds the result. This copies those 176
bytes, after checking that the target still holds the placeholders in the same layout.
"""
import struct, sys

configured = open(sys.argv[1], "rb").read()
target = bytearray(open(sys.argv[2], "rb").read())


def block(data):
    """Offset of the twenty configured values, just after the marker string."""
    if data.count(b"$`#*") != 1:
        raise SystemExit("expected exactly one configuration marker")
    marker = data.find(b"$`#*")
    length = struct.unpack(">H", data[marker + 4:marker + 6])[0]
    if length != 1270:
        raise SystemExit(f"unexpected marker string length {length}")
    return marker + 6 + length


source, destination = block(configured), block(target)
placeholder = struct.pack(">Hh", 0x7FFF, -4444) * 20
names = b"\x00\x02XX\x00\x29" + b"0" * 41 + b"\x00" + b"\x00\x02XX\x00\x29" + b"1" * 41 + b"\x00"
if bytes(target[destination:destination + 176]) != placeholder + names:
    raise SystemExit("the target is not an unconfigured parser509 build")
values = configured[source:source + 176]
if any(struct.unpack(">H", values[4 * k:4 * k + 2])[0] != 0x7FFF for k in range(20)):
    raise SystemExit("the configured parser does not hold twenty integer values")
target[destination:destination + 176] = values
open(sys.argv[3], "wb").write(target)
print("configured", sys.argv[3], [struct.unpack(">h", values[4 * k + 2:4 * k + 4])[0] for k in range(20)])
