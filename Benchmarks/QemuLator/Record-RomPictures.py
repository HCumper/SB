"""Records what the QL ROM's own SuperBASIC draws for each picture in SBRuntimeTests/Fixtures/ql-rom-pictures.txt.

The file explains its format. The pictures are drawn in Q-emuLator on the JS ROM, and each is saved as the
32 KiB of screen memory.
Usage: python Record-RomPictures.py <work folder> [--check]
Without --check the pictures in the file are replaced by the ROM's. With it, differences are listed.
"""
import base64
import importlib.util
import sys
import zlib
from pathlib import Path

FOLDER = Path(__file__).resolve().parent
PICTURES = FOLDER.parents[1] / "SBRuntimeTests" / "Fixtures" / "ql-rom-pictures.txt"

specification = importlib.util.spec_from_file_location("answers", FOLDER / "Record-RomAnswers.py")
answers = importlib.util.module_from_spec(specification)
specification.loader.exec_module(answers)


def pictures(lines):
    """(line number, BASIC lines, picture) for each picture, and the BASIC line that each starts with."""
    found, start = [], ""
    for number, line in enumerate(lines):
        if line.startswith("start: "):
            start = line.partition(": ")[2]
        elif line and not line.startswith("#"):
            source, _, picture = line.rpartition(" => ")
            found.append((number, source.partition(": ")[2].split(" // "), picture))
    return found, start


def program(found, start):
    lines = []
    for index, (_, code, _) in enumerate(found):
        lines += [start, *code, f"SBYTES win1_p{index},131072,32768"]
    lines.append("OPEN_NEW#6,win1_done:PRINT#6;1:CLOSE#6")
    return "".join(f"{100 + 10 * i} {line}\n" for i, line in enumerate(lines))


if __name__ == "__main__":
    lines = PICTURES.read_text(encoding="ascii").splitlines()
    found, start = pictures(lines)
    drive = answers.run(program(found, start), Path(sys.argv[1]).resolve())
    missing = [found[i][1] for i in range(len(found)) if not (drive / f"p{i}").exists()]
    if missing:
        sys.exit(f"The ROM did not draw {len(missing)} of {len(found)} pictures. The first is: {missing[0]}")
    changed = 0
    for index, (number, _, picture) in enumerate(found):
        screen = (drive / f"p{index}").read_bytes()[-32768:]
        recorded = b"" if picture == "?" else zlib.decompress(base64.b64decode(picture))
        if screen != recorded:
            changed += 1
            source = lines[number].rpartition(" => ")[0]
            print(source)
            lines[number] = f"{source} => {base64.b64encode(zlib.compress(screen, 9)).decode()}"
    print(f"{changed} of {len(found)} pictures differ from the file")
    if "--check" not in sys.argv:
        PICTURES.write_text("\n".join(lines) + "\n", encoding="ascii", newline="\n")
