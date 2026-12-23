"""Records what the QL ROM's own SuperBASIC prints for each snippet in SBTests/Fixtures/ql-rom-answers.txt.

The snippets run in Q-emuLator on the JS ROM. Each line of the file holds one snippet and its answer:

    line of BASIC // another line => what they print

The program that runs them traps errors and carries on, printing "error -18" where one happened.
Usage: python Record-RomAnswers.py <work folder> [--check]
Without --check the answers in the file are replaced by the ROM's. With it, differences are listed.
"""
import re
import subprocess
import sys
import time
from pathlib import Path

ANSWERS = Path(__file__).resolve().parents[2] / "SBTests" / "Fixtures" / "ql-rom-answers.txt"
EMULATOR = Path(r"C:\Program Files (x86)\Q-emuLator")
SECONDS = 60  # in all, and without any more output:
QUIET_SECONDS = 8


def snippets(text):
    """(line number, options, BASIC lines, answer) for each snippet; '#' starts a comment line."""
    for number, line in enumerate(text.splitlines()):
        if line.strip() and not line.startswith("#"):
            source, _, answer = line.partition(" => ")
            options, _, code = source.partition(": ") if source.startswith("not ") else ("", "", source)
            yield number, options, code.strip().split(" // "), answer.strip()


def program(items):
    lines = ["WHEN ERRor", 'PRINT#5;"error";ERNUM;" ";', "CONTINUE", "END WHEN", "OPEN_NEW#5,win1_out"]
    for index, (_, _, code, _) in enumerate(items):
        lines.append(f'PRINT#5:PRINT#5;"@{index}@";')
        lines += [re.sub(r"\bPRINT ", "PRINT#5;", line) for line in code]
    lines += ["CLOSE#5", "OPEN_NEW#6,win1_done:PRINT#6;1:CLOSE#6"]
    return "".join(f"{100 + 10 * i} {line}\n" for i, line in enumerate(lines))


def run(source, work):
    """Runs a BASIC program on the ROM until it has written win1_done, and returns the folder that is win1_."""
    drive = work / "win1"
    drive.mkdir(parents=True, exist_ok=True)
    for file in drive.iterdir():
        # Only what an earlier run wrote: the folder may hold other files.
        if re.fullmatch(r"out|done|p\d+", file.name):
            file.unlink()
    (drive / "BOOT").write_bytes(source.encode("ascii"))
    settings = {
        "Ram": "640K", "MainRom": EMULATOR / "QL ROMs" / "QL_ROM_JS", "BackRom": EMULATOR / "QL ROMs" / "TK2_rom",
        "BackRomActive": "Yes", "UseHardDiskName": "Yes", "HardDiskName": "WIN", "Subdirs": "Yes", "Speed": "Full",
        "FastStartup": "Yes", "AutoStartSession": "Yes", "FirstKey": "F1", "DisplayMode": "Window", "Sound": "Off",
        # Q-emuLator's own drawing is not quite the ROM's: it draws a BLOCK that is 512 wide, for one.
        "AcceleratedGraphics": "No", "ExpRomActive": "No",
        "TCP": "Off", "Slot1": drive}
    settings.update({f"Slot{n}": "Empty" for n in range(2, 9)})
    (work / "run.QCF").write_text("".join(f"{key}={value}\n" for key, value in settings.items()))
    emulator = subprocess.Popen([EMULATOR / "QemuLator.exe", work / "run.QCF"])
    try:
        start = grown = time.time()
        size = 0
        while not (drive / "done").exists() and time.time() < min(start + SECONDS, grown + QUIET_SECONDS):
            time.sleep(0.25)
            written = sum(file.stat().st_size for file in drive.iterdir())
            if written != size:
                size, grown = written, time.time()
    finally:
        emulator.kill()
        emulator.wait()
    return drive


def ask(items, work):
    text = (run(program(items), work) / "out").read_bytes().decode("latin-1")
    found = re.findall(r"@(\d+)@(.*?)(?=\n@\d+@|\Z)", text, re.S)
    answers = {int(index): " ".join(answer.split()) for index, answer in found}
    if len(answers) != len(items):
        last = items[max(answers)][2] if answers else "nothing"
        sys.exit(f"The ROM stopped after {len(answers)} of {len(items)} snippets, at: {last}")
    return answers


if __name__ == "__main__":
    text = ANSWERS.read_text(encoding="ascii")
    items = list(snippets(text))
    answers = ask(items, Path(sys.argv[1]).resolve())
    lines = text.splitlines()
    changed = 0
    for index, (number, options, code, old) in enumerate(items):
        if answers[index] != old:
            changed += 1
            print(f"{' // '.join(code)}: file {old!r}, ROM {answers[index]!r}")
            lines[number] = f"{options + ': ' if options else ''}{' // '.join(code)} => {answers[index]}"
    print(f"{len(items)} snippets, {changed} answers differed.")
    if "--check" not in sys.argv:
        ANSWERS.write_bytes(("\n".join(lines) + "\n").encode("ascii"))
