"""Prepare a Q-emuLator run in which genuine Turbo 5.09 compiles parser509 with chosen directives.

Usage: python prepare-turbo-variant.py <new run directory> <directive replacements...>

Each replacement is NAME=VALUE, for example TURBO_optim=0 or TURBO_taskn='"Turbo 5.09"'. A name
already among the 24 November run's directives (lines 1-11) is replaced on its line; any other
is added as line 12, 13 and so on. The rest of the source is unchanged. The output object is
drive/p509t and the files s and e bracket the compile, as in Run-Turbo-Compile.ps1.
"""
import hashlib, pathlib, shutil, sys

SOURCE_SHA256 = "bc46254655d4adc253dc3fee46071eb1fec091d3d5123128b7fad14f369e2e57"
turbo_run = pathlib.Path(r"C:\Source\codex-workspace\.scratch\turbo-parser-compile\run3")
run = pathlib.Path(sys.argv[1]).resolve()
if run.exists():
    raise SystemExit(f"Refusing to reuse {run}")
source = (turbo_run / "drive" / "p509_bas").read_bytes()
if hashlib.sha256(source).hexdigest() != SOURCE_SHA256:
    raise SystemExit("p509_bas is not the source of the 24 November runs")
lines = source.split(b"\n")
directives = {line.split(b" ", 2)[1].decode(): index for index, line in enumerate(lines[:11])}
extra = 12
for replacement in sys.argv[2:]:
    name, value = replacement.split("=", 1)
    if name in directives:
        index = directives[name]
        lines[index] = f"{index + 1} {name} {value}".encode("ascii")
    else:
        lines.insert(extra - 1, f"{extra} {name} {value}".encode("ascii"))
        extra += 1
drive = run / "drive"
drive.mkdir(parents=True)
(drive / "p509_bas").write_bytes(b"\n".join(lines))
for name in ("parser_task", "codegen_task", "ttk"):
    shutil.copyfile(turbo_run / "drive" / name, drive / name)
shutil.copyfile(turbo_run / "drive" / "boot", drive / "boot")
win = lambda p: str(p).replace("/", chr(92))
config = (turbo_run / "turbo.QCF").read_text().replace(win(turbo_run / "drive"), win(drive))
if win(drive) not in config:
    raise SystemExit("configuration not rewritten")
(run / "turbo.QCF").write_text(config, encoding="ascii", newline="\r\n")
print("prepared", run)
print(b"\n".join(lines[:extra]).decode("ascii"))
