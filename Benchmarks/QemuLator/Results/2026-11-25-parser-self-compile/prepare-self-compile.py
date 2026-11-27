"""Prepare a Q-emuLator run in which a compiled Turbo parser compiles parser509 itself.

Usage: python prepare-self-compile.py <new run directory> <parser executable>

The drive holds the parser as `pt`, the genuine Turbo 5.09 code generator as `cg`, the Turbo
Toolkit and the same prepared parser509 source as the 24 November Turbo runs. Files s, m and e
bracket parsing and code generation. The emulator runs at GoldCard speed with 1920 KiB, a
GoldCard's memory, because Turbo's FAST build of the parser does not fit in 640 KiB beside the
source and its IR.
"""
import hashlib, pathlib, shutil, sys

SOURCE_SHA256 = "bc46254655d4adc253dc3fee46071eb1fec091d3d5123128b7fad14f369e2e57"
turbo_run = pathlib.Path(r"C:\Source\codex-workspace\.scratch\turbo-parser-compile\run3")
run, parser = pathlib.Path(sys.argv[1]).resolve(), pathlib.Path(sys.argv[2])
if run.exists():
    raise SystemExit(f"Refusing to reuse {run}")
source = (turbo_run / "drive" / "p509_bas").read_bytes()
if hashlib.sha256(source).hexdigest() != SOURCE_SHA256:
    raise SystemExit("p509_bas is not the source both compilers compiled")
drive = run / "drive"
drive.mkdir(parents=True)
(drive / "p509_bas").write_bytes(source)
shutil.copyfile(turbo_run / "drive" / "codegen_task", drive / "cg")
shutil.copyfile(turbo_run / "drive" / "ttk", drive / "ttk")
shutil.copyfile(parser, drive / "pt")

# Boot: load the toolkit, queue the compile line, then LOAD the program. SuperBASIC runs the
# queued line once LOAD returns to command mode.
command = ('OPEN_NEW #3,mdv1_s:CLOSE #3:EXECUTE_W mdv1_pt;"*":OPEN_NEW #3,mdv1_m:CLOSE #3:'
           'EW mdv1_cg:OPEN_NEW #3,mdv1_e:CLOSE #3')
if len(command) > 120:
    raise SystemExit(f"command too long for the keyboard queue: {len(command)}")
typed = command.replace('"', '"&CHR$(34)&"')
boot = ['LRESPR "mdv1_ttk"', 'PROG_USE "mdv1_"', 'DATA_USE "mdv1_"',
        f'TYPE_IN "{typed}"&CHR$(10)', 'LOAD "mdv1_p509_bas"']
(drive / "boot").write_bytes("".join(f"{100 + 10 * i} {line}\n" for i, line in enumerate(boot)).encode("ascii"))

win = lambda p: str(p).replace("/", chr(92))
config = (turbo_run / "turbo.QCF").read_text()
config = config.replace(win(turbo_run / "drive"), win(drive)).replace("Ram=640K", "Ram=1920K")
if "Speed=GoldCard" not in config or "Ram=1920K" not in config or win(drive) not in config:
    raise SystemExit("configuration not rewritten")
(run / "turbo.QCF").write_text(config, encoding="ascii", newline="\r\n")
print("prepared", run, "with", parser.name, hashlib.sha256(parser.read_bytes()).hexdigest()[:16])
