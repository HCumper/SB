"""Make diagnostic copies of SB's code generator and 68000 emulator for profiling Turbo's parser.

Usage: python prepare-parser-profiler.py <repository> <output directory>

The production sources are read, never edited. Each edit is anchored on text that must occur
exactly once, so a changed source stops preparation instead of producing a wrong copy:

- ProfileCodegen.fs is SB/TurboCodegen.fs recording, for every byte it writes, what wrote it
  (runtime entry, a shared threaded template and its number, the threaded dispatcher, a
  threaded stream word, a native template and its number, a native block, loop or condition,
  or the array helper pool) and the IR offset it came from.
- ProfileM68k.fs is SBTests/M68kEmulator.fs counting every bus access (each byte or word read
  or written, instruction fetches included), so a 68000 cycle estimate can be made.

Profile-Parser.fsx is copied beside them with the compiler's bin directory filled in.
"""
import hashlib, json, pathlib, sys

repository, output = pathlib.Path(sys.argv[1]).resolve(), pathlib.Path(sys.argv[2]).resolve()
here = pathlib.Path(__file__).resolve().parent


def patch(source, edits):
    for old, new in edits:
        if source.count(old) != 1:
            raise SystemExit(f"anchor not found exactly once: {old[:70]!r}")
        source = source.replace(old, new)
    return source


codegen_edits = [
    ("module TurboCodegen\n", "module ProfileCodegen\n"),
    ("    NativeConditions: TurboNativeConditions.Report option\n}",
     "    NativeConditions: TurboNativeConditions.Report option\n"
     "    Segments: (int * int * string * int) array\n}"),
    ("typeof<TurboCodegenOutput>.Assembly", "typeof<TurboCodegen.TurboCodegenOutput>.Assembly"),
    ("    let output = ResizeArray<byte>()\n",
     "    let output = ResizeArray<byte>()\n"
     "    let segments = ResizeArray<int * int * string * int>()\n"
     "    let mutable traceKind = \"runtime-entry\"\n"
     "    let mutable traceOrigin = 0\n"),
    ("    let write (bytes: byte[]) = output.AddRange bytes\n",
     "    let write (bytes: byte[]) =\n"
     "        let first = output.Count\n"
     "        output.AddRange bytes\n"
     "        if bytes.Length > 0 then segments.Add(first, output.Count, traceKind, traceOrigin)\n"),
    ("        write (slice lib (this.CodeAddress record) length)\n        write interpreter\n",
     "        let previous = traceKind\n"
     "        traceKind <- sprintf \"shared-P:%d\" (word lib record)\n"
     "        write (slice lib (this.CodeAddress record) length)\n"
     "        traceKind <- \"thread-dispatch\"\n"
     "        write interpreter\n"
     "        traceKind <- previous\n"),
    ("        write pool.Code\n",
     "        let previous = traceKind\n"
     "        traceKind <- \"array-helper\"\n"
     "        write pool.Code\n"
     "        traceKind <- previous\n"),
    ("            match nativeLoops.TryGetValue ic,nativeBlocks.TryGetValue ic with\n"
     "            | _ when not pMode && nativeConditions.ContainsKey ic -> this.Condition nativeConditions[ic]\n",
     "            traceOrigin <- ic\n"
     "            traceKind <- if pMode then \"threaded-data\" else sprintf \"native-template:%d\" (word ir ic)\n"
     "            match nativeLoops.TryGetValue ic,nativeBlocks.TryGetValue ic with\n"
     "            | _ when not pMode && nativeConditions.ContainsKey ic ->\n"
     "                traceKind <- \"native-condition\"\n"
     "                this.Condition nativeConditions[ic]\n"),
    ("                if pass<>0 then write loop.Code\n",
     "                traceKind <- \"native-loop\"\n                if pass<>0 then write loop.Code\n"),
    ("                if pass<>0 then write block.Code\n",
     "                traceKind <- \"native-block\"\n                if pass<>0 then write block.Code\n"),
    ("                  NativeConditions = nativeConditionReport }",
     "                  NativeConditions = nativeConditionReport\n"
     "                  Segments = segments.ToArray() }"),
]

emulator_edits = [
    ("module SBTests.M68kEmulator\n", "module ProfileM68k\n"),
    ("    let mutable instructionWordsFetched = 0L\n",
     "    let mutable instructionWordsFetched = 0L\n    let mutable busAccesses = 0L\n"),
    ("    member _.InstructionWordsFetched = instructionWordsFetched\n",
     "    member _.InstructionWordsFetched = instructionWordsFetched\n"
     "    /// Byte and word bus accesses, instruction fetches included.\n"
     "    member _.BusAccesses = busAccesses\n"),
    ("    member this.ReadByte(address: uint32) = uint32 memory[this.Address(address, 1u)]\n",
     "    member this.ReadByte(address: uint32) =\n"
     "        busAccesses <- busAccesses + 1L\n"
     "        uint32 memory[this.Address(address, 1u)]\n"),
    ("    member this.ReadWord(address: uint32) =\n",
     "    member this.ReadWord(address: uint32) =\n        busAccesses <- busAccesses + 1L\n"),
    ("    member this.WriteByte(address: uint32, value: uint32) = memory[this.Address(address, 1u)] <- byte value\n",
     "    member this.WriteByte(address: uint32, value: uint32) =\n"
     "        busAccesses <- busAccesses + 1L\n"
     "        memory[this.Address(address, 1u)] <- byte value\n"),
    ("    member this.WriteWord(address: uint32, value: uint32) =\n",
     "    member this.WriteWord(address: uint32, value: uint32) =\n        busAccesses <- busAccesses + 1L\n"),
]

output.mkdir(parents=True, exist_ok=True)
provenance = []
for source, target, edits in [("SB/TurboCodegen.fs", "ProfileCodegen.fs", codegen_edits),
                              ("SBTests/M68kEmulator.fs", "ProfileM68k.fs", emulator_edits)]:
    text = (repository / source).read_text(encoding="utf-8-sig")
    result = patch(text, edits)
    (output / target).write_text(result, encoding="utf-8")
    provenance.append({"Source": source, "SourceSha256": hashlib.sha256(text.encode()).hexdigest(),
                       "Copy": target, "CopySha256": hashlib.sha256(result.encode()).hexdigest()})
script = (here / "Profile-Parser.fsx").read_text(encoding="utf-8-sig")
script = script.replace("@COMPILER_BIN@", (repository / "SB/bin/Debug/net10.0").as_posix())
(output / "Profile-Parser.fsx").write_text(script, encoding="utf-8")
library = hashlib.sha256((repository / "SB/TurboRuntime/lib537.bin").read_bytes()).hexdigest().upper()
runtime_map = json.loads((repository / "Benchmarks/Profiling/runtime-map.json").read_text(encoding="utf-8"))
if runtime_map["LibrarySha256"] != library:
    raise SystemExit("Benchmarks/Profiling/runtime-map.json names a different lib537.bin")
(output / "runtime-map.json").write_text(json.dumps(runtime_map, indent=2), encoding="utf-8")
(output / "provenance.json").write_text(json.dumps(provenance, indent=2), encoding="utf-8")
print("prepared", output)
