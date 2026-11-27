// Runs a compiled Turbo parser in SB's 68000 interpreter on a Q-emuLator memory snapshot and
// counts, for every executed address, instructions, fetch words, bus accesses and estimated
// 68000 cycles. prepare-parser-profiler.py copies this script beside the diagnostic sources.
//
//   dotnet fsi Profile-Parser.fsx run <snapshot drive> <parser> <output dir>
//   dotnet fsi Profile-Parser.fsx map-sb <SB source> <unconfigured SB parser> <segments.json>
//   dotnet fsi Profile-Parser.fsx map-turbo <Turbo IR> <unconfigured Turbo parser> <segments.json>
//
// The snapshot drive holds `rom` (SBYTES of 0..$17FFF) and `ram` (SBYTES of $20000..$1FFFFF),
// saved by SuperBASIC after LRESPR of the Turbo Toolkit and LOAD of the source, which is where
// a real run executes the parser. The ROM, the Toolkit and SuperBASIC's program and name table
// are therefore the real ones. The parser is loaded at $400068 with a job header and job table
// entry, and QDOS traps are answered by the host: memory allocation, the clock, console output
// (kept as text) and files (kept in the output directory). Trap time is not counted.
#r "@COMPILER_BIN@/SBRuntime.dll"
#r "@COMPILER_BIN@/Antlr4.Runtime.Standard.dll"
#r "@COMPILER_BIN@/FSharpPlus.dll"
#r "@COMPILER_BIN@/SBLib.dll"
#r "@COMPILER_BIN@/Serilog.dll"
#r "@COMPILER_BIN@/SB.dll"
#load "ProfileM68k.fs"
#load "ProfileCodegen.fs"

open System
open System.IO
open System.Text
open System.Text.Json
open System.Collections.Generic
open System.Security.Cryptography
open ProfileM68k

let args = fsi.CommandLineArgs |> Array.skip 1
let sha (bytes: byte[]) = Convert.ToHexString(SHA256.HashData bytes)
let jsonOptions = JsonSerializerOptions(WriteIndented = true)
let readExecutable path =
    let bytes = File.ReadAllBytes path
    if Encoding.ASCII.GetString(bytes, 0, 18) <> "]!QDOS File Header" then failwith $"{path} is not an executable"
    bytes

// -- 68000 cycle estimate ---------------------------------------------------------------------
// Every byte or word bus access costs 4 cycles; this adds each instruction's internal cycles
// from the MC68000 timing tables (the listed time less 4 per access the interpreter makes).
let indexed mode register = mode = 6 || (mode = 7 && register = 3)
let sourceExtra mode register = if mode = 4 || indexed mode register then 2 else 0
let registerOrImmediate mode register = mode = 0 || mode = 1 || (mode = 7 && register = 4)
let jumpExtra mode register =
    match mode, register with
    | 2, _ -> 4
    | 5, _ | 7, 0 | 7, 2 -> 2
    | 6, _ | 7, 3 -> 6
    | _ -> 0

/// Internal cycles of opcode `op`. `taken` says the next PC is not the sequential one; `before`
/// and `after` are the low word of the register a DBcc, Scc or register shift names.
let internalCycles (op: int) (taken: bool) (before: uint32) (after: uint32) =
    let mode = (op >>> 3) &&& 7
    let register = op &&& 7
    let size = (op >>> 6) &&& 3
    match op >>> 12 with
    | 0x0 ->
        if op &&& 0x0100 <> 0 || (op >>> 9) &&& 7 = 4 then
            if mode = 0 then (match size with 0 -> 2 | 2 -> 6 | _ -> 4) else sourceExtra mode register
        elif mode = 7 && register = 4 then 8
        elif mode = 0 then (if size = 2 then (if (op >>> 9) &&& 7 = 6 then 2 else 4) else 0)
        else sourceExtra mode register
    | 0x1 | 0x2 | 0x3 -> sourceExtra mode register + (if (op >>> 6) &&& 7 = 6 then 2 else 0)
    | 0x4 ->
        if op = 0x4E75 || op = 0x4E77 then 4
        elif op &&& 0xFFF0 = 0x4E40 || op = 0x4E71 then 0
        elif op &&& 0xFFF0 = 0x4E50 then 0
        elif op &&& 0xFF80 = 0x4E80 then jumpExtra mode register
        elif op &&& 0xFFF8 = 0x4840 || op &&& 0xFFB8 = 0x4880 then 0
        elif op &&& 0xFFC0 = 0x4840 then (if indexed mode register then 4 else 0)
        elif op &&& 0xFB80 = 0x4880 then (if op &&& 0x0400 <> 0 then 4 else 0) + (if indexed mode register then 2 else 0)
        elif op &&& 0xF1C0 = 0x41C0 then (if indexed mode register then 4 else 0)
        elif op &&& 0xFFC0 = 0x44C0 || op &&& 0xFFC0 = 0x46C0 then 4 + sourceExtra mode register
        elif op &&& 0xFFC0 = 0x40C0 then (if mode = 0 then 2 else 0)
        elif op &&& 0xFF00 = 0x4A00 || op &&& 0xFFC0 = 0x4AC0 then sourceExtra mode register
        elif mode = 0 then (if size = 2 then 2 else 0)
        else sourceExtra mode register
    | 0x5 ->
        if size = 3 then
            if mode = 1 then (if taken then 2 elif before <> after then 6 else 4)
            elif mode = 0 then (if after &&& 0xFFu = 0xFFu then 2 else 0)
            else sourceExtra mode register
        elif mode = 1 then 4
        elif mode = 0 then (if size = 2 then 4 else 0)
        else sourceExtra mode register
    | 0x6 ->
        let short = op &&& 0xFF <> 0
        let condition = (op >>> 8) &&& 15
        if condition < 2 || taken then (if short then 6 else 2) else 4
    | 0x7 -> 0
    | 0x8 | 0xC ->
        let opmode = (op >>> 6) &&& 7
        if op &&& 0xF1C0 = 0x80C0 then 106 + sourceExtra mode register
        elif op &&& 0xF1C0 = 0x81C0 then 120 + sourceExtra mode register
        elif op &&& 0xF0C0 = 0xC0C0 then 50 + sourceExtra mode register
        elif op &&& 0xF1F8 = 0xC140 || op &&& 0xF1F8 = 0xC148 || op &&& 0xF1F8 = 0xC188 then 2
        elif opmode = 2 then (if registerOrImmediate mode register then 4 else 2) + sourceExtra mode register
        else sourceExtra mode register
    | 0x9 | 0xD ->
        let opmode = (op >>> 6) &&& 7
        if opmode = 3 then 4 + sourceExtra mode register
        elif opmode = 7 || opmode = 2 then (if registerOrImmediate mode register then 4 else 2) + sourceExtra mode register
        elif opmode < 3 then sourceExtra mode register
        elif mode = 0 then (if opmode = 6 then 4 else 0)
        elif mode = 1 then 2
        else sourceExtra mode register
    | 0xB ->
        let opmode = (op >>> 6) &&& 7
        if opmode = 3 || opmode = 7 then 2 + sourceExtra mode register
        elif opmode < 3 then (if opmode = 2 then 2 else 0) + sourceExtra mode register
        elif mode = 1 then 0
        elif mode = 0 then (if opmode = 6 then 4 else 0)
        else sourceExtra mode register
    | 0xE ->
        if size = 3 then 0
        else
            let count =
                if op &&& 0x20 <> 0 then int (before &&& 63u)
                else (let n = (op >>> 9) &&& 7 in if n = 0 then 8 else n)
            (if size = 2 then 4 else 2) + 2 * count
    | _ -> 0

// -- running a parser on a snapshot -----------------------------------------------------------
let regions = [| "own code"; "runtime library"; "QL ROM"; "Toolkit II ROM"; "Turbo Toolkit"; "other RAM"; "heap" |]
let templateNames =
    use map = JsonDocument.Parse(File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "runtime-map.json")))
    map.RootElement.GetProperty("Templates").EnumerateArray()
    |> Seq.map (fun t -> t.GetProperty("Number").GetInt32(), t.GetProperty("Name").GetString()) |> Map.ofSeq

let run (snapshot: string) (parserPath: string) (outputDirectory: string) (segmentsPath: string option) =
    if Directory.Exists outputDirectory then failwith $"refusing to reuse {outputDirectory}"
    Directory.CreateDirectory(Path.Combine(outputDirectory, "files")) |> ignore
    let rom = (File.ReadAllBytes(Path.Combine(snapshot, "rom")))[30..]
    let ram = (File.ReadAllBytes(Path.Combine(snapshot, "ram")))[30..]
    if rom.Length <> 0x18000 || ram.Length <> 0x1E0000 then failwith "unexpected snapshot sizes"
    let executable = readExecutable parserPath
    let code = executable[30..]
    let dataspace = int ((uint32 executable[22] <<< 24) ||| (uint32 executable[23] <<< 16) ||| (uint32 executable[24] <<< 8) ||| uint32 executable[25])
    let memory = Array.zeroCreate<byte> 0x1000000
    Array.blit rom 0 memory 0 rom.Length
    Array.blit ram 0 memory 0x20000 ram.Length
    let cpu = Cpu(memory)
    let peekW (a: uint32) = (uint32 memory[int a] <<< 8) ||| uint32 memory[int a + 1]
    let peekL (a: uint32) = (peekW a <<< 16) ||| peekW (a + 2u)
    let pokeW (a: uint32) (v: uint32) = memory[int a] <- byte (v >>> 8); memory[int a + 1] <- byte v
    let pokeL (a: uint32) (v: uint32) = pokeW a (v >>> 16); pokeW (a + 2u) v
    let sv = 0x28000u
    let jobHeader = 0x400000u
    let jobBase = jobHeader + 0x68u
    let top = jobBase + uint32 code.Length + uint32 dataspace
    if top > 0x500000u then failwith "the parser and its dataspace overlap the host heap"
    Array.blit code 0 memory (int jobBase) code.Length
    let jobId = 0x00010001u
    pokeL jobHeader (top - jobHeader)
    pokeL (jobHeader + 4u) jobBase
    pokeW (jobHeader + 0x10u) 1u
    memory[int jobHeader + 0x13] <- 32uy
    let jobTable = peekL (sv + 0x68u)
    if peekL (jobTable + 4u) <> 0xFF000000u then failwith "job table slot 1 is in use"
    pokeL (jobTable + 4u) jobHeader
    pokeW (sv + 0x62u) 1u
    let basicHeader = peekL jobTable
    let mutable heap = 0x500000u
    let allocate (length: uint32) =
        let length = (length + 15u) &&& ~~~7u
        let address = heap
        heap <- heap + length + 16u
        if heap > 0x800000u then failwith "host heap exhausted"
        Array.fill memory (int address) (int length) 0uy
        pokeL address length
        address

    // Console text, files and traps.
    let console = StringBuilder()
    let trapCounts = SortedDictionary<string, int64>()
    let count key = trapCounts[key] <- (match trapCounts.TryGetValue key with | true, n -> n + 1L | _ -> 1L)
    let channels = Dictionary<uint32, string * ResizeArray<byte> * int ref * bool>()
    let mutable nextChannel = 0x00010010u
    let filesDirectory = Path.Combine(outputDirectory, "files")
    let readName (a: uint32) = Encoding.Latin1.GetString(memory, int a + 2, int (peekW a))
    let hostName (name: string) =
        let name = name.ToLowerInvariant()
        let device = name.IndexOf '_'
        name.Substring(device + 1)
    let mutable relativeA6 = false
    let trapLog = ResizeArray<string>()
    let mutable exitCode = None
    let ok () = cpu.D[0] <- 0u
    let error (code: int) = cpu.D[0] <- uint32 code
    let steps () = cpu.Steps
    let unsupported number operation = raise (M68kFault $"unsupported TRAP #{number} D0=${operation:X2}")
    cpu.TrapHandler <- fun cpu number ->
        let operation = int (cpu.D[0] &&& 0xFFu)
        if number <> 4 then count $"TRAP #{number} D0=${operation:X2}"
        if trapLog.Count >= 400 then trapLog.RemoveAt 0
        if true then
            let detail = if number = 2 && operation = 1 then " " + readName (if relativeA6 then cpu.A[0] + cpu.A[6] else cpu.A[0]) else ""
            trapLog.Add $"{cpu.Steps} PC=${cpu.Pc - 2u:X6} TRAP #{number} D0=${operation:X2} D1=${cpu.D[1]:X8} D2=${cpu.D[2]:X8} D3=${cpu.D[3]:X8} A0=${cpu.A[0]:X8} A1=${cpu.A[1]:X8}{detail}"
        let relative = relativeA6 && (number = 2 || number = 3)
        if number = 2 || number = 3 then relativeA6 <- false
        if relative then
            if number = 2 then cpu.A[0] <- cpu.A[0] + cpu.A[6]
            cpu.A[1] <- cpu.A[1] + cpu.A[6]
        match number, operation with
        | 0, _ -> cpu.StatusRegister <- cpu.StatusRegister ||| 0x2000u
        | 4, _ -> relativeA6 <- true
        | 1, 0x00 -> cpu.D[1] <- jobId; cpu.D[2] <- 0x312E3130u; cpu.A[0] <- sv; ok ()
        | 1, 0x02 ->
            let id = if cpu.D[1] = 0xFFFFFFFFu then jobId else cpu.D[1]
            if id = 0u then
                cpu.D[1] <- (if cpu.D[2] = 0u then jobId else 0u); cpu.D[2] <- 0u; cpu.D[3] <- 32u
                cpu.A[0] <- basicHeader + 0x68u; ok ()
            elif id = jobId then
                cpu.D[1] <- 0u; cpu.D[2] <- 0u; cpu.D[3] <- 32u; cpu.A[0] <- jobBase; ok ()
            else error -2
        | 1, (0x04 | 0x05) ->
            if cpu.D[1] = 0xFFFFFFFFu || cpu.D[1] = jobId then
                exitCode <- Some(int32 cpu.D[3]); cpu.Halt()
            else error -2
        | 1, 0x06 -> cpu.D[1] <- 0x100000u; cpu.D[2] <- 0x100000u; ok ()
        | 1, (0x07 | 0x08 | 0x0B) -> ok ()
        | 1, 0x10 -> cpu.D[1] <- 0u; cpu.D[2] <- 0u; ok () // MT.DMODE: 512-pixel mode, monitor.
        | 1, 0x11 -> // MT.IPCOM: the IPC answers BEEP, and KEYROW with no key down.
            count $"IPC command ${memory[int cpu.A[3]]:X2}"
            cpu.D[1] <- 0u; ok ()
        | 1, 0x0E -> cpu.A[0] <- allocate cpu.D[1] + 16u; ok ()
        | 1, 0x13 -> cpu.D[1] <- 0x40000000u + uint32 (steps () / 2000000L); ok ()
        | 1, 0x18 -> let a = allocate cpu.D[1] in pokeL (a + 8u) cpu.D[2]; cpu.A[0] <- a; ok ()
        | 1, 0x19 -> ok ()
        | 2, 0x01 ->
            let name = readName cpu.A[0]
            let mode = int cpu.D[3]
            let upper = name.ToUpperInvariant()
            if upper.StartsWith "CON" || upper.StartsWith "SCR" then
                channels[nextChannel] <- (name, ResizeArray(), ref 0, true)
                cpu.A[0] <- nextChannel; nextChannel <- nextChannel + 1u; ok ()
            else
                let host = Path.Combine(filesDirectory, hostName name)
                let input = Path.Combine(snapshot, hostName name)
                if mode = 0 || mode = 1 then
                    let existing = if File.Exists host then Some host elif upper.StartsWith "MDV1_" && File.Exists input then Some input else None
                    match existing with
                    | Some path ->
                        let bytes = File.ReadAllBytes path
                        let bytes = if bytes.Length >= 30 && Encoding.ASCII.GetString(bytes, 0, 18) = "]!QDOS File Header" then bytes[30..] else bytes
                        channels[nextChannel] <- (name, ResizeArray bytes, ref 0, false)
                        cpu.A[0] <- nextChannel; nextChannel <- nextChannel + 1u; ok ()
                    | None -> error -7
                elif mode = 2 && File.Exists host then error -8
                else
                    File.WriteAllBytes(host, [||])
                    channels[nextChannel] <- (name, ResizeArray(), ref 0, false)
                    cpu.A[0] <- nextChannel; nextChannel <- nextChannel + 1u; ok ()
        | 2, 0x02 ->
            match channels.TryGetValue cpu.A[0] with
            | true, (name, data, _, isConsole) ->
                if not isConsole then File.WriteAllBytes(Path.Combine(filesDirectory, hostName name), data.ToArray())
                channels.Remove cpu.A[0] |> ignore; ok ()
            | _ -> error -6
        | 2, 0x04 -> (let host = Path.Combine(filesDirectory, hostName (readName cpu.A[0])) in if File.Exists host then File.Delete host); ok ()
        | 3, 0x70 -> error -15 // IOP.PINF: no Pointer Environment, as on the emulated QL.
        | 3, 0x4F -> error -15 // FS.XINF: a level-2 call the JS ROM's devices lack.
        | 3, _ ->
            match channels.TryGetValue cpu.A[0] with
            | false, _ -> error -6
            | true, (name, data, position, isConsole) ->
                let length = int (cpu.D[2] &&& 0xFFFFu)
                let send (bytes: byte[]) =
                    if isConsole then console.Append(Encoding.Latin1.GetString bytes) |> ignore
                    else
                        for b in bytes do
                            if position.Value < data.Count then data[position.Value] <- b else data.Add b
                            position.Value <- position.Value + 1
                match operation with
                | 0x00 -> if isConsole then error -1 elif position.Value < data.Count then ok () else error -10
                | 0x01 ->
                    if isConsole then error -1
                    elif position.Value < data.Count then cpu.D[1] <- uint32 data[position.Value]; position.Value <- position.Value + 1; ok ()
                    else error -10
                | 0x02 | 0x03 ->
                    if isConsole then error -1
                    else
                        let mutable n = 0
                        let mutable stop = false
                        while not stop && n < length && position.Value < data.Count do
                            let b = data[position.Value]
                            memory[int cpu.A[1] + n] <- b
                            n <- n + 1; position.Value <- position.Value + 1
                            if operation = 2 && b = 10uy then stop <- true
                        cpu.A[1] <- cpu.A[1] + uint32 n; cpu.D[1] <- uint32 n
                        if n = 0 && length > 0 then error -10
                        elif operation = 2 && not stop then error -5
                        else ok ()
                | 0x05 -> send [| byte cpu.D[1] |]; ok ()
                | 0x07 ->
                    send memory[int cpu.A[1] .. int cpu.A[1] + length - 1]
                    cpu.A[1] <- cpu.A[1] + uint32 length; cpu.D[1] <- uint32 length; ok ()
                | 0x0A -> pokeW cpu.A[1] 512u; pokeW (cpu.A[1] + 2u) 256u; pokeL (cpu.A[1] + 4u) 0u; ok ()
                | 0x0B -> pokeW cpu.A[1] 85u; pokeW (cpu.A[1] + 2u) 25u; pokeL (cpu.A[1] + 4u) 0u; ok ()
                | n when n >= 0x09 && n <= 0x36 -> ok ()
                | 0x40 | 0x41 -> ok ()
                | 0x42 -> position.Value <- min data.Count (int cpu.D[1]); cpu.D[1] <- uint32 position.Value; ok ()
                | 0x43 -> position.Value <- max 0 (min data.Count (position.Value + int cpu.D[1])); cpu.D[1] <- uint32 position.Value; ok ()
                | 0x45 -> // FS.MDINF: a medium named QEMULATOR with 8 MiB free of 16.
                    Array.blit (Encoding.ASCII.GetBytes "QEMULATOR ") 0 memory (int cpu.A[1]) 10
                    cpu.A[1] <- cpu.A[1] + 10u; cpu.D[1] <- 0x40008000u; ok ()
                | 0x46 -> cpu.D[1] <- 14u; ok ()
                | 0x47 ->
                    let header = Array.zeroCreate<byte> 64
                    let fileLength = data.Count + 64
                    header[0] <- byte (fileLength >>> 24); header[1] <- byte (fileLength >>> 16); header[2] <- byte (fileLength >>> 8); header[3] <- byte fileLength
                    let n = min length 64
                    Array.blit header 0 memory (int cpu.A[1]) n
                    cpu.A[1] <- cpu.A[1] + uint32 n; cpu.D[1] <- uint32 n; ok ()
                | 0x48 ->
                    let n = min (int cpu.D[2]) (data.Count - position.Value)
                    for i in 0 .. n - 1 do memory[int cpu.A[1] + i] <- data[position.Value + i]
                    position.Value <- position.Value + n; cpu.A[1] <- cpu.A[1] + uint32 n; ok ()
                | 0x49 ->
                    send memory[int cpu.A[1] .. int cpu.A[1] + int cpu.D[2] - 1]
                    cpu.A[1] <- cpu.A[1] + cpu.D[2]; ok ()
                | _ -> unsupported number operation
        | _ -> unsupported number operation
        if relative && number = 3 then cpu.A[1] <- cpu.A[1] - cpu.A[6]
    // Runtime errors end the profile.
    let hook vector index =
        let address = 0x1000u + index * 4u
        pokeW vector address
        cpu.Hooks[address] <- fun cpu -> raise (M68kFault $"QDOS error vector ${vector:X2} D0={int32 cpu.D[0]}")
    hook 0xCAu 0u
    hook 0xCCu 1u

    cpu.A[6] <- jobBase
    cpu.A[4] <- uint32 code.Length
    cpu.A[5] <- uint32 code.Length + uint32 dataspace
    cpu.A[7] <- top - 8u
    pokeW cpu.A[7] 0u
    pokeW (cpu.A[7] + 2u) 1u
    memory[int cpu.A[7] + 4] <- byte '*'
    cpu.Pc <- jobBase

    // With a code map, each instruction belongs to the template, native block or dispatcher
    // that last ran in the parser's own code: runtime library, ROM and Toolkit time is charged
    // to its caller. Owner 0 is startup, before the first mapped code.
    let owners = ResizeArray<string>([ "startup" ])
    let ownerOf = Array.create (code.Length / 2 + 1) -1
    let entryOf = Array.create (code.Length / 2 + 1) -1
    // The IR record each instruction serves: a native segment's own record, or for a shared
    // threaded template the record whose stream word dispatched it (the word before A5).
    let irOf = Array.create (code.Length / 2 + 1) -1
    let streamIr = Array.create (code.Length / 2 + 1) -1
    let mutable irLength = 0
    segmentsPath |> Option.iter (fun path ->
        use map = JsonDocument.Parse(File.ReadAllText path)
        let mutable lastOrigin = -1
        for segment in map.RootElement.EnumerateArray() do
            let first, finish = segment.GetProperty("First").GetInt32(), segment.GetProperty("End").GetInt32()
            let kind, origin = segment.GetProperty("Kind").GetString(), segment.GetProperty("IrOffset").GetInt32()
            let name (number: string) = templateNames.TryFind(int number) |> Option.defaultValue number
            let label =
                match kind.Split ':' with
                | [| "runtime-entry" |] -> None
                | [| "threaded-data" |] -> Some "threaded stream data"
                | [| "thread-dispatch" |] -> Some "threaded dispatch"
                | [| "shared-P"; number |] -> Some("threaded " + name number)
                | [| "native-template"; number |] -> Some(name number)
                | _ -> Some kind
            irLength <- max irLength (origin + 1)
            for address in first / 2 .. (finish - 1) / 2 do
                if kind = "threaded-data" then streamIr[address] <- origin
                elif kind.StartsWith "shared-P" then irOf[address] <- -2
                elif kind <> "runtime-entry" && kind <> "thread-dispatch" && kind <> "array-helper" then irOf[address] <- origin
            match label with
            | None -> ()
            | Some label ->
                let index = match owners.IndexOf label with -1 -> owners.Add label; owners.Count - 1 | i -> i
                for address in first / 2 .. (finish - 1) / 2 do ownerOf[address] <- index
                if kind.StartsWith "shared-P" || origin <> lastOrigin then entryOf[first / 2] <- index
            if not (kind.StartsWith "shared-P" || kind = "thread-dispatch") then lastOrigin <- origin)
    let ownerCycles = Dictionary<int * int, int64 * int64>()
    let entries = Array.zeroCreate<int64> 4096
    let respr, ramtop = peekL (sv + 0x1Cu), peekL (sv + 0x20u)
    let mutable owner = 0
    let mutable previousOwner = 0
    let mutable previousRegion = 0
    let mutable currentIr = -1
    let mutable previousIr = -1
    let irCycles = Array.zeroCreate<int64> (irLength + 1)
    let irInstructions = Array.zeroCreate<int64> (irLength + 1)
    let irEntries = Array.zeroCreate<int64> (irLength + 1)
    let limit = 0x800000
    let counts = Array.zeroCreate<int64> (limit / 2)
    let fetches = Array.zeroCreate<int64> (limit / 2)
    let accesses = Array.zeroCreate<int64> (limit / 2)
    let cycles = Array.zeroCreate<int64> (limit / 2)
    let mutable previous = -1
    let mutable previousOp = 0
    let mutable previousFetch = 0L
    let mutable previousBus = 0L
    let mutable before = 0u
    let mutable watched = -1
    let finish (pc: int) =
        if previous >= 0 then
            let f = cpu.InstructionWordsFetched - previousFetch
            let b = cpu.BusAccesses - previousBus
            let i = previous / 2
            fetches[i] <- fetches[i] + f
            accesses[i] <- accesses[i] + b
            let after = if watched >= 0 then cpu.D[watched] &&& 0xFFFFu else 0u
            let c = 4L * b + int64 (internalCycles previousOp (pc <> previous + 2 * int f) before after)
            cycles[i] <- cycles[i] + c
            let key = previousOwner, previousRegion
            let n, total = match ownerCycles.TryGetValue key with | true, v -> v | _ -> 0L, 0L
            ownerCycles[key] <- (n + 1L, total + c)
            if previousIr >= 0 then
                irCycles[previousIr] <- irCycles[previousIr] + c
                irInstructions[previousIr] <- irInstructions[previousIr] + 1L
    let started = Diagnostics.Stopwatch.StartNew()
    try
        while not cpu.Halted do
            let pc = int cpu.Pc
            finish pc
            if pc >= limit then raise (M68kFault $"execution at ${pc:X6}")
            counts[pc / 2] <- counts[pc / 2] + 1L
            let offset = pc - int jobBase
            previousRegion <-
                if offset >= 0 && offset < code.Length then
                    let index = ownerOf[offset / 2]
                    if index >= 0 then
                        owner <- index
                        let ir = irOf[offset / 2]
                        if entryOf[offset / 2] >= 0 then
                            entries[index] <- entries[index] + 1L
                            if ir = -2 then
                                let word = (int cpu.A[5] - 2 - int jobBase) / 2
                                currentIr <- if word >= 0 && word < streamIr.Length then streamIr[word] else -1
                            elif ir >= 0 then currentIr <- ir
                            if currentIr >= 0 && ir <> -1 then irEntries[currentIr] <- irEntries[currentIr] + 1L
                        elif ir >= 0 then currentIr <- ir
                        0
                    else 1
                elif pc < 0xC000 then 2
                elif pc < 0x18000 then 3
                elif uint32 pc >= respr && uint32 pc < ramtop then 4
                elif pc < 0x200000 then 5
                else 6
            previousOwner <- owner
            previousIr <- currentIr
            previous <- pc
            previousOp <- int (peekW (uint32 pc))
            previousFetch <- cpu.InstructionWordsFetched
            previousBus <- cpu.BusAccesses
            let group = previousOp >>> 12
            watched <-
                if group = 5 && (previousOp >>> 6) &&& 3 = 3 && (previousOp >>> 3) &&& 7 <= 1 then previousOp &&& 7
                elif group = 0xE && (previousOp >>> 6) &&& 3 <> 3 && previousOp &&& 0x20 <> 0 then (previousOp >>> 9) &&& 7
                else -1
            before <- if watched >= 0 then cpu.D[watched] &&& 0xFFFFu else 0u
            if cpu.Steps >= 3_000_000_000L then raise (M68kFault "step limit")
            cpu.Step()
        finish (int cpu.Pc)
    with M68kFault message ->
        File.WriteAllText(Path.Combine(outputDirectory, "console.txt"), console.ToString())
        File.WriteAllLines(Path.Combine(outputDirectory, "traps.log"), trapLog)
        failwithf "%s PC=$%06X steps=%d" message cpu.Pc cpu.Steps
    let elapsed = started.Elapsed.TotalSeconds

    // The IR the parser leaves for the code generator, found as the boot file of the
    // 25 November IR capture finds it: PEEK_L(PEEK_L(164192)+36).
    let block = peekL 0x28160u
    let irAddress = if block <> 0u then peekL (block + 36u) else 0u
    let irBlock = if block <> 0u then [| for i in 0 .. 63 -> memory[int block + i] |] else [||]
    if irAddress <> 0u then File.WriteAllBytes(Path.Combine(outputDirectory, "ir-region.bin"), memory[int irAddress .. int irAddress + 0x60000 - 1])
    File.WriteAllText(Path.Combine(outputDirectory, "console.txt"), console.ToString())
    File.WriteAllLines(Path.Combine(outputDirectory, "traps.log"), trapLog)
    if segmentsPath.IsSome then
        use attribution = new StreamWriter(Path.Combine(outputDirectory, "owners.csv"))
        attribution.WriteLine "owner,region,instructions,cycles,entries"
        for KeyValue((o, r), (n, c)) in ownerCycles |> Seq.sortBy (fun p -> p.Key) do
            attribution.WriteLine $"\"{owners[o]}\",{regions[r]},{n},{c},{(if r = 0 then entries[o] else 0L)}"
        use records = new StreamWriter(Path.Combine(outputDirectory, "ir-records.csv"))
        records.WriteLine "irOffset,instructions,cycles,entries"
        for i in 0 .. irLength do
            if irInstructions[i] > 0L || irEntries[i] > 0L then records.WriteLine $"{i},{irInstructions[i]},{irCycles[i]},{irEntries[i]}"
    use rows = new StreamWriter(Path.Combine(outputDirectory, "pc-counts.csv"))
    rows.WriteLine "pc,instructions,fetchWords,busAccesses,cycles"
    for i in 0 .. counts.Length - 1 do
        if counts[i] > 0L then rows.WriteLine $"{i * 2},{counts[i]},{fetches[i]},{accesses[i]},{cycles[i]}"
    let summary =
        {| Parser = Path.GetFullPath parserPath; ParserSha256 = sha executable; Snapshot = Path.GetFullPath snapshot
           JobBase = jobBase; CodeBytes = code.Length; Dataspace = dataspace; ExitCode = exitCode
           Steps = cpu.Steps; Instructions = Array.sum counts; FetchWords = cpu.InstructionWordsFetched
           BusAccesses = cpu.BusAccesses; EstimatedCycles = Array.sum cycles; Traps = trapCounts
           IrBlock = Convert.ToHexString irBlock; IrAddress = irAddress; HostSeconds = elapsed |}
    File.WriteAllText(Path.Combine(outputDirectory, "summary.json"), JsonSerializer.Serialize(summary, jsonOptions))
    printfn "exit %A, %d instructions, %d estimated cycles, %.1f s" exitCode summary.Instructions summary.EstimatedCycles elapsed

// -- code maps --------------------------------------------------------------------------------
/// Each IR record's byte offset, the routine it is in (from SB's DEFine label comments) and its text.
let writeRecords (items: HirTurboIrBackend.IrItem list) (destination: string) =
    use output = new StreamWriter(destination)
    output.WriteLine "irOffset\troutine\trecord"
    let mutable offset = 0
    let mutable routine = "<main>"
    for item in items do
        match item with
        | HirTurboIrBackend.LabelDef(_, comment) when comment.StartsWith "DEFine " -> routine <- comment.Split(' ')[2]
        | _ -> ()
        let text = (HirTurboIrBackend.formatListing [ item ]).TrimEnd('\n')
        output.WriteLine $"{offset}\t{routine}\t{text}"
        offset <- offset + (HirTurboIrBackend.serialize [ item ]).Length

let writeSegments (mapped: ProfileCodegen.TurboCodegenOutput) (unconfigured: string) (destination: string) =
    let executable = readExecutable unconfigured
    if mapped.Code <> executable[30..] then
        let first = Seq.zip mapped.Code executable[30..] |> Seq.tryFindIndex (fun (a, b) -> a <> b)
        failwithf "the code map's code differs from %s (lengths %d, %d; first difference %A)" unconfigured mapped.Code.Length (executable.Length - 30) first
    let rows = mapped.Segments |> Array.map (fun (first, finish, kind, origin) -> {| First = first; End = finish; Kind = kind; IrOffset = origin |})
    File.WriteAllText(destination, JsonSerializer.Serialize(rows, jsonOptions))
    printfn "%d segments; code identical to %s" rows.Length unconfigured

match args[0] with
| "run" -> run args[1] args[2] args[3] (if args.Length > 4 then Some args[4] else None)
| "map-sb" ->
    let source, unconfigured, destination = args[1], args[2], args[3]
    // getSettings reads appsettings.json beside the compiler, as the CLI does.
    AppContext.SetData("APP_CONTEXT_BASE_DIRECTORY", Path.GetDirectoryName(typeof<TurboCodegen.TurboCodegenOutput>.Assembly.Location))
    let unconfiguredBytes = readExecutable unconfigured
    let taskName = Encoding.ASCII.GetString(unconfiguredBytes, 40, int unconfiguredBytes[39])
    let settings = CompilerPipeline.getSettings [| source; Path.Combine(Path.GetTempPath(), taskName); "false"; "turbo"; "--hir-opt"; "--native-regions"; "--regalloc"; "--turbo-arguments" |]
    let _, _, ast = CompilerPipeline.loadAstFromInput settings |> Result.defaultWith (fun e -> failwithf "%A" e)
    let state = CompilerPipeline.runSemanticAnalysis ast
    if not state.Errors.IsEmpty then failwithf "semantic errors: %A" state.Errors
    let hir = CompilerPipeline.runHirLowering state |> Result.defaultWith (fun e -> failwithf "%A" e)
    let configure (target: HirTurboIrBackend.TurboIrOptions) = { target with TurboArguments = true }
    let ir, output =
        CompilerPipeline.generateTurboExecutableWithTarget configure settings.TurboHirOptimization true true state taskName hir
        |> Result.defaultWith (String.concat "; " >> failwith)
    if TurboCodegen.executableFile output <> readExecutable unconfigured then failwith "SB's rebuilt parser differs"
    let intercom = HirTurboIrBackend.intercomDirectives hir
    let options =
        { ProfileCodegen.defaultCodegenOptions with
            TaskName = taskName
            DataspaceKiB = intercom.DataspaceKiB |> Option.defaultValue ProfileCodegen.defaultCodegenOptions.DataspaceKiB
            StackSize = intercom.StackSize
            LocalRegisterAllocation = true; NativeIntegerForLoops = true; NativeForLoopProofs = ir.NativeForLoopProofs }
    let mapped = ProfileCodegen.generateFromIr options ir.Bytes |> Result.defaultWith (String.concat "; " >> failwith)
    File.WriteAllBytes(Path.ChangeExtension(destination, ".ir"), ir.Bytes)
    writeRecords ir.Items (Path.ChangeExtension(destination, ".records.tsv"))
    writeSegments mapped unconfigured destination
| "map-turbo" ->
    let irPath, unconfigured, destination = args[1], args[2], args[3]
    let executable = readExecutable unconfigured
    let taskName = Encoding.ASCII.GetString(executable, 40, int executable[39])
    let ir = File.ReadAllBytes irPath
    let ir =
        match HirTurboIrBackend.decode ir with
        | Ok _ -> ir
        | Error message ->
            // A region saved from memory runs past the end-of-IR word; keep the stream itself.
            let extra = message.Split(' ')[0] |> int
            ir[.. ir.Length - extra - 1]
    writeRecords (HirTurboIrBackend.decode ir |> Result.defaultWith failwith) (Path.ChangeExtension(destination, ".records.tsv"))
    let stack = if args[5] = "default" then None else Some(int args[5])
    let options = { ProfileCodegen.defaultCodegenOptions with TaskName = taskName; DataspaceKiB = int args[4]; StackSize = stack }
    let mapped = ProfileCodegen.generateFromIr options ir |> Result.defaultWith (String.concat "; " >> failwith)
    writeSegments mapped unconfigured destination
| other -> failwithf "unknown mode %s" other
