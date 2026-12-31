module EmbeddedExtensions

open System
open System.IO
open System.Text
open System.Text.RegularExpressions

open Types

// EmbeddedExtensions builds files of SuperBASIC extensions into a compiled program, as Turbo does
// for a remark such as
//
//     REMark %%win1_Dev_movemem_cde,0,12
//
// The first number is the offset in the file of code to call when the program starts, or 0 for
// none; the second is the offset of its keyword definitions, a table for the ROM's BP.INIT.
// Turbo's runtime finds the files in the program by a marker and takes a keyword from them before
// it looks in SuperBASIC's name list (Library 5.37, L932-L961 and L1016-L1057).

/// A remark that asks for a file.
type Request =
    { FileName: string
      Initialisation: int
      Definitions: int
      Position: SourcePosition }

/// A file to build in, with its keywords spelled as it spells them.
type EmbeddedExtension =
    { Path: string
      Initialisation: int
      Definitions: int
      Code: byte[]
      Keywords: string list }

/// What a remark says: nothing about extensions, a file to build in, or an unreadable request.
type private Reading =
    | Ordinary
    | Asks of fileName: string * initialisation: int * definitions: int
    | Unreadable of string

/// Turbo's parser takes at most eight files (P 22110).
let private mostFiles = 8

/// The runtime takes an offset as a signed word.
let private largestOffset = int Int16.MaxValue

/// The bytes Turbo's runtime looks for, from the end of the program backwards, a word at a time.
let private marker = "((TZ>>"B

let private requestPattern = Regex(@"^REM(?:ark)?\s*%%\s*([A-Za-z].*)$", RegexOptions.IgnoreCase ||| RegexOptions.Singleline)
let private filePattern = Regex(@"^([^,]+?)\s*,\s*(\d{1,5})\s*,\s*(\d{1,5})\s*$")

let private readRemark (remark: string) =
    let request = requestPattern.Match(remark.Trim())
    if not request.Success then Ordinary
    else
        let file = filePattern.Match request.Groups[1].Value
        if file.Success then Asks(file.Groups[1].Value, int file.Groups[2].Value, int file.Groups[3].Value)
        else Unreadable request.Groups[1].Value

/// How a Windows file's name appears on the QL, where a full stop in it is an underscore.
let private qlName (name: string) = name.Replace('.', '_').ToUpperInvariant()

/// The file that a QL file name stands for, in the folder of the program. As a device or folder
/// may be missing there, win1_Dev_movemem_cde is that name, or Dev_movemem_cde, or movemem_cde.
/// An underscore can also divide a folder from what is in it, so Dev\movemem.cde is found too.
let private findFile (folder: string) (fileName: string) =
    let rec within (directory: string) (name: string) =
        let files = Directory.GetFiles directory |> Array.filter (fun path -> qlName (Path.GetFileName path) = qlName name)
        match files |> Array.tryFind (fun path -> String.Equals(Path.GetFileName path, name, StringComparison.OrdinalIgnoreCase)) with
        | Some path -> Some path
        | None when files.Length > 0 -> Some(Array.min files)
        | None ->
            Directory.GetDirectories directory
            |> Array.sortByDescending _.Length
            |> Array.tryPick (fun path ->
                let start = qlName (Path.GetFileName path) + "_"
                if name.Length > start.Length && (qlName name).StartsWith(start, StringComparison.Ordinal) then
                    within path (name.Substring start.Length)
                else
                    None)
    if fileName.IndexOfAny [| '\\'; '/'; ':' |] >= 0 then
        let path = Path.Combine(folder, fileName)
        if File.Exists path then Some path else None
    else
        let parts = fileName.Split '_'
        seq { 0 .. parts.Length - 1 }
        |> Seq.map (fun first -> String.Join('_', parts[first..]))
        |> Seq.filter (fun name -> name <> "")
        |> Seq.tryPick (within folder)

/// A file's contents without the header that emulators put before a QL file on a PC, which
/// gives its own length in words.
let private withoutFileHeader (bytes: byte[]) =
    let title = "]!QDOS File Header"B
    if bytes.Length > title.Length + 1 && bytes[.. title.Length - 1] = title then
        bytes[min bytes.Length (2 * int bytes[title.Length + 1]) ..]
    else
        bytes

let private signedWord (code: byte[]) offset = int (int16 ((uint16 code[offset] <<< 8) ||| uint16 code[offset + 1]))

/// The keywords that a table for BP.INIT defines: a word that counts the procedures, an entry for
/// each, and a zero word, then the same for functions. An entry is the distance from itself to
/// the routine, and the name after a byte with its length. None if the table is not a sound one,
/// as a program with it could crash.
let private readKeywords (code: byte[]) definitions =
    let isName (name: string) = name <> "" && name |> Seq.forall (fun character -> character > ' ')
    let rec entries position names =
        if position + 2 > code.Length then None
        else
            match signedWord code position with
            | 0 -> Some(position + 2, names)
            | distance ->
                let routine = position + distance
                let nameStart = position + 3
                if nameStart > code.Length || routine < 0 || routine >= code.Length || routine % 2 <> 0 then None
                else
                    let length = int code[position + 2]
                    if nameStart + length > code.Length then None
                    else
                        let name = Encoding.Latin1.GetString(code, nameStart, length)
                        if isName name then entries (position + 2 + (length + 2) / 2 * 2) (name :: names) else None
    if definitions % 2 <> 0 || definitions > largestOffset || definitions + 2 > code.Length then None
    else
        entries (definitions + 2) []
        |> Option.bind (fun (functions, procedures) -> entries (functions + 2) procedures)
        |> Option.map (snd >> List.rev)
        |> Option.filter (List.isEmpty >> not)

let private hasMarker (code: byte[]) =
    seq { 0 .. 2 .. code.Length - marker.Length } |> Seq.exists (fun offset -> code[offset .. offset + marker.Length - 1] = marker)

/// The files that a program's remarks ask for, with warnings about those left out and errors.
/// As in Turbo, a file that cannot be found is left out: its keywords can still be loaded
/// before the program runs. An offset that is wrong would crash the program, so it is an error.
let load (folder: string) (remarks: (string * SourcePosition) list) =
    let extensions = ResizeArray<EmbeddedExtension>()
    let warnings = ResizeArray<string>()
    let errors = ResizeArray<string>()
    let report (messages: ResizeArray<string>) kind fileName position message =
        messages.Add $"{kind} EmbeddedExtension [{fileName}] {describeSourcePosition position}: {message}"
    let requests =
        remarks
        |> List.choose (fun (remark, position) ->
            match readRemark remark with
            | Ordinary -> None
            | Asks(fileName, initialisation, definitions) ->
                Some { FileName = fileName; Initialisation = initialisation; Definitions = definitions; Position = position }
            | Unreadable text ->
                report warnings "Warning" text position "REMark %% needs the name of an extension file and two offsets in it, as in REMark %%win1_movemem_cde,0,12, so nothing is built in for it"
                None)
    for request in requests do
        let warn = report warnings "Warning" request.FileName request.Position
        let fail = report errors "Error" request.FileName request.Position
        if request.Initialisation = 1 then
            warn "The offset 1 marks a configuration file, which SB does not build in"
        else
            match findFile folder request.FileName with
            | None -> warn $"The extension file is not in the program's folder, '{folder}', so it is not built in and its keywords must be loaded before the program runs"
            | Some path ->
                let code = File.ReadAllBytes path |> withoutFileHeader
                if request.Initialisation % 2 <> 0 || request.Initialisation > largestOffset || request.Initialisation >= code.Length then
                    fail $"'{path}' has no start-up code at offset {request.Initialisation}"
                elif hasMarker code then
                    fail $"'{path}' cannot be built in, as it contains the marker by which a program finds its extensions"
                else
                    match readKeywords code request.Definitions with
                    | None -> fail $"'{path}' has no table of keywords at offset {request.Definitions}"
                    | Some keywords ->
                        extensions.Add
                            { Path = path
                              Initialisation = request.Initialisation
                              Definitions = request.Definitions
                              Code = code
                              Keywords = keywords }
                        if extensions.Count = mostFiles + 1 then fail $"A program can have at most {mostFiles} extension files built in"
    List.ofSeq extensions, List.ofSeq warnings, List.ofSeq errors

/// Every keyword of the files by its normalized name, spelled as the file that the runtime takes it
/// from spells it: the first one that has it. The runtime compares names byte for byte.
let spellings (extensions: EmbeddedExtension list) =
    extensions
    |> List.collect _.Keywords
    |> List.distinctBy normalizeIdentifier
    |> List.map (fun name -> normalizeIdentifier name, name)
    |> Map.ofList

/// The data that holds the files in a program (Turbo's Set_Exts, P 27126-27274): the marker; for
/// each file a long word with the distance to the next, the two offsets and the file, padded to an
/// even length; and a word of -1.
let programData (extensions: EmbeddedExtension list) =
    let word value = [| byte (value >>> 8); byte value |]
    [| yield! marker
       for extension in extensions do
           let code = if extension.Code.Length % 2 = 0 then extension.Code else Array.append extension.Code [| 0uy |]
           let distance = code.Length + 8
           yield! word (distance >>> 16)
           yield! word distance
           yield! word extension.Initialisation
           yield! word extension.Definitions
           yield! code
       yield! word -1 |]
