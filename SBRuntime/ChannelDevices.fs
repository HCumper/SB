namespace SBRuntime

open System
open System.IO
open System.Text

// Files as SuperBASIC's channels use them.

/// A file that is open as a channel. A character is a byte, whose value is its code, and whatever is read or
/// written goes on from the one place that the channel has in the file.
[<AllowNullLiteral>]
type QlFile private (stream: FileStream) =
    /// Does something with a file, whose failure is SuperBASIC's error.
    static let onFile path action =
        try
            action ()
        with
        | :? FileNotFoundException
        | :? DirectoryNotFoundException
        | :? ArgumentException
        | :? NotSupportedException -> raise (SuperBasicError.NotFound())
        | :? IOException
        | :? UnauthorizedAccessException when File.Exists path -> raise (SuperBasicError.InUse())
        | :? IOException
        | :? UnauthorizedAccessException -> raise (SuperBasicError.NotFound())

    /// As on the QL, a file that is open can be opened again only when both are for reading.
    static let openStream (path: string) (mode: FileMode) (access: FileAccess) =
        let share = if access = FileAccess.Read then FileShare.Read else FileShare.None
        onFile path (fun () -> new QlFile(new FileStream(path, mode, access, share)))

    /// OPEN_NEW, COPY and RENAME never replace a file.
    static let checkIsNew path = if File.Exists path then raise (SuperBasicError.AlreadyExists())

    static let checkExists path = if not (File.Exists path) then raise (SuperBasicError.NotFound())

    let checkCanWrite () = if not stream.CanWrite then raise (SuperBasicError.ReadOnly())

    let readByte () =
        match (if stream.CanRead then stream.ReadByte() else -1) with
        | -1 -> raise (SuperBasicError.EndOfFile())
        | value -> byte value

    /// OPEN_IN
    static member OpenForReading path = openStream path FileMode.Open FileAccess.Read
    /// OPEN_NEW
    static member Create path =
        checkIsNew path
        openStream path FileMode.CreateNew FileAccess.ReadWrite
    /// OPEN, for a file that exists
    static member OpenForUpdate path = openStream path FileMode.Open FileAccess.ReadWrite
    static member OpenForAppending path =
        let file: QlFile = openStream path FileMode.OpenOrCreate FileAccess.ReadWrite
        file.Position <- file.Length
        file

    static member Copy(source: string, target: string) =
        checkExists source
        checkIsNew target
        onFile source (fun () -> File.Copy(source, target, false))
    /// DELETE, for which a file that is not there is no error.
    static member Delete(path: string) = if File.Exists path then onFile path (fun () -> File.Delete path)
    static member Move(source: string, target: string) =
        checkExists source
        checkIsNew target
        onFile source (fun () -> File.Move(source, target, false))

    /// The column that PRINT has come to.
    member val Column = 0 with get, set
    member _.Length = stream.Length
    member _.Position
        with get () = stream.Position
        and set (value: int64) = stream.Position <- max 0L (min value stream.Length)
    member _.IsEndOfFile = stream.Position >= stream.Length

    member _.Write(bytes: byte array) =
        checkCanWrite ()
        stream.Write(bytes, 0, bytes.Length)
        stream.Flush()

    /// Writes text. A character that has no QL code goes out as its UTF-8 bytes.
    member this.Write(text: string) =
        this.Write(if text |> Seq.forall (fun character -> character <= 'ÿ') then Encoding.Latin1.GetBytes text else QlFile.BytesOf text)

    static member BytesOf(text: string) =
        text.EnumerateRunes()
        |> Seq.collect (fun rune -> if rune.Value <= 255 then [| byte rune.Value |] else Encoding.UTF8.GetBytes(rune.ToString()))
        |> Seq.toArray

    /// The next byte.
    member _.ReadByte() = int (readByte ())
    member _.ReadBytes count = Array.init count (fun _ -> readByte ())

    /// The rest of the line, or null at the end of the file. A PC's end of line is one too.
    member _.ReadLine() : string =
        let line = StringBuilder()
        let rec read () =
            match (if stream.CanRead then stream.ReadByte() else -1) with
            | -1 -> line.Length > 0
            | 10 -> true
            | value ->
                line.Append(char value) |> ignore
                read ()
        if read () then line.ToString().TrimEnd '\r' else null

    /// PUT, which writes a value as the QL holds it: two bytes for an integer, six for a float, and the
    /// characters of a string after their number, a word.
    member this.Put(value: SBValue) =
        let word number = [| byte (number >>> 8); byte number |]
        match value with
        | Numeric(IntNumber number) -> this.Write(word number)
        | Numeric(FloatNumber number) -> this.Write(QlFloat.toBytes number)
        | Text text ->
            let bytes = QlFile.BytesOf text
            this.Write(Array.append (word bytes.Length) bytes)
        | Uninitialized -> raise (SuperBasicError.ErrorInExpression())

    /// GET
    member this.GetInteger() = int (int16 ((this.ReadByte() <<< 8) ||| this.ReadByte()))
    member this.GetFloat() = QlFloat.ofBytes (this.ReadBytes 6)
    member this.GetString() =
        let length = this.GetInteger()
        if length < 0 then raise (SuperBasicError.OutOfRange())
        Encoding.Latin1.GetString(this.ReadBytes length)

    /// BPUT, which writes a number from 0 to 255 as a byte, and a string's characters.
    member this.PutBytes(value: SBValue) =
        match value with
        | Text text -> this.Write text
        | number ->
            match RuntimeValues.toInt number with
            | number when number >= 0 && number <= 255 -> this.Write [| byte number |]
            | _ -> raise (SuperBasicError.Overflow())

    member _.Truncate() =
        checkCanWrite ()
        stream.SetLength stream.Position

    interface IDisposable with
        member _.Dispose() = stream.Dispose()

/// A channel that is a file.
type IFileChannel =
    inherit IChannel
    abstract File: QlFile
