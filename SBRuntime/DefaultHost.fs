namespace SBRuntime

open System
open System.IO
open System.Collections.Generic
open SBDisplay

// Minimal default host implementation for console-style execution and tests.

type DefaultHostOptions = {
    ReadLine: unit -> string option
    ReadScreenLine: ChannelId -> string option
    FlushInput: unit -> unit
    ReadKey: unit -> KeyInfo option
    KeyAvailable: unit -> bool
    KeyRowState: int -> int
    WriteLine: string -> unit
}

module private ScreenDefaults =
    let defaultPaperForChannel channelNumber =
        match channelNumber with
        | 1 -> 2
        | _ -> 0

    let defaultWindowForChannel (mode: ScreenModeInfo) channelNumber =
        let bottomHeight =
            if mode.Height >= 256 then 40
            else max 24 (mode.Height / 6)

        let topHeight = max 1 (mode.Height - bottomHeight)
        let bottomY = min (mode.Height - bottomHeight) topHeight
        let leftWidth = max 1 (mode.Width / 2)
        let rightWidth = max 1 (mode.Width - leftWidth)

        match channelNumber with
        | 0 -> mode.Width, bottomHeight, 0, bottomY
        | 1 -> mode.Width, topHeight, 0, 0
        | 2 -> leftWidth, topHeight, 0, 0
        | _ -> mode.Width, mode.Height, 0, 0

    let defaultCharacterSizeForMode (mode: ScreenModeInfo) =
        mode.DefaultCharacterSize

    let supportedModes =
        [ { Mode = QlMode4
            Width = 512
            Height = 256
            Colors = Some 4
            Name = "QL Mode 4"
            IsQlCompatible = true
            BaseTextCellWidth = 6
            BaseTextCellHeight = 10
            DefaultCharacterSize = 0, 0 }
          { Mode = QlMode8
            Width = 512
            Height = 256
            Colors = Some 8
            Name = "QL Mode 8"
            IsQlCompatible = true
            BaseTextCellWidth = 12
            BaseTextCellHeight = 10
            DefaultCharacterSize = 0, 0 }
          { Mode = ExtendedMode 256
            Width = 256
            Height = 256
            Colors = Some 8
            Name = "Extended Mode 256"
            IsQlCompatible = false
            BaseTextCellWidth = 8
            BaseTextCellHeight = 8
            DefaultCharacterSize = 0, 0 }
          { Mode = ExtendedMode 512
            Width = 512
            Height = 256
            Colors = Some 4
            Name = "Extended Mode 512"
            IsQlCompatible = false
            BaseTextCellWidth = 8
            BaseTextCellHeight = 8
            DefaultCharacterSize = 0, 0 } ]

module private TextLayout =
    /// The columns and rows of characters that a window has.
    let gridSize (mode: ScreenModeInfo) width height characterSize =
        let advance, cellHeight = TextCells.size mode characterSize
        // The QL writes no character that does not fit in the window as a whole.
        let count length size = max 1 (if mode.IsQlCompatible then length / size else (length + size - 1) / size)
        count width advance, count height cellHeight

/// Colours as the QL codes them: the main colour in bits 0 to 2, main XOR contrast in bits 3 to 5,
/// and the stipple in bits 6 and 7.
module private CompositeColor =
    /// Set in a pixel, or in a colour to draw with, that flashes.
    let flashBit = 0x01000000

    let encode values fallback =
        let encoded main contrast stipple =
            let main, contrast = abs main % 8, abs contrast % 8
            main ||| ((main ^^^ contrast) <<< 3) ||| ((stipple &&& 3) <<< 6)
        match values with
        | [] -> fallback
        | [ color ] -> color &&& 0xFF
        | [ main; contrast ] -> encoded main contrast 3
        | main :: contrast :: stipple :: _ -> encoded main contrast stipple

    /// The colour, 0 to 7, that a coded colour has at a pixel of the screen.
    let at isMode8 column row color =
        let main = color &&& 7
        let column = if isMode8 then column >>> 1 else column
        let isContrast =
            match (color >>> 6) &&& 3 with
            | 0 -> row &&& 1 = 0 && column &&& 1 = 1
            | 1 -> row &&& 1 = 1
            | 2 -> column &&& 1 = 1
            | _ -> (row + column) &&& 1 = 1
        (if isContrast then main ^^^ ((color >>> 3) &&& 7) else main) ||| (color &&& flashBit)

module private DevicePaths =
    let private unsupportedFileDevices =
        [ "CON"; "SCR"; "NUL"; "PRT" ]

    let tryParseDirectoryBackedSpec (normalized: string) =
        let knownPrefixes = [ "RAM"; "FLP"; "WIN"; "MDV" ]
        knownPrefixes
        |> List.tryPick (fun prefix ->
            if normalized.StartsWith(prefix) then
                let suffix = normalized.Substring(prefix.Length)
                let digitCount = suffix |> Seq.takeWhile Char.IsDigit |> Seq.length
                if digitCount > 0 && suffix.Length > digitCount && suffix[digitCount] = '_' then
                    let device = normalized.Substring(0, prefix.Length + digitCount)
                    let rest = normalized.Substring(prefix.Length + digitCount + 1)
                    Some(device, if String.IsNullOrWhiteSpace rest then None else Some rest)
                else
                    None
            else
                None)

    let tryResolveDirectoryBackedPath (normalized: string) =
        tryParseDirectoryBackedSpec normalized
        |> Option.bind (fun (device, leafNameOpt) ->
            leafNameOpt
            |> Option.map (fun leafName ->
                let root = Path.Combine(Directory.GetCurrentDirectory(), "RuntimeDevices", device.ToLowerInvariant())
                Directory.CreateDirectory(root) |> ignore
                Path.Combine(root, leafName)))

    let resolveFilePath (pathSpec: string) =
        let trimmed = pathSpec.Trim()

        if String.IsNullOrWhiteSpace trimmed then
            Result.Error(InvalidHostArgument "File path cannot be empty.")
        elif Path.IsPathRooted(trimmed) then
            try
                Result.Ok(Path.GetFullPath(trimmed))
            with
            | ex -> Result.Error(DeviceOpenFailed ex.Message)
        else
            let normalized = trimmed.ToUpperInvariant()

            if unsupportedFileDevices |> List.exists normalized.StartsWith then
                Result.Error(InvalidHostArgument $"Device path '{pathSpec}' does not refer to a file-backed device.")
            else
                match tryResolveDirectoryBackedPath normalized with
                | Some resolvedPath -> Result.Ok resolvedPath
                | None ->
                    try
                        Result.Ok(Path.GetFullPath(trimmed))
                    with
                    | ex -> Result.Error(DeviceOpenFailed ex.Message)

    let private listEntries (directoryPath: string) =
        Directory.EnumerateFileSystemEntries(directoryPath)
        |> Seq.map Path.GetFileName
        |> Seq.sort
        |> Seq.toList

    let private listEntriesWithPrefix (directoryPath: string) (prefix: string) =
        listEntries directoryPath
        |> List.filter (fun name -> name.StartsWith(prefix, StringComparison.OrdinalIgnoreCase))

    let listDirectoryEntries (pathSpec: string option) =
        let cwd = Directory.GetCurrentDirectory()

        let listCurrentDirectory prefixOpt =
            let entries = listEntries cwd
            match prefixOpt with
            | Some prefix when not (String.IsNullOrWhiteSpace prefix) ->
                entries |> List.filter (fun name -> name.StartsWith(prefix, StringComparison.OrdinalIgnoreCase))
            | _ -> entries

        let specText =
            pathSpec
            |> Option.map _.Trim()
            |> Option.filter (fun text -> not (String.IsNullOrWhiteSpace text))

        match specText with
        | None -> Result.Ok(listCurrentDirectory None)
        | Some spec when Path.IsPathRooted(spec) ->
            try
                if Directory.Exists(spec) then
                    Result.Ok(listEntries spec)
                else
                    let parent =
                        match Path.GetDirectoryName(spec) with
                        | null
                        | "" -> cwd
                        | value -> value
                    if Directory.Exists(parent) then
                        Result.Ok(listEntriesWithPrefix parent (Path.GetFileName(spec)))
                    else
                        Result.Error(InvalidHostArgument $"Directory '{parent}' does not exist.")
            with
            | ex -> Result.Error(DeviceOpenFailed ex.Message)
        | Some spec ->
            let normalized = spec.ToUpperInvariant()
            match tryParseDirectoryBackedSpec normalized with
            | Some(device, leafPrefix) ->
                try
                    let root = Path.Combine(cwd, "RuntimeDevices", device.ToLowerInvariant())
                    Directory.CreateDirectory(root) |> ignore
                    let entries =
                        match leafPrefix with
                        | Some prefix -> listEntriesWithPrefix root prefix
                        | None -> listEntries root
                    Result.Ok(entries |> List.map (fun name -> $"{device.ToLowerInvariant()}_{name}"))
                with
                | ex -> Result.Error(DeviceOpenFailed ex.Message)
            | None ->
                try
                    Result.Ok(listCurrentDirectory (Some spec))
                with
                | ex -> Result.Error(DeviceOpenFailed ex.Message)

/// The characters of a window by line and column, for hosts and tests that read a window's text.
/// They follow a scroll or pan as nearly as whole cells allow; the picture itself is exact.
type private TextGrid(columns: int, rows: int, paper: int) =
    let blank paper =
        { Character = ' '; CodePoint = int ' '; Ink = 7; Paper = paper; Strip = paper; HasBackground = false }
    let cells: ScreenTextCell[,] = Array2D.create (max 1 rows) (max 1 columns) (blank paper)

    member _.Snapshot() = Array2D.copy cells
    member _.Write(column, row, cell: ScreenTextCell) =
        if row >= 0 && row < Array2D.length1 cells && column >= 0 && column < Array2D.length2 cells then
            cells[row, column] <- cell
    /// Moves the cells of an area right and down, and blanks those left behind.
    member _.Move(column, row, width, height, right, down, paper) =
        let before = Array2D.copy cells
        for y in max 0 row .. min (Array2D.length1 cells) (row + height) - 1 do
            for x in max 0 column .. min (Array2D.length2 cells) (column + width) - 1 do
                let fromX, fromY = x - right, y - down
                let isInside =
                    fromX >= max 0 column && fromX < min (Array2D.length2 cells) (column + width)
                    && fromY >= max 0 row && fromY < min (Array2D.length1 cells) (row + height)
                cells[y, x] <- if isInside then before[fromY, fromX] else blank paper
    member _.Clear(column, row, width, height, paper) =
        for y in max 0 row .. min (Array2D.length1 cells) (row + height) - 1 do
            for x in max 0 column .. min (Array2D.length2 cells) (column + width) - 1 do
                cells[y, x] <- blank paper

/// The one picture that all windows draw in, as on the QL. Its pixels are QL colours, 0 to 7,
/// with flashBit set in those that flash; a stipple is worked out as it is drawn.
type private ScreenBuffer(initialMode: ScreenModeInfo) =
    let mutable mode = initialMode
    let mutable pixels = Array2D.create initialMode.Height initialMode.Width 0

    member _.Mode = mode
    member _.Resize(newMode: ScreenModeInfo) =
        mode <- newMode
        pixels <- Array2D.create newMode.Height newMode.Width 0
    member _.GetPixel(x: int, y: int) =
        if x >= 0 && x < mode.Width && y >= 0 && y < mode.Height then pixels[y, x] else 0
    member _.SetPixel(x: int, y: int, color: int) =
        if x >= 0 && x < mode.Width && y >= 0 && y < mode.Height then pixels[y, x] <- color
    /// Draws a rectangle in a colour, or combines the colour with what is there (OVER -1).
    /// A stipple is taken from the pixel stippleRight columns and stippleDown rows away.
    member _.Paint(x: int, y: int, width: int, height: int, color: int, isExclusive: bool, stippleRight: int, stippleDown: int) =
        for row in max 0 y .. min mode.Height (y + height) - 1 do
            for column in max 0 x .. min mode.Width (x + width) - 1 do
                let drawn = CompositeColor.at (mode.Mode = QlMode8) (column + stippleRight) (row + stippleDown) color
                pixels[row, column] <- if isExclusive then pixels[row, column] ^^^ drawn else drawn
    /// Moves an area's picture right and down, and fills what is left behind.
    member this.Move(x: int, y: int, width: int, height: int, right: int, down: int, color: int) =
        let left, top = max 0 x, max 0 y
        let width, height = min mode.Width (x + width) - left, min mode.Height (y + height) - top
        if width > 0 && height > 0 then
            let before = pixels[top .. top + height - 1, left .. left + width - 1]
            this.Paint(left, top, width, height, color, false, 0, 0)
            // The QL pans by words of 16 columns. In a word that also takes some of the picture,
            // the stipple left behind has moved with it.
            if right > 0 then
                let first = max left ((left / 16 + right / 16) * 16)
                this.Paint(first, top, left + width - first, height, color, false, -right, 0)
            elif right < 0 then
                let last = min (left + width) (((left + width - 1) / 16 + right / 16 + 1) * 16)
                this.Paint(left, top, last - left, height, color, false, -right, 0)
            for row in max 0 down .. min height (height + down) - 1 do
                for column in max 0 right .. min width (width + right) - 1 do
                    pixels[top + row, left + column] <- before[row - down, column - right]
    /// Gives each pixel of an area the colour that the list has for its present one.
    member _.Recolor(x: int, y: int, width: int, height: int, colors: int list) =
        // Mode 4 has no blue: white is 6 to the QL.
        let bits = if mode.Mode = QlMode4 then 6 else 7
        for row in max 0 y .. min mode.Height (y + height) - 1 do
            for column in max 0 x .. min mode.Width (x + width) - 1 do
                let color = List.tryItem (pixels[row, column] &&& bits) colors
                pixels[row, column] <- color |> Option.map ((&&&) 7) |> Option.defaultValue pixels[row, column]
    member _.Snapshot() = Array2D.copy pixels

/// What a window keeps for its drawing, beside its text settings: OVER, UNDER, FLASH, and the
/// ink, FILL and position of its graphics.
type private WindowDrawing() =
    member val Ink = 7 with get, set
    member val Over = 0 with get, set
    member val Under = false with get, set
    member val Flash = false with get, set
    member val X = QlNumber.zero with get, set
    member val Y = QlNumber.zero with get, set
    /// While FILL is on, the last column drawn on each row, rows counted from the bottom.
    member val FillColumns: Dictionary<int, int> option = None with get, set
    member this.Reset() =
        this.Ink <- 7
        this.Over <- 0
        this.Under <- false
        this.Flash <- false
        this.X <- QlNumber.zero
        this.Y <- QlNumber.zero
        this.FillColumns <- None

type private ScreenChannelConfig = {
    Window: (int * int * int * int) option
    Border: int option
}

module private ScreenDeviceStrings =
    let private tryParsePositiveInt (text: string) =
        match Int32.TryParse(text) with
        | true, value when value >= 0 -> Some value
        | _ -> None

    let private tryParsePair (text: string) =
        let pieces = text.Split('X', StringSplitOptions.RemoveEmptyEntries)
        if pieces.Length = 2 then
            match tryParsePositiveInt pieces[0], tryParsePositiveInt pieces[1] with
            | Some left, Some right -> Some(left, right)
            | _ -> None
        else
            None

    let tryParseScreenChannelConfig (normalizedName: string) =
        let trimmed =
            if normalizedName.StartsWith("CON_") then
                normalizedName.Substring(4)
            elif normalizedName.StartsWith("SCR_") then
                normalizedName.Substring(4)
            else
                String.Empty

        if String.IsNullOrEmpty trimmed then
            Some { Window = None; Border = None }
        else
            let segments = trimmed.Split('_')

            let geometryAndOrigin, borderText =
                match segments with
                | [| geometry |] -> geometry, None
                | [| geometry; border |] -> geometry, if String.IsNullOrWhiteSpace border then None else Some border
                | _ -> String.Empty, None

            let geometryText, originText =
                if geometryAndOrigin.Contains('A') then
                    let parts = geometryAndOrigin.Split('A')
                    if parts.Length = 2 then parts[0], Some parts[1] else geometryAndOrigin, None
                else
                    geometryAndOrigin, None

            let window =
                match String.IsNullOrWhiteSpace geometryText, originText with
                | true, None -> Some None
                | _ ->
                    match
                        (if String.IsNullOrWhiteSpace geometryText then Some(0, 0) else tryParsePair geometryText),
                        (match originText with
                         | None -> Some(0, 0)
                         | Some value -> tryParsePair value)
                    with
                    | Some(width, height), Some(x, y) -> Some(Some(width, height, x, y))
                    | _ -> None

            let border =
                match borderText with
                | None -> Some None
                | Some value -> tryParsePositiveInt value |> Option.map Some

            match window, border with
            | Some parsedWindow, Some parsedBorder ->
                Some { Window = parsedWindow; Border = parsedBorder }
            | _ -> None

type private DefaultChannel(id: ChannelId, kind: ChannelKind, reader: unit -> string option, writer: string -> unit) =
    interface IChannel with
        member _.Id = id
        member _.Kind = kind
        member _.WriteText text = writer text
        member _.ReadText() = reader ()
        member _.IsEndOfFile() = false
        member _.Flush() = ()
        member _.Close() = ()

type private NullChannel(id: ChannelId) =
    interface IChannel with
        member _.Id = id
        member _.Kind = NamedChannel "NUL"
        member _.WriteText(_text) = ()
        member _.ReadText() = None
        member _.IsEndOfFile() = true
        member _.Flush() = ()
        member _.Close() = ()

type private DefaultPrinterChannel(id: ChannelId, writer: string -> unit) =
    interface IChannel with
        member _.Id = id
        member _.Kind = PrinterChannel
        member _.WriteText text = writer text
        member _.ReadText() = None
        member _.IsEndOfFile() = true
        member _.Flush() = ()
        member _.Close() = ()

/// mirrorToWriter sends the channel's text to writer as well as the screen; lineBreaksToWriter
/// sends its NewLine too, for a terminal (DefaultHost.createConsole).
type private DefaultScreenChannel(id: ChannelId, kind: ChannelKind, screenReader: ChannelId -> string option, writer: string -> unit, mirrorToWriter: bool, lineBreaksToWriter: bool, initialMode: ScreenModeInfo, config: ScreenChannelConfig option, buffer: ScreenBuffer, gate: obj) =
    let (ChannelId channelNumber) = id
    let drawing = WindowDrawing()
    let mutable outerWindow = 0, 0, 0, 0
    let mutable window = 0, 0, 0, 0
    let mutable width = None
    let mutable recolor: int list option = None
    let mutable palette = None
    /// In pixels from the window's top left corner.
    let mutable cursor = 0, 0
    // A new line starts when the next character is written, so that a line printed at the
    // bottom of the window stays there until then, as on the QL.
    let mutable newLineIsPending = false
    let mutable cursorVisible = false
    let mutable characterSize = 0, 0
    let mutable characterFonts = 0, 0
    let mutable ink = 7
    let mutable paper = 0
    let mutable strip = 0
    let mutable borderSize = 0
    let mutable borderColor: int option = None
    let mutable mode = initialMode
    let mutable text = TextGrid(1, 1, 0)
    let mutable hasOwnPlace = config |> Option.bind _.Window |> Option.isSome

    let characterCell() = TextCells.size mode characterSize

    let textMetrics() =
        let width, height, _, _ = window
        TextLayout.gridSize mode width height characterSize

    /// The furthest place, in pixels, where a character can still be written.
    let lastPosition() =
        let advance, cellHeight = characterCell()
        if mode.IsQlCompatible then
            let width, height, _, _ = window
            width - advance, height - cellHeight
        else
            let columns, rows = textMetrics()
            (columns - 1) * advance, (rows - 1) * cellHeight

    /// Puts the cursor at a place in the window, in pixels.
    let setCursor (x, y) =
        let lastX, lastY = lastPosition()
        let x = if mode.Mode = QlMode8 then x &&& ~~~1 else x
        cursor <- max 0 (min lastX x), max 0 (min lastY y)
        newLineIsPending <- false

    let setCursorCell (column, row) =
        let columns, rows = textMetrics()
        let advance, cellHeight = characterCell()
        setCursor (max 0 (min (columns - 1) column) * advance, max 0 (min (rows - 1) row) * cellHeight)

    /// The column and row that a place in the window, in pixels, belongs to.
    let cellAt (x, y) =
        let columns, rows = textMetrics()
        let advance, cellHeight = characterCell()
        min (columns - 1) (x / advance), min (rows - 1) (y / cellHeight)

    let resetText() =
        let columns, rows = textMetrics()
        text <- TextGrid(columns, rows, paper)

    /// The border lies inside the outer window, twice as wide at the sides as at top and bottom.
    /// Without a colour it is not drawn.
    let applyBorder size color =
        let size = max 0 size
        let outerWidth, outerHeight, x, y = outerWindow
        window <- max 1 (outerWidth - 4 * size), max 1 (outerHeight - 2 * size), x + 2 * size, y + size
        if size <> borderSize then
            setCursor (0, 0)
            resetText()
        borderSize <- size
        borderColor <- if size = 0 then None else color
        match borderColor with
        | Some color ->
            let paint x y width height = buffer.Paint(x, y, width, height, color, false, 0, 0)
            paint x y outerWidth size
            paint x (y + outerHeight - size) outerWidth size
            paint x (y + size) (2 * size) (outerHeight - 2 * size)
            paint (x + outerWidth - 2 * size) (y + size) (2 * size) (outerHeight - 2 * size)
        | None -> ()

    /// The areas that CLS, SCROLL and PAN take, in cells: 0 the whole window, 1 and 2 the lines
    /// above and below the cursor's, 3 that line, and 4 the part of it from the cursor on.
    let textArea part =
        let columns, rows = textMetrics()
        let column, row = cellAt cursor
        match part with
        | 1 -> 0, 0, columns, row
        | 2 -> 0, row + 1, columns, rows - row - 1
        | 3 -> 0, row, columns, 1
        | 4 -> column, row, columns - column, 1
        | _ -> 0, 0, columns, rows

    /// The same areas in pixels of the screen. The cursor's line is as high as a character even in a
    /// window that is not.
    let pixelArea part =
        let width, height, x, y = window
        let _, cellHeight = characterCell()
        let left, top = cursor
        match part with
        | 1 -> x, y, width, top
        | 2 -> x, y + top + cellHeight, width, height - top - cellHeight
        | 3 -> x, y + top, width, cellHeight
        | 4 -> x + left, y + top, width - left, cellHeight
        | _ -> x, y, width, height

    let move part right down =
        let x, y, width, height = pixelArea part
        buffer.Move(x, y, width, height, right, down, paper)
        let advance, cellHeight = characterCell()
        let cells distance size = int (Math.Round(float distance / float size))
        let column, row, columns, rows = textArea part
        text.Move(column, row, columns, rows, cells right advance, cells down cellHeight, paper)

    let clear part =
        if part = 0 then setCursor (0, 0)
        let x, y, width, height = pixelArea part
        buffer.Paint(x, y, width, height, paper, false, 0, 0)
        let column, row, columns, rows = textArea part
        text.Clear(column, row, columns, rows, paper)

    let startNewLine() =
        let _, cellHeight = characterCell()
        let _, y = cursor
        if y + cellHeight > snd (lastPosition()) then
            move 0 0 -cellHeight
            cursor <- 0, y
        else
            cursor <- 0, y + cellHeight
        newLineIsPending <- false

    let lineIsFull() = fst cursor > fst (lastPosition())

    let startPendingLine() =
        if newLineIsPending || lineIsFull() then startNewLine()

    /// The QL's way with a change of size: the cursor keeps its place, unless a character no longer fits there.
    let setCharacterSize size =
        startPendingLine()
        characterSize <- size
        if lineIsFull() then startNewLine()
        let x, y = cursor
        if y > snd (lastPosition()) then
            move 0 0 -10
            cursor <- x, max 0 (y - 10)
        resetText()

    let newLine() =
        if newLineIsPending then startNewLine()
        newLineIsPending <- true

    let writeCharacter character =
        startPendingLine()
        let left, top = cursor
        let isTransparent = drawing.Over <> 0
        let isExclusive = drawing.Over = -1
        let windowWidth, windowHeight, windowX, windowY = window
        let advance, cellHeight = characterCell()
        let x, y = windowX + left, windowY + top
        let paint left top width height color exclusive =
            let width = min width (windowX + windowWidth - left)
            let height = min height (windowY + windowHeight - top)
            buffer.Paint(left, top, width, height, color, exclusive, 0, 0)

        if not isTransparent then paint x y advance cellHeight strip false

        let ink = if drawing.Flash && mode.Mode = QlMode8 then ink ||| CompositeColor.flashBit else ink
        // UNDER replaces the ninth of a character's ten rows.
        let underline = if drawing.Under then 8 else -1
        if mode.IsQlCompatible then
            // Ten rows, the first of them empty. The wide sizes have pixels twice as wide, the tall ones twice as high.
            let letter = QlFont.rowsOf (QlBitmapFont.qlCode character)
            let pixelWidth, pixelHeight = (if advance >= 12 then 2 else 1), cellHeight / 10
            for row in 0 .. 9 do
                let rowTop = y + row * pixelHeight
                if row = underline then
                    paint x rowTop advance pixelHeight ink isExclusive
                elif row > 0 then
                    for column in 0 .. 4 do
                        if (letter[row - 1] >>> (4 - column)) &&& 1 = 1 then
                            paint (x + (column + 1) * pixelWidth) rowTop pixelWidth pixelHeight ink isExclusive
        else
            let glyph = QlBitmapFont.glyphForCharacter (int character) character
            let glyphRows = min 8 glyph.Length
            let glyphWidth = min advance 8
            let glyphTop = max 0 ((cellHeight - min cellHeight glyphRows) / 2)
            for pixelRow in 0 .. cellHeight - 1 do
                if drawing.Under && pixelRow = cellHeight * 8 / 10 then
                    paint x (y + pixelRow) advance 1 ink isExclusive
                elif character <> ' ' && pixelRow >= glyphTop && pixelRow < glyphTop + glyphRows then
                    for pixelColumn in 0 .. glyphWidth - 1 do
                        if (int glyph[pixelRow - glyphTop] >>> (pixelColumn * 8 / glyphWidth)) &&& 1 = 1 then
                            paint (x + pixelColumn) (y + pixelRow) 1 1 ink isExclusive

        let column, row = cellAt cursor
        text.Write(column, row, { Character = character; CodePoint = int character; Ink = ink; Paper = paper; Strip = strip; HasBackground = not isTransparent })
        cursor <- left + advance, top

    let writeText content =
        for character in content do
            match character with
            | '\r' -> ()
            | '\n' -> newLine()
            | _ -> writeCharacter character

    let resetForMode (selectedMode: ScreenModeInfo) =
        mode <- selectedMode
        outerWindow <- ScreenDefaults.defaultWindowForChannel selectedMode channelNumber
        width <- None
        recolor <- None
        palette <- None
        cursorVisible <- false
        characterSize <- ScreenDefaults.defaultCharacterSizeForMode selectedMode
        characterFonts <- 0, 0
        ink <- 7
        paper <- ScreenDefaults.defaultPaperForChannel channelNumber
        strip <- paper
        drawing.Reset()
        config |> Option.bind _.Window |> Option.iter (fun configured -> outerWindow <- configured)
        window <- outerWindow
        applyBorder (config |> Option.bind _.Border |> Option.defaultValue 0) None
        setCursor (0, 0)
        resetText()

    /// Clears the window and draws its border again.
    let redraw() =
        // SB's own place for #2 is on top of #1, where the QL has it beside or under it, so #2 is
        // left out until a program gives it a place.
        if channelNumber <> 2 || hasOwnPlace then
            let size, color = borderSize, borderColor
            applyBorder 0 None
            clear 0
            applyBorder size color
        setCursor (0, 0)
        resetText()

    /// Between the QL's modes a window keeps its place, border and colours, as on the QL.
    let changeMode (selectedMode: ScreenModeInfo) =
        if mode.IsQlCompatible && selectedMode.IsQlCompatible then
            mode <- selectedMode
            recolor <- None
            palette <- None
            characterSize <- ScreenDefaults.defaultCharacterSizeForMode selectedMode
            drawing.Over <- 0
            drawing.Under <- false
            drawing.Flash <- false
        else
            resetForMode selectedMode
        redraw()

    do
        resetForMode initialMode

    let synchronized action = lock gate action

    member _.Drawing = drawing

    interface IScreenChannel with
        member _.Id = id
        member _.Kind = kind
        member _.WriteText text =
            synchronized (fun () ->
                writeText text
                if mirrorToWriter then
                    writer text)
        member _.ReadText() = screenReader id
        member _.IsEndOfFile() = false
        member _.Flush() = ()
        member _.Close() = ()
        member _.Clear() = synchronized (fun () -> clear 0)
        member _.ClearPart(part) = synchronized (fun () -> clear part)
        member _.NewLine() =
            synchronized (fun () ->
                newLine()
                if mirrorToWriter && lineBreaksToWriter then
                    writer "\n")
        member _.SetWindow(width, height, x, y) =
            synchronized (fun () ->
                // The QL makes the column and width even, and takes the border away.
                let even value = if mode.IsQlCompatible then value &&& ~~~1 else value
                outerWindow <- even width, height, even x, y
                hasOwnPlace <- true
                applyBorder 0 None
                setCursor (0, 0)
                resetText())
        member _.GetWindow() = synchronized (fun () -> window)
        member _.SetScroll(distance, part) = synchronized (fun () -> move part 0 distance)
        member _.GetScroll() = 0
        member _.SetWidth(value) = synchronized (fun () -> width <- Some value)
        member _.GetWidth() = synchronized (fun () -> width)
        member _.SetPan(distance, part) =
            synchronized (fun () ->
                move part (if mode.Mode = QlMode8 then distance &&& ~~~1 else distance) 0)
        member _.GetPan() = 0
        member _.SetRecolor(values) =
            synchronized (fun () ->
                let width, height, x, y = window
                buffer.Recolor(x, y, width, height, values)
                recolor <- Some values)
        member _.GetRecolor() = synchronized (fun () -> recolor)
        member _.SetPalette(values) = synchronized (fun () -> palette <- Some values)
        member _.GetPalette() = synchronized (fun () -> palette)
        member _.SetCursor(column, row) = synchronized (fun () -> setCursorCell (column, row))
        member _.GetCursor() =
            synchronized (fun () ->
                startPendingLine()
                cellAt cursor)
        member _.SetCursorPosition(x, y) = synchronized (fun () -> setCursor (x, y))
        member _.GetCursorPosition() =
            synchronized (fun () ->
                startPendingLine()
                cursor)
        member _.SetCursorVisible(value) =
            synchronized (fun () ->
                if value then startPendingLine()
                cursorVisible <- value)
        member _.GetCursorVisible() = synchronized (fun () -> cursorVisible)
        member _.SetCharacterSize(width, height) =
            synchronized (fun () -> setCharacterSize (width, height))
        member _.GetCharacterSize() = synchronized (fun () -> characterSize)
        member _.SetCharacterFonts(font1, font2) =
            synchronized (fun () ->
                let currentFont1, currentFont2 = characterFonts
                characterFonts <-
                    (if font1 = -1 then currentFont1 else font1),
                    (if font2 = -1 then currentFont2 else font2))
        member _.GetCharacterFonts() = synchronized (fun () -> characterFonts)
        member _.SetInk(values: int list) = synchronized (fun () -> ink <- CompositeColor.encode values 7)
        member _.SetPaper(value: int) =
            synchronized (fun () ->
                paper <- value
                strip <- value)
        member _.SetStrip(values: int list) = synchronized (fun () -> strip <- CompositeColor.encode values paper)
        member _.SetBorder(size, color) =
            synchronized (fun () -> applyBorder size color)
    member _.ApplyMode(mode: ScreenModeInfo) =
        synchronized (fun () -> changeMode mode)
    /// Clears the window, as the QL's are when it starts.
    member _.Redraw() = synchronized redraw
    member _.Snapshot() =
        synchronized (fun () ->
            let width, height, x, y = window
            let picture = Array2D.init (max 1 height) (max 1 width) (fun row column -> buffer.GetPixel(x + column, y + row))
            // Where the next character goes, apart from the scroll that it may start.
            let position =
                let _, y = cursor
                if newLineIsPending || lineIsFull() then 0, max y (min (snd (lastPosition())) (y + snd (characterCell())))
                else cursor

            { ChannelId = Some channelNumber
              Title = $"#{channelNumber}"
              Kind = kind
              Window = window
              OuterWindow = outerWindow
              Cursor = cellAt position
              CursorPosition = position
              CursorVisible = cursorVisible
              CharacterSize = characterSize
              Ink = ink
              Paper = paper
              Strip = strip
              BorderSize = borderSize
              BorderColor = borderColor
              Recolor = recolor
              Palette = palette
              Text = text.Snapshot()
              Pixels = picture
              Surface = picture })

type private DefaultFileChannel(id: ChannelId, path: string, mode: FileOpenMode) =
    let sharedStream, reader, writer =
        match mode with
        | OpenForInput ->
            None, Some(new StreamReader(File.Open(path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite))), None
        | OpenForOutput ->
            None, None, Some(new StreamWriter(File.Open(path, FileMode.Create, FileAccess.Write, FileShare.Read)))
        | OpenForAppend ->
            None, None, Some(new StreamWriter(File.Open(path, FileMode.Append, FileAccess.Write, FileShare.Read)))
        | OpenForUpdate ->
            let stream = File.Open(path, FileMode.OpenOrCreate, FileAccess.ReadWrite, FileShare.Read)
            Some stream, Some(new StreamReader(stream)), Some(new StreamWriter(stream))

    interface IChannel with
        member _.Id = id
        member _.Kind = FileChannel
        member _.WriteText text =
            match writer with
            | Some streamWriter ->
                streamWriter.WriteLine(text)
                streamWriter.Flush()
            | None -> ()
        member _.ReadText() =
            match reader with
            | Some streamReader when not streamReader.EndOfStream -> Some(streamReader.ReadLine())
            | _ -> None
        member _.IsEndOfFile() =
            match reader with
            | Some streamReader -> streamReader.EndOfStream
            | None -> false
        member _.Flush() =
            match writer with
            | Some streamWriter -> streamWriter.Flush()
            | None -> ()
        member _.Close() =
            match sharedStream with
            | Some stream ->
                stream.Dispose()
            | None ->
                match reader with
                | Some streamReader -> streamReader.Dispose()
                | None -> ()

                match writer with
                | Some streamWriter -> streamWriter.Dispose()
                | None -> ()

type private DefaultChannelManager(defaultChannels: IChannel list, screenReader: ChannelId -> string option, writer: string -> unit, mirrorScreens: bool, currentMode: unit -> ScreenModeInfo, buffer: ScreenBuffer, gate: obj) as this =
    let channels = Dictionary<ChannelId, IChannel>()
    let fixedChannels = HashSet<ChannelId>()
    let screenChannels = Dictionary<ChannelId, DefaultScreenChannel>()

    do
        for channel in defaultChannels do
            channels[channel.Id] <- channel
            fixedChannels.Add(channel.Id) |> ignore
            match channel with
            | :? DefaultScreenChannel as screenChannel -> screenChannels[channel.Id] <- screenChannel
            | _ -> ()

    let createNamedChannel (requestedId: ChannelId) (name: string) (fileModeOverride: FileOpenMode option) =
        let trimmed = name.Trim()
        let normalized = trimmed.ToUpperInvariant()

        if normalized.StartsWith("CON") then
            match ScreenDeviceStrings.tryParseScreenChannelConfig normalized with
            | Some config ->
                let channel = DefaultScreenChannel(requestedId, ConsoleChannel, screenReader, writer, mirrorScreens, mirrorScreens, currentMode(), Some config, buffer, gate)
                Result.Ok(channel :> IChannel)
            | None ->
                Result.Error(InvalidHostArgument $"Console device string '{name}' is invalid.")
        elif normalized.StartsWith("SCR") then
            match ScreenDeviceStrings.tryParseScreenChannelConfig normalized with
            | Some config ->
                let channel = DefaultScreenChannel(requestedId, ScreenChannel, screenReader, writer, mirrorScreens, mirrorScreens, currentMode(), Some config, buffer, gate)
                Result.Ok(channel :> IChannel)
            | None ->
                Result.Error(InvalidHostArgument $"Screen device string '{name}' is invalid.")
        elif normalized.StartsWith("NUL") then
            Result.Ok(NullChannel(requestedId) :> IChannel)
        elif normalized.StartsWith("PRT") then
            Result.Ok(DefaultPrinterChannel(requestedId, writer) :> IChannel)
        elif Path.IsPathRooted(trimmed) then
            try
                let mode = fileModeOverride |> Option.defaultValue OpenForUpdate
                let channel = DefaultFileChannel(requestedId, trimmed, mode) :> IChannel
                Result.Ok channel
            with
            | ex -> Result.Error(DeviceOpenFailed ex.Message)
        else
            match DevicePaths.tryResolveDirectoryBackedPath normalized with
            | Some fullPath ->
                try
                    let mode = fileModeOverride |> Option.defaultValue OpenForUpdate
                    let channel = DefaultFileChannel(requestedId, fullPath, mode) :> IChannel
                    Result.Ok channel
                with
                | ex -> Result.Error(DeviceOpenFailed ex.Message)
            | None ->
                Result.Error(UnsupportedHostOperation $"Channel '{name}' is not supported by DefaultHost.")

    member _.TryGet(channelId: ChannelId) =
        lock gate (fun () ->
            match channels.TryGetValue channelId with
            | true, channel -> Some channel
            | false, _ -> None)

    member _.Register(channel: IChannel) =
        lock gate (fun () ->
            channels[channel.Id] <- channel
            match channel with
            | :? DefaultScreenChannel as screenChannel -> screenChannels[channel.Id] <- screenChannel
            | _ -> ()
            Result.Ok())

    member _.ApplyMode(mode: ScreenModeInfo) =
        lock gate (fun () ->
            for pair in screenChannels do
                pair.Value.ApplyMode(mode))

    /// The graphics state of a window, if the channel is one.
    member _.TryFindDrawing(channelId: ChannelId) =
        match screenChannels.TryGetValue channelId with
        | true, channel -> Some channel.Drawing
        | false, _ -> None

    member _.ScreenPanes() =
        lock gate (fun () ->
            screenChannels.Values
            |> Seq.map (fun channel -> channel.Snapshot())
            |> Seq.sortBy (fun pane -> pane.ChannelId |> Option.defaultValue Int32.MaxValue)
            |> Seq.toList)

    member _.OpenResolved(requestedId: ChannelId, name: string, fileModeOverride: FileOpenMode option) =
        lock gate (fun () ->
            match channels.TryGetValue requestedId with
            | true, existingChannel ->
                if fixedChannels.Contains(requestedId) then
                    Result.Error(InvalidHostArgument $"Channel #{requestedId} already exists.")
                else
                    createNamedChannel requestedId name fileModeOverride
                    |> Result.bind (fun replacement ->
                        existingChannel.Close()
                        channels[requestedId] <- replacement
                        screenChannels.Remove(requestedId) |> ignore
                        match replacement with
                        | :? DefaultScreenChannel as screenChannel -> screenChannels[requestedId] <- screenChannel
                        | _ -> ()
                        Result.Ok())
            | false, _ ->
                createNamedChannel requestedId name fileModeOverride
                |> Result.bind this.Register)

    interface IChannelManager with
        member _.Open(name: string) =
            lock gate (fun () ->
                let mutable candidate = 3
                while channels.ContainsKey(ChannelId candidate) do
                    candidate <- candidate + 1
                let channelId = ChannelId candidate
                createNamedChannel channelId name None
                |> Result.bind this.Register
                |> Result.map (fun () -> channelId))

        member _.OpenAs(requestedId: ChannelId, name: string) =
            this.OpenResolved(requestedId, name, None)

        member _.Get(channelId: ChannelId) =
            lock gate (fun () ->
                match channels.TryGetValue channelId with
                | true, channel -> Result.Ok channel
                | false, _ -> Result.Error(ChannelNotFound channelId))

        member _.Close(channelId: ChannelId) =
            lock gate (fun () ->
                match channels.TryGetValue channelId with
                | true, channel ->
                    if fixedChannels.Contains(channelId) then
                        Result.Error(InvalidHostArgument $"Channel #{channelId} is a default channel and cannot be closed.")
                    else
                        channel.Close()
                        channels.Remove(channelId) |> ignore
                        screenChannels.Remove(channelId) |> ignore
                        Result.Ok()
                | false, _ -> Result.Error(ChannelNotFound channelId))

/// Draws as the QL's ROM does (QlDrawing), each window with its own ink, FILL, OVER and position.
type private DefaultGraphicsDevice(buffer: ScreenBuffer, gate: obj, defaultDrawing: WindowDrawing, tryFindDrawing: ChannelId -> WindowDrawing option) =
    let mutable window = 512, 256, 0, 0
    let mutable scale = 100.0, 0.0, 0.0
    let mutable drawing = defaultDrawing
    let synchronized action = lock gate action
    let number = QlNumber.ofFloat

    let scaledWindow () : QlDrawing.Window =
        let _, height, _, _ = window
        let size, originX, originY = scale
        { Height = height
          Scale = number size
          OriginX = number originX
          OriginY = number originY
          Aspect = if buffer.Mode.IsQlCompatible then QlDrawing.qlAspect else QlNumber.one
          PixelWidth = if buffer.Mode.Mode = QlMode8 then 2 else 1 }

    /// Draws a figure. While FILL is on, a pixel only marks its row, and each later one fills the
    /// row from the last to itself, so that figures drawn after one another fill what lies between.
    let draw figure =
        let width, height, left, top = window
        let target = scaledWindow ()
        let paint column row columns stippleDown =
            buffer.Paint(left + column, top + row, columns, 1, drawing.Ink, (drawing.Over = -1), 0, stippleDown)
        figure target (fun column rowFromBottom ->
            if rowFromBottom >= 0 && rowFromBottom < height then
                let row = height - 1 - rowFromBottom
                match drawing.FillColumns with
                | Some columns ->
                    match columns.TryGetValue rowFromBottom with
                    | true, previous ->
                        let first, last = max 0 (min previous column), min width (max previous column)
                        paint first row (last - first) 0
                    | false, _ -> ()
                    columns[rowFromBottom] <- column
                | None when column >= 0 && column < width ->
                    // The ROM takes the stipple of single pixels from the row below.
                    paint column row target.PixelWidth 1
                | None -> ())

    let moveTo x y =
        drawing.X <- x
        drawing.Y <- y

    let absolute (x, y) = number x, number y
    let relative (dx, dy) = QlNumber.add drawing.X (number dx), QlNumber.add drawing.Y (number dy)

    let pointAt (x, y) =
        moveTo x y
        draw (fun target plot -> QlDrawing.point target x y plot)

    let lineTo (x, y) =
        let startX, startY = drawing.X, drawing.Y
        moveTo x y
        draw (fun target plot -> QlDrawing.line target startX startY x y plot)

    let ellipseAt (x, y) radius eccentricity angle =
        moveTo x y
        draw (fun target plot -> QlDrawing.ellipse target x y (number radius) (number eccentricity) (number angle) plot)

    let arcTo (x, y) angle =
        let startX, startY = drawing.X, drawing.Y
        moveTo x y
        draw (fun target plot -> QlDrawing.arc target startX startY x y (number angle) plot)

    let pairs values =
        values
        |> List.chunkBySize 2
        |> List.choose (function
            | [ x; y ] -> Some(x, y)
            | _ -> None)

    interface IGraphicsDevice with
        member _.SelectChannel(channelId) =
            synchronized (fun () ->
                drawing <- channelId |> Option.bind tryFindDrawing |> Option.defaultValue defaultDrawing)
        member _.SetDrawingContext(drawingWindow, _pan, scaleContext) =
            synchronized (fun () ->
                window <- drawingWindow
                scale <- scaleContext)
        member _.Plot(x, y) = synchronized (fun () -> pointAt (absolute (x, y)))
        member _.Point(x, y) = synchronized (fun () -> pointAt (absolute (x, y)))
        member _.PointRelative(dx, dy) = synchronized (fun () -> pointAt (relative (dx, dy)))
        member _.MoveTo(x, y) = synchronized (fun () -> absolute (x, y) ||> moveTo)
        member _.MoveRelative(dx, dy) = synchronized (fun () -> relative (dx, dy) ||> moveTo)
        member _.Draw(x, y) = synchronized (fun () -> lineTo (absolute (x, y)))
        member _.Line(x1, y1, x2, y2) =
            synchronized (fun () ->
                absolute (x1, y1) ||> moveTo
                lineTo (absolute (x2, y2)))
        member _.LineRelative(values) =
            synchronized (fun () ->
                for step in pairs values do
                    lineTo (relative step))
        member _.DLine(values) =
            synchronized (fun () ->
                match pairs values with
                | [ point ] -> pointAt (absolute point)
                | first :: rest ->
                    absolute first ||> moveTo
                    for point in rest do
                        lineTo (absolute point)
                | [] -> ())
        member _.Circle(x, y, radius) = synchronized (fun () -> ellipseAt (absolute (x, y)) radius 1.0 0.0)
        member _.CircleRelative(dx, dy, radius) = synchronized (fun () -> ellipseAt (relative (dx, dy)) radius 1.0 0.0)
        member _.Ellipse(x, y, radius, ratio, angle) =
            synchronized (fun () -> ellipseAt (absolute (x, y)) radius ratio angle)
        member _.EllipseRelative(dx, dy, radius, ratio, angle) =
            synchronized (fun () -> ellipseAt (relative (dx, dy)) radius ratio angle)
        member _.Arc(x1, y1, x2, y2, angle) =
            synchronized (fun () ->
                if not (Double.IsNaN x1 || Double.IsNaN y1) then absolute (x1, y1) ||> moveTo
                arcTo (absolute (x2, y2)) angle)
        member _.ArcRelative(dx1, dy1, dx2, dy2, angle) =
            synchronized (fun () ->
                if not (Double.IsNaN dx1 || Double.IsNaN dy1) then relative (dx1, dy1) ||> moveTo
                arcTo (relative (dx2, dy2)) angle)
        member _.Block(width, height, x, y, color) =
            synchronized (fun () ->
                let windowWidth, windowHeight, left, top = window
                let nearest (value: float) = int (Math.Floor(value + 0.5))
                let column value = if buffer.Mode.Mode = QlMode8 then nearest value &&& ~~~1 else nearest value
                // The QL keeps nine bits of a size, so that a block 512 wide draws nothing.
                let size value = if buffer.Mode.IsQlCompatible && value > 0 then value &&& 0x1FF else value
                let x, y, width, height = column x, nearest y, size (column width), size (nearest height)
                let firstColumn, firstRow = max 0 x, max 0 y
                buffer.Paint(
                    left + firstColumn,
                    top + firstRow,
                    min windowWidth (x + width) - firstColumn,
                    min windowHeight (y + height) - firstRow,
                    color,
                    (drawing.Over = -1),
                    0,
                    0))
        member _.SetInk(values: int list) = synchronized (fun () -> drawing.Ink <- CompositeColor.encode values 7)
        member _.SetFill(value: int) =
            synchronized (fun () -> drawing.FillColumns <- if value = 0 then None else Some(Dictionary()))
        member _.SetScale(size, originX, originY) = synchronized (fun () -> scale <- size, originX, originY)
        member _.SetOver(value: int) = synchronized (fun () -> drawing.Over <- value)
        member _.SetUnder(value: int) = synchronized (fun () -> drawing.Under <- value <> 0)
        member _.SetFlash(value: int) = synchronized (fun () -> drawing.Flash <- value <> 0)
        member _.SetPenDown(_value: bool) = ()
        member _.Turn(_angle) = ()
        member _.TurnTo(_angle) = ()
        member _.Clear() =
            synchronized (fun () ->
                let width, height, x, y = window
                buffer.Paint(x, y, width, height, 0, false, 0, 0))

type private DefaultInputDevice(reader: unit -> string option, readKey: unit -> KeyInfo option, keyAvailable: unit -> bool, keyRowState: int -> int, flushInput: unit -> unit) =
    interface IInputDevice with
        member _.ReadLine() = reader ()
        member _.ReadKey() = readKey ()
        member _.KeyAvailable() = keyAvailable ()
        member _.GetKeyRow(row) = keyRowState row
        member _.Flush() =
            flushInput ()
            while keyAvailable () do
                readKey () |> ignore

type private NullSoundDevice() =
    let mutable beepingUntil = DateTime.MinValue

    interface ISoundDevice with
        member _.Beep(_pitch, duration) =
            if duration > 0 then
                beepingUntil <- DateTime.UtcNow.AddMilliseconds(float duration)
            else
                beepingUntil <- DateTime.MinValue
        member _.IsBeeping() =
            DateTime.UtcNow < beepingUntil

type private NullFileSystem() =
    interface IDeviceFileSystem with
        member _.OpenFile(_path, _mode) =
            Result.Error(UnsupportedHostOperation "File channels are not implemented in DefaultHost.")
        member _.OpenFileAs(_channelId, _path, _mode) =
            Result.Error(UnsupportedHostOperation "File channels are not implemented in DefaultHost.")
        member _.ListDirectory(_pathSpec) =
            Result.Error(UnsupportedHostOperation "Directory listing is not implemented in DefaultHost.")
        member _.Exists(_path) = false
        member _.Copy(_sourcePath, _targetPath) =
            Result.Error(UnsupportedHostOperation "File copy is not implemented in DefaultHost.")
        member _.Move(_sourcePath, _targetPath) =
            Result.Error(UnsupportedHostOperation "File move is not implemented in DefaultHost.")
        member _.Delete(_path) =
            Result.Error(UnsupportedHostOperation "File deletion is not implemented in DefaultHost.")

/// consoleWriter, when given, receives the text of every screen and console window as it is
/// written, line breaks included, for a host whose screen is a terminal. Otherwise only #0's text
/// goes to options.WriteLine.
type private DefaultRuntimeHost(options: DefaultHostOptions, consoleWriter: (string -> unit) option) =
    let mutable currentMode = ScreenDefaults.supportedModes[0]
    let screenBuffer = ScreenBuffer(currentMode)
    let screenGate = obj ()
    let memory = Dictionary<int, byte>()
    let qlScreenBaseAddress = 131072
    let qlScreenRowBytes = 128
    let qlScreenHeight = 256
    let qlScreenSize = qlScreenRowBytes * qlScreenHeight
    let screenReader channelId = options.ReadScreenLine channelId
    let screenWriter, mirrorScreens =
        match consoleWriter with
        | Some write -> write, true
        | None -> options.WriteLine, false
    let channel0 = DefaultScreenChannel(ChannelId 0, ChannelKind.ConsoleChannel, screenReader, screenWriter, true, mirrorScreens, currentMode, None, screenBuffer, screenGate)
    let channel1 = DefaultScreenChannel(ChannelId 1, ChannelKind.ScreenChannel, screenReader, screenWriter, mirrorScreens, mirrorScreens, currentMode, None, screenBuffer, screenGate)
    let channel2 = DefaultScreenChannel(ChannelId 2, ChannelKind.ScreenChannel, screenReader, screenWriter, mirrorScreens, mirrorScreens, currentMode, None, screenBuffer, screenGate)
    let channelManager =
        [ channel0 :> IChannel
          channel1 :> IChannel
          channel2 :> IChannel ]
        |> fun defaults -> DefaultChannelManager(defaults, screenReader, screenWriter, mirrorScreens, (fun () -> currentMode), screenBuffer, screenGate)
    do for channel in [ channel0; channel1; channel2 ] do channel.Redraw()

    let graphics = DefaultGraphicsDevice(screenBuffer, screenGate, channel1.Drawing, channelManager.TryFindDrawing) :> IGraphicsDevice
    let input = DefaultInputDevice(options.ReadLine, options.ReadKey, options.KeyAvailable, options.KeyRowState, options.FlushInput) :> IInputDevice
    let sound = NullSoundDevice() :> ISoundDevice
    /// The screen's row, the first of its columns and the bit plane that a byte of the QL's screen
    /// memory holds, in modes 4 and 8: the even byte of a word has the green bits of eight columns.
    let tryMapScreenAddress address =
        let offset = address - qlScreenBaseAddress
        if (currentMode.Mode = QlMode4 || currentMode.Mode = QlMode8) && offset >= 0 && offset < qlScreenSize then
            let byteInRow = offset % qlScreenRowBytes
            Some(offset / qlScreenRowBytes, byteInRow / 2 * 8, byteInRow % 2 = 0)
        else
            None
    /// The colour that one of a screen byte's bits stands for, bit 7 being bit 0 here. In mode 8
    /// each second bit belongs to the pixel before it: flash beside green, blue beside red.
    let screenBitColor isGreenByte bit =
        match isGreenByte, currentMode.Mode = QlMode8 && bit % 2 = 1 with
        | true, false -> 4
        | true, true -> CompositeColor.flashBit
        | false, false -> 2
        | false, true -> 1
    let readScreenByte (row, column, isGreenByte) =
        let pixel bit =
            if currentMode.Mode = QlMode8 then
                let first = column + (bit &&& ~~~1)
                screenBuffer.GetPixel(first, row) ||| screenBuffer.GetPixel(first + 1, row)
            else
                screenBuffer.GetPixel(column + bit, row)
        [ 0 .. 7 ]
        |> List.sumBy (fun bit -> if pixel bit &&& screenBitColor isGreenByte bit <> 0 then 1 <<< (7 - bit) else 0)
        |> byte
    let writeScreenByte (row, column, isGreenByte) (value: byte) =
        let green = if isGreenByte then value else readScreenByte (row, column, true)
        let red = if isGreenByte then readScreenByte (row, column, false) else value
        let colorOf (data: byte) isGreen bit = if int data &&& (1 <<< (7 - bit)) <> 0 then screenBitColor isGreen bit else 0
        for bit in 0 .. 7 do
            if currentMode.Mode = QlMode8 then
                let first = bit &&& ~~~1
                let color = [ first; first + 1 ] |> List.sumBy (fun bit -> colorOf green true bit ||| colorOf red false bit)
                screenBuffer.SetPixel(column + bit, row, color)
            else
                // Green and red together are white.
                let color = colorOf green true bit ||| colorOf red false bit
                screenBuffer.SetPixel(column + bit, row, (if color = 6 then 7 else color))
    let tryReadByte address =
        if address < 0 then
            Result.Error(InvalidHostArgument $"Memory address {address} is invalid.")
        else
            match tryMapScreenAddress address with
            | Some place ->
                lock screenGate (fun () -> Result.Ok(readScreenByte place))
            | None ->
                match memory.TryGetValue address with
                | true, value -> Result.Ok value
                | false, _ -> Result.Ok 0uy
    let writeByte address value =
        if address < 0 then
            Result.Error(InvalidHostArgument $"Memory address {address} is invalid.")
        else
            match tryMapScreenAddress address with
            | Some place ->
                lock screenGate (fun () -> writeScreenByte place value)
                Result.Ok()
            | None ->
                memory[address] <- value
                Result.Ok()
    let peekWord address =
        tryReadByte address
        |> Result.bind (fun b0 ->
            tryReadByte (address + 1)
            |> Result.map (fun b1 -> (int b0 <<< 8) ||| int b1))
    let peekLong address =
        tryReadByte address
        |> Result.bind (fun b0 ->
            tryReadByte (address + 1)
            |> Result.bind (fun b1 ->
                tryReadByte (address + 2)
                |> Result.bind (fun b2 ->
                    tryReadByte (address + 3)
                    |> Result.map (fun b3 -> (int b0 <<< 24) ||| (int b1 <<< 16) ||| (int b2 <<< 8) ||| int b3))))
    let pokeWord address value =
        writeByte address (byte ((value >>> 8) &&& 0xFF))
        |> Result.bind (fun () -> writeByte (address + 1) (byte (value &&& 0xFF)))
    let pokeLong address value =
        writeByte address (byte ((value >>> 24) &&& 0xFF))
        |> Result.bind (fun () -> writeByte (address + 1) (byte ((value >>> 16) &&& 0xFF)))
        |> Result.bind (fun () -> writeByte (address + 2) (byte ((value >>> 8) &&& 0xFF)))
        |> Result.bind (fun () -> writeByte (address + 3) (byte (value &&& 0xFF)))
    let files =
        { new IDeviceFileSystem with
            member _.OpenFile(_path, _mode) =
                Result.Error(UnsupportedHostOperation "DefaultHost requires an explicit channel id for file open.")
            member _.OpenFileAs(channelId, path, mode) =
                let trimmed = path.Trim()
                let looksLikeDevice =
                    trimmed.Contains("_") && not (trimmed.Contains(Path.DirectorySeparatorChar) || trimmed.Contains(Path.AltDirectorySeparatorChar) || Path.IsPathRooted(trimmed))

                if looksLikeDevice then
                    channelManager.OpenResolved(channelId, trimmed, Some mode)
                else
                    match channelManager.TryGet channelId with
                    | Some _ -> Result.Error(InvalidHostArgument $"Channel #{channelId} already exists.")
                    | None ->
                        try
                            let fullPath = Path.GetFullPath(path)
                            let channel = DefaultFileChannel(channelId, fullPath, mode) :> IChannel
                            channelManager.Register(channel)
                        with
                        | ex -> Result.Error(DeviceOpenFailed ex.Message)
            member _.ListDirectory(pathSpec) =
                DevicePaths.listDirectoryEntries pathSpec
            member _.Exists(path) =
                match DevicePaths.resolveFilePath path with
                | Result.Ok resolvedPath -> File.Exists(resolvedPath)
                | Result.Error _ -> false
            member _.Copy(sourcePath, targetPath) =
                DevicePaths.resolveFilePath sourcePath
                |> Result.bind (fun resolvedSource ->
                    DevicePaths.resolveFilePath targetPath
                    |> Result.bind (fun resolvedTarget ->
                        try
                            let targetDirectory = Path.GetDirectoryName(resolvedTarget)
                            if not (String.IsNullOrWhiteSpace targetDirectory) then
                                Directory.CreateDirectory(targetDirectory) |> ignore
                            File.Copy(resolvedSource, resolvedTarget, true)
                            Result.Ok()
                        with
                        | ex -> Result.Error(DeviceOpenFailed ex.Message)))
            member _.Move(sourcePath, targetPath) =
                DevicePaths.resolveFilePath sourcePath
                |> Result.bind (fun resolvedSource ->
                    DevicePaths.resolveFilePath targetPath
                    |> Result.bind (fun resolvedTarget ->
                        try
                            let targetDirectory = Path.GetDirectoryName(resolvedTarget)
                            if not (String.IsNullOrWhiteSpace targetDirectory) then
                                Directory.CreateDirectory(targetDirectory) |> ignore
                            if File.Exists(resolvedTarget) then
                                File.Delete(resolvedTarget)
                            File.Move(resolvedSource, resolvedTarget)
                            Result.Ok()
                        with
                        | ex -> Result.Error(DeviceOpenFailed ex.Message)))
            member _.Delete(path) =
                DevicePaths.resolveFilePath path
                |> Result.bind (fun resolvedPath ->
                    try
                        File.Delete(resolvedPath)
                        Result.Ok()
                    with
                    | ex -> Result.Error(DeviceOpenFailed ex.Message)) }
    let environment =
        { new IEnvironmentProvider with
            member _.GetVariable(name) =
                let normalized = name.Trim().ToUpperInvariant()
                let tryNames names =
                    names
                    |> List.tryPick (fun candidate -> System.Environment.GetEnvironmentVariable(candidate) |> Option.ofObj)

                match normalized with
                | "PROG_USE" -> Some(Directory.GetCurrentDirectory())
                | "HOME" -> tryNames [ "HOME"; "USERPROFILE" ]
                | "TMPDIR"
                | "TEMP_USE" -> tryNames [ normalized; "TEMP"; "TMP" ]
                | "USER" -> tryNames [ "USER"; "USERNAME" ]
                | _ ->
                    match System.Environment.GetEnvironmentVariable(name) |> Option.ofObj with
                    | Some value -> Some value
                    | None -> tryNames [ normalized ] }
    let memoryDevice =
        { new IMemoryDevice with
            member _.Peek8(address) =
                tryReadByte address |> Result.map int
            member _.Peek16(address) =
                peekWord address
            member _.Peek32(address) =
                peekLong address
            member _.Poke8(address, value) =
                writeByte address (byte (value &&& 0xFF))
            member _.Poke16(address, value) =
                pokeWord address value
            member _.Poke32(address, value) =
                pokeLong address value }

    member _.DisplaySurface =
        { new IDisplaySurface with
            member _.GetSnapshot() =
                lock screenGate (fun () ->
                    { Mode = currentMode
                      Picture = screenBuffer.Snapshot()
                      Panes = channelManager.ScreenPanes() }) }

    interface IRuntimeHost with
        member _.Channels = channelManager :> IChannelManager
        member _.Screen =
            { new IScreenDevice with
                member _.Clear() = (channel1 :> IScreenChannel).Clear()
                member _.ClearPart(part) = (channel1 :> IScreenChannel).ClearPart(part)
                member _.NewLine() = (channel1 :> IScreenChannel).NewLine()
                member _.SetWindow(width, height, x, y) = (channel1 :> IScreenChannel).SetWindow(width, height, x, y)
                member _.GetWindow() = (channel1 :> IScreenChannel).GetWindow()
                member _.SetScroll(distance, part) = (channel1 :> IScreenChannel).SetScroll(distance, part)
                member _.GetScroll() = (channel1 :> IScreenChannel).GetScroll()
                member _.SetWidth(value) = (channel1 :> IScreenChannel).SetWidth(value)
                member _.GetWidth() = (channel1 :> IScreenChannel).GetWidth()
                member _.SetPan(distance, part) = (channel1 :> IScreenChannel).SetPan(distance, part)
                member _.GetPan() = (channel1 :> IScreenChannel).GetPan()
                member _.SetRecolor(values) = (channel1 :> IScreenChannel).SetRecolor(values)
                member _.GetRecolor() = (channel1 :> IScreenChannel).GetRecolor()
                member _.SetPalette(values) = (channel1 :> IScreenChannel).SetPalette(values)
                member _.GetPalette() = (channel1 :> IScreenChannel).GetPalette()
                member _.SetCursor(x, y) = (channel1 :> IScreenChannel).SetCursor(x, y)
                member _.GetCursor() = (channel1 :> IScreenChannel).GetCursor()
                member _.SetCursorVisible(value) = (channel1 :> IScreenChannel).SetCursorVisible(value)
                member _.GetCursorVisible() = (channel1 :> IScreenChannel).GetCursorVisible()
                member _.SetCharacterSize(width, height) = (channel1 :> IScreenChannel).SetCharacterSize(width, height)
                member _.GetCharacterSize() = (channel1 :> IScreenChannel).GetCharacterSize()
                member _.SetCursorPosition(x, y) = (channel1 :> IScreenChannel).SetCursorPosition(x, y)
                member _.GetCursorPosition() = (channel1 :> IScreenChannel).GetCursorPosition()
                member _.SetCharacterFonts(font1, font2) = (channel1 :> IScreenChannel).SetCharacterFonts(font1, font2)
                member _.GetCharacterFonts() = (channel1 :> IScreenChannel).GetCharacterFonts()
                member _.WriteText(text) = (channel1 :> IScreenChannel).WriteText(text)
                member _.SetInk(values) = (channel1 :> IScreenChannel).SetInk(values)
                member _.SetPaper(value) = (channel1 :> IScreenChannel).SetPaper(value)
                member _.SetStrip(values) = (channel1 :> IScreenChannel).SetStrip(values)
                member _.SetBorder(size, color) = (channel1 :> IScreenChannel).SetBorder(size, color)
                member _.GetSupportedModes() = ScreenDefaults.supportedModes
                member _.GetMode() = currentMode
                member _.SetMode(requestedMode) =
                    match ScreenDefaults.supportedModes |> List.tryFind (fun candidate -> candidate.Mode = requestedMode) with
                    | Some selected ->
                        currentMode <- selected
                        screenBuffer.Resize(selected)
                        channelManager.ApplyMode(currentMode)
                        Result.Ok()
                    | None ->
                        Result.Error(UnsupportedHostOperation $"Screen mode '{requestedMode}' is not supported by DefaultHost.") }
        member _.Graphics = graphics
        member _.Input = input
        member _.Sound = sound
        member _.Files = files
        member _.Environment = environment
        member _.Memory = memoryDevice

module DefaultHost =
    let create options : IRuntimeHost =
        DefaultRuntimeHost(options, None) :> IRuntimeHost

    /// A host for a terminal: the text of every window goes to write as it is printed, so PRINT
    /// to #1 or #2 shows as well as #0. Graphics, colours and cursor positions are not shown.
    let createConsole options (write: string -> unit) : IRuntimeHost =
        DefaultRuntimeHost(options, Some write) :> IRuntimeHost

    let createWithDisplay options : IRuntimeHost * IDisplaySurface =
        let host = DefaultRuntimeHost(options, None)
        (host :> IRuntimeHost), host.DisplaySurface
