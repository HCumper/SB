namespace SBRuntime

// Host abstraction interfaces for channels, screen, graphics, input, sound, and files.

type ChannelId = ChannelId of int

type ChannelKind =
    | ConsoleChannel
    | ScreenChannel
    | FileChannel
    | PrinterChannel
    | PipeChannel
    | NamedChannel of string

type FileOpenMode =
    | OpenForInput
    | OpenForOutput
    | OpenForAppend
    | OpenForUpdate

type ScreenMode =
    | QlMode4
    | QlMode8
    | ExtendedMode of int

type ScreenModeInfo = {
    Mode: ScreenMode
    Width: int
    Height: int
    Colors: int option
    Name: string
    IsQlCompatible: bool
    BaseTextCellWidth: int
    BaseTextCellHeight: int
    DefaultCharacterSize: int * int
}

module TextCells =
    /// Pixels from one character to the next, across and down, at a character size (CSIZE).
    let size (mode: ScreenModeInfo) (characterSize: int * int) =
        let widthSize, heightSize = characterSize
        if mode.IsQlCompatible then
            // Mode 8 has no characters narrower than 12.
            let widthSize = if mode.Mode = QlMode8 then widthSize ||| 2 else widthSize
            [| 6; 8; 12; 16 |][widthSize &&& 3], (if heightSize &&& 1 = 1 then 20 else 10)
        else
            let width = mode.BaseTextCellWidth * max 1 (widthSize + 1)
            max 1 (width - max 4 ((2 * width) / 3)), mode.BaseTextCellHeight * max 1 (heightSize + 1)

type KeyInfo = {
    KeyCode: int
    Character: char option
    Shift: bool
    Control: bool
}

/// The codes that INKEY$ gives on the QL for ENTER and the cursor keys.
module QlKeys =
    [<Literal>]
    let Enter = 10
    [<Literal>]
    let Left = 192
    [<Literal>]
    let Right = 200
    [<Literal>]
    let Up = 208
    [<Literal>]
    let Down = 216

    let ofConsoleKey (key: System.ConsoleKeyInfo) =
        match key.Key with
        | System.ConsoleKey.LeftArrow -> Left
        | System.ConsoleKey.RightArrow -> Right
        | System.ConsoleKey.UpArrow -> Up
        | System.ConsoleKey.DownArrow -> Down
        | _ when key.KeyChar = '\r' -> Enter
        | _ -> int key.KeyChar

type RuntimeHostError =
    /// An error of SuperBASIC's: a file that is not there, or is in use.
    | SuperBasicFailure of SuperBasicError
    | ChannelNotFound of ChannelId
    | DeviceOpenFailed of string
    | UnsupportedHostOperation of string
    | InvalidHostArgument of string

type IChannel =
    abstract Id: ChannelId
    abstract Kind: ChannelKind
    abstract WriteText: string -> unit
    abstract ReadText: unit -> string option
    abstract IsEndOfFile: unit -> bool
    abstract Flush: unit -> unit
    abstract Close: unit -> unit

type IScreenChannel =
    inherit IChannel
    abstract Clear: unit -> unit
    /// Clears a part of the window: 1 above the cursor's line, 2 below it, 3 that line, 4 the line from the cursor on.
    abstract ClearPart: int -> unit
    abstract NewLine: unit -> unit
    abstract SetWindow: int * int * int * int -> unit
    abstract GetWindow: unit -> int * int * int * int
    /// Moves the window's picture down by a number of pixels: all of it (0), or the lines above (1) or below (2) the cursor's.
    abstract SetScroll: distance: int * part: int -> unit
    abstract GetScroll: unit -> int
    abstract SetWidth: int -> unit
    abstract GetWidth: unit -> int option
    /// Moves the window's picture right by a number of pixels: all of it (0), the cursor's line (3), or that line from the cursor on (4).
    abstract SetPan: distance: int * part: int -> unit
    abstract GetPan: unit -> int
    abstract SetRecolor: int list -> unit
    abstract GetRecolor: unit -> int list option
    abstract SetPalette: int list -> unit
    abstract GetPalette: unit -> int list option
    /// The cursor's column and row, in characters.
    abstract SetCursor: int * int -> unit
    abstract GetCursor: unit -> int * int
    /// The cursor's place in the window, in pixels.
    abstract SetCursorPosition: x: int * y: int -> unit
    abstract GetCursorPosition: unit -> int * int
    abstract SetCursorVisible: bool -> unit
    abstract GetCursorVisible: unit -> bool
    abstract SetCharacterSize: int * int -> unit
    abstract GetCharacterSize: unit -> int * int
    abstract SetCharacterFonts: int * int -> unit
    abstract GetCharacterFonts: unit -> int * int
    abstract SetInk: int list -> unit
    abstract SetPaper: int -> unit
    abstract SetStrip: int list -> unit
    abstract SetBorder: int * int option -> unit

type IChannelManager =
    abstract Open: string -> Result<ChannelId, RuntimeHostError>
    abstract OpenAs: ChannelId * string -> Result<unit, RuntimeHostError>
    abstract Get: ChannelId -> Result<IChannel, RuntimeHostError>
    abstract Close: ChannelId -> Result<unit, RuntimeHostError>

type IScreenDevice =
    abstract Clear: unit -> unit
    /// Clears a part of the window: 1 above the cursor's line, 2 below it, 3 that line, 4 the line from the cursor on.
    abstract ClearPart: int -> unit
    abstract NewLine: unit -> unit
    abstract SetWindow: int * int * int * int -> unit
    abstract GetWindow: unit -> int * int * int * int
    /// Moves the window's picture down by a number of pixels: all of it (0), or the lines above (1) or below (2) the cursor's.
    abstract SetScroll: distance: int * part: int -> unit
    abstract GetScroll: unit -> int
    abstract SetWidth: int -> unit
    abstract GetWidth: unit -> int option
    /// Moves the window's picture right by a number of pixels: all of it (0), the cursor's line (3), or that line from the cursor on (4).
    abstract SetPan: distance: int * part: int -> unit
    abstract GetPan: unit -> int
    abstract SetRecolor: int list -> unit
    abstract GetRecolor: unit -> int list option
    abstract SetPalette: int list -> unit
    abstract GetPalette: unit -> int list option
    /// The cursor's column and row, in characters.
    abstract SetCursor: int * int -> unit
    abstract GetCursor: unit -> int * int
    /// The cursor's place in the window, in pixels.
    abstract SetCursorPosition: x: int * y: int -> unit
    abstract GetCursorPosition: unit -> int * int
    abstract SetCursorVisible: bool -> unit
    abstract GetCursorVisible: unit -> bool
    abstract SetCharacterSize: int * int -> unit
    abstract GetCharacterSize: unit -> int * int
    abstract SetCharacterFonts: int * int -> unit
    abstract GetCharacterFonts: unit -> int * int
    abstract WriteText: string -> unit
    abstract SetInk: int list -> unit
    abstract SetPaper: int -> unit
    abstract SetStrip: int list -> unit
    abstract SetBorder: int * int option -> unit
    abstract GetSupportedModes: unit -> ScreenModeInfo list
    abstract GetMode: unit -> ScreenModeInfo
    abstract SetMode: ScreenMode -> Result<unit, RuntimeHostError>

type IGraphicsDevice =
    /// Chooses the window whose ink, FILL, OVER, UNDER, FLASH and position the other members use.
    abstract SelectChannel: ChannelId option -> unit
    abstract SetDrawingContext: (int * int * int * int) * int * (double * double * double) -> unit
    abstract Plot: double * double -> unit
    abstract Point: double * double -> unit
    abstract PointRelative: double * double -> unit
    abstract MoveTo: double * double -> unit
    abstract MoveRelative: double * double -> unit
    abstract Draw: double * double -> unit
    abstract Line: double * double * double * double -> unit
    abstract LineRelative: double list -> unit
    abstract DLine: double list -> unit
    abstract Circle: double * double * double -> unit
    abstract CircleRelative: double * double * double -> unit
    abstract Ellipse: double * double * double * double * double -> unit
    abstract EllipseRelative: double * double * double * double * double -> unit
    abstract Arc: double * double * double * double * double -> unit
    abstract ArcRelative: double * double * double * double * double -> unit
    abstract Block: double * double * double * double * int -> unit
    abstract SetInk: int list -> unit
    abstract SetFill: int -> unit
    abstract SetScale: double * double * double -> unit
    abstract SetOver: int -> unit
    abstract SetUnder: int -> unit
    abstract SetFlash: int -> unit
    abstract SetPenDown: bool -> unit
    abstract Turn: double -> unit
    abstract TurnTo: double -> unit
    abstract Clear: unit -> unit

type IInputDevice =
    abstract ReadLine: unit -> string option
    abstract ReadKey: unit -> KeyInfo option
    abstract KeyAvailable: unit -> bool
    abstract GetKeyRow: int -> int
    abstract Flush: unit -> unit

type ISoundDevice =
    /// Starts a sound of a pitch as BEEP counts it, for so many milliseconds. None stops the sound.
    abstract Beep: int * int -> unit
    abstract IsBeeping: unit -> bool

type IDeviceFileSystem =
    abstract OpenFile: string * FileOpenMode -> Result<ChannelId, RuntimeHostError>
    abstract OpenFileAs: ChannelId * string * FileOpenMode -> Result<unit, RuntimeHostError>
    abstract ListDirectory: string option -> Result<string list, RuntimeHostError>
    abstract Exists: string -> bool
    abstract Copy: string * string -> Result<unit, RuntimeHostError>
    abstract Move: string * string -> Result<unit, RuntimeHostError>
    abstract Delete: string -> Result<unit, RuntimeHostError>

type IEnvironmentProvider =
    abstract GetVariable: string -> string option

type IMemoryDevice =
    abstract Peek8: int -> Result<int, RuntimeHostError>
    abstract Peek16: int -> Result<int, RuntimeHostError>
    abstract Peek32: int -> Result<int, RuntimeHostError>
    abstract Poke8: int * int -> Result<unit, RuntimeHostError>
    abstract Poke16: int * int -> Result<unit, RuntimeHostError>
    abstract Poke32: int * int -> Result<unit, RuntimeHostError>

type ScreenTextCell = {
    Character: char
    CodePoint: int
    Ink: int
    Paper: int
    Strip: int
    HasBackground: bool
}

type ScreenPaneSnapshot = {
    ChannelId: int option
    Title: string
    Kind: ChannelKind
    Window: int * int * int * int
    OuterWindow: int * int * int * int
    /// The cursor's column and row, in characters, and its place in the window in pixels.
    Cursor: int * int
    CursorPosition: int * int
    CursorVisible: bool
    CharacterSize: int * int
    Ink: int
    Paper: int
    Strip: int
    BorderSize: int
    BorderColor: int option
    Recolor: int list option
    Palette: int list option
    Text: ScreenTextCell[,]
    Pixels: int[,]
    Surface: int[,]
}

type ScreenDisplaySnapshot = {
    Mode: ScreenModeInfo
    /// The whole screen, by row and column. Each pane's picture is a part of it.
    Picture: int[,]
    Panes: ScreenPaneSnapshot list
}

type IDisplaySurface =
    abstract GetSnapshot: unit -> ScreenDisplaySnapshot

type IRuntimeHost =
    abstract Channels: IChannelManager
    abstract Screen: IScreenDevice
    abstract Graphics: IGraphicsDevice
    abstract Input: IInputDevice
    abstract Sound: ISoundDevice
    abstract Files: IDeviceFileSystem
    abstract Environment: IEnvironmentProvider
    abstract Memory: IMemoryDevice
