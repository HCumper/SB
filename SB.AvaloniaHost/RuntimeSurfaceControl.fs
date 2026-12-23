namespace SBAvaloniaHost

open System
open System.Runtime.InteropServices
open Avalonia
open Avalonia.Controls
open Avalonia.Media
open Avalonia.Media.Imaging
open Avalonia.Platform
open SBDisplay
open SBRuntime

type RuntimeSurfaceControl() as this =
    inherit Control()

    static let flashBit = 0x01000000

    static let qlPalette =
        [| Color.Parse("#000000")
           Color.Parse("#0000FF")
           Color.Parse("#FF0000")
           Color.Parse("#FF00FF")
           Color.Parse("#00FF00")
           Color.Parse("#00FFFF")
           Color.Parse("#FFFF00")
           Color.Parse("#FFFFFF") |]

    let legalQlColor (mode: ScreenMode) color =
        let normalized = abs color % 8
        match mode with
        | QlMode4
        | ExtendedMode 512 ->
            match normalized with
            | 0
            | 1 -> 0
            | 2
            | 3 -> 2
            | 4
            | 5 -> 4
            | _ -> 7
        | _ ->
            normalized

    let colorFor mode palette color =
        let color = legalQlColor mode color
        let mapped = palette |> Option.bind (List.tryItem color) |> Option.defaultValue color
        qlPalette[legalQlColor mode mapped]

    let isFlashVisible () =
        let phase = DateTime.UtcNow.Ticks / TimeSpan.TicksPerMillisecond / 300L
        phase % 2L = 0L

    do
        RenderOptions.SetBitmapInterpolationMode(this, BitmapInterpolationMode.None)

    member val DisplaySurface: IDisplaySurface option = None with get, set

    member this.AttachDisplaySurface(surface: IDisplaySurface) =
        this.DisplaySurface <- Some surface
        this.InvalidateVisual()

    override this.Render(context: DrawingContext) =
        base.Render(context)

        let bounds = Rect(0.0, 0.0, this.Bounds.Width, this.Bounds.Height)
        let background = SolidColorBrush(Color.Parse("#10151B"))

        context.FillRectangle(background, bounds)

        match this.DisplaySurface with
        | None ->
            ()
        | Some surface ->
            let snapshot = surface.GetSnapshot()
            let drawArea = bounds
            let modeWidth = max 1 snapshot.Mode.Width
            let modeHeight = max 1 snapshot.Mode.Height
            let rawScale = min (drawArea.Width / float modeWidth) (drawArea.Height / float modeHeight)
            let scale = max 1.0 (Math.Floor rawScale)
            let screenWidth = float modeWidth * scale
            let screenHeight = float modeHeight * scale
            let screenOriginX = Math.Floor(drawArea.X + ((drawArea.Width - screenWidth) / 2.0))
            let screenOriginY = Math.Floor(drawArea.Y + ((drawArea.Height - screenHeight) / 2.0))
            // The host draws text, borders and graphics in one picture, as the QL does, so that the
            // window shows what PEEK reads. PALETTE changes how a window's part of it looks.
            let picture = snapshot.Picture
            let height, width = Array2D.length1 picture, Array2D.length2 picture
            let showsFlash = isFlashVisible ()
            let colorsFor palette = Array.init 8 (colorFor snapshot.Mode.Mode palette)
            let shown = Array2D.create height width (colorsFor None)
            for pane in snapshot.Panes do
                if pane.Palette.IsSome then
                    let colors = colorsFor pane.Palette
                    let paneWidth, paneHeight, x, y = pane.Window
                    for row in max 0 y .. min height (y + paneHeight) - 1 do
                        for column in max 0 x .. min width (x + paneWidth) - 1 do
                            shown[row, column] <- colors

            use bitmap =
                new WriteableBitmap(PixelSize(width, height), Vector(96.0, 96.0), PixelFormat.Bgra8888, AlphaFormat.Opaque)
            use framebuffer = bitmap.Lock()
            let bytes = Array.zeroCreate<byte> (framebuffer.RowBytes * height)
            for row in 0 .. height - 1 do
                for column in 0 .. width - 1 do
                    let pixel = picture[row, column]
                    let isHidden = pixel &&& flashBit <> 0 && not showsFlash
                    let color = if isHidden then qlPalette[0] else shown[row, column][pixel &&& 7]
                    let offset = row * framebuffer.RowBytes + column * 4
                    bytes[offset] <- color.B
                    bytes[offset + 1] <- color.G
                    bytes[offset + 2] <- color.R
                    bytes[offset + 3] <- color.A
            Marshal.Copy(bytes, 0, framebuffer.Address, bytes.Length)
            context.DrawImage(bitmap, Rect(0.0, 0.0, float width, float height), Rect(screenOriginX, screenOriginY, screenWidth, screenHeight))

            for pane in snapshot.Panes do
                if pane.CursorVisible then
                    let _, _, x, y = pane.Window
                    let left, top = pane.CursorPosition
                    let advance, cellHeight = TextCells.size snapshot.Mode pane.CharacterSize
                    let caretHeight = max 2.0 (scale * 2.0)
                    let caret =
                        Rect(
                            screenOriginX + float (x + left) * scale,
                            screenOriginY + float (y + top + cellHeight) * scale - caretHeight,
                            float advance * scale,
                            caretHeight)
                    context.FillRectangle(SolidColorBrush(qlPalette[7]), caret)
