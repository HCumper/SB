namespace SBRuntime

open System

/// Raised by QL arithmetic whose result does not fit; the QL draws nothing then.
exception QlOverflow

/// A number as the QL holds it: Mantissa / 2^31 * 2^(Exponent - $800), with the mantissa
/// normalised. Which pixel a point falls on depends on how the QL rounds these.
[<Struct>]
type QlNumber = { Exponent: int; Mantissa: int }

/// The arithmetic of the QL's ROM (JS), rounding included.
module QlNumber =
    let private make exponent mantissa = { Exponent = exponent; Mantissa = mantissa }

    let zero = make 0 0
    let half = make 0x800 0x40000000
    let one = make 0x801 0x40000000
    let two = make 0x802 0x40000000
    let four = make 0x803 0x40000000
    let sixteen = make 0x805 0x40000000
    let pi = make 0x802 0x6487ED51
    let halfPi = make 0x801 0x6487ED51

    let private checkedExponent exponent =
        if exponent &&& 0x1000 <> 0 then raise QlOverflow
        exponent

    /// rounding is what an earlier shift added to or took from the mantissa: doubling it back
    /// recovers that bit.
    let private normalise exponent mantissa rounding =
        let fits (value: int64) = value = int64 (int32 value)
        if mantissa = 0 then zero
        else
            let doubled = int64 mantissa * 2L
            if not (fits doubled) then make exponent mantissa
            else
                let recovered = doubled - int64 rounding
                let mutable value = int (if fits recovered then recovered else doubled)
                let mutable power = exponent - 1
                let mutable shift = 16
                while shift > 0 && power >= 0 do
                    let shifted = int64 value <<< shift
                    if fits shifted then
                        value <- int shifted
                        power <- power - shift
                    if power >= 0 then shift <- shift >>> 1
                if power < 0 then make 0 (value >>> min 31 -power) else make power value

    let private shiftRounding mantissa count =
        if count = 0 then struct (mantissa, 0)
        else
            let shifted = mantissa >>> count
            if (mantissa >>> (count - 1)) &&& 1 = 0 then struct (shifted, 0)
            elif count = 1 && shifted &&& 1 = 0 then struct (shifted, -1)
            else struct (shifted + 1, 1)

    let add left right =
        let difference = left.Exponent - right.Exponent
        let larger, smaller = if difference >= 0 then left, right else right, left
        if abs difference >= 32 then larger
        else
            let struct (shifted, rounding) = shiftRounding smaller.Mantissa (abs difference)
            let sum = int64 shifted + int64 larger.Mantissa
            if sum <> int64 (int32 sum) then
                make (checkedExponent (larger.Exponent + 1)) (int (sum >>> 1))
            else
                normalise larger.Exponent (int sum) rounding

    let negate value =
        match value.Mantissa with
        | Int32.MinValue ->
            if (value.Exponent + 1) &&& 0x1000 <> 0 then make value.Exponent Int32.MaxValue
            else make (value.Exponent + 1) 0x40000000
        | 0x40000000 when value.Exponent > 0 -> make (value.Exponent - 1) Int32.MinValue
        | mantissa -> make value.Exponent -mantissa

    let abs value = if value.Mantissa < 0 then negate value else value

    let subtract left right = add left (negate right)

    let multiply left right =
        if left.Mantissa = 0 || right.Mantissa = 0 then zero
        else
            let a, b = abs left, abs right
            let product = (uint64 a.Mantissa <<< 1) * (uint64 b.Mantissa <<< 1)
            let high = uint32 (product >>> 32)
            let exponent = a.Exponent + b.Exponent - 0x800
            let result =
                if exponent < 0 then zero
                elif high >= 0x80000000u then make (checkedExponent exponent) (int ((high >>> 1) + (high &&& 1u)))
                elif exponent = 0 then zero
                else
                    let rounded = high + (uint32 (product >>> 31) &&& 1u)
                    if rounded >= 0x80000000u then make (checkedExponent exponent) (int (rounded >>> 1))
                    else make (checkedExponent (exponent - 1)) (int rounded)
            if (left.Mantissa < 0) <> (right.Mantissa < 0) then negate result else result

    let divide left right =
        if right.Mantissa = 0 then raise QlOverflow
        elif left.Mantissa = 0 then left
        else
            let a, b = abs left, abs right
            let exponent = a.Exponent + 0x800 - b.Exponent
            let result =
                if exponent < 0 then zero
                else
                    checkedExponent exponent |> ignore
                    let dividend, divisor = uint64 a.Mantissa <<< 31, uint64 b.Mantissa
                    let quotient, remainder = uint32 (dividend / divisor), dividend % divisor
                    let halved value = make (exponent + 1) (int ((value >>> 1) + (value &&& 1u)))
                    if quotient >= 0x80000000u then halved quotient
                    elif remainder * 2UL >= divisor && remainder <> 0UL then
                        if quotient + 1u >= 0x80000000u then halved (quotient + 1u) else make exponent (int (quotient + 1u))
                    else make exponent (int quotient)
            if (left.Mantissa < 0) <> (right.Mantissa < 0) then negate result else result

    let private timesTwoTo power value = { value with Exponent = value.Exponent + power }

    let ofInt (value: int) = normalise 0x81F value 0

    /// The nearest QL number, which is what the QL would hold for the same constant or result.
    let ofFloat (value: float) =
        if value = 0.0 || not (Double.IsFinite value) then zero
        else
            let power = Math.ILogB(Math.Abs value) + 1
            let mantissa = int64 (Math.Round(Math.ScaleB(Math.Abs value, 31 - power)))
            let power, mantissa = if mantissa = 0x80000000L then power + 1, 0x40000000L else power, mantissa
            if power + 0x800 < 0 then zero
            else
                let positive = make (checkedExponent (power + 0x800)) (int mantissa)
                if value < 0.0 then negate positive else positive

    let toFloat value = Math.ScaleB(float value.Mantissa, value.Exponent - 0x800 - 31)

    /// The whole number at or below the value, and whether it fits a long word. One that does
    /// not still gives the bits the QL leaves.
    let private floorBits value =
        let shift = 31 - max 0 (value.Exponent - 0x800)
        if shift >= 0 then struct (value.Mantissa >>> shift, shift)
        else struct ((if value.Mantissa < 0 then -1 else 0), shift)

    /// The nearest whole number, halves upwards, and whether it fits a long word.
    let nearestLong value =
        let struct (bits, shift) = floorBits (add value half)
        struct (bits, shift >= 0)

    let private wordOf struct (bits, shift) = if shift < 16 then raise QlOverflow else bits
    let nearestWord value = wordOf (floorBits (add value half))
    let private floorWord value = wordOf (floorBits value)

    /// coefficients run from the highest power down.
    let private polynomial coefficients x =
        match coefficients with
        | first :: rest -> rest |> List.fold (fun sum next -> add (multiply sum x) next) first
        | [] -> zero

    // x less n times pi, taken off in two parts to keep the precision.
    let private withoutMultipleOfPi n x =
        let less part x = subtract x (multiply n part)
        x |> less (make 0x802 0x64880000) |> less (make 0x7F0 0xB54442D1)

    let private sineSeries y =
        let square = multiply y y
        let series =
            polynomial
                [ make 0x7E7 0x997C79C0; make 0x7EE 0x5C5AE940; make 0x7F4 0x97FA15C1
                  make 0x7FA 0x444442DD; make 0x7FE 0xAAAAAAB0; zero ]
                square
        add y (multiply y series)

    let private overPi x =
        if x.Exponent > 0x810 then raise QlOverflow
        multiply x (make 0x7FF 0x517CC1B7)

    let sin x =
        let turns = nearestWord (overPi x)
        let result = x |> withoutMultipleOfPi (ofInt turns) |> sineSeries
        if turns &&& 1 = 1 then negate result else result

    let cos x =
        let x = abs x
        let turns = floorWord (overPi x)
        let result = x |> withoutMultipleOfPi (timesTwoTo -1 (ofInt (2 * turns + 1))) |> sineSeries
        if turns &&& 1 = 0 then negate result else result

    let sqrt x =
        if x.Mantissa = 0 then x
        elif x.Mantissa < 0 then raise QlOverflow
        else
            let power = x.Exponent - 0x800
            let fraction = { x with Exponent = 0x800 }
            let guess =
                if power &&& 1 = 1 then polynomial [ make 0x800 0x6AD4D402; make 0x800 0x4B8A5CE6 ] fraction
                else polynomial [ make 0x800 0x4B8A5CE6; make 0x7FF 0x6AD4D402 ] fraction
            let improve root = timesTwoTo -1 (add root (divide x root))
            guess |> timesTwoTo (power >>> 1) |> improve |> improve

    /// The arctangent as ARC gets it. The ROM means to reduce arguments above tan(15 degrees),
    /// but its graphics calls leave part of another constant there and reduce those above .256.
    let atanForArc x =
        let positive = abs x
        let inverted = positive.Exponent > 0x800
        let y = if inverted then divide one positive else positive
        let reduced = (subtract y (make 0x7FF 0x4189374C)).Mantissa > 0x00FFFFFF
        let root3 = make 0x801 0x6ED9EBA1
        let y =
            if reduced then divide (polynomial [ root3; make 0x800 0x80000000 ] y) (polynomial [ one; root3 ] y)
            else y
        let square = multiply y y
        let series =
            divide
                (polynomial [ make 0x800 0xA3D62904; make 0x801 0xA3D5AC3B; zero ] square)
                (polynomial [ one; make 0x803 0x4C091DF8; make 0x803 0x451FBEDF ] square)
        let angle = add y (multiply y series)
        let angle = if reduced then add angle (make 0x800 0x430548E1) else angle
        let angle = if inverted then add (negate angle) halfPi else angle
        if x.Mantissa < 0 then negate angle else angle

/// SuperBASIC's POINT, LINE, ARC and ELLIPSE, as the QL's ROM (JS) draws them. A figure is a
/// curve whose pixels are followed octant by octant; the ROM's integers wrap at 32 bits, and so
/// do these. Positions handed to plot are in the window's pixels, y counted up from its bottom
/// row, and may lie outside the window.
module QlDrawing =
    open QlNumber

    /// The window a figure is drawn in, with its SCALE.
    type Window = {
        Height: int
        Scale: QlNumber
        OriginX: QlNumber
        OriginY: QlNumber
        /// The width of a graphics unit relative to its height, 1.355 on the QL.
        Aspect: QlNumber
        /// 2 in MODE 8, whose pixels are two of the screen's 512 columns wide.
        PixelWidth: int
    }

    let qlAspect = { Exponent = 0x801; Mantissa = 0x56B851EC }

    let private times = multiply
    let private plus = add
    let private minus = subtract
    let private squared x = multiply x x

    let private unitHeight window = divide (ofInt (window.Height - 1)) (abs window.Scale)

    // A position already in pixels of the window's height, moved to SCALE's origin.
    let private toPixels window x y =
        let height = divide (ofInt (window.Height - 1)) window.Scale
        let across = times (plus x (negate (times window.OriginX height))) window.Aspect
        let up = plus y (negate (times window.OriginY height))
        across, up

    let private pixelColumn window struct (value, _) = value &&& -window.PixelWidth

    /// The curve A x^2 + B y^2 - 2 C x y + 2 U x + 2 V y = 0 about its start, followed
    /// anticlockwise from the start until it is within a pixel of the end.
    let private follow (window: Window) startX startY endX endY a b c u v octants (plot: int -> int -> unit) =
        let mutable x = startX
        let mutable y = startY
        let mutable squareX, squareY = -window.PixelWidth, 0
        let mutable diagonalX, diagonalY = -window.PixelWidth, 1
        let mutable k1 = a
        let mutable k2 = a + c
        let mutable k3 = a + b + 2 * c
        let mutable across = u + (-(a + c) >>> 1)
        let mutable along = v - across
        let mutable error = ((-(b >>> 2) - v) >>> 1) + across
        let mutable left = 8
        let mutable lastWasSquare = false

        let changeAtSquare () =
            if squareX = 0 then diagonalX <- -diagonalX
            if squareY = 0 then diagonalY <- -diagonalY
            let w = k2 - k1
            k1 <- -k1
            k2 <- w + k1
            k3 <- 4 * w - k3
            across <- -across - w
            error <- -error - along + across
            along <- along - 2 * across - w
            left <- left - 1
            lastWasSquare <- true

        let changeAtDiagonal () =
            if squareY = 0 then
                squareX <- 0
                squareY <- diagonalY
            elif squareX = 0 then
                squareY <- 0
                squareX <- diagonalX
            let w = 2 * k2 - k3
            k1 <- w - k1
            k2 <- k2 - k3
            k3 <- -k3
            let previous = along
            across <- across + previous - (k2 >>> 1)
            error <- across - (previous >>> 1) - error + (k3 >>> 3)
            along <- (w >>> 1) - previous
            left <- left - 1
            lastWasSquare <- false

        // The octant the start lies in.
        while left > 0 && (across < 0 || along < 0) do
            if lastWasSquare then changeAtDiagonal () else changeAtSquare ()

        if left > 0 then
            left <- octants

            let isAtEnd () =
                left < 0
                || (left <= 2
                    && Math.Abs(int64 y - int64 endY) <= 1L
                    && Math.Abs(int64 x - int64 endX) <= int64 window.PixelWidth)

            let rec isFinished () =
                if isAtEnd () || (across = 0 && along = 0) then true
                elif (across < 0 || (across = 0 && along < 0)) && not lastWasSquare then
                    changeAtSquare ()
                    isFinished ()
                elif along < 0 && lastWasSquare then
                    changeAtDiagonal ()
                    isFinished ()
                else false

            plot x y
            // The ROM never finishes some very thin ellipses. No figure needs this many pixels.
            let mutable steps = 10_000_000
            while steps > 0 && not (isFinished ()) do
                steps <- steps - 1
                if error < 0 then
                    across <- across - k1
                    along <- along + k2
                    error <- error + across
                    x <- x + squareX
                    y <- y + squareY
                else
                    across <- across - k2
                    along <- along + k3
                    error <- error - along
                    x <- x + diagonalX
                    y <- y + diagonalY
                plot x y

    // 16 times a coefficient, to keep some of its fraction.
    let private coefficient value = nearestLong { value with Exponent = value.Exponent + 4 }

    /// An ellipse or circular arc about its start, which lies on its shorter axis and where the
    /// curve runs at the angle of this sine and cosine to the horizontal. Lengths are in pixels
    /// of the window's height; those ending in 2 are squared.
    let private followConic window startX startY endX endY major2 minor2 minor sine cosine octants plot =
        let startAcross, startUp = times sine minor, times cosine minor
        let sine2, cosine2 = squared sine, squared cosine
        let c = times (times (minus major2 minor2) cosine) sine
        let a = plus (times cosine2 minor2) (times sine2 major2)
        let b = plus (times sine2 minor2) (times cosine2 major2)
        let v = negate (plus (times b startUp) (times c startAcross))
        let u = plus (times a startAcross) (times c startUp)

        let across = divide (ofInt window.PixelWidth) window.Aspect
        let startX, startY = toPixels window startX startY
        let endX, endY = toPixels window endX endY
        let values =
            [| coefficient (times a (squared across)); coefficient b; coefficient (times c across)
               coefficient (times u across); coefficient v
               nearestLong startX; nearestLong startY; nearestLong endX; nearestLong endY |]
        let value index = let struct (bits, _) = values[index] in bits

        // The ROM draws nothing when a coefficient does not fit, as for a circle of radius 512.
        if values |> Array.forall (fun struct (_, fits) -> fits) && value 0 <> 0 && value 1 <> 0 then
            follow window (pixelColumn window values[5]) (value 6) (pixelColumn window values[7]) (value 8)
                (value 0) (value 1) (value 2) (value 3) (value 4) octants plot

    let private drawingNothingOnOverflow action =
        try action ()
        with QlOverflow -> ()

    let line window x1 y1 x2 y2 plot =
        drawingNothingOnOverflow (fun () ->
            let unit = unitHeight window
            let x1, y1, x2, y2 = times unit x1, times unit y1, times unit x2, times unit y2
            let across = divide (ofInt window.PixelWidth) window.Aspect
            let u = times (times (minus y2 y1) sixteen) across
            let v = times (minus x1 x2) sixteen
            let startX, startY = toPixels window x1 y1
            let endX, endY = toPixels window x2 y2
            let bits struct (value, _) = value
            follow window (pixelColumn window (nearestLong startX)) (bits (nearestLong startY))
                (pixelColumn window (nearestLong endX)) (bits (nearestLong endY))
                0 0 0 (bits (coefficient u)) (bits (coefficient v)) 0 plot)

    let point window x y plot = line window x y x y plot

    let ellipse window x y radius eccentricity angle plot =
        drawingNothingOnOverflow (fun () ->
            let radius = abs radius
            let other = times (abs eccentricity) radius
            // The curve starts on its shorter axis.
            let major, minor, angle =
                if eccentricity.Exponent >= 0x801 then other, radius, angle
                else radius, other, plus angle halfPi
            let unit = unitHeight window
            let x, y, major, minor = times unit x, times unit y, times unit major, times unit minor
            let sine, cosine = sin angle, cos angle
            let startX = plus x (times sine minor)
            let startY = plus y (negate (times cosine minor))
            followConic window startX startY startX startY (squared major) (squared minor) minor sine cosine 8 plot)

    let arc window x1 y1 x2 y2 angle plot =
        drawingNothingOnOverflow (fun () ->
            let x1, y1, x2, y2, angle =
                if angle.Mantissa > 0 then x1, y1, x2, y2, angle else x2, y2, x1, y1, negate angle
            let unit = unitHeight window
            let x1, y1, x2, y2 = times unit x1, times unit y1, times unit x2, times unit y2
            let across, up = minus x1 x2, minus y1 y2
            let octants = nearestWord (plus (divide (times angle four) pi) one)
            let halfAngle = divide angle two
            let chord2 = plus (squared up) (squared across)
            let sine = sin halfAngle
            let radius2 = divide chord2 (squared (plus sine sine))
            let radius = sqrt radius2
            let nearlyNothing = { Exponent = 0x7F7; Mantissa = 0x4189374C }
            let direction = minus (atanForArc (divide up (plus across nearlyNothing))) halfAngle
            let direction = if across.Mantissa >= 0 then plus direction pi else direction
            let isWholeCircle =
                angle.Exponent > 0x803 || (angle.Exponent = 0x803 && (angle.Mantissa >>> 16) >= 0x6487)
            if not isWholeCircle then
                followConic window x1 y1 x2 y2 radius2 radius2 radius (sin direction) (cos direction) octants plot)
