namespace SBRuntime

open System
open System.Globalization

// Shared runtime value representation and coercion helpers for SuperBASIC values.

type SBNumber =
    | IntNumber of int
    | FloatNumber of double

type SBValue =
    | Uninitialized
    | Numeric of SBNumber
    | Text of string

module RuntimeValues =
    let zero = Numeric(IntNumber 0)

    let ofInt value =
        Numeric(IntNumber value)

    let ofFloat value =
        Numeric(FloatNumber value)

    let ofString value =
        Text value

    let toFloat value =
        match value with
        | Numeric(IntNumber n) -> float n
        | Numeric(FloatNumber n) -> n
        | Text text ->
            match Double.TryParse(text, NumberStyles.Float ||| NumberStyles.AllowThousands, CultureInfo.InvariantCulture) with
            | true, parsed -> parsed
            | false, _ -> 0.0
        | Uninitialized -> 0.0

    /// A float as an integer: SuperBASIC rounds to the nearest, and halves upwards (2.5 is 3, -2.5 is -2).
    let roundToInteger (value: float) = Math.Floor(value + 0.5)

    let toInt value =
        match value with
        | Numeric(IntNumber n) -> n
        | Numeric(FloatNumber n) -> int (roundToInteger n)
        | Text text ->
            match Int32.TryParse(text, NumberStyles.Integer, CultureInfo.InvariantCulture) with
            | true, parsed -> parsed
            | false, _ -> 0
        | Uninitialized -> 0

    /// A number as SuperBASIC writes it, which is how the QL ROM's CN.FTOD writes a float: rounded
    /// to 7 significant digits; from .1 to 999999.9 in fixed form with no leading or trailing
    /// zeros (.5, -2.25, 123456.7), otherwise in E form (1E6, 1.234568E7, 5E-2). Integers fit
    /// 16 bits on the QL, where they come out the same either way.
    let formatNumber (value: float) =
        if value = 0.0 then
            "0"
        elif Double.IsNaN value || Double.IsInfinity value then
            value.ToString(CultureInfo.InvariantCulture)
        else
            // d.ddddddE+xxx: the 7 digits, rounded, and the exponent of the first.
            let text = abs(value).ToString("E6", CultureInfo.InvariantCulture)
            let mark = text.IndexOf 'E'
            let digits = text.Substring(0, mark).Replace(".", "")
            let exponent = Int32.Parse(text.Substring(mark + 1), NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture)
            let sign = if value < 0.0 then "-" else ""
            let withFraction (whole: string) (fraction: string) =
                match fraction.TrimEnd '0' with
                | "" -> whole
                | kept -> whole + "." + kept
            if exponent >= -1 && exponent <= 5 then
                sign + withFraction (digits.Substring(0, exponent + 1)) (digits.Substring(exponent + 1))
            else
                sign + withFraction (digits.Substring(0, 1)) (digits.Substring 1) + "E" + string exponent

    let toText value =
        match value with
        | Numeric(IntNumber n) -> formatNumber (float n)
        | Numeric(FloatNumber n) -> formatNumber n
        | Text text -> text
        | Uninitialized -> String.Empty

    let normalizeNumber = toFloat

    /// SuperBASIC '==' on floats, as Turbo's mosteq_float (lib537): equal to about 1 part in
    /// 10^7, that is within 127 units of a QL float's 31-bit mantissa at the larger operand's
    /// exponent. Integers compare exactly (mosteq_int is eq_int).
    let almostEqualFloats (left: double) (right: double) =
        left = right
        || abs (left - right) <= Math.ScaleB(127.0, Math.ILogB(max (abs left) (abs right)) - 30)

    // Where a character sorts in the QL ROM: codes from 128, then the full stop, digits, letters
    // (AaBb...), the underscore, and the other characters in code order.
    let private characterRank (character: char) =
        let code = int character
        if code >= 128 then code - 65536
        elif character = '.' then 0
        elif Char.IsAsciiDigit character then 1 + code - int '0'
        elif Char.IsAsciiLetterUpper character then 11 + 2 * (code - int 'A')
        elif Char.IsAsciiLetterLower character then 12 + 2 * (code - int 'a')
        elif character = '_' then 63
        else 64 + code

    // The number that starts at index, as its whole digits without leading zeros, its fraction
    // without trailing ones, and where it ends. None unless a digit starts it, perhaps after a point.
    let private tryNumberAt (text: string) index =
        let isDigitAt position = position < text.Length && Char.IsAsciiDigit text[position]
        if isDigitAt index || (text[index] = '.' && isDigitAt (index + 1)) then
            let rec digitsEnd position = if isDigitAt position then digitsEnd (position + 1) else position
            let wholeEnd = digitsEnd index
            let whole = text.Substring(index, wholeEnd - index).TrimStart '0'
            if wholeEnd < text.Length && text[wholeEnd] = '.' then
                let fractionEnd = digitsEnd (wholeEnd + 1)
                Some(whole, text.Substring(wholeEnd + 1, fractionEnd - wholeEnd - 1).TrimEnd '0', fractionEnd)
            else
                Some(whole, "", wholeEnd)
        else
            None

    /// Compares strings as the QL ROM does (UT.CSTR): negative, zero or positive. Numbers inside
    /// the strings compare by value, so "a9" comes before "a10" and "1" equals "01". '==' ignores
    /// case; '=', '<' and the others do not.
    let compareStrings ignoreCase (left: string) (right: string) =
        let rec compareFrom leftIndex rightIndex =
            if leftIndex >= left.Length || rightIndex >= right.Length then
                compare (left.Length - leftIndex) 0 - compare (right.Length - rightIndex) 0
            else
                match tryNumberAt left leftIndex, tryNumberAt right rightIndex with
                | Some(leftWhole, leftFraction, leftNext), Some(rightWhole, rightFraction, rightNext) ->
                    let order =
                        if leftWhole.Length <> rightWhole.Length then compare leftWhole.Length rightWhole.Length
                        else
                            match String.CompareOrdinal(leftWhole, rightWhole) with
                            | 0 -> String.CompareOrdinal(leftFraction, rightFraction)
                            | different -> different
                    if order <> 0 then order else compareFrom leftNext rightNext
                | _ ->
                    let fold character = if ignoreCase then Char.ToUpperInvariant character else character
                    let order = compare (characterRank (fold left[leftIndex])) (characterRank (fold right[rightIndex]))
                    if order <> 0 then order else compareFrom (leftIndex + 1) (rightIndex + 1)
        compareFrom 0 0

    /// SuperBASIC '==' on strings, which ignores case.
    let almostEqualStrings (left: string) (right: string) = compareStrings true left right = 0

    /// Where INSTR finds a string within another, counting from 1, or 0. It ignores case.
    let findString (sought: string) (text: string) =
        text.IndexOf(sought, StringComparison.OrdinalIgnoreCase) + 1

    /// FILL$: the first two characters of the string, repeated to the given length. None for an
    /// empty string or a negative length, which are errors.
    let fillString (source: string) length =
        if source.Length = 0 || length < 0 then None
        else
            let pattern = if source.Length = 1 then source + source else source.Substring(0, 2)
            Some(String.init length (fun index -> string pattern[index % 2]))

    /// Assigning to part of a string: the text after a$(start TO finish) = value, or None when the
    /// range is out of range. capacity is the size DIM gave the string, or null; a null finish is
    /// the end. Only characters of the text change, a short value being filled out with spaces.
    let replaceSlice (text: string) (capacity: Nullable<int>) start (finish: Nullable<int>) (value: string) =
        let last = if finish.HasValue then finish.Value elif capacity.HasValue then capacity.Value else text.Length
        let inRange =
            start >= 1
            && if capacity.HasValue then start <= last && last <= capacity.Value
               else start <= text.Length && start <= last + 1
        if not inRange then None
        else
            text
            |> String.mapi (fun index character ->
                let offset = index + 1 - start
                if offset < 0 || index >= last then character
                elif offset < value.Length then value[offset]
                else ' ')
            |> Some

    // How far a FOR variable may be from the end and still count as there: 1/4096 of the power of
    // two within the step.
    let private forLoopTolerance (step: float) = Math.ScaleB(1.0, Math.ILogB(abs step) - 12)

    /// Whether a FOR range has a pass for this value. A step of 0 gives one pass, and only when the
    /// start is below the end.
    let forLoopCovers (value: float) (finish: float) (step: float) =
        if step = 0.0 then value < finish
        elif step > 0.0 then value - finish <= forLoopTolerance step
        else finish - value <= forLoopTolerance step

    /// The variable's value in a FOR range's next pass, or NaN when there is none. As in the ROM, a
    /// value within the tolerance of the end becomes the end, so 0 TO 1 STEP .1 ends at 1 exactly.
    let nextForValue (value: float) (finish: float) (step: float) =
        let next = value + step
        if step = 0.0 || not (forLoopCovers next finish step) then nan
        elif abs (next - finish) <= forLoopTolerance step then finish
        else next

    /// DIV, which rounds down, and MOD, whose result has the divisor's sign. Neither divides by 0.
    let floorDivide (left: int) (right: int) =
        let quotient = left / right
        if left % right <> 0 && (left < 0) <> (right < 0) then quotient - 1 else quotient

    let floorModulo (left: int) (right: int) = left - right * floorDivide left right

    /// Whether a rounded value fits the QL's 16-bit integers; one that does not is an overflow.
    let fitsInteger (value: float) = value >= -32768.0 && value <= 32767.0

    /// The characters DIM a$(n) makes room for: n rounded up to an even number.
    let dimensionedStringLength size = size + size % 2

    let formatOutputValue = toText

    let makeNumeric isFloat number =
        if isFloat then
            ofFloat number
        else
            ofInt (int (roundToInteger number))
