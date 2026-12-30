namespace SBRuntime

open System

/// SuperBASIC's floats on the QL, which have a mantissa of 31 bits and a sign. These work as the QL ROM's
/// routines do, bit for bit, so that a sum comes to the same, and compares the same, on a PC. The numbers are
/// kept as doubles, whose range is smaller: past 1.8E308 they overflow, where the QL goes on to 1.6E616.
module QlFloat =
    // The part of a double's mantissa that a QL float has no room for, and half of a QL float's last bit.
    let private extraBits = 0x3FFFFFL
    let private halfBit = 0x200000L

    /// The nearest QL float to value + error, where error is smaller than a double can show beside value.
    let private roundWith (error: float) (value: float) =
        let bits = BitConverter.DoubleToInt64Bits value
        let extra = bits &&& extraBits
        if extra = 0L || not (Double.IsFinite value) then value
        elif extra = halfBit && error <> 0.0 && (error < 0.0) <> (value < 0.0) then BitConverter.Int64BitsToDouble(bits - extra)
        else BitConverter.Int64BitsToDouble((bits + halfBit) &&& ~~~extraBits)

    /// The QL float that is nearest to a number.
    let round value = roundWith 0.0 value

    let multiply (left: float) (right: float) =
        let product = left * right
        if BitConverter.DoubleToInt64Bits product &&& extraBits = halfBit then
            roundWith (Math.FusedMultiplyAdd(left, right, -product)) product
        else round product

    let divide (left: float) (right: float) =
        let quotient = left / right
        if BitConverter.DoubleToInt64Bits quotient &&& extraBits = halfBit then
            let remainder = Math.FusedMultiplyAdd(-quotient, right, left)
            roundWith (if right < 0.0 then -remainder else remainder) quotient
        else round quotient

    /// The exponent of a QL float: its mantissa is from 2^30 up to 2^31, or from -2^31 up to -2^30.
    let private exponentOf (value: float) =
        let exponent = Math.ILogB value + 1
        if value < 0.0 && BitConverter.DoubleToInt64Bits value &&& 0xFFFFFFFFFFFFFL = 0L then exponent - 1 else exponent

    /// The ROM shifts the smaller number's mantissa to match the larger one's, and rounds it then. When the sum has
    /// to be shifted back, it takes back one of the lost bits, and no more.
    let private addShifted left right =
        let leftExponent, rightExponent = exponentOf left, exponentOf right
        let struct (larger, exponent, smaller, count) =
            if leftExponent >= rightExponent then struct (left, leftExponent, right, leftExponent - rightExponent)
            else struct (right, rightExponent, left, rightExponent - leftExponent)
        if count >= 32 then larger
        else
            let fits value = value >= -2147483648.0 && value <= 2147483647.0
            let mantissa = Math.ScaleB(larger, 31 - exponent)
            let exact = Math.ScaleB(smaller, 31 - exponent)
            let whole = Math.Floor exact
            let shifted =
                if exact - whole < 0.5 then whole
                elif count = 1 && Math.IEEERemainder(whole, 2.0) = 0.0 then whole
                else whole + 1.0
            let sum = mantissa + shifted
            if sum = 0.0 then 0.0
            elif not (fits sum) then Math.ScaleB(Math.Floor(sum / 2.0), exponent - 30)
            elif not (fits (sum * 2.0)) then Math.ScaleB(sum, exponent - 31)
            else
                let recovered = mantissa * 2.0 + Math.Floor(exact * 2.0)
                Math.ScaleB((if fits recovered then recovered else sum * 2.0), exponent - 32)

    let add (left: float) (right: float) =
        let sum = left + right
        let difference = sum - left
        let error = (left - (sum - difference)) + (right - difference)
        let mantissa = BitConverter.DoubleToInt64Bits sum &&& 0xFFFFFFFFFFFFFL
        // An exact answer is the ROM's too, but for two cases: a number that is too small for the ROM to take from
        // the other, which leaves a mantissa of ones, and numbers that are only half a last bit apart.
        let isRom = error = 0.0 && mantissa &&& extraBits = 0L && mantissa <> 0xFFFFFFFC00000L
        if (isRom && (mantissa <> 0L || abs sum > abs left * 1E-8 || sum = 0.0)) || not (Double.IsFinite sum) then sum
        else addShifted (round left) (round right)

    let subtract left right = add left -right

    let private powerOf (value: float) count =
        let mutable result = 1.0
        let mutable factor = value
        let mutable left = count
        while left > 0 do
            if left &&& 1 = 1 then result <- multiply result factor
            left <- left >>> 1
            if left > 0 then factor <- multiply factor factor
        result

    let power (value: float) (exponent: float) =
        if exponent = Math.Floor exponent && exponent >= -32768.0 && exponent <= 32767.0 then
            if exponent >= 0.0 then powerOf value (int exponent) else powerOf (divide 1.0 value) (int -exponent)
        else round (Math.Exp(multiply exponent (round (Math.Log value))))

    /// The six bytes that PUT writes for a number: the exponent and the mantissa, each with its high byte first.
    let toBytes (value: float) : byte array =
        let value = round value
        if value = 0.0 then Array.zeroCreate 6
        else
            let exponent = exponentOf value
            let mantissa = int (Math.ScaleB(value, 31 - exponent))
            [| (exponent + 0x800) >>> 8; exponent + 0x800; mantissa >>> 24; mantissa >>> 16; mantissa >>> 8; mantissa |]
            |> Array.map byte

    let ofBytes (bytes: byte array) =
        let mantissa = bytes[2..] |> Array.fold (fun total value -> (total <<< 8) ||| int value) 0
        Math.ScaleB(float mantissa, (int bytes[0] <<< 8) + int bytes[1] - 2079)

    /// The ROM's functions take numbers from -limit up to, but not including, limit. Any other is an overflow, for
    /// which nan stands.
    let private within limit calculate (value: float) =
        if value >= -limit && value < limit then round (calculate value) else nan
    let sine value = within 65536.0 Math.Sin value
    let cosine value = within 65536.0 Math.Cos (abs value)
    let tangent value = within 32768.0 Math.Tan value
    let cotangent value = within 32768.0 (fun number -> -1.0 / Math.Tan number) -value
    let exponential value = within 512.0 Math.Exp value
    /// INT, whose result has to fit 32 bits.
    let wholePart (value: float) =
        let whole = Math.Floor value
        if whole >= -2147483648.0 && whole <= 2147483647.0 then whole else nan

    let private degreesInRadian = round (180.0 / Math.PI)
    let private radiansInDegree = round (Math.PI / 180.0)
    let toDegrees value = multiply value degreesInRadian
    let toRadians value = multiply value radiansInDegree

    /// The 7 digits of a number other than 0, as a whole number, and the exponent of the first of them. These are
    /// the steps of the ROM's CN.FTOD: it scales the number by tens in its own arithmetic, leaves out the fraction
    /// and rounds the 8th digit. The last digit is therefore not always that of the nearest number.
    let sevenDigits (value: float) =
        let mutable number = abs (round value)
        let mutable exponent = 6
        while number >= 100007936.0 do
            number <- divide number 10.0
            exponent <- exponent + 1
        while number < 10000384.0 do
            number <- multiply number 10.0
            exponent <- exponent - 1
        let mutable digits = (int number + 5) / 10
        exponent <- exponent + 1
        if digits >= 10000000 then
            digits <- (digits + 5) / 10
            exponent <- exponent + 1
        struct (digits, exponent)

    /// A number with its point moved: number / 10^decimals. The ROM's power of ten can be past a double's range, so
    /// it is kept as a number from 1 up to 2 and a power of two.
    let private movePoint (number: float) decimals =
        let mutable tens = 1.0
        let mutable tensExponent = 0
        let mutable factor = 1.25
        let mutable factorExponent = 3
        let mutable count = abs decimals
        while count > 0 do
            if count &&& 1 = 1 then
                tens <- multiply tens factor
                tensExponent <- tensExponent + factorExponent
                if tens >= 2.0 then
                    tens <- tens / 2.0
                    tensExponent <- tensExponent + 1
            count <- count >>> 1
            factor <- multiply factor factor
            factorExponent <- factorExponent * 2
            if factor >= 2.0 then
                factor <- factor / 2.0
                factorExponent <- factorExponent + 1
        let moved = if decimals > 0 then divide number tens else multiply number tens
        if not (Double.IsFinite moved) then moved
        else
            let exponent = Math.ILogB moved + (if decimals > 0 then -tensExponent else tensExponent)
            let mantissa = Math.ScaleB(moved, -(Math.ILogB moved))
            if exponent < -1022 then 0.0
            // The rounding can take the largest numbers just past the range.
            elif exponent = 1024 && mantissa < 1.00000001 then Math.ScaleB(2.0 - Math.ScaleB(1.0, -30), 1023)
            elif exponent > 1023 then Double.PositiveInfinity
            else Math.ScaleB(mantissa, exponent)

    /// The number that digits stand for with a point before the last few of them, as the ROM reads it. A negative
    /// count of decimals adds noughts.
    let ofDigits (digits: string) decimals =
        let mutable number = 0.0
        for digit in digits do number <- add (multiply number 10.0) (float (int digit - int '0'))
        if number = 0.0 then 0.0 else movePoint number decimals
