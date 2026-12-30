namespace SBRuntime

open System
open System.Globalization

// Implementations of expression built-ins such as ABS, VAL, LEFT$, RIGHT$, DATE, and RND.

type BuiltInFunctionError =
    | ArityMismatch of string
    | UnsupportedArguments of string
    | NotImplemented of string

module BuiltInFunctions =
    let private qlEpoch = DateTime(1961, 1, 1, 0, 0, 0, DateTimeKind.Utc)

    let private secondsSinceQlEpoch (clock: unit -> DateTime) =
        int64 (clock().ToUniversalTime().Subtract(qlEpoch).TotalSeconds)

    /// The QL counts waiting time in frames, 50 a second.
    let private ticksPerFrame = TimeSpan.TicksPerSecond / 50L

    /// Waits for a key, which it uses up, until so many of the QL's frames have begun. A negative
    /// number waits for as long as it takes. The frames go by the clock, as a sleep lasts longer
    /// than it is asked to.
    let readKeyWithin (readKey: unit -> KeyInfo option) (clock: unit -> DateTime) (sleepMilliseconds: int -> unit) frames =
        let now () = clock().ToUniversalTime().Ticks
        let limit = (now () / ticksPerFrame + int64 frames) * ticksPerFrame

        let rec wait () =
            match readKey () with
            | Some key -> Some key
            | None ->
                let remaining = if frames < 0 then ticksPerFrame else limit - now ()
                if remaining <= 0L then
                    None
                else
                    sleepMilliseconds (int (Math.Ceiling(TimeSpan.FromTicks(min remaining ticksPerFrame).TotalMilliseconds)))
                    wait ()

        wait ()

    let evaluate
        (name: string)
        (isFloat: bool)
        (clock: unit -> DateTime)
        (random: unit -> Random)
        (getEnvironmentVariable: string -> string option)
        (readKey: unit -> KeyInfo option)
        (sleepMilliseconds: int -> unit)
        (keyRowState: int -> int)
        (isEndOfFile: int -> bool)
        (allowRangePair: bool)
        (args: SBValue list)
        =
        let normalized = name.Trim().ToUpperInvariant()
        let oneArg (f: SBValue -> SBValue) =
            match args with
            | [ value ] -> Result.Ok(f value)
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects one argument.")
        let twoArgs (f: SBValue -> SBValue -> SBValue) =
            match args with
            | [ left; right ] -> Result.Ok(f left right)
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects two arguments.")
        let clampStartIndex start length =
            max 0 (min length (start - 1))
        let nullCharacterString = string (char 0)
        let readKeyWithTimeout timeoutFrames =
            timeoutFrames
            |> Option.defaultValue 0
            |> readKeyWithin readKey clock sleepMilliseconds
        let parseKeyboardArgs () =
            match args with
            | [] -> Result.Ok None
            | [ timeout ] -> Result.Ok(Some(RuntimeValues.toInt timeout))
            | [ _channel; timeout ] -> Result.Ok(Some(RuntimeValues.toInt timeout))
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects zero, one, or two arguments.")

        match normalized with
        | "ABS" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (abs (RuntimeValues.normalizeNumber value)))
        | "ACOS" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (Math.Acos(RuntimeValues.normalizeNumber value)))
        | "ACOT" ->
            oneArg (fun value ->
                let number = RuntimeValues.normalizeNumber value
                let angle =
                    if number = 0.0 then Math.PI / 2.0
                    else Math.Atan(1.0 / number)
                RuntimeValues.makeNumeric isFloat angle)
        | "ADATE" ->
            oneArg (fun value ->
                let currentSeconds = secondsSinceQlEpoch clock
                let adjustedSeconds = currentSeconds + int64 (RuntimeValues.toInt value)
                RuntimeValues.makeNumeric isFloat (float adjustedSeconds))
        | "ASC"
        | "CODE" ->
            oneArg (fun value ->
                let text = RuntimeValues.toText value
                if String.IsNullOrEmpty text then RuntimeValues.ofInt 0
                else RuntimeValues.ofInt (int text[0]))
        | "ASIN" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (Math.Asin(RuntimeValues.normalizeNumber value)))
        | "ATAN" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (Math.Atan(RuntimeValues.normalizeNumber value)))
        | "CHR$" ->
            oneArg (fun value ->
                let codePoint = RuntimeValues.toWord value &&& 255
                Text(string (char codePoint)))
        | "COS" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (QlFloat.cosine (RuntimeValues.normalizeNumber value)))
        | "COT" ->
            oneArg (fun value -> RuntimeValues.makeNumeric isFloat (QlFloat.cotangent (RuntimeValues.normalizeNumber value)))
        | "DATE$"
        | "DAY$" ->
            let written = if normalized = "DAY$" then RuntimeValues.dayName else RuntimeValues.dateText
            match args with
            | [] -> Result.Ok(Text(written (secondsSinceQlEpoch clock)))
            | [ value ] -> Result.Ok(Text(written (int64 (RuntimeValues.toInt value))))
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects zero or one argument.")
        | "DEG" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (QlFloat.toDegrees (RuntimeValues.normalizeNumber value)))
        | "EOF" ->
            oneArg (fun value ->
                RuntimeValues.ofFloat (if isEndOfFile (RuntimeValues.toInt value) then 1.0 else 0.0))
        | "EXP" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (QlFloat.exponential (RuntimeValues.normalizeNumber value)))
        | "FILL$" ->
            match args with
            | [ source; length ] ->
                match RuntimeValues.fillString (RuntimeValues.toText source) (RuntimeValues.toWord length) with
                | Some text -> Result.Ok(Text text)
                | None -> Result.Error(UnsupportedArguments "FILL$ needs a string that is not empty and a length of 0 or more.")
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects two arguments.")
        | "GETENV$" ->
            oneArg (fun value ->
                let name = RuntimeValues.toText value
                Text(getEnvironmentVariable name |> Option.defaultValue String.Empty))
        | "INKEY" ->
            parseKeyboardArgs ()
            |> Result.map (fun timeoutFrames ->
                let value =
                    match readKeyWithTimeout timeoutFrames with
                    | Some { KeyCode = keyCode } -> keyCode
                    | None -> 0
                RuntimeValues.ofInt value)
        | "INT" -> oneArg (fun value -> RuntimeValues.ofFloat (QlFloat.wholePart (RuntimeValues.normalizeNumber value)))
        | "KEYROW" ->
            oneArg (fun value ->
                let row = RuntimeValues.toInt value
                if row < 0 || row > 7 then RuntimeValues.ofInt 0
                else RuntimeValues.ofInt (keyRowState row))
        | "INSTR" ->
            twoArgs (fun needle haystack ->
                RuntimeValues.ofInt (RuntimeValues.findString (RuntimeValues.toText needle) (RuntimeValues.toText haystack)))
        | "LEN" ->
            oneArg (fun value ->
                RuntimeValues.ofInt (RuntimeValues.toText value).Length)
        | "MID$" ->
            match args with
            | [ source; start ] ->
                let text = RuntimeValues.toText source
                let startIndex = clampStartIndex (RuntimeValues.toInt start) text.Length
                Text(text.Substring(startIndex))
                |> Result.Ok
            | [ source; start; length ] ->
                let text = RuntimeValues.toText source
                let startIndex = clampStartIndex (RuntimeValues.toInt start) text.Length
                let count = max 0 (min (RuntimeValues.toInt length) (text.Length - startIndex))
                Text(text.Substring(startIndex, count))
                |> Result.Ok
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects two or three arguments.")
        | "LN" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (Math.Log(RuntimeValues.normalizeNumber value)))
        | "LOG"
        | "LOG10" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (Math.Log10(RuntimeValues.normalizeNumber value)))
        | "PI" ->
            match args with
            | [] -> Result.Ok(RuntimeValues.makeNumeric isFloat Math.PI)
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects no arguments.")
        | "RAD" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (QlFloat.toRadians (RuntimeValues.normalizeNumber value)))
        | "ROUND" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (Math.Round(RuntimeValues.normalizeNumber value)))
        | "SGN" ->
            oneArg (fun value ->
                let number = RuntimeValues.normalizeNumber value
                let sign =
                    if number > 0.0 then 1.0
                    elif number < 0.0 then -1.0
                    else 0.0
                RuntimeValues.makeNumeric isFloat sign)
        | "SIN" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (QlFloat.sine (RuntimeValues.normalizeNumber value)))
        | "STR$" -> oneArg (fun value -> Text(RuntimeValues.toText value))
        | "SQRT" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (Math.Sqrt(RuntimeValues.normalizeNumber value)))
        | "TAN" -> oneArg (fun value -> RuntimeValues.makeNumeric isFloat (QlFloat.tangent (RuntimeValues.normalizeNumber value)))
        | "VAL" ->
            oneArg (fun value ->
                match Double.TryParse(RuntimeValues.toText value, NumberStyles.Float ||| NumberStyles.AllowThousands, CultureInfo.InvariantCulture) with
                | true, number -> RuntimeValues.ofFloat (QlFloat.round number)
                | false, _ -> RuntimeValues.ofInt 0)
        | "LEFT$" ->
            twoArgs (fun source length ->
                let text = RuntimeValues.toText source
                let count = max 0 (min text.Length (RuntimeValues.toInt length))
                Text(text.Substring(0, count)))
        | "RIGHT$" ->
            twoArgs (fun source length ->
                let text = RuntimeValues.toText source
                let count = max 0 (min text.Length (RuntimeValues.toInt length))
                Text(text.Substring(text.Length - count, count)))
        | "DATE" ->
            match args with
            | [] ->
                Result.Ok(RuntimeValues.ofFloat (float (int (secondsSinceQlEpoch clock))))
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects no arguments.")
        | "INKEY$" ->
            parseKeyboardArgs ()
            |> Result.map (fun timeoutFrames ->
                let text =
                    match readKeyWithTimeout timeoutFrames with
                    | Some { Character = Some ch } -> string ch
                    | Some { Character = None; KeyCode = keyCode } when keyCode >= 0 && keyCode <= 255 -> string (char keyCode)
                    | Some _ -> nullCharacterString
                    | None -> String.Empty
                Text text)
        | "RND" ->
            match args with
            | [] -> Result.Ok(RuntimeValues.ofFloat (random().NextDouble()))
            // RND(n) is RND(0 TO n).
            | [ _ ]
            | [ _; _ ] when args.Length = 1 || allowRangePair ->
                let bounds = args |> List.map (fun value -> RuntimeValues.roundToInteger (RuntimeValues.toFloat value))
                let first, last = (if args.Length = 1 then 0.0 else bounds.Head), List.last bounds
                if not (RuntimeValues.fitsInteger first && RuntimeValues.fitsInteger last) then
                    raise (SuperBasicError.Overflow())
                elif first > last then
                    Result.Error(UnsupportedArguments "RND's first number is larger than its last.")
                else
                    Result.Ok(RuntimeValues.ofInt (random().Next(int first, int last + 1)))
            | _ -> Result.Error(UnsupportedArguments $"Built-in function '{name}' received unsupported arguments.")
        | "REPL$" ->
            match args with
            | [ source; replacement; start ] ->
                let text = RuntimeValues.toText source
                let repl = RuntimeValues.toText replacement
                let startIndex = clampStartIndex (RuntimeValues.toInt start) text.Length
                let replaceCount = min repl.Length (text.Length - startIndex)
                let prefix = text.Substring(0, startIndex)
                let suffix = text.Substring(startIndex + replaceCount)
                Result.Ok(Text(prefix + repl + suffix))
            | [ source; replacement; start; length ] ->
                let text = RuntimeValues.toText source
                let repl = RuntimeValues.toText replacement
                let startIndex = clampStartIndex (RuntimeValues.toInt start) text.Length
                let replaceCount = max 0 (min (RuntimeValues.toInt length) (text.Length - startIndex))
                let prefix = text.Substring(0, startIndex)
                let suffix = text.Substring(startIndex + replaceCount)
                Result.Ok(Text(prefix + repl + suffix))
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects three or four arguments.")
        | "TIME" ->
            match args with
            | [] ->
                let current = int (clock().ToUniversalTime().TimeOfDay.TotalSeconds)
                Result.Ok(RuntimeValues.makeNumeric isFloat (float current))
            | [ value ] ->
                let current = int (clock().ToUniversalTime().TimeOfDay.TotalSeconds)
                let adjusted = (current + RuntimeValues.toInt value) % 86400
                let wrapped = if adjusted < 0 then adjusted + 86400 else adjusted
                Result.Ok(RuntimeValues.makeNumeric isFloat (float wrapped))
            | _ -> Result.Error(ArityMismatch $"Built-in function '{name}' expects zero or one argument.")
        | _ -> Result.Error(NotImplemented $"Built-in function '{name}' is not implemented.")
