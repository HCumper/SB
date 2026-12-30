namespace SBRuntime

open System
open System.Globalization

// Implementations of statement built-ins such as PRINT, INPUT, BEEP, and CLS.

type BuiltInInputType =
    | InputInt
    | InputFloat
    | InputString

module BuiltInStatements =
    let private printContinueSentinel = "\uE000PRINT_CONTINUE\uE000"
    let private printCommaSentinel = "\uE000PRINT_COMMA\uE000"
    let private printPlingSentinel = "\uE000PRINT_PLING\uE000"
    let private printToSentinel = "\uE000PRINT_TO\uE000"
    // '\\' among INPUT's prompts.
    let private printNewlineSentinel = "\uE000PRINT_NEWLINE\uE000"
    let private printZoneWidth = 8

    let printColumnAfter column (text: string) =
        let lastBreak = max (text.LastIndexOf '\n') (text.LastIndexOf '\r')
        if lastBreak < 0 then column + text.Length else text.Length - lastBreak - 1

    /// PRINT's items laid out by the separator markers among them. Items that meet, after ';',
    /// are written one after the other, as on the QL: PRINT "k";1 writes k1.
    let formatPrintLineAt initialColumn values =
        let builder = Text.StringBuilder()
        let mutable column = initialColumn

        let appendSpaces count =
            if count > 0 then
                builder.Append(' ', count) |> ignore
                column <- column + count

        let appendText (text: string) =
            builder.Append(text) |> ignore
            column <- printColumnAfter column text

        let rec loop remaining =
            match remaining with
            | [] -> ()
            | Text sentinel :: rest when sentinel = printContinueSentinel ->
                loop rest
            | Text sentinel :: rest when sentinel = printCommaSentinel ->
                appendSpaces (printZoneWidth - column % printZoneWidth)
                loop rest
            | Text sentinel :: rest when sentinel = printNewlineSentinel ->
                builder.Append('\n') |> ignore
                column <- 0
                loop rest
            | Text sentinel :: rest when sentinel = printPlingSentinel ->
                // '!': a space between items, none at the start of the line.
                if column > 0 then appendSpaces 1
                loop rest
            | Text sentinel :: target :: rest when sentinel = printToSentinel ->
                // 'TO n': spaces to column n (0-based), but always one.
                appendSpaces (max 1 (RuntimeValues.toInt target - column))
                loop rest
            | value :: rest ->
                appendText (RuntimeValues.formatOutputValue value)
                loop rest

        loop values
        builder.ToString()

    let formatPrintLine values = formatPrintLineAt 0 values

    /// How long BEEP's sound goes on, in milliseconds. BEEP counts 72 millionths of a second in 16 bits, and 0 is until
    /// the next BEEP.
    let beepMilliseconds duration =
        match duration &&& 0xFFFF with
        | 0 -> Int32.MaxValue
        | units -> max 1 (units * 72 / 1000)

    /// The value of a line read by INPUT, which takes a line for each variable.
    let parseInputValue expectedType raw =
        match expectedType with
        | InputString -> Text raw
        | InputFloat -> RuntimeValues.ofFloat (RuntimeValues.parseNumber raw)
        | InputInt -> RuntimeValues.ofInt (RuntimeValues.parseShortInteger raw)
