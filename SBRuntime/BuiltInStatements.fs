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

    let formatPrintLineAt initialColumn values =
        let builder = Text.StringBuilder()
        let mutable suppressSeparator = false
        let mutable column = initialColumn

        let appendSpaces count =
            if count > 0 then
                builder.Append(' ', count) |> ignore
                column <- column + count

        let appendText (text: string) =
            if builder.Length > 0 && not suppressSeparator then
                appendSpaces 1
            builder.Append(text) |> ignore
            column <- printColumnAfter column text
            suppressSeparator <- false

        let advanceToNextPrintZone () =
            appendSpaces (printZoneWidth - column % printZoneWidth)
            suppressSeparator <- true

        let rec loop remaining =
            match remaining with
            | [] -> ()
            | Text sentinel :: rest when sentinel = printContinueSentinel ->
                suppressSeparator <- true
                loop rest
            | Text sentinel :: rest when sentinel = printCommaSentinel ->
                advanceToNextPrintZone ()
                loop rest
            | Text sentinel :: rest when sentinel = printNewlineSentinel ->
                builder.Append('\n') |> ignore
                column <- 0
                suppressSeparator <- true
                loop rest
            | Text sentinel :: rest when sentinel = printPlingSentinel ->
                // '!': one space between items, none at the start of the line.
                if column > 0 && (builder.Length = 0 || builder[builder.Length - 1] <> ' ') then appendSpaces 1
                suppressSeparator <- true
                loop rest
            | Text sentinel :: target :: rest when sentinel = printToSentinel ->
                // 'TO n': pad to column n (0-based).
                let targetColumn = RuntimeValues.toInt target
                if targetColumn > column then appendSpaces (targetColumn - column)
                suppressSeparator <- true
                loop rest
            | value :: rest ->
                appendText (RuntimeValues.formatOutputValue value)
                loop rest

        loop values
        builder.ToString()

    let formatPrintLine values = formatPrintLineAt 0 values

    let splitInputLine (line: string option) =
        match line with
        | Some text ->
            text.Split([| ',' |], StringSplitOptions.None)
            |> Array.toList
            |> List.map (fun segment -> segment.Trim())
        | None -> []

    let parseInputValue expectedType raw =
        match expectedType with
        | InputString -> Text raw
        | InputFloat ->
            match Double.TryParse(raw, NumberStyles.Float ||| NumberStyles.AllowThousands, CultureInfo.InvariantCulture) with
            | true, number -> RuntimeValues.ofFloat number
            | false, _ -> RuntimeValues.ofFloat 0.0
        | InputInt ->
            match Int32.TryParse(raw, NumberStyles.Integer, CultureInfo.InvariantCulture) with
            | true, number -> RuntimeValues.ofInt number
            | false, _ -> RuntimeValues.ofInt 0
