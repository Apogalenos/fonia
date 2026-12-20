namespace Fonia.Vectors

open System

/// <summary>
/// One line of a manifest: a stored vector and what is known about it.
/// </summary>
type ManifestEntry =
    {
        /// The path of the vector file relative to the manifest's folder, with forward slashes and the extension.
        EntryPath: string
        /// The SHA-256 of the file's bytes, 64 lowercase hexadecimal digits.
        EntryChecksum: string
        /// The number of elements.
        EntryCount: int
        /// The sizes of the dimensions, whose product is the count.
        EntryShape: int list
        /// The versions of the generator, as written in the manifest.
        EntryGenerator: string
    }

/// <summary>
/// Why a manifest's text is not accepted. Line numbers start at one.
/// </summary>
type ManifestError =
    | FinalLineFeedMissing
    | FieldCountWrong of line: int * found: int
    | PathInvalid of line: int * found: string
    | ChecksumInvalid of line: int * found: string
    | CountInvalid of line: int * found: string
    | ShapeInvalid of line: int * found: string
    | CountShapeDiffer of line: int * count: int * shape: int list
    | GeneratorInvalid of line: int * found: string
    | PathsNotAscending of line: int * found: string

module Manifest =

    [<Literal>]
    let private LargestCount = 2147483647

    /// <summary>
    /// The value of a run of ASCII decimal digits, when it fits an int.
    /// </summary>
    /// <param name="digits">The digits, each between zero and nine.</param>
    /// <returns>The value, or None when it exceeds the largest int.</returns>
    let private valueOfDigits digits =
        digits
        |> List.fold
            (fun total digit ->
                match total with
                | None -> None
                | Some held ->
                    let place = int digit - int '0'

                    if held > (LargestCount - place) / 10 then
                        None
                    else
                        Some(held * 10 + place))
            (Some 0)

    /// <summary>
    /// Names a count field: ASCII decimal digits, without a leading zero, at most the largest int.
    /// </summary>
    /// <param name="text">The field's text.</param>
    /// <returns>The count when the text is one.</returns>
    let private (|CountField|_|) text =
        match text |> Seq.toList with
        | [] -> None
        | '0' :: [] -> Some 0
        | '0' :: _ -> None
        | characters when characters |> List.forall Char.IsAsciiDigit -> valueOfDigits characters
        | _ -> None

    /// <summary>
    /// The count a field states, when it states one.
    /// </summary>
    /// <param name="text">The field's text.</param>
    /// <returns>The count, or None when the text is not a count.</returns>
    let private countOf text =
        match text with
        | CountField count -> Some count
        | _ -> None

    /// <summary>
    /// Names a shape field: sizes joined by a lowercase x, each a count field.
    /// </summary>
    /// <param name="text">The field's text.</param>
    /// <returns>The sizes when the text is one.</returns>
    let private (|ShapeField|_|) text =
        match text with
        | "" -> None
        | _ ->
            match text.Split 'x' |> Array.toList |> List.map countOf with
            | sizes when sizes |> List.forall Option.isSome -> sizes |> List.choose id |> Some
            | _ -> None

    /// <summary>
    /// The product of the sizes of a shape, when it fits the largest count.
    /// </summary>
    /// <param name="shape">The sizes, each non-negative.</param>
    /// <returns>The product, or None when it exceeds the largest int; a shape holding zero has product zero.</returns>
    let private productOf shape =
        if shape |> List.contains 0 then
            Some 0
        else
            shape
            |> List.fold
                (fun total size ->
                    match total with
                    | None -> None
                    | Some held ->
                        match int64 held * int64 size with
                        | product when product > int64 LargestCount -> None
                        | product -> Some(int product))
                (Some 1)

    /// <summary>
    /// Checks that a name is one or more non-empty segments of lowercase letters, digits, hyphens and underscores.
    /// </summary>
    /// <param name="name">The name, with segments separated by slashes.</param>
    /// <returns>True when every segment uses only the allowed characters.</returns>
    let isPlainName name =
        (name
         |> String.forall (fun character ->
             Char.IsAsciiLetterLower character
             || Char.IsAsciiDigit character
             || character = '-'
             || character = '_'
             || character = '/'))
        && (name.Split '/' |> Array.forall (fun segment -> segment <> ""))

    /// <summary>
    /// Names a path field: a plain name with the extension.
    /// </summary>
    /// <param name="path">The field's text.</param>
    /// <returns>True when the text ends with the extension and its stem is a plain name.</returns>
    let private (|PathField|_|) path =
        match path with
        | "" -> false
        | _ ->
            path.EndsWith(".f64", StringComparison.Ordinal)
            && isPlainName (path.Substring(0, String.length path - 4))

    /// <summary>
    /// Names a checksum field: sixty-four lowercase hexadecimal digits.
    /// </summary>
    /// <param name="text">The field's text.</param>
    /// <returns>True when the text is sixty-four digits from zero to nine and a to f.</returns>
    let private (|ChecksumField|_|) text =
        String.length text = 64 && text |> String.forall Char.IsAsciiHexDigitLower

    /// <summary>
    /// Names a generator field: non-empty printable ASCII.
    /// </summary>
    /// <param name="text">The field's text.</param>
    /// <returns>True when every character lies between space and tilde.</returns>
    let private (|GeneratorField|_|) text =
        text <> ""
        && text |> String.forall (fun character -> character >= ' ' && character <= '~')

    /// <summary>
    /// Checks the path field of a line.
    /// </summary>
    /// <param name="lineNumber">The line's number.</param>
    /// <param name="path">The path field.</param>
    /// <returns>Unit, or the line and the invalid path.</returns>
    let private pathAccepted lineNumber path =
        match path with
        | PathField -> Ok()
        | _ -> Error(PathInvalid(lineNumber, path))

    /// <summary>
    /// Checks the checksum field of a line.
    /// </summary>
    /// <param name="lineNumber">The line's number.</param>
    /// <param name="text">The checksum field.</param>
    /// <returns>Unit, or the line and the invalid checksum.</returns>
    let private checksumAccepted lineNumber text =
        match text with
        | ChecksumField -> Ok()
        | _ -> Error(ChecksumInvalid(lineNumber, text))

    /// <summary>
    /// Reads the count field of a line.
    /// </summary>
    /// <param name="lineNumber">The line's number.</param>
    /// <param name="text">The count field.</param>
    /// <returns>The count, or the line and the invalid field.</returns>
    let private countAccepted lineNumber text =
        match text with
        | CountField count -> Ok count
        | _ -> Error(CountInvalid(lineNumber, text))

    /// <summary>
    /// Reads the shape field of a line.
    /// </summary>
    /// <param name="lineNumber">The line's number.</param>
    /// <param name="text">The shape field.</param>
    /// <returns>The sizes, or the line and the invalid field.</returns>
    let private shapeAccepted lineNumber text =
        match text with
        | ShapeField shape -> Ok shape
        | _ -> Error(ShapeInvalid(lineNumber, text))

    /// <summary>
    /// Checks that the count of a line is the product of its shape.
    /// </summary>
    /// <param name="lineNumber">The line's number.</param>
    /// <param name="count">The count field's value.</param>
    /// <param name="shape">The shape field's sizes.</param>
    /// <returns>Unit, or the line, the count and the shape that differ.</returns>
    let private productAccepted lineNumber count shape =
        match productOf shape with
        | Some product when product = count -> Ok()
        | _ -> Error(CountShapeDiffer(lineNumber, count, shape))

    /// <summary>
    /// Checks the generator field of a line.
    /// </summary>
    /// <param name="lineNumber">The line's number.</param>
    /// <param name="text">The generator field.</param>
    /// <returns>Unit, or the line and the invalid generator.</returns>
    let private generatorAccepted lineNumber text =
        match text with
        | GeneratorField -> Ok()
        | _ -> Error(GeneratorInvalid(lineNumber, text))

    /// <summary>
    /// Checks that a path follows the previous path in ordinal order.
    /// </summary>
    /// <param name="lineNumber">The line's number.</param>
    /// <param name="previous">The path of the previous line, when there is one.</param>
    /// <param name="path">The path of this line.</param>
    /// <returns>Unit, or the line and the path that does not ascend.</returns>
    let private orderAccepted lineNumber previous path =
        match previous with
        | Some earlier when String.CompareOrdinal(earlier, path) >= 0 -> Error(PathsNotAscending(lineNumber, path))
        | _ -> Ok()

    /// <summary>
    /// Splits a line at its tabs, keeping a blank line as one empty field.
    /// </summary>
    /// <param name="line">The line's text.</param>
    /// <returns>The fields.</returns>
    let private fieldsOf line =
        match line with
        | "" -> [ "" ]
        | _ -> line.Split '\t' |> Array.toList

    /// <summary>
    /// Reads the count and the shape of a line and checks that the count is the product of the shape.
    /// </summary>
    /// <param name="lineNumber">The line's number.</param>
    /// <param name="countText">The count field.</param>
    /// <param name="shapeText">The shape field.</param>
    /// <returns>The count and the shape, or the first fault among the three checks.</returns>
    let private countAndShape lineNumber countText shapeText =
        countAccepted lineNumber countText
        |> Result.bind (fun count ->
            shapeAccepted lineNumber shapeText
            |> Result.bind (fun shape -> productAccepted lineNumber count shape |> Result.map (fun () -> count, shape)))

    /// <summary>
    /// Reads one line's five fields into an entry, judging the fields in order.
    /// </summary>
    /// <param name="lineNumber">The line's number.</param>
    /// <param name="previous">The path of the previous line, when there is one.</param>
    /// <param name="fields">The fields split at the tabs.</param>
    /// <returns>The entry, or the first fault of the line.</returns>
    let private entryLine lineNumber previous fields =
        match fields with
        | [ path; checksum; countText; shapeText; generator ] ->
            pathAccepted lineNumber path
            |> Result.bind (fun () -> checksumAccepted lineNumber checksum)
            |> Result.bind (fun () -> countAndShape lineNumber countText shapeText)
            |> Result.bind (fun (count, shape) ->
                generatorAccepted lineNumber generator
                |> Result.bind (fun () -> orderAccepted lineNumber previous path)
                |> Result.map (fun () ->
                    { EntryPath = path
                      EntryChecksum = checksum
                      EntryCount = count
                      EntryShape = shape
                      EntryGenerator = generator }))
        | _ -> Error(FieldCountWrong(lineNumber, List.length fields))

    /// <summary>
    /// Reads the lines left, carrying the entries accepted and the path of the previous line.
    /// </summary>
    /// <param name="lineNumber">The number of the next line.</param>
    /// <param name="previous">The path of the previous line, when there is one.</param>
    /// <param name="entries">The entries accepted so far, in reverse.</param>
    /// <param name="remaining">The lines not yet read.</param>
    /// <returns>The entries in reverse, or the first fault.</returns>
    [<TailCall>]
    let rec private collect lineNumber previous entries remaining =
        match remaining with
        | [] -> Ok entries
        | line :: rest ->
            match entryLine lineNumber previous (fieldsOf line) with
            | Error fault -> Error fault
            | Ok entry -> collect (lineNumber + 1) (Some entry.EntryPath) (entry :: entries) rest

    /// <summary>
    /// Reads the text of a manifest.
    /// </summary>
    /// <param name="text">The whole text.</param>
    /// <returns>The entries in file order, or the first fault.</returns>
    let parse text =
        match text with
        | "" -> Ok []
        | _ when not (text.EndsWith("\n", StringComparison.Ordinal)) -> Error FinalLineFeedMissing
        | _ ->
            let pieces = text.Split '\n' |> Array.toList
            let terminated = pieces |> List.take (List.length pieces - 1)
            collect 1 None [] terminated |> Result.map List.rev
