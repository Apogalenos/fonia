module Fonia.Examples.Tests.ExampleScan

open System.Text.RegularExpressions

/// <summary>
/// One fault found in the text of an example, with its line (counted from 1).
/// </summary>
type Finding =
    | UnusedBinding of line: int * name: string
    | TabCharacter of line: int
    | BodyNotFourSpacesIn of line: int
    | PaddedSpaces of line: int
    | LineTooLong of line: int * length: int
    | TrailingPipe of line: int

/// <summary>
/// What a fenced block of the rules document says it is.
/// </summary>
type FenceKind =
    | Real
    | Surface
    | Rejected
    | RejectedCaught
    | Untagged of info: string

/// <summary>
/// A fenced F# block of a Markdown document.
/// </summary>
type Fence =
    {
        /// <summary>The tag written after the language on the opening line.</summary>
        Kind: FenceKind
        /// <summary>The line of the document that holds the first line of the block, counted from 1.</summary>
        StartLine: int
        /// <summary>The text of the nearest heading above the block, with its marks.</summary>
        Heading: string
        /// <summary>The lines of the block, joined with line feeds, without the fences.</summary>
        Text: string
    }

let maximumLineLength = 120

/// <summary>
/// Splits text into lines, dropping a trailing carriage return from each line.
/// </summary>
/// <param name="text">The text to split.</param>
/// <returns>The lines, counted from the first.</returns>
let private splitLines text =
    Regex.Split(text, "\n")
    |> Array.map (fun line ->
        match line.EndsWith "\r" with
        | true -> line.Substring(0, String.length line - 1)
        | false -> line)
    |> Array.toList

/// <summary>
/// Replaces the content of each single-line string literal with underscores, keeping its quotes.
/// </summary>
/// <param name="line">The line to view as code.</param>
/// <returns>The code view of the line.</returns>
let private codeView line =
    let step (inString, escaped, built) character =
        match inString, escaped, character with
        | _, true, _ -> true, false, '_' :: built
        | true, false, '\\' -> true, true, '_' :: built
        | true, false, '"' -> false, false, '"' :: built
        | true, false, _ -> true, false, '_' :: built
        | false, _, '"' -> true, false, '"' :: built
        | false, _, _ -> false, false, character :: built
    match String.length line with
    | 0 -> ""
    | _ ->
        let _, _, characters = line.ToCharArray() |> Array.fold step (false, false, [])
        characters |> List.rev |> List.toArray |> System.String

/// <summary>
/// The number of leading space characters of a line.
/// </summary>
/// <param name="line">The line to measure.</param>
/// <returns>The indentation of the line.</returns>
let private indentOf line = Regex.Match(line, "^ *").Length

/// <summary>
/// Whether a line holds nothing but spaces.
/// </summary>
/// <param name="line">The line to test.</param>
/// <returns>True when the line is blank or only spaces.</returns>
let private isBlankLine line = indentOf line = String.length line

/// <summary>
/// Whether the trimmed end of a code view opens a body.
/// </summary>
/// <param name="trimmedCode">The code view of a line with trailing spaces removed.</param>
/// <returns>True when the line ends with a lone assignment equals sign.</returns>
let private opensBody trimmedCode =
    match String.length trimmedCode with
    | 0 -> false
    | length ->
        trimmedCode[length - 1] = '='
        && (length = 1 || trimmedCode[length - 2] = ' ')

/// <summary>
/// The zero-based index of the first line from a start that is not blank.
/// </summary>
/// <param name="lines">The lines of the example.</param>
/// <param name="start">The zero-based index to start from.</param>
/// <returns>The index of the next non-blank line, or None when none follows.</returns>
let private nextNonBlankIndex lines start =
    lines
    |> Array.indexed
    |> Array.skip start
    |> Array.tryFind (fun (_, line) -> not (isBlankLine line))
    |> Option.map fst

/// <summary>
/// The line a finding points at.
/// </summary>
/// <param name="found">The finding.</param>
/// <returns>The line, counted from 1.</returns>
let private findingLine found =
    match found with
    | UnusedBinding(line, _)
    | TabCharacter line
    | BodyNotFourSpacesIn line
    | PaddedSpaces line
    | LineTooLong(line, _)
    | TrailingPipe line -> line

/// <summary>
/// The layout findings of one line of an example.
/// </summary>
/// <param name="lines">The lines of the example.</param>
/// <param name="index">The zero-based index of the line to scan.</param>
/// <returns>The findings at that line and at the line below a body that it opens.</returns>
let private layoutAtLine lines index =
    let line = Array.get lines index
    let number = index + 1
    let code = codeView line
    let trimmedCode = Regex.Replace(code, " +$", "")
    let here =
        [ if String.exists (fun character -> character = '\t') line then
              TabCharacter number
          if String.length line > maximumLineLength then
              LineTooLong(number, String.length line)
          if trimmedCode.EndsWith "|>" || trimmedCode.EndsWith "<|" then
              TrailingPipe number
          if Regex.IsMatch(code, @"\S {2,}\S") then
              PaddedSpaces number ]
    let below =
        match opensBody trimmedCode, nextNonBlankIndex lines (index + 1) with
        | true, Some nextIndex when indentOf (Array.get lines nextIndex) <> indentOf line + 4 -> [ BodyNotFourSpacesIn(nextIndex + 1) ]
        | _ -> []
    here @ below

/// <summary>
/// The faults of layout of an example that a scan of its text can see.
/// </summary>
/// <param name="text">The text of the example.</param>
/// <returns>The findings, in the order of their lines.</returns>
let layout text =
    let lines = splitLines text |> Array.ofList
    lines
    |> Array.indexed
    |> Array.toList
    |> List.collect (fun (index, _) -> layoutAtLine lines index)
    |> List.sortBy findingLine

/// <summary>
/// Whether a line starts at column zero with the keyword of a top-level binding.
/// </summary>
/// <param name="line">The line to test.</param>
/// <returns>True when the line is a top-level let binding.</returns>
let private isTopLevelBinding line =
    String.length line >= 4
    && line.StartsWith "let"
    && (line[3] = ' ' || line[3] = '\t')

/// <summary>
/// Removes the binding modifiers from the start of the text after let.
/// </summary>
/// <param name="text">The text after the keyword let.</param>
/// <returns>The text after its binding modifiers.</returns>
let private stripModifiers text =
    let trimmed =
        match String.length text with
        | 0 -> ""
        | _ -> text.TrimStart()
    Regex.Replace(trimmed, @"^(?:(?:rec|inline|private|internal|mutable)\s+)*", "")

/// <summary>
/// The valid, distinct, non-wildcard names among comma-separated or bar-separated parts.
/// </summary>
/// <param name="parts">The parts that may hold binding names.</param>
/// <returns>The binding names, in their written order.</returns>
let private namesOfParts parts =
    parts
    |> Array.map (fun part ->
        match String.length part with
        | 0 -> ""
        | _ -> part.Trim())
    |> Array.filter (fun name -> name <> "" && name <> "_" && Regex.IsMatch(name, @"^[A-Za-z_][A-Za-z0-9_']*$"))
    |> Array.distinct
    |> Array.toList

/// <summary>
/// The names a top-level let binding defines.
/// </summary>
/// <param name="line">The code view of the binding line.</param>
/// <returns>The names the binding defines, empty for an unrecognised form.</returns>
let private parseBindingNames line =
    let afterLet =
        match String.length line with
        | 0 -> ""
        | _ ->
            match line.StartsWith "let" with
            | true -> line.Substring 3
            | false -> ""
    let remainder = stripModifiers afterLet
    match remainder.StartsWith "(|", remainder.StartsWith "(" with
    | true, _ ->
        match remainder.IndexOf "|)" with
        | -1 -> []
        | found -> namesOfParts (remainder.Substring(2, found - 2).Split '|')
    | false, true ->
        match remainder.IndexOf ')' with
        | -1 -> []
        | found -> namesOfParts (remainder.Substring(1, found - 1).Split ',')
    | false, false ->
        let first = Regex.Match(remainder, @"^[A-Za-z_][A-Za-z0-9_']*")
        match first.Success with
        | false -> []
        | true ->
            let name = first.Value
            let afterName = remainder.Substring first.Length
            match afterName.TrimStart().StartsWith "," with
            | false ->
                match name with
                | "_" -> []
                | _ -> [ name ]
            | true -> namesOfParts (Regex.Replace(remainder, "=.*$", "").Split ',')

/// <summary>
/// Whether a line ends the extent of the binding above it.
/// </summary>
/// <param name="line">The line to test.</param>
/// <returns>True when the line starts at column zero and does not continue the binding.</returns>
let private endsBindingExtent line =
    let startsAtColumnZero =
        String.length line > 0 && not (System.Char.IsWhiteSpace line[0])
    let continues =
        line.StartsWith ")"
        || line.StartsWith "]"
        || line.StartsWith "}"
        || line.StartsWith "|>"
    startsAtColumnZero && not continues

/// <summary>
/// The index of the last line of a binding's extent.
/// </summary>
/// <param name="lines">The lines of the example.</param>
/// <param name="start">The zero-based index of the binding's line.</param>
/// <returns>The zero-based index of the last line in its extent.</returns>
let private extentEnd lines start =
    lines
    |> Array.indexed
    |> Array.skip (start + 1)
    |> Array.tryFind (fun (_, line) -> endsBindingExtent line)
    |> Option.map (fun (index, _) -> index - 1)
    |> Option.defaultValue (Array.length lines - 1)

/// <summary>
/// Whether a name occurs as a whole word in the code views from a start onwards.
/// </summary>
/// <param name="codeLines">The code views of the example's lines.</param>
/// <param name="start">The zero-based index of the first line to search.</param>
/// <param name="name">The name to search for.</param>
/// <returns>True when the name is used after the start.</returns>
let private mentionsName codeLines start name =
    let pattern = @"(?<![\w'.])" + Regex.Escape name + @"(?![\w'])"
    codeLines
    |> Array.skip start
    |> Array.exists (fun code -> String.length code > 0 && Regex.IsMatch(code, pattern))

/// <summary>
/// The top-level bindings of an example that nothing after them uses and that are not the last binding.
/// </summary>
/// <param name="text">The text of the example.</param>
/// <returns>The findings, in the order of their lines.</returns>
let unused text =
    let lines = splitLines text |> Array.ofList
    let codeLines = lines |> Array.map codeView
    let bindings =
        lines
        |> Array.indexed
        |> Array.choose (fun (index, line) ->
            match isTopLevelBinding line with
            | true -> Some(index, parseBindingNames codeLines[index])
            | false -> None)
        |> Array.toList
    match bindings with
    | [] -> []
    | _ ->
        let lastIndex = bindings |> List.map fst |> List.max
        bindings
        |> List.collect (fun (index, names) ->
            match index = lastIndex with
            | true -> []
            | false ->
                let after = extentEnd lines index + 1
                names
                |> List.filter (fun name -> not (mentionsName codeLines after name))
                |> List.map (fun name -> UnusedBinding(index + 1, name)))

/// <summary>
/// Every fault of an example: its layout and its unused bindings, except the names that are allowed.
/// </summary>
/// <param name="allowedNames">The names whose unused definition is allowed, each with a reason in the allow-file.</param>
/// <param name="text">The text of the example.</param>
/// <returns>The findings, in the order of their lines.</returns>
let findings allowedNames text =
    let unusedFindings =
        unused text
        |> List.filter (fun found ->
            match found with
            | UnusedBinding(_, name) -> not (Set.contains name allowedNames)
            | TabCharacter _
            | BodyNotFourSpacesIn _
            | PaddedSpaces _
            | LineTooLong _
            | TrailingPipe _ -> true)
    layout text @ unusedFindings |> List.sortBy findingLine

/// <summary>
/// The info string of a line that opens a fenced block.
/// </summary>
/// <param name="line">The line to test.</param>
/// <returns>Some with the trimmed info string after three backticks, or None.</returns>
let private fenceInfo line =
    let trimmed =
        match String.length line with
        | 0 -> ""
        | _ -> line.Trim()
    match trimmed.StartsWith "```" with
    | true -> Some((trimmed.Substring 3).Trim())
    | false -> None

/// <summary>
/// The kind of an F# fence named by its info string.
/// </summary>
/// <param name="info">The trimmed info string of the opening fence line.</param>
/// <returns>The kind of the fence.</returns>
let private fenceKind info =
    match info with
    | "fsharp real" -> Real
    | "fsharp surface" -> Surface
    | "fsharp rejected" -> Rejected
    | "fsharp rejected caught" -> RejectedCaught
    | _ -> Untagged info

/// <summary>
/// Collects the lines of a fenced block up to its closing fence.
/// </summary>
/// <param name="lines">The numbered lines after the opening fence line.</param>
/// <returns>The lines of the block and the lines after its closing fence.</returns>
let rec private collectFenceBody lines =
    match lines with
    | [] -> [], []
    | (_, line) :: rest ->
        let trimmed =
            match String.length line with
            | 0 -> ""
            | _ -> line.Trim()
        match trimmed = "```" with
        | true -> [], rest
        | false ->
            let body, remaining = collectFenceBody rest
            (line :: body, remaining)

/// <summary>
/// Parses the fenced blocks of one language of a Markdown document.
/// </summary>
/// <param name="language">The word the info string of a wanted block starts with.</param>
/// <param name="lines">The numbered lines left to scan.</param>
/// <param name="heading">The nearest heading above the lines.</param>
/// <returns>The blocks of that language in the remaining lines, in document order.</returns>
let rec private parseFences language lines heading =
    match lines with
    | [] -> []
    | (number, line) :: rest ->
        let trimmed =
            match String.length line with
            | 0 -> ""
            | _ -> line.Trim()
        match trimmed.StartsWith "#" with
        | true -> parseFences language rest trimmed
        | false ->
            match fenceInfo line with
            | None -> parseFences language rest heading
            | Some info ->
                let body, remaining = collectFenceBody rest
                match info.StartsWith(string language) with
                | false -> parseFences language remaining heading
                | true ->
                    { Kind = fenceKind info
                      StartLine = number + 1
                      Heading = heading
                      Text = String.concat "\n" body }
                    :: parseFences language remaining heading

/// <summary>
/// The fenced blocks of one language in a Markdown document, each with its tag and the heading above it.
/// </summary>
/// <param name="language">The word the info string of a wanted block starts with: fsharp, csharp or xml.</param>
/// <param name="markdown">The text of the document.</param>
/// <returns>The blocks, in the order of the document.</returns>
let fencesIn language markdown =
    splitLines markdown
    |> List.indexed
    |> List.map (fun (index, line) -> index + 1, line)
    |> fun lines -> parseFences language lines ""

/// <summary>
/// The fenced F# blocks of a Markdown document, each with its tag and the heading above it.
/// </summary>
/// <param name="markdown">The text of the document.</param>
/// <returns>The blocks, in the order of the document.</returns>
let fences markdown = fencesIn "fsharp" markdown
