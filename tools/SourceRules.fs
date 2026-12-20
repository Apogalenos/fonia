module Fonia.Tools.SourceRules

open System
open System.Text.RegularExpressions

/// <summary>
/// One finding of a rule, with the line it is on counted from 1 and the sentence that says what is wrong.
/// </summary>
type Problem =
    {
        /// The line of the finding, counted from 1.
        Line: int
        /// What is wrong and which rule says so.
        Message: string
    }

/// <summary>
/// The head of a function or member as read from one line: its name, the named parameters it takes and whether it is a member.
/// </summary>
type private Declaration =
    {
        /// The name of the function or member.
        Name: string
        /// The named parameters found on the line.
        Parameters: string list
        /// True for a member, an abstract member or a constructor, which need documentation at any depth.
        IsMember: bool
    }

/// <summary>
/// What one reading of a file finds: the interiors of its literals and the starts of its comments.
/// </summary>
type private Scan =
    {
        /// The ranges of characters inside string and character literals.
        Blanked: (int * int) list
        /// The positions where a comment other than a documentation line begins.
        Comments: int list
    }

/// <summary>
/// What kind of declaration opens a block, which decides whether a definition inside it is at module level and whether a
/// field line inside it belongs to a record.
/// </summary>
type private Scope =
    | ModuleScope
    | TypeScope
    | OtherScope

/// <summary>
/// A line without its leading blanks.
/// </summary>
/// <param name="line">Any text.</param>
/// <returns>The text with its leading white space removed.</returns>
let private trimmedStart line = (string line).TrimStart()

/// <summary>
/// Finds where a literal that opens with a double quote at the given position ends.
/// </summary>
/// <param name="text">The source text.</param>
/// <param name="start">The index of the opening quote.</param>
/// <returns>The index just after the closing quote, or the length of the text when the literal is never closed.</returns>
let private stringEnd text start =
    let length = String.length text
    let isVerbatim = start > 0 && text[start - 1] = '@'
    let isTriple = start + 2 < length && text[start + 1] = '"' && text[start + 2] = '"'
    let rec plain index =
        match index >= length with
        | true -> length
        | false ->
            match text[index] with
            | '\\' -> plain (index + 2)
            | '"' -> index + 1
            | _ -> plain (index + 1)
    let rec verbatim index =
        match index >= length with
        | true -> length
        | false ->
            match text[index], index + 1 < length && text[index + 1] = '"' with
            | '"', true -> verbatim (index + 2)
            | '"', false -> index + 1
            | _ -> verbatim (index + 1)
    match isTriple, isVerbatim with
    | true, _ ->
        match text.IndexOf("\"\"\"", startIndex = start + 3, comparisonType = StringComparison.Ordinal) with
        | -1 -> length
        | found -> found + 3
    | false, true -> verbatim (start + 1)
    | false, false -> plain (start + 1)

/// <summary>
/// Finds where a block comment that opens at the given position ends, counting nested block comments.
/// </summary>
/// <param name="text">The source text.</param>
/// <param name="start">The index of the opening parenthesis of the comment.</param>
/// <returns>The index just after the matching close, or the length of the text when it is never closed.</returns>
let private blockCommentEnd text start =
    let length = String.length text
    let rec walk index depth =
        match index + 1 >= length, depth with
        | true, _ -> length
        | false, 0 -> index
        | false, _ ->
            match text[index], text[index + 1] with
            | '(', '*' -> walk (index + 2) (depth + 1)
            | '*', ')' -> walk (index + 2) (depth - 1)
            | _ -> walk (index + 1) depth
    walk (start + 2) 1

/// <summary>
/// Reads the source once, noting the interior of every string and character literal and the start of every comment.
/// </summary>
/// <param name="text">The source text of an F# file.</param>
/// <returns>The ranges to blank and the positions where a comment other than a documentation line begins.</returns>
let private scan text =
    let length = String.length text
    let onlyBlanksBefore index =
        let lineStart = text.LastIndexOf('\n', startIndex = max 0 (index - 1)) + 1
        text.Substring(lineStart, index - lineStart) |> String.forall Char.IsWhiteSpace
    let rec walk index blanked comments =
        match index >= length with
        | true -> { Blanked = blanked; Comments = List.rev comments }
        | false ->
            match text[index] with
            | '"' ->
                let finish = stringEnd text index
                walk finish ((index + 1, max (index + 1) (finish - 1)) :: blanked) comments
            | '\'' when index + 2 < length && text[index + 1] <> '\\' && text[index + 2] = '\'' ->
                walk (index + 3) ((index + 1, index + 2) :: blanked) comments
            | '\'' when index + 1 < length && text[index + 1] = '\\' ->
                match text.IndexOf('\'', startIndex = index + 2) with
                | -1 -> walk (index + 1) blanked comments
                | close when close - index <= 10 -> walk (close + 1) ((index + 1, close) :: blanked) comments
                | _ -> walk (index + 1) blanked comments
            | '/' when index + 1 < length && text[index + 1] = '/' ->
                let isDocumentation =
                    index + 2 < length && text[index + 2] = '/' && not (index + 3 < length && text[index + 3] = '/') && onlyBlanksBefore index
                let finish =
                    match text.IndexOf('\n', startIndex = index) with
                    | -1 -> length
                    | found -> found
                match isDocumentation with
                | true -> walk finish blanked comments
                | false -> walk finish blanked (index :: comments)
            | '(' when index + 1 < length && text[index + 1] = '*' ->
                match index + 2 < length && text[index + 2] = ')' with
                | true -> walk (index + 3) blanked comments
                | false -> walk (blockCommentEnd text index) blanked (index :: comments)
            | _ -> walk (index + 1) blanked comments
    walk 0 [] []

/// <summary>
/// Replaces the interior of every string and character literal by spaces, keeping line ends, so that a line-based reading
/// never mistakes the text of a literal for code.
/// </summary>
/// <param name="text">The source text of an F# file.</param>
/// <returns>The same text with literal interiors blanked.</returns>
let private blanked text =
    let characters = (string text).ToCharArray()
    (scan text).Blanked
    |> List.iter (fun (first, last) ->
        for index in first .. last - 1 do
            match characters[index] with
            | '\n'
            | '\r' -> ()
            | _ -> characters[index] <- ' ')
    new String(characters)

/// <summary>
/// The line number, counted from 1, of a position in the text.
/// </summary>
/// <param name="text">The source text.</param>
/// <param name="index">A position in the text.</param>
/// <returns>The line the position is on.</returns>
let private lineOf text index =
    1 + (text |> Seq.take index |> Seq.filter (fun character -> character = '\n') |> Seq.length)

/// <summary>
/// Finds every comment of an F# file, which CONTRIBUTING.md forbids: a line or trailing comment, a block comment, a separator.
/// Documentation lines, text inside literals and the multiplication operator in parentheses are not comments.
/// </summary>
/// <param name="text">The source text of an F# file.</param>
/// <returns>One problem for each comment, with its line.</returns>
let commentProblems text =
    (scan text).Comments
    |> List.map (fun index -> { Line = lineOf text index; Message = "a comment (CONTRIBUTING.md): remove it or move the reason into the function's remarks" })

let private attributes = Regex(@"^(\[<[^\]]*>\]\s*)+")
let private moduleHead = Regex(@"^module\s+[\w.]+\s*=\s*$")
let private typeHead = Regex(@"^(?:type\s+[^=]*|and\s+(?:\[<[^\]]*>\]\s*)*(?:(?:private|internal|public)\s+)?[A-Z][^=]*)=")
let private exceptionHead = Regex(@"^exception\s+[A-Za-z_]")
let private letHead =
    Regex(
        @"^(let|and)\s+(?:rec\s+)?(?:inline\s+)?(?:(?:private|internal|public)\s+)?(?:inline\s+)?(?:mutable\s+)?(?<name>``[^`]+``|\(\|[^)]*\|\)|[A-Za-z_][\w']*)(?<rest>.*)$"
    )
let private memberHead =
    Regex(
        @"^(?:static\s+)?(?:member|override|default)\s+(?:(?:private|internal|inline)\s+)*(?:(?:[A-Za-z_]\w*)\.)?(?<name>[A-Za-z_][\w']*)(?<rest>.*)$"
    )
let private abstractHead = Regex(@"^(?:static\s+)?abstract\s+(?:member\s+)?(?<name>[A-Za-z_][\w']*)\s*:(?<rest>.*)$")
let private constructorHead = Regex(@"^new\s*(?<rest>\(.*)$")
let private valueRest = Regex(@"^\s*(<[^>]*>)?\s*(:[^=]*)?=")
let private identifier = Regex(@"^[A-Za-z_][\w']*")
let private fieldNames = Regex(@"(?:^|[{;])\s*[A-Z][A-Za-z0-9_]*\s*:(?!:)")
let private fieldLine = Regex(@"^\{?\s*[A-Z][A-Za-z0-9_]*\s*:(?!:)")

/// <summary>
/// Splits the parameter part of a definition at the top level into its atoms: words, and bracketed groups kept whole.
/// </summary>
/// <param name="rest">The text after the name of a function, up to and including its equals sign when it is on the line.</param>
/// <returns>The atoms before the first top-level equals sign or colon.</returns>
let private atoms rest =
    let step (depth, current, found, finished) character =
        match finished, character, depth with
        | true, _, _ -> depth, current, found, true
        | false, ('=' | ':'), 0 -> depth, current, found, true
        | false, ' ', 0 ->
            match current with
            | "" -> depth, current, found, false
            | held -> depth, "", held :: found, false
        | false, ('(' | '[' | '{'), _ -> depth + 1, current + string character, found, false
        | false, (')' | ']' | '}'), _ -> depth - 1, current + string character, found, false
        | false, _, _ -> depth, current + string character, found, false
    let _, last, found, _ = rest |> Seq.fold step (0, "", [], false)
    List.rev (match last with "" -> found | held -> held :: found)

/// <summary>
/// The names one part of a parameter pattern binds: a plain word, or the lower-case words after the union case a pattern destructures.
/// </summary>
/// <param name="part">One comma-separated part of a bracketed pattern, or a whole plain atom.</param>
/// <returns>The identifiers the part binds, so that `Duration nanoseconds` binds `nanoseconds` and not `Duration`.</returns>
let private boundNames part =
    let tokens =
        Regex.Matches(Regex.Replace(trimmedStart part, ":.*$", ""), @"[A-Za-z_][\w']*") |> Seq.map (fun found -> found.Value) |> List.ofSeq
    match tokens with
    | [] -> []
    | first :: rest when Char.IsUpper first[0] -> rest |> List.filter (fun name -> Char.IsLower name[0])
    | first :: _ -> [ first ]

/// <summary>
/// The names a parameter atom introduces: a plain word, or the names bound by each part of a bracketed tuple.
/// </summary>
/// <param name="atom">One parameter atom.</param>
/// <returns>The named parameters in it; wildcards, unit and record or list patterns name none.</returns>
let private namesIn atom =
    let whole = string atom
    let inner =
        match whole.StartsWith "(" && whole.EndsWith ")", whole.StartsWith "{" || whole.StartsWith "[" with
        | _, true -> [||]
        | true, _ -> whole.Substring(1, String.length whole - 2).Split ','
        | false, _ -> [| whole |]
    inner
    |> List.ofArray
    |> List.collect boundNames
    |> List.filter (fun name -> not (name.StartsWith "_") && not (List.contains name [ "struct"; "mutable"; "inline" ]))

/// <summary>
/// The names in a signature written with named parameters, such as an abstract member's.
/// </summary>
/// <param name="signature">The text after the colon of an abstract member.</param>
/// <returns>Each word that is followed by a colon.</returns>
let private namesInSignature signature =
    Regex.Matches(signature, @"\??([A-Za-z_][\w']*)\s*:")
    |> Seq.map (fun found -> found.Groups[1].Value)
    |> Seq.filter (fun name -> not (name.StartsWith "_"))
    |> List.ofSeq

/// <summary>
/// Reads a line as the head of a function or member, if it is one.
/// </summary>
/// <param name="line">A line of code with its attributes and indentation removed.</param>
/// <returns>The declaration, or nothing when the line is a value, a type or anything else.</returns>
let private declarationOf line =
    let letMatch = letHead.Match line
    let memberMatch = memberHead.Match line
    let abstractMatch = abstractHead.Match line
    let constructorMatch = constructorHead.Match line
    match letMatch.Success, memberMatch.Success, abstractMatch.Success, constructorMatch.Success with
    | true, _, _, _ ->
        let name = letMatch.Groups["name"].Value
        let rest = letMatch.Groups["rest"].Value
        match name = "struct" || valueRest.IsMatch rest with
        | true -> None
        | false ->
            let parameters = rest |> fun held -> Regex.Replace(held, @"^<[^>]*>", "") |> atoms |> List.collect namesIn
            Some { Name = name; Parameters = parameters; IsMember = false }
    | _, true, _, _ ->
        let name = memberMatch.Groups["name"].Value
        let parameters = memberMatch.Groups["rest"].Value |> atoms |> List.collect namesIn
        match name with
        | "val" -> Some { Name = name; Parameters = []; IsMember = true }
        | _ -> Some { Name = name; Parameters = parameters; IsMember = true }
    | _, _, true, _ ->
        Some { Name = abstractMatch.Groups["name"].Value; Parameters = namesInSignature abstractMatch.Groups["rest"].Value; IsMember = true }
    | _, _, _, true ->
        Some { Name = "new"; Parameters = constructorMatch.Groups["rest"].Value |> atoms |> List.collect namesIn; IsMember = true }
    | _ -> None

/// <summary>
/// Strips the leading attributes from a line of code.
/// </summary>
/// <param name="line">A line of code, indentation included.</param>
/// <returns>The line without indentation and without any attributes at its start.</returns>
let private withoutAttributes line = attributes.Replace(trimmedStart line, "")

/// <summary>
/// Whether a line holds nothing but attributes.
/// </summary>
/// <param name="line">A line of code.</param>
/// <returns>True when the line is only attributes.</returns>
let private isAttributeLine line =
    let trimmed = trimmedStart line
    trimmed.StartsWith "[<" && withoutAttributes line = ""

/// <summary>
/// Whether a line is a documentation line.
/// </summary>
/// <param name="line">A line of code.</param>
/// <returns>True when the line begins, after its indentation, with three slashes.</returns>
let private isDocumentation line = (trimmedStart line).StartsWith "///"

/// <summary>
/// The number of leading blanks of a line.
/// </summary>
/// <param name="line">A line of code.</param>
/// <returns>The indentation in characters.</returns>
let private indentOf line = String.length line - String.length (trimmedStart line)

/// <summary>
/// Whether the text of a documentation block is XML as the Visual Studio form has it: every piece of text sits inside an
/// opened element, and a summary is present.
/// </summary>
/// <param name="block">The lines of the block with the three slashes removed.</param>
/// <returns>True when the block is well formed in that sense.</returns>
let private isXml block =
    let joined = String.concat "\n" block
    let tags = Regex.Matches(joined, @"</?(summary|remarks|example|code|returns|param|typeparam|see|c|para)\b[^>]*>")
    let outsideTags = Regex.Replace(joined, @"<summary>.*?</summary>|<remarks>.*?</remarks>|<example>.*?</example>|<returns>.*?</returns>|<param\b[^>]*>.*?</param>|<typeparam\b[^>]*>.*?</typeparam>", "", RegexOptions.Singleline)
    joined.Contains "<summary>" && joined.Contains "</summary>" && tags.Count % 2 = 0 && String.IsNullOrWhiteSpace outsideTags

/// <summary>
/// The head of a definition across the lines it is written on: the line itself, and when it has no equals sign, the lines
/// indented deeper below it up to the one that carries the equals sign.
/// </summary>
/// <param name="rows">The lines of the file with literals blanked.</param>
/// <param name="index">The index of the first line of the definition.</param>
/// <returns>The head as one line of text, attributes removed.</returns>
let private headAt rows index =
    let first = withoutAttributes (Array.item index rows)
    let indent = indentOf (Array.item index rows)
    let below =
        rows
        |> Array.skip (index + 1)
        |> Array.truncate 12
        |> Array.takeWhile (fun row -> not (String.IsNullOrWhiteSpace row) && indentOf row > indent)
    match first.Contains "=", below |> Array.tryFindIndex (fun row -> row.Contains "=") with
    | true, _
    | false, None -> first
    | false, Some found -> String.concat " " (first :: (below |> Array.truncate (found + 1) |> Array.map trimmedStart |> List.ofArray))

/// <summary>
/// Finds the problems of documentation in an F# file, from CONTRIBUTING.md: a function or member without a
/// summary, a named parameter without its param element, a documentation block that is not XML and one that sits on
/// something other than a function or member.
/// </summary>
/// <param name="requireParameters">Whether a parameter without a param element is a problem; test facts are exempt from it by the caller.</param>
/// <param name="text">The source text of an F# file.</param>
/// <returns>One problem for each finding, with its line.</returns>
let documentationProblems requireParameters text =
    let rows = (blanked text).Split '\n' |> Array.map _.TrimEnd('\r')
    let blockAbove index =
        let start = rows |> Array.take index |> Array.rev |> Array.skipWhile isAttributeLine |> Array.takeWhile isDocumentation |> Array.rev
        start |> Array.map (fun row -> (trimmedStart row).Substring 3)
    let targetBelow index =
        rows |> Array.skip index |> Array.tryFindIndex (fun row -> not (isDocumentation row) && not (isAttributeLine row)) |> Option.map (fun offset -> index + offset)
    let isFact index =
        rows |> Array.take index |> Array.rev |> Array.takeWhile (fun row -> isAttributeLine row || isDocumentation row) |> Array.exists (fun row -> row.Contains "Fact" || row.Contains "Theory")
    let step (stack, problems) (index, row) =
        let code = withoutAttributes row
        match String.IsNullOrWhiteSpace row || isDocumentation row || isAttributeLine row with
        | true -> stack, problems
        | false ->
            let indent = indentOf row
            let parents = stack |> List.skipWhile (fun (held, _) -> held >= indent)
            let atModuleLevel = parents |> List.forall (fun (_, scope) -> scope = ModuleScope)
            let inType = parents |> List.tryHead |> Option.exists (fun (_, scope) -> scope = TypeScope)
            let declaration = declarationOf (headAt rows index)
            let isLetFunction = declaration |> Option.exists (fun held -> not held.IsMember)
            let needsDocumentation = declaration |> Option.exists (fun held -> held.IsMember || atModuleLevel)
            let block = blockAbove index
            let missing =
                match needsDocumentation, declaration with
                | true, Some held when Array.isEmpty block -> [ { Line = index + 1; Message = $"{held.Name} has no documentation (CONTRIBUTING.md)" } ]
                | true, Some held ->
                    let joined = String.concat "\n" block
                    let noSummary = if joined.Contains "<summary>" then [] else [ { Line = index + 1; Message = $"{held.Name} has no summary" } ]
                    let unnamed =
                        match requireParameters && not (isFact index) with
                        | false -> []
                        | true ->
                            held.Parameters
                            |> List.filter (fun name -> not (joined.Contains $"<param name=\"{name}\">"))
                            |> List.map (fun name -> { Line = index + 1; Message = $"{held.Name} documents no parameter {name}" })
                    noSummary @ unnamed
                | _ -> []
            let isModule = moduleHead.IsMatch code
            let isType = typeHead.IsMatch code
            let isException = exceptionHead.IsMatch code
            let typeMissing =
                match isType || isException, block |> String.concat "\n" with
                | true, joined when not (joined.Contains "<summary>") -> [ { Line = index + 1; Message = "a type without a summary (CONTRIBUTING.md)" } ]
                | _ -> []
            let fieldCount = fieldNames.Matches(code).Count
            let fieldMissing =
                match (inType || isType) && fieldCount > 0, Array.isEmpty block with
                | true, _ when fieldCount > 1 || (isType && fieldCount > 0) -> [ { Line = index + 1; Message = "a record field line must hold one field, declared on its own line with a /// line above it (CONTRIBUTING.md)" } ]
                | true, true -> [ { Line = index + 1; Message = "a record field without its /// line (CONTRIBUTING.md)" } ]
                | _ -> []
            let scope = if isModule then Some ModuleScope elif isType then Some TypeScope elif isLetFunction || declaration.IsSome || letHead.IsMatch code then Some OtherScope else None
            let next = match scope with | Some held -> (indent, held) :: parents | None -> parents
            next, problems @ missing @ typeMissing @ fieldMissing
    let _, missing = rows |> Array.indexed |> Array.fold step ([], [])
    let misplaced =
        rows
        |> Array.indexed
        |> Array.filter (fun (index, row) -> isDocumentation row && (index = 0 || not (isDocumentation rows[index - 1])))
        |> Array.toList
        |> List.collect (fun (index, _) ->
            let last = rows |> Array.skip index |> Array.takeWhile isDocumentation |> Array.length |> (+) index
            let block = rows[index .. last - 1] |> Array.map (fun row -> (trimmedStart row).Substring 3)
            let targetLine = targetBelow last |> Option.map (headAt rows)
            let isFunction = targetLine |> Option.bind declarationOf |> Option.isSome
            let isTypeTarget = targetLine |> Option.exists (fun line -> typeHead.IsMatch line || exceptionHead.IsMatch line)
            let isField = targetLine |> Option.exists fieldLine.IsMatch
            let notXml = if isField || isXml block then [] else [ { Line = index + 1; Message = "documentation that is not XML with a summary (CONTRIBUTING.md)" } ]
            let wrongPlace = if isFunction || isTypeTarget || isField then [] else [ { Line = index + 1; Message = "documentation on something other than a function, member, type or record field (CONTRIBUTING.md)" } ]
            notXml @ wrongPlace)
    missing @ misplaced |> List.sortBy _.Line

let private classHead = Regex(@"^type\s+(?:private\s+|internal\s+)?[A-Za-z_][\w']*(?:<[^>]*>)?\s*(?:private\s+|internal\s+)?\(")
let private typeMember = Regex(@"^(?:static\s+)?(?:member|override|default|new|inherit|val)\b|^inherit\b")
let private typeTest = Regex(@":\?>?(?!\s*[\w.]*Exception\b)")
let private interfaceBlock = Regex(@"^interface\s+[\w.]+(?:<[\w.<>,' ]+>)?\s+with\s*$")
let private customEquality = Regex(@"\bCustomEquality\b|\bCustomComparison\b")

/// <summary>
/// Finds the object orientation CONTRIBUTING.md forbids outside the files listed as exceptions: a class (a type with a
/// constructor), inheritance, an override, a default implementation, a member or constructor or value field on a type (an interface implementation inside a struct record is allowed), a
/// downcast, a type test and custom equality attributes. Members of object expressions, which implement ports, are not found.
/// </summary>
/// <param name="text">The source text of an F# file.</param>
/// <returns>One problem for each finding, with its line.</returns>
let objectProblems text =
    let rows = (blanked text).Split '\n' |> Array.map _.TrimEnd('\r')
    let isStructAt index =
        rows |> Array.take index |> Array.rev |> Array.takeWhile (fun row -> isAttributeLine row || isDocumentation row) |> Array.exists (fun row -> row.Contains "Struct")
    let step (stack, problems) (index, row) =
        match String.IsNullOrWhiteSpace row || isDocumentation row || isAttributeLine row with
        | true -> stack, problems
        | false ->
            let indent = indentOf row
            let code = withoutAttributes row
            let parents = stack |> List.skipWhile (fun (held, _) -> held >= indent)
            let parentKind = parents |> List.tryHead |> Option.map snd
            let inType = parentKind = Some 1 || parentKind = Some 2
            let isInterfaceBlock = interfaceBlock.IsMatch code
            let found message = { Line = index + 1; Message = message }
            let here =
                [ if classHead.IsMatch code then found "a class (CONTRIBUTING.md): write a module of functions, and an object expression for a port"
                  if isInterfaceBlock && parentKind <> Some 2 then found "an interface implemented by something other than a struct record (CONTRIBUTING.md): a port is an object expression"
                  if inType && not isInterfaceBlock && typeMember.IsMatch code then found "a member, override, default, constructor or inheritance on a type (CONTRIBUTING.md): put the behaviour in a module beside the type"
                  if typeTest.IsMatch code then found "a downcast or type test (CONTRIBUTING.md)" ]
            let isType = typeHead.IsMatch code
            let next =
                match isType, isInterfaceBlock, letHead.IsMatch code with
                | true, _, _ -> (indent, (if isStructAt index then 2 else 1)) :: parents
                | _, true, _ -> (indent, 0) :: parents
                | _, _, true -> (indent, 0) :: parents
                | _ -> parents
            next, problems @ here
    let equality =
        rows
        |> Array.indexed
        |> Array.filter (fun (_, row) -> customEquality.IsMatch row)
        |> Array.map (fun (index, _) -> { Line = index + 1; Message = "custom equality or comparison (CONTRIBUTING.md): write a function in the type's module" })
        |> List.ofArray
    (rows |> Array.indexed |> Array.fold step ([], []) |> snd) @ equality |> List.sortBy _.Line

let private tryStart = Regex(@"^try\b")
let private handlerCase = Regex(@"^\|?\s*(?<pattern>[^|].*?)\s*(?:\bwhen\b.*)?->")

/// <summary>
/// Whether the pattern of a handler's case names a type: a type test, or an uppercase name such as a partial active pattern
/// that classifies the exception. A wildcard or a lowercase identifier catches everything and is not allowed.
/// </summary>
/// <param name="pattern">The pattern of one case of a handler.</param>
/// <returns>True when the pattern names what it catches.</returns>
let private namesAType pattern =
    let trimmed = trimmedStart pattern
    trimmed.StartsWith ":?" || trimmed.StartsWith "(|" || (trimmed.Length > 0 && Char.IsUpper trimmed[0])

/// <summary>
/// Finds the handlers that catch everything, which CONTRIBUTING.md forbids: every case of a
/// `try ... with` must name the exception type it turns into a value, one case per type the call is documented to throw.
/// </summary>
/// <param name="text">The source text of an F# file.</param>
/// <returns>One problem for each case that is a wildcard or a bare lowercase identifier.</returns>
let exceptionProblems text =
    let rows = (blanked text).Split '\n' |> Array.map _.TrimEnd('\r')
    let caseProblem index pattern =
        match namesAType pattern with
        | true -> []
        | false -> [ { Line = index + 1; Message = "a handler that catches everything: match the exception types the call is documented to throw, one case each" } ]
    let step (tries, handlers, problems) (index, row) =
        let code = (withoutAttributes row).TrimEnd()
        let indent = indentOf row
        let nearestHeader () =
            rows
            |> Array.take index
            |> Array.tryFindIndexBack (fun earlier -> not (String.IsNullOrWhiteSpace earlier) && indentOf earlier <= indent && not ((trimmedStart earlier).StartsWith "|"))
        match code with
        | "" -> tries, handlers, problems
        | held when tryStart.IsMatch held && held.Contains " with " ->
            let pattern = held.Substring(held.IndexOf " with " + 6)
            tries, handlers, problems @ caseProblem index (Regex.Replace(pattern, @"\s*->.*$", ""))
        | held when tryStart.IsMatch held -> indent :: tries, handlers, problems
        | held when held.StartsWith "with" && (held.Length = 4 || held[4] = ' ') && (tries |> List.tryHead = Some indent) ->
            let inline' = held.Substring 4
            let found =
                match handlerCase.Match(inline'.TrimStart()) with
                | matched when matched.Success && inline'.Trim() <> "" -> caseProblem index matched.Groups["pattern"].Value
                | _ -> []
            List.tail tries, index :: handlers, problems @ found
        | held when held.StartsWith "|" && (nearestHeader () |> Option.exists (fun at -> List.contains at handlers)) ->
            let matched = handlerCase.Match held
            tries, handlers, problems @ (match matched.Success with | true -> caseProblem index matched.Groups["pattern"].Value | false -> [])
        | _ -> tries, handlers, problems
    let _, _, found = rows |> Array.indexed |> Array.fold step ([], [], [])
    found

let private bindingHead = Regex(@"^(?<keyword>let|and)\s+(?<rec>rec\s+)?(?:(?:private|internal|public|inline|mutable)\s+)*(?<name>[A-Za-z_][\w']*)")
let private wordBeforeBrace = Regex(@"([A-Za-z_][\w']*)\s*$")
let private wordsThatOpenNoBuilder = set [ "return"; "yield"; "then"; "else"; "in"; "do"; "with"; "of"; "when"; "if"; "match"; "fun"; "function"; "new"; "to"; "downto"; "try"; "finally"; "begin"; "not"; "and"; "or" ]
let private taskBuilders = set [ "task"; "taskSeq"; "backgroundTask" ]

/// <summary>
/// What the text before a line says about the computation expression that encloses it.
/// </summary>
type private Enclosing =
    | InTask
    | OutsideTask
    | Unreadable

/// <summary>
/// Reads what an opening brace opens from the word before it, across line ends.
/// </summary>
/// <param name="text">The text that holds the brace.</param>
/// <param name="position">The position of the brace.</param>
/// <returns>Whether the brace opens a task builder, or nothing when it opens a record, an object expression or another construct without a builder word.</returns>
let private builderKind text position =
    match (wordBeforeBrace.Match(text, 0, position)).Groups[1].Value with
    | "" -> None
    | word when Set.contains word wordsThatOpenNoBuilder -> None
    | word -> Some(Set.contains word taskBuilders)

/// <summary>
/// Finds the innermost computation expression around the end of a text, by the braces it opened and has not closed.
/// </summary>
/// <param name="text">The code from the binding's head to the position asked about, literals blanked.</param>
/// <returns>InTask when the innermost builder is a task builder, OutsideTask for any other builder, and Unreadable when a brace closes what nothing opened or no builder is open.</returns>
let private enclosingBuilder text =
    let held =
        Regex.Matches(text, "[{}]")
        |> Seq.cast<Match>
        |> Seq.fold
            (fun stack found ->
                match stack, found.Value with
                | None, _ -> None
                | Some opened, "{" -> Some(builderKind text found.Index :: opened)
                | Some(_ :: rest), _ -> Some rest
                | Some [], _ -> None)
            (Some [])
    match held |> Option.map (List.choose id) with
    | Some(true :: _) -> InTask
    | Some(false :: _) -> OutsideTask
    | Some []
    | None -> Unreadable

/// <summary>
/// A binding head read from a line: the keyword, the name, the line, its indentation and whether `rec` follows the keyword.
/// </summary>
type private Head =
    {
        /// Either let or and.
        HeadKeyword: string
        /// The name the binding gives.
        HeadName: string
        /// The line of the head, counted from 0.
        HeadLine: int
        /// The number of blanks before the head.
        HeadIndent: int
        /// Whether the keyword is followed by rec.
        HeadIsRecursive: bool
    }

/// <summary>
/// Finds the recursive functions whose computation expression returns, or awaits, a call to a function of their own group: the stack
/// grows with the number of steps when every await completes at once, and the fault shows only on work that is already complete.
/// An `async` is outside the rule because the `return!` of an F# `async` is a tail call that runs in constant stack.
/// The rule judges the innermost builder that encloses the line of the call, read from the braces opened since the binding's head: a call
/// whose innermost builder is an `async`, a `seq` or any builder other than the task builders is not refused, even when a `task` appears beside it
/// or around it, and one whose innermost builder is a `task` is refused even inside an `async`. Where the braces cannot be matched, or no builder is open, the finding is kept.
/// The rule reads the call in three forms: `return! name`, `do! name` and `let! pattern = name`, the last being the call whose result is bound and then used.
/// It still misses a call that reaches the group through a value (a function passed on, a partial application, a call in a lambda or a pipe such as `name x |> Task.map f`
/// without a `let!` or `return!` directly before the name), and any recursion in the text of a file it cannot read as source.
/// </summary>
/// <param name="text">The source text of an F# file.</param>
/// <returns>One problem for each `return!`, `do!` or `let! pattern =` of a member of the `let rec` group whose innermost enclosing builder is a `task`, `taskSeq` or `backgroundTask`.</returns>
let recursiveTaskProblems text =
    let rows =
        (blanked text).Split '\n'
        |> Array.map (fun row -> match (trimmedStart row).StartsWith "//" with | true -> "" | false -> row.TrimEnd('\r'))
    let heads =
        rows
        |> Array.indexed
        |> Array.choose (fun (index, row) ->
            let found = bindingHead.Match(trimmedStart row)
            match found.Success with
            | false -> None
            | true ->
                Some
                    {
                        HeadKeyword = found.Groups["keyword"].Value
                        HeadName = found.Groups["name"].Value
                        HeadLine = index
                        HeadIndent = indentOf row
                        HeadIsRecursive = found.Groups["rec"].Success
                    })
    let groups =
        heads
        |> Array.fold
            (fun groups head ->
                match head.HeadKeyword, groups with
                | "and", (first :: _ as current) :: older when first.HeadIndent = head.HeadIndent -> (current @ [ head ]) :: older
                | _ -> [ head ] :: groups)
            []
        |> List.filter (fun group -> (List.head group).HeadIsRecursive)
    let bodyOf head =
        let ending =
            rows
            |> Array.indexed
            |> Array.tryFind (fun (index, row) -> index > head.HeadLine && not (String.IsNullOrWhiteSpace row) && indentOf row <= head.HeadIndent)
            |> Option.map fst
            |> Option.defaultValue (Array.length rows)
        [ head.HeadLine .. ending - 1 ]
    let problemsOfGroup group =
        let names = group |> List.map (fun head -> Regex.Escape head.HeadName) |> String.concat "|"
        let recursion = Regex($@"\b(?:(?<how>return!|do!)|(?<how>let!)\s+[^=]+?=)\s*\(?\s*(?<name>{names})(?![\w'.])")
        group
        |> List.collect (fun head ->
            let body = bodyOf head
            body
            |> List.choose (fun index ->
                let found = recursion.Match rows[index]
                let enclosing () =
                    (body |> List.takeWhile (fun earlier -> earlier < index) |> List.map (fun earlier -> rows[earlier]))
                    @ [ rows[index].Substring(0, found.Index) ]
                    |> String.concat "\n"
                    |> enclosingBuilder
                match found.Success with
                | false -> None
                | true ->
                    match enclosing () with
                    | OutsideTask -> None
                    | InTask
                    | Unreadable ->
                        let name = found.Groups["name"].Value
                        let how = found.Groups["how"].Value
                        Some
                            {
                                Line = index + 1
                                Message =
                                    $"{name} recurses through {how} in a task: the stack grows with the number of steps when the awaits complete at once; use a fold, List.tryPick or one loop in one task, or put the file on guard/recursive-tasks.allowed with the reason"
                            }))
    groups |> List.collect problemsOfGroup |> List.distinctBy _.Line |> List.sortBy _.Line

/// <summary>
/// The recursive-task problems of a set of files, within the paths the rule covers and outside the files its allow list names.
/// </summary>
/// <param name="scope">The path prefixes the rule covers.</param>
/// <param name="allowed">The paths on the allow list.</param>
/// <param name="files">Each file's repository path and its text.</param>
/// <returns>For each problem, the file's path and the problem.</returns>
let recursiveTaskFindings scope allowed files =
    files
    |> List.filter (fun (path, _) ->
        let covered prefix = String.length path >= String.length prefix && path.Substring(0, String.length prefix) = prefix
        List.exists covered scope && not (List.contains path allowed))
    |> List.collect (fun (path, text) -> recursiveTaskProblems text |> List.map (fun problem -> path, problem))
