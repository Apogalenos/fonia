#load "tools/SourceRules.fs"

open System
open System.Diagnostics
open System.IO
open System.Runtime.InteropServices
open System.Security.Cryptography
open System.Text
open System.Text.RegularExpressions
open System.Threading.Tasks
open System.Xml.Linq
open Fonia.Tools.SourceRules

let root =
    Environment.GetEnvironmentVariable "FONIA_ROOT"
    |> Option.ofObj
    |> Option.filter (fun value -> value <> "")
    |> Option.defaultValue __SOURCE_DIRECTORY__

/// <summary>
/// The repository path of a path relative to it.
/// </summary>
/// <param name="relative">The path relative to the repository.</param>
/// <returns>The repository path.</returns>
let fullPath relative = Path.Combine(root, relative)

/// <summary>
/// Reads a repository file's text.
/// </summary>
/// <param name="relative">The file's path, relative to the repository.</param>
/// <returns>The file's text.</returns>
let readText relative = File.ReadAllText(fullPath relative)

/// <summary>
/// Splits text into lines.
/// </summary>
/// <param name="text">The text to split.</param>
/// <returns>The lines.</returns>
let lines text = Regex.Split(text, "\r?\n")

/// <summary>
/// Runs a program in the repository and returns its exit code and standard output.
/// </summary>
/// <param name="program">The program to run.</param>
/// <param name="arguments">The program's arguments.</param>
/// <returns>The exit code and the standard output.</returns>
let capture program arguments =
    let info =
        ProcessStartInfo(
            FileName = program, Arguments = arguments, WorkingDirectory = root,
            RedirectStandardOutput = true, RedirectStandardError = true, UseShellExecute = false)
    use started = Process.Start info
    let errors = started.StandardError.ReadToEndAsync()
    let output = started.StandardOutput.ReadToEnd()
    started.WaitForExit()
    errors.Wait()
    started.ExitCode, output

/// <summary>
/// Runs git with the given arguments and returns its exit code and output.
/// </summary>
/// <param name="arguments">The git arguments.</param>
/// <returns>The exit code and the output.</returns>
let git arguments = capture "git" arguments

/// <summary>
/// The size a git cat-file header announces for a blob.
/// </summary>
/// <param name="header">The header's fields: the object name, its type and its size.</param>
/// <returns>The size when the header is that of a blob, otherwise none.</returns>
let private (|BlobOfSize|_|) header =
    match header with
    | [| _; "blob"; size |] ->
        match Int32.TryParse size with
        | true, length -> Some length
        | _ -> None
    | _ -> None

/// <summary>
/// The committed text of every given file at HEAD, read by one git process.
/// </summary>
/// <param name="paths">The files' paths.</param>
/// <returns>For each path, the text, or None when the file is not at HEAD.</returns>
/// <remarks>
/// One git process answers every request in order; a blob is decoded as the text a git show would print, and anything
/// else, or an answer that stops early, is None.
/// </remarks>
let atHeadAll paths =
    let request = paths |> List.map (fun path -> $"HEAD:{path}\n") |> String.concat ""
    let info =
        ProcessStartInfo(
            FileName = "git", Arguments = "cat-file --batch", WorkingDirectory = root,
            RedirectStandardInput = true, RedirectStandardOutput = true, RedirectStandardError = true, UseShellExecute = false,
            StandardInputEncoding = UTF8Encoding false)
    use started = Process.Start info
    let errors = started.StandardError.ReadToEndAsync()
    let writing = Task.Run(Action(fun () -> started.StandardInput.Write request; started.StandardInput.Close()))
    use buffer = new MemoryStream()
    started.StandardOutput.BaseStream.CopyTo buffer
    writing.Wait()
    started.WaitForExit()
    errors.Wait()
    let answer = buffer.ToArray()
    let textAt start size =
        use reader = new StreamReader(new MemoryStream(answer, start, size), UTF8Encoding false, true)
        reader.ReadToEnd()
    let rec read position remaining =
        match remaining with
        | [] -> []
        | path :: rest ->
            let lineEnd = if position < answer.Length then Array.IndexOf(answer, 10uy, position) else -1
            let header = if lineEnd < 0 then [||] else (Encoding.UTF8.GetString(answer, position, lineEnd - position)).Split ' '
            match lineEnd, header with
            | -1, _ -> remaining |> List.map (fun left -> left, None)
            | _, BlobOfSize size when lineEnd + 1 + size <= answer.Length ->
                (path, Some(textAt (lineEnd + 1) size)) :: read (lineEnd + 1 + size + 1) rest
            | _, BlobOfSize _ -> remaining |> List.map (fun left -> left, None)
            | _ -> (path, None) :: read (lineEnd + 1) rest
    read 0 paths |> Map.ofList

/// <summary>
/// The committed text of a file at HEAD, if it exists there.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>The text, or None when the file is not at HEAD.</returns>
let atHead path = atHeadAll [ path ] |> Map.find path

let repositoryFiles =
    snd (git "ls-files --cached --others --exclude-standard")
    |> lines
    |> Array.filter (fun path -> path <> "" && File.Exists(fullPath path))
    |> Array.distinct

/// <summary>
/// Whether the path lies under the folder.
/// </summary>
/// <param name="folder">The folder's name.</param>
/// <param name="path">The path to test.</param>
/// <returns>True when the path lies under the folder.</returns>
let underFolder folder path = Regex($"^{Regex.Escape folder}/").Match(path).Success

let private extension = Regex(@"\.[^./]*$")

/// <summary>
/// Whether the path has one of the given extensions.
/// </summary>
/// <param name="extensions">The extensions to accept.</param>
/// <param name="path">The path to test.</param>
/// <returns>True when the path's extension is one of them.</returns>
let withExtension extensions path = List.contains (extension.Match path).Value extensions

/// <summary>
/// One finding of a check, with its check, location and problem.
/// </summary>
type Finding =
    {
        /// The check that found it.
        Check: string
        /// Where it was found.
        Location: string
        /// What is wrong.
        Problem: string
    }

/// <summary>
/// A finding of a check.
/// </summary>
/// <param name="check">The check that found it.</param>
/// <param name="location">Where it was found.</param>
/// <param name="problem">What is wrong.</param>
/// <returns>The finding.</returns>
let finding check location problem = { Check = check; Location = location; Problem = problem }

/// <summary>
/// The meaningful lines of a guard data file: text after a hash and blank lines removed.
/// </summary>
/// <param name="relative">The data file's path, relative to the repository.</param>
/// <returns>The meaningful lines.</returns>
let dataLines relative =
    File.ReadAllLines(fullPath relative)
    |> Array.map (fun line -> line.Split '#' |> Array.head)
    |> Array.map _.Trim()
    |> Array.filter (fun line -> line <> "")

/// <summary>
/// The data lines of a file that a repository may leave out; none when the file is absent.
/// </summary>
/// <param name="relative">The path of the file from the repository's root.</param>
/// <returns>The lines without comments and blank lines.</returns>
let optionalDataLines relative =
    match File.Exists(fullPath relative) with
    | true -> dataLines relative
    | false -> [||]

/// <summary>
/// Runs a program in the repository with its output shown, each variable of guard/run-environment.txt set to its folder when it is unset or empty.
/// </summary>
/// <param name="program">The program to run.</param>
/// <param name="arguments">The program's arguments.</param>
/// <returns>The program's exit code.</returns>
/// <remarks>Every command carries AVALONIA_TELEMETRY_OPTOUT=1: a build of an Avalonia project sends no usage data.</remarks>
let run program arguments =
    let info = ProcessStartInfo(FileName = program, Arguments = arguments, WorkingDirectory = root, UseShellExecute = false)
    info.Environment["AVALONIA_TELEMETRY_OPTOUT"] <- "1"

    for fields in optionalDataLines "guard/run-environment.txt" |> Array.map (fun line -> Regex.Split(line, @"\s+")) do
        if String.IsNullOrEmpty(Environment.GetEnvironmentVariable fields[0]) then
            info.Environment[fields[0]] <- fullPath fields[1]

    use started = Process.Start info
    started.WaitForExit()
    started.ExitCode

/// <summary>
/// Source text with comments and string literals blanked, so checks see only code.
/// </summary>
/// <param name="text">The source text.</param>
/// <returns>The text with comments and string literals blanked.</returns>
let codeOnly text =
    let withoutStrings = Regex.Replace(text, "\"\"\".*?\"\"\"|@\"(?:[^\"]|\"\")*\"|\"(?:[^\"\\\\]|\\\\.)*\"", "\"\"")
    Regex.Replace(withoutStrings, "//.*$", "", RegexOptions.Multiline)

let statusLine = Regex(@"^\s*-\s*\*\*Status:\*\*")

/// <summary>
/// The text with its status line removed.
/// </summary>
/// <param name="text">The document's text.</param>
/// <returns>The text without the status line.</returns>
let withoutStatus text = lines text |> Array.filter (fun line -> not (statusLine.IsMatch line))

/// <summary>
/// Findings for accepted documents that changed beyond their status line.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// An accepted ADR may change only in its status line (ADR-0000).
/// </remarks>
let acceptedDocuments () =
    let documents =
        repositoryFiles |> Array.filter (fun path -> Regex.IsMatch(path, @"^docs/adr/\d{4}-.*\.md$")) |> Array.toList
    let committedTexts = atHeadAll documents
    documents
    |> List.collect (fun path ->
        match Map.find path committedTexts with
        | Some committed when committed.Contains "**Status:** Accepted" || committed.Contains "**Status:** accepted" ->
            match withoutStatus committed = withoutStatus (readText path) with
            | true -> []
            | false -> [ finding "Accepted documents" path "an accepted ADR may change only in its status line" ]
        | _ -> [])

/// <summary>
/// Findings for append-only files whose earlier entries changed.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// DIVERGENCES.md and PITFALLS.md are append-only.
/// </remarks>
let appendOnly () =
    [ "DIVERGENCES.md"; "PITFALLS.md" ]
    |> List.collect (fun path ->
        match atHead path, File.Exists(fullPath path) with
        | Some committed, true when (readText path).StartsWith(committed.TrimEnd()) -> []
        | Some _, true -> [ finding "Append-only files" path "earlier entries were changed or removed" ]
        | Some _, false -> [ finding "Append-only files" path "the file was deleted" ]
        | None, _ -> [])

let baselinePath = "tests/Fonia.Acceptance/baseline.txt"

/// <summary>
/// The targets a baseline file's text names: one per line, blank lines and spaces ignored.
/// </summary>
/// <param name="text">The text.</param>
/// <returns>The names.</returns>
let baselineNames text =
    lines text |> Array.map (fun line -> line.Trim()) |> Array.filter (fun line -> line <> "") |> Set.ofArray

/// <summary>
/// The text DIVERGENCES.md gained since HEAD.
/// </summary>
/// <returns>The text after the committed text, all of the file when it is new, or nothing when there is no file.</returns>
let divergencesGained () =
    match atHead "DIVERGENCES.md", File.Exists(fullPath "DIVERGENCES.md") with
    | _, false -> ""
    | None, true -> readText "DIVERGENCES.md"
    | Some committed, true ->
        let current = readText "DIVERGENCES.md"
        let kept = committed.TrimEnd()

        if current.StartsWith kept then current.Substring kept.Length else current

/// <summary>
/// Findings for targets removed from the acceptance baseline without a divergence that names them.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// A line of the baseline at HEAD that is absent now is refused unless the text DIVERGENCES.md gained contains the token acceptance:NAME for that target (ADR-0003 rule 1, the ratchet).
/// </remarks>
let baselines () =
    match atHead baselinePath with
    | None -> []
    | Some committed ->
        let now = if File.Exists(fullPath baselinePath) then baselineNames (readText baselinePath) else Set.empty
        let gained = divergencesGained ()

        Set.difference (baselineNames committed) now
        |> Set.toList
        |> List.filter (fun name -> not (Regex($@"\bacceptance:{Regex.Escape name}\b").IsMatch gained))
        |> List.map (fun name ->
            finding "Baselines" baselinePath $"{name} was removed from the baseline without an entry in DIVERGENCES.md that contains acceptance:{name}")

let spellingRules = dataLines "guard/spelling.words" |> Array.map (fun line -> Regex.Split(line, @"\s+"))

/// <summary>
/// The spelling rules of a kind.
/// </summary>
/// <param name="kind">The rule kind.</param>
/// <returns>The rules of that kind.</returns>
let rulesOfKind kind = spellingRules |> Array.filter (fun fields -> fields[0] = kind)

/// <summary>
/// The stems of the spelling rules of a kind.
/// </summary>
/// <param name="kind">The rule kind.</param>
/// <returns>The stems.</returns>
let stemsOf kind = rulesOfKind kind |> Array.map (fun fields -> fields[1])

let izeEnding = "(e|es|ed|ing|ation|ations|er|ers|able)"
let yzeEnding = "(e|es|ed|ing|er|ers)"
let izeWord = Regex($"""^({String.Join("|", stemsOf "stem")})iz{izeEnding}$""", RegexOptions.IgnoreCase)
let yzeWord = Regex($"""^({String.Join("|", stemsOf "yze")})yz{yzeEnding}$""", RegexOptions.IgnoreCase)
let americanWords = rulesOfKind "word" |> Array.map (fun fields -> fields[1], fields[2]) |> Map.ofArray

let allowanceFields = dataLines "guard/spelling.allowed" |> Array.map (fun line -> Regex.Split(line, @"\s+"))
let allowedEverywhere = allowanceFields |> Array.filter (fun fields -> fields.Length = 1) |> Array.map (fun fields -> fields[0]) |> Set.ofArray
let allowedInFile = allowanceFields |> Array.filter (fun fields -> fields.Length = 2) |> Array.map (fun fields -> fields[0], fields[1]) |> Set.ofArray

/// <summary>
/// Whether the token is allowed at the path.
/// </summary>
/// <param name="path">The file's path.</param>
/// <param name="token">The token to check.</param>
/// <returns>True when the token is allowed everywhere or in the file.</returns>
let isAllowed path token = allowedEverywhere.Contains token || allowedInFile.Contains((path, token))

/// <summary>
/// The British form of an American spelling, if the word is one.
/// </summary>
/// <param name="word">The word to check.</param>
/// <returns>The British form, or None when the word is not an American spelling or is in capitals.</returns>
/// <remarks>
/// Words in capitals (SQL keywords) are left alone.
/// </remarks>
let britishFormOf word =
    let lower = word |> String.map Char.ToLowerInvariant
    let capitals = String.length word > 1 && word |> String.forall (fun letter -> not (Char.IsLower letter))
    match capitals, americanWords.TryFind lower, izeWord.IsMatch word, yzeWord.IsMatch word with
    | true, _, _, _ -> None
    | false, Some british, _, _ -> Some british
    | false, None, true, _ -> Some(Regex.Replace(word, $"iz(?={izeEnding}$)", "is", RegexOptions.IgnoreCase))
    | false, None, false, true -> Some(Regex.Replace(word, $"yz(?={yzeEnding}$)", "ys", RegexOptions.IgnoreCase))
    | false, None, false, false -> None

let properNames = dataLines "guard/proper-names.txt" |> Array.map (fun name -> $@"\b{Regex.Escape name}\b")
let protectedInProse =
    Regex(String.Join("|", Array.append [| @"`[^`\n]*`"; @"https?://\S+"; @"\b[\w.-]+/[\w./-]+"; "\"[^\"\\n]{3,200}\""; "“[^”\\n]{3,200}”" |] properNames))
let urls = Regex(@"https?://\S+")

/// <summary>
/// The prose of a Markdown file as (line number, text).
/// </summary>
/// <param name="text">The Markdown text.</param>
/// <returns>The prose lines with their numbers.</returns>
/// <remarks>
/// Code fences and Sources or References sections are left out.
/// </remarks>
let markdownProse text =
    lines text
    |> Array.mapi (fun index line -> index + 1, line)
    |> Array.fold (fun (inFence, sourcesLevel, kept) (number, line) ->
        let fence = Regex.IsMatch(line, @"^\s*```")
        let heading = Regex.Match(line, @"^(#+)\s+(.*)")
        let level = heading.Groups[1].Length
        let opensSources = heading.Success && Regex.IsMatch(heading.Groups[2].Value, @"\b(Sources|References|Bibliography)\b")
        match fence, inFence, heading.Success, sourcesLevel with
        | true, _, _, _ -> not inFence, sourcesLevel, kept
        | false, true, _, _ -> inFence, sourcesLevel, kept
        | false, false, true, _ when opensSources -> inFence, Some level, kept
        | false, false, true, Some sources when level <= sources -> inFence, None, (number, line) :: kept
        | false, false, _, Some _ -> inFence, sourcesLevel, kept
        | false, false, _, None -> inFence, sourcesLevel, (number, line) :: kept) (false, None, [])
    |> fun (_, _, kept) -> List.rev kept

/// <summary>
/// The findings for a misspelt word.
/// </summary>
/// <param name="path">The file's path.</param>
/// <param name="number">The line number.</param>
/// <param name="word">The misspelt word.</param>
/// <returns>The finding, or none when the word is allowed or already British.</returns>
let misspelt path number word =
    match isAllowed path word, britishFormOf word with
    | false, Some british -> [ finding "British spelling" $"{path}:{number}" $"'{word}' should be '{british}'" ]
    | _ -> []

/// <summary>
/// Spelling findings in numbered lines.
/// </summary>
/// <param name="path">The file's path.</param>
/// <param name="numberedLines">The lines with their numbers.</param>
/// <returns>The findings.</returns>
/// <remarks>
/// A token is checked whole against the allowlist, then word by word, so a name owned by others is allowed as that name
/// only, never as a word inside our own identifiers.
/// </remarks>
let spellingInLines path numberedLines =
    numberedLines
    |> List.collect (fun (number, line) ->
        Regex.Matches(line, "[A-Za-z_][A-Za-z0-9_]*")
        |> Seq.toList
        |> List.filter (fun token -> not (isAllowed path token.Value))
        |> List.collect (fun token ->
            Regex.Matches(token.Value, "[A-Z]+(?![a-z])|[A-Z]?[a-z]+")
            |> Seq.toList
            |> List.collect (fun part -> misspelt path number part.Value)))

/// <summary>
/// Spelling findings in a Markdown file.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>The findings.</returns>
let spellingInMarkdown path =
    markdownProse (readText path)
    |> List.map (fun (number, line) -> number, protectedInProse.Replace(line, " "))
    |> spellingInLines path

/// <summary>
/// Spelling findings in a source file.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>The findings.</returns>
let spellingInSource path =
    lines (readText path)
    |> Array.toList
    |> List.mapi (fun index line -> index + 1, urls.Replace(line, " "))
    |> spellingInLines path

/// <summary>
/// Whether the path is excluded from the spelling check.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>True when the path is excluded.</returns>
let spellingExcluded path =
    [ "third_party"; "guard"; "assets" ] |> List.exists (fun folder -> underFolder folder path)
    || path = "LICENSE" || path = "NOTICE"

/// <summary>
/// Spelling findings across the repository's prose and source.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// The check follows CONTRIBUTING.md.
/// </remarks>
let britishSpelling () =
    repositoryFiles
    |> Array.filter (fun path -> not (spellingExcluded path))
    |> Array.toList
    |> List.collect (fun path ->
        match Path.GetExtension path with
        | ".md" -> spellingInMarkdown path
        | ".fs" | ".fsx" | ".fsi" | ".cs" | ".fsproj" | ".csproj" | ".props" -> spellingInSource path
        | _ -> [])

let definitionLine = Regex(@"^\s*(type|\||abstract|val|inherit|interface|exception|\[<|#)")
let fieldDeclaration = Regex(@"^\s*\{?\s*[A-Z][A-Za-z0-9_]*\s*:")
let annotationColon = Regex(@"(?<!:):(?![:?>=])")

/// <summary>
/// A file's annotations: colons in code that are not definitions, record fields or operators.
/// </summary>
/// <param name="text">The source text.</param>
/// <returns>The number of annotations.</returns>
let annotationCount text =
    lines text
    |> Array.map codeOnly
    |> Array.filter (fun code -> not (definitionLine.IsMatch code || fieldDeclaration.IsMatch code))
    |> Array.sumBy (fun code -> annotationColon.Matches(code).Count)

let annotationBaseline =
    dataLines "guard/annotations.baseline"
    |> Array.map (fun line -> Regex.Split(line, @"\s+") |> Array.toList)
    |> Array.map (fun fields -> fields[0], (int fields[1], String.concat " " fields[2..]))
    |> Map.ofArray

/// <summary>
/// Findings for files whose type annotations exceed their budget.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// A type annotation needs a reason and a place in the budget (CONTRIBUTING.md).
/// </remarks>
let annotations () =
    repositoryFiles
    |> Array.filter (withExtension [ ".fs"; ".fsx"; ".fsi" ])
    |> Array.toList
    |> List.collect (fun path ->
        let budget, reason = annotationBaseline.TryFind path |> Option.defaultValue (0, "")
        match annotationCount (readText path) with
        | 0 -> []
        | found when found > budget ->
            [ finding
                  "Type annotations"
                  path
                  $"{found} annotations, budget {budget} in guard/annotations.baseline: restructure so the type is inferred (CONTRIBUTING.md)" ]
        | _ when reason = "" -> [ finding "Type annotations" path "the budget row in guard/annotations.baseline has no reason (CONTRIBUTING.md)" ]
        | _ -> [])

let mutationAllowed = dataLines "src/mutation.allowed" |> Set.ofArray
let mutation = Regex(@"\bmutable\b|<-|\bNativePtr\b|\bUnsafe\.|\bNativeMemory\.")

/// <summary>
/// Findings for mutation outside the allowed files.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Mutation is allowed only in the files src/mutation.allowed lists (CONTRIBUTING.md).
/// </remarks>
let mutationOutsideAllowedFiles () =
    repositoryFiles
    |> Array.filter (fun path -> underFolder "src" path && withExtension [ ".fs"; ".cs" ] path && not (mutationAllowed.Contains path))
    |> Array.toList
    |> List.collect (fun path ->
        lines (codeOnly (readText path))
        |> Array.toList
        |> List.mapi (fun index line -> index + 1, line)
        |> List.filter (fun (_, line) -> mutation.IsMatch line)
        |> List.map (fun (number, _) -> finding "Mutation" $"{path}:{number}" "mutation outside src/mutation.allowed"))

let pureComponents = Array.append (dataLines "guard/pure-components.txt") (dataLines "guard/deterministic-components.txt")
let bannedInPureCode =
    [ @"\bDateTime(Offset)?\.(Now|UtcNow|Today)\b", "read time through a port"
      @"\bStopwatch\b", "measure time through a port"
      @"\bnew\s+Random\b|\bRandom\(|\bRandom\.Shared\b|\bGuid\.NewGuid\b", "draw randomness through a port, from a seed"
      @"\bTask\.Run\b|\bThread\b|\bThreadPool\b|\bParallel\.", "threads belong to the device backends"
      @"\bFile\.|\bFileStream\b|\bDirectory\.|\bRandomAccess\b", "use the disk through a port"
      @"\bSocket\b|\bHttpClient\b|\bSystem\.Net\b", "no network in the engine"
      @"\bEnvironment\.", "take configuration as a value"
      @"System\.Reflection\.Emit|\bDynamicMethod\b|\.Compile\(\)", "no runtime code generation (CONTRIBUTING.md)"
      @"\bDllImport\b|\bLibraryImport\b", "P/Invoke only in a device backend (CONTRIBUTING.md)"
      @"(?<!override\s.{0,40})\.GetHashCode\(\)", "stable hashes only (CONTRIBUTING.md)" ]
    |> List.map (fun (pattern, reason) -> Regex(pattern), reason)

/// <summary>
/// Findings for banned APIs in pure components.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Pure components must be free of effects, code generation and P/Invoke (CONTRIBUTING.md).
/// </remarks>
let bannedApis () =
    repositoryFiles
    |> Array.filter (fun path -> pureComponents |> Array.exists (fun name -> underFolder $"src/{name}" path) && withExtension [ ".fs"; ".cs" ] path)
    |> Array.toList
    |> List.collect (fun path ->
        lines (codeOnly (readText path))
        |> Array.toList
        |> List.mapi (fun index line -> index + 1, line)
        |> List.collect (fun (number, line) ->
            bannedInPureCode
            |> List.filter (fun (pattern, _) -> pattern.IsMatch line)
            |> List.map (fun (_, reason) -> finding "Banned API in a pure component" $"{path}:{number}" reason)))

let printfFamily = @"\b(sprintf|failwithf|printf|printfn|eprintf|kprintf)\b"
let printfCall = Regex printfFamily
let formatSpecifier = Regex("\"[^\"\\n]*%(?<specifier>[AdxXfiO])")
let errorToString = Regex(@"\b\w*(?:Error|Refusal|Failure)\.ToString\s*\(\)")
let formattingAllowed = dataLines "guard/format.allowed" |> Array.map (fun line -> (Regex.Split(line, @"\s+")).[0]) |> Set.ofArray

/// <summary>
/// Findings for formatted strings and for the text form of an error value in the components of src.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// A message is an interpolated string, never a printf-family format, and an error is shown by a function in its
/// type's module, never by ToString (CONTRIBUTING.md code conventions, Golden Point 11).
/// </remarks>
let formattedStrings () =
    repositoryFiles
    |> Array.filter (fun path -> underFolder "src" path && withExtension [ ".fs" ] path && not (formattingAllowed.Contains path))
    |> Array.toList
    |> List.collect (fun path ->
        lines (readText path)
        |> Array.toList
        |> List.mapi (fun index line -> index + 1, line)
        |> List.collect (fun (number, line) ->
            let code = codeOnly line
            let call = printfCall.Match code
            let specifier = formatSpecifier.Match line
            let specifierName = specifier.Groups["specifier"].Value
            let formatted =
                match call.Success, specifier.Success with
                | true, true ->
                    [ finding
                          "Formatted strings"
                          $"{path}:{number}"
                          ("'%" + specifierName + "' in a string passed to " + call.Value + ": build the message with an interpolated string (CONTRIBUTING.md \"Modern F#\")") ]
                | true, false ->
                    [ finding
                          "Formatted strings"
                          $"{path}:{number}"
                          $"{call.Value}: build the message with an interpolated string (CONTRIBUTING.md \"Modern F#\")" ]
                | false, _ -> []
            let errorText =
                match errorToString.Match code with
                | found when found.Success ->
                    [ finding
                          "Formatted strings"
                          $"{path}:{number}"
                          "ToString() on an error, refusal or failure value: show it with a function in its type's module (CONTRIBUTING.md code conventions)" ]
                | _ -> []
            formatted @ errorText))

let sourceFiles = repositoryFiles |> Array.filter (withExtension [ ".fs"; ".fsx"; ".fsi" ]) |> Array.toList

/// <summary>
/// The findings of a rule over every source file.
/// </summary>
/// <param name="check">The check's name.</param>
/// <param name="rule">The rule that finds problems in one file.</param>
/// <returns>The findings.</returns>
let problemsOf check rule =
    sourceFiles
    |> List.collect (fun path ->
        rule (readText path)
        |> List.map (fun problem -> finding check $"{path}:{problem.Line}" problem.Message))

let objectExceptions =
    [ "src/objects.allowed"; "tests/objects.allowed"; "tools/objects.allowed" ]
    |> List.collect (fun path -> dataLines path |> Array.toList)
    |> List.map (fun line -> (Regex.Split(line, @"\s+")).[0])

/// <summary>
/// Findings for object orientation (CONTRIBUTING.md) in the files not listed as exceptions.
/// </summary>
/// <returns>The findings.</returns>
let objects () =
    sourceFiles
    |> List.filter (fun path -> not (List.contains path objectExceptions))
    |> List.collect (fun path ->
        objectProblems (readText path)
        |> List.map (fun problem -> finding "Object orientation" $"{path}:{problem.Line}" problem.Message))

/// <summary>
/// Findings for handlers that catch everything, in the files not listed in `guard/exceptions.allowed`.
/// </summary>
/// <returns>The findings.</returns>
let exceptions () =
    let allowed = dataLines "guard/exceptions.allowed" |> Array.toList |> List.map (fun line -> (Regex.Split(line, @"\s+")).[0])
    sourceFiles
    |> List.filter (fun path -> not (List.contains path allowed))
    |> List.collect (fun path ->
        exceptionProblems (readText path)
        |> List.map (fun problem -> finding "Exception handlers" $"{path}:{problem.Line}" problem.Message))

/// <summary>
/// Findings for recursive functions that return themselves from a task, in the files under `src/` not listed in `guard/recursive-tasks.allowed`.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// The scope widens to `tests/` and `tools/` when the sites there are fixed or listed.
/// </remarks>
let recursiveTasks () =
    let allowed = dataLines "guard/recursive-tasks.allowed" |> Array.toList |> List.map (fun line -> (Regex.Split(line, @"\s+")).[0])
    sourceFiles
    |> List.map (fun path -> path, readText path)
    |> recursiveTaskFindings [ "src/"; "tests/"; "tools/" ] allowed
    |> List.map (fun (path, problem) -> finding "Recursive tasks" $"{path}:{problem.Line}" problem.Message)

/// <summary>
/// Findings for comments in the repository's F# files.
/// </summary>
/// <returns>The findings.</returns>
let comments () = problemsOf "Comments" commentProblems

/// <summary>
/// Findings for missing or misplaced documentation in the repository's F# files.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// The check follows CONTRIBUTING.md.
/// </remarks>
let documentation () = problemsOf "Documentation" (documentationProblems true)

let testAttribute = Regex(@"\[<\s*(Fact|Theory|Property)\b")
let skippedTest = Regex(@"\bSkip\s*=")

/// <summary>
/// Findings for tests that were removed or skipped.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Tests are never removed or skipped (CONTRIBUTING.md "Never"). A file that is gone from its path but stands at another under tests with the same name and no fewer tests was moved, not deleted (the rename of a test folder).
/// </remarks>
let weakenedTests () =
    let testFiles =
        repositoryFiles |> Array.filter (fun path -> underFolder "tests" path && withExtension [ ".fs"; ".cs" ] path) |> Array.toList
    let committedTexts = atHeadAll testFiles
    testFiles
    |> List.collect (fun path ->
        let current = readText path
        let committed = Map.find path committedTexts |> Option.map (fun text -> testAttribute.Matches(text).Count) |> Option.defaultValue 0
        let now = testAttribute.Matches(current).Count
        let skips = skippedTest.Matches(codeOnly current).Count
        [ match now < committed with
          | true -> finding "Tests" path $"{committed - now} tests removed; record a divergence instead of removing a test"
          | false -> ()
          match skips with
          | 0 -> ()
          | count -> finding "Tests" path $"{count} skipped tests" ])
    |> fun found ->
        let gone =
            snd (git "ls-tree -r --name-only HEAD tests")
            |> lines
            |> Array.filter (fun path -> withExtension [ ".fs"; ".cs" ] path && not (File.Exists(fullPath path)))
            |> Array.toList

        let goneTexts = atHeadAll gone

        let movedTo path =
            let before = Map.find path goneTexts |> Option.map (fun text -> testAttribute.Matches(text).Count) |> Option.defaultValue 0

            testFiles
            |> List.exists (fun other ->
                Path.GetFileName other = Path.GetFileName path
                && testAttribute.Matches(readText other).Count >= before)

        let removedFiles =
            gone
            |> List.filter (movedTo >> not)
            |> List.map (fun path -> finding "Tests" path "test file deleted")
        found @ removedFiles

let versionedReference = Regex(@"<PackageReference[^>]*\bVersion\s*=")

/// <summary>
/// Findings for package versions set outside Directory.Packages.props.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Package versions live only in Directory.Packages.props (CONTRIBUTING.md).
/// </remarks>
let packageVersions () =
    repositoryFiles
    |> Array.filter (withExtension [ ".fsproj"; ".csproj" ])
    |> Array.toList
    |> List.filter (fun path -> versionedReference.IsMatch(readText path))
    |> List.map (fun path -> finding "Package versions" path "a version belongs in Directory.Packages.props")

let private xmlComments = Regex(@"<!--.*?-->", RegexOptions.Singleline)
let private tailcallsElement = Regex(@"<Tailcalls\b[^>]*>\s*(?<value>[^<]*?)\s*</Tailcalls>", RegexOptions.IgnoreCase)
let private tailcallsFlag = Regex(@"--tailcalls\+|-p:Tailcalls=true|/p:Tailcalls=true|Tailcalls=true", RegexOptions.IgnoreCase)
let private forFSharpProjects =
    Regex(@"<PropertyGroup[^>]*Condition=""[^""]*\.fsproj[^""]*""[^>]*>(?<body>.*?)</PropertyGroup>", RegexOptions.Singleline)

/// <summary>
/// Whether the value of a Tailcalls element switches tail calls off.
/// </summary>
/// <param name="value">The text of the element.</param>
/// <returns>True when the value is false, in any case and with any spaces around it.</returns>
let private tailcallsOff value = Regex.Match(value, @"^\s*false\s*$", RegexOptions.IgnoreCase).Success

/// <summary>
/// The values of every Tailcalls element in the text of a project file, comments excluded.
/// </summary>
/// <param name="text">The text of the file.</param>
/// <returns>The values.</returns>
let private tailcallsValues text =
    tailcallsElement.Matches(xmlComments.Replace(text, ""))
    |> Seq.map (fun found -> found.Groups["value"].Value)
    |> Seq.toList

/// <summary>
/// Findings for the setting that keeps the compiler from emitting the tail-call prefix.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Directory.Build.props must switch Tailcalls off for every F# project, and no other project file may switch it back
/// on, nor hide the root file with a Directory.Build.props or .targets of its own. The runtime's helper for a tail call
/// with many arguments once made a kernel call silently do nothing under load (P2.S08a, PITFALLS).
/// </remarks>
let tailCalls () =
    let propsPath = "Directory.Build.props"
    let propsText = if File.Exists(fullPath propsPath) then xmlComments.Replace(readText propsPath, "") else ""

    let switchedOff =
        forFSharpProjects.Matches propsText
        |> Seq.exists (fun group -> tailcallsValues group.Groups["body"].Value |> List.exists tailcallsOff)

    let missing =
        match switchedOff with
        | true -> []
        | false -> [ finding "Tail calls" propsPath "Directory.Build.props must set <Tailcalls>false</Tailcalls> for the F# projects" ]

    let projectFiles =
        repositoryFiles |> Array.filter (withExtension [ ".fsproj"; ".csproj"; ".props"; ".targets" ]) |> Array.toList

    let switchedOn =
        projectFiles
        |> List.collect (fun path ->
            let text = xmlComments.Replace(readText path, "")

            [ if tailcallsValues text |> List.exists (tailcallsOff >> not) then
                  finding "Tail calls" path "a Tailcalls value other than false"
              if tailcallsFlag.IsMatch text then
                  finding "Tail calls" path "tail calls switched on by a flag" ])

    let hiding =
        projectFiles
        |> List.filter (fun path ->
            let name = Path.GetFileName path
            (name = "Directory.Build.props" || name = "Directory.Build.targets") && path <> propsPath)
        |> List.map (fun path -> finding "Tail calls" path "a nested Directory.Build file could hide the root setting")

    missing @ switchedOn @ hiding

let kernelComponents = dataLines "guard/kernel-components.txt"
let bannedInKernels =
    [ @"\bMath\.", "Math is the platform's libm: write the function from its definition"
      @"\bMathF\.", "MathF is the platform's libm: write the function from its definition"
      @"\bFma\.|\bMultiplyAddEstimate\b|\bFusedMultiplyAdd\b", "no fused multiply-add: a kernel rounds each operation (ADR-0002)"
      @"\bVector(128|256|512)\.(Sin|Cos|Exp|Log|Log2)\b", "no vector transcendental: its bits are the platform's (ADR-0002)" ]
    |> List.map (fun (pattern, reason) -> Regex(pattern), reason)

/// <summary>
/// Findings for platform arithmetic in the kernel components.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Components listed in guard/kernel-components.txt must give the same bits on every platform (ADR-0002).
/// </remarks>
let kernelArithmetic () =
    repositoryFiles
    |> Array.filter (fun path -> kernelComponents |> Array.exists (fun name -> underFolder $"src/{name}" path) && withExtension [ ".fs"; ".cs" ] path)
    |> Array.toList
    |> List.collect (fun path ->
        lines (codeOnly (readText path))
        |> Array.toList
        |> List.mapi (fun index line -> index + 1, line)
        |> List.collect (fun (number, line) ->
            bannedInKernels
            |> List.filter (fun (pattern, _) -> pattern.IsMatch line)
            |> List.map (fun (_, reason) -> finding "Kernel arithmetic" $"{path}:{number}" reason)))

let librariesAllowedPath = "guard/system-libraries.allowed"
let knownPlatforms = Set.ofList [ "windows"; "linux"; "macos"; "ios"; "android"; "browser" ]
let libraryNameInCall =
    Regex("""\b(?:DllImport|LibraryImport|NativeLibrary\s*\.\s*(?:Load|TryLoad))\s*\(\s*(?:"(?<literal>(?:[^"\\]|\\.)*)"|(?<identifier>[A-Za-z_][\w.]*))""")
let libraryNameBinding = Regex("""\blet\s+(?:private\s+|internal\s+|inline\s+|mutable\s+)*(?<name>[A-Za-z_]\w*)\s*=\s*"(?<value>(?:[^"\\]|\\.)*)"\s*$""")
let nativeFileName = Regex(@"\.(so(\.\d+)*|dll|dylib|a|lib|wasm)$|(^|/)runtimes/[^/]+/native/", RegexOptions.IgnoreCase)
let nativeProjectItem = Regex("""(?:Include|Update|PackagePath|Link)\s*=\s*"[^"]*(?:\.(?:so(?:\.\d+)*|dll|dylib|a|lib|wasm)\b|runtimes[/\\][^/\\"]*[/\\]native)""", RegexOptions.IgnoreCase)

/// <summary>
/// The rows of the list of system libraries, split into name, platforms and reason.
/// </summary>
/// <returns>Each row's text, name, platforms and reason; none when the list does not exist.</returns>
let librariesAllowed () =
    match File.Exists(fullPath librariesAllowedPath) with
    | false -> []
    | true ->
        dataLines librariesAllowedPath
        |> Array.toList
        |> List.map (fun row ->
            let parts = Regex.Split(row, @"\s+")
            row, parts[0], (match parts.Length with | 1 -> "" | _ -> parts[1]), String.concat " " (Array.skip (min 2 parts.Length) parts))

/// <summary>
/// The lines of a source file that are not comments, with their numbers.
/// </summary>
/// <param name="path">The file's path.</param>
/// <returns>The numbered lines whose first character after the blanks is not the start of a comment.</returns>
let uncommentedLines path =
    lines (readText path)
    |> Array.toList
    |> List.mapi (fun index line -> index + 1, line)
    |> List.filter (fun (_, line) -> not (line.TrimStart().StartsWith "//"))

/// <summary>
/// Findings for the libraries the code imports by name and for native files in the tree.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// The engine is managed code with no native library of our own (FR-DES-03): a DllImport, a LibraryImport or a
/// NativeLibrary load must name, by a literal that the same file binds if it is a name, a library listed in
/// guard/system-libraries.allowed with its platform and its reason; a library whose name says it is ours or whose name
/// is a path outside the system is refused. No file with a native extension and no runtimes/*/native folder is in the
/// tree or in an item of a project file, so no pack can carry one.
/// </remarks>
let systemLibraries () =
    let rows = librariesAllowed ()
    let listed = rows |> List.map (fun (_, name, _, _) -> name) |> Set.ofList
    let platformList = Set.toList knownPlatforms |> String.concat ", "

    let rowFindings =
        rows
        |> List.collect (fun (row, name, platforms, reason) ->
            [ if platforms = "" || reason = "" then
                  finding "System libraries" librariesAllowedPath $"the row '{row}' has no platform or no reason: write '<library> <platform>[,<platform>] <reason>'"
              elif platforms.Split ',' |> Array.exists (knownPlatforms.Contains >> not) then
                  finding "System libraries" librariesAllowedPath $"the row '{row}' names a platform that is not one of {platformList}"
              if Regex.IsMatch(name, "fonia", RegexOptions.IgnoreCase) || name.Contains ".." then
                  finding "System libraries" librariesAllowedPath $"the row '{row}' lists a library of ours or a path outside the system: no native library of our own (FR-DES-03)" ])

    let importFindings =
        repositoryFiles
        |> Array.filter (withExtension [ ".fs"; ".fsx"; ".cs" ])
        |> Array.toList
        |> List.collect (fun path ->
            let numbered = uncommentedLines path

            let bindings =
                numbered
                |> List.map (fun (_, line) -> libraryNameBinding.Match line)
                |> List.filter _.Success
                |> List.map (fun found -> found.Groups["name"].Value, found.Groups["value"].Value)
                |> Map.ofList

            numbered
            |> List.collect (fun (number, line) ->
                libraryNameInCall.Matches line
                |> Seq.toList
                |> List.choose (fun found ->
                    let location = $"{path}:{number}"

                    let literal = found.Groups["literal"].Value
                    let identifier = found.Groups["identifier"].Value

                    match found.Groups["literal"].Success with
                    | true when listed.Contains literal -> None
                    | true -> Some(finding "System libraries" location $"the library '{literal}' is not in {librariesAllowedPath}: list it with its platform and its reason, or do not import it")
                    | false ->
                        match Map.tryFind identifier bindings with
                        | Some value when listed.Contains value -> None
                        | Some value -> Some(finding "System libraries" location $"the library '{value}' (named by {identifier}) is not in {librariesAllowedPath}: list it with its platform and its reason, or do not import it")
                        | None -> Some(finding "System libraries" location $"the library named by {identifier} is not a string literal bound in this file: write the name as a literal so that the guard can read it"))))

    let nativeFileFindings =
        repositoryFiles
        |> Array.filter nativeFileName.IsMatch
        |> Array.toList
        |> List.map (fun path -> finding "System libraries" path "a native file of ours in the tree: no native library, no runtimes/*/native folder (FR-DES-03)")

    let nativeItemFindings =
        repositoryFiles
        |> Array.filter (withExtension [ ".fsproj"; ".csproj"; ".props"; ".targets"; ".nuspec" ])
        |> Array.toList
        |> List.collect (fun path ->
            lines (xmlComments.Replace(readText path, ""))
            |> Array.toList
            |> List.mapi (fun index line -> index + 1, line)
            |> List.filter (fun (_, line) -> nativeProjectItem.IsMatch line)
            |> List.map (fun (number, _) -> finding "System libraries" $"{path}:{number}" "a project item that packs or links a native file: nothing of ours is native (FR-DES-03)"))

    rowFindings @ importFindings @ nativeFileFindings @ nativeItemFindings

let vectorsFolder = "tests/vectors"
let vectorsManifest = $"{vectorsFolder}/MANIFEST.sha256"

/// <summary>
/// The manifest's entries: the path relative to the vectors folder, the checksum and the count, with the line number.
/// </summary>
/// <returns>The entries that could be read, and the findings for the lines that could not.</returns>
let manifestEntries () =
    let readings =
        match File.Exists(fullPath vectorsManifest) with
        | false -> []
        | true ->
            (readText vectorsManifest).Split '\n'
            |> Array.toList
            |> List.mapi (fun index line -> index + 1, line)
            |> List.filter (fun (_, line) -> line <> "")
            |> List.map (fun (number, line) ->
                match line.Split '\t' with
                | [| path; checksum; count; _; _ |] when Regex.IsMatch(count, "^(0|[1-9][0-9]*)$") && count.Length < 10 ->
                    Ok(path, checksum, int64 count, number)
                | _ -> Error(finding "Reference vectors" $"{vectorsManifest}:{number}" "the line is not five tab-separated fields with a count"))
    readings |> List.choose (fun reading -> match reading with Ok entry -> Some entry | Error _ -> None),
    readings |> List.choose (fun reading -> match reading with Error problem -> Some problem | Ok _ -> None)

/// <summary>
/// Findings for reference vectors and the manifest that do not agree, in either direction.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Every .f64 file under tests/vectors has a manifest line with its checksum and a length of count times eight;
/// every manifest line has its file. Other files there are not examined (ADR-0003 rule 3).
/// </remarks>
let referenceVectors () =
    let entries, unreadable = manifestEntries ()
    let files =
        repositoryFiles
        |> Array.filter (fun path -> underFolder vectorsFolder path && withExtension [ ".f64" ] path)
        |> Array.toList
    let relative path = Path.GetRelativePath(vectorsFolder, path)
    let entriesNamed = entries |> List.groupBy (fun (name, _, _, _) -> name) |> Map.ofList
    let fileNames = files |> List.map relative |> Set.ofList
    let fileProblems =
        files
        |> List.collect (fun path ->
            match Map.tryFind (relative path) entriesNamed with
            | None -> [ finding "Reference vectors" path "the file has no line in MANIFEST.sha256" ]
            | Some [ _, checksum, count, _ ] ->
                let bytes = File.ReadAllBytes(fullPath path)
                let found = Convert.ToHexStringLower(SHA256.HashData bytes)
                [ if int64 bytes.Length <> count * 8L then
                      finding "Reference vectors" path $"the file holds {bytes.Length} bytes, the manifest's count of {count} needs {count * 8L}"
                  if found <> checksum then
                      finding "Reference vectors" path $"the SHA-256 is {found}, the manifest says {checksum}" ]
            | Some _ -> [ finding "Reference vectors" path "the manifest has several lines for the file" ])
    let lineProblems =
        entries
        |> List.filter (fun (name, _, _, _) -> not (Set.contains name fileNames))
        |> List.map (fun (name, _, _, number) -> finding "Reference vectors" $"{vectorsManifest}:{number}" $"the line names {name}, which is not a file")
    let strayFiles =
        match File.Exists(fullPath vectorsManifest), files with
        | false, _ :: _ -> [ finding "Reference vectors" vectorsManifest "vectors exist but there is no manifest" ]
        | _, _ -> []
    unreadable @ strayFiles @ fileProblems @ lineProblems

let fitterComponents = optionalDataLines "guard/fitter-components.txt" |> Array.toList
let plannedFitterComponents = [ "Fonia.Search"; "Fonia.Loss"; "Fonia.Features"; "Fonia.Fit"; "Fonia.Fit.Host" ]
let measuresProject = "Fonia.Measures"

/// <summary>
/// The name of a project from its path.
/// </summary>
/// <param name="path">The project file's path.</param>
/// <returns>The file's name without .fsproj.</returns>
let projectName path = FileInfo(path).Name.Replace(".fsproj", "")

/// <summary>
/// The project files a project file references, as repository paths.
/// </summary>
/// <param name="path">The project file's path, relative to the repository.</param>
/// <returns>The referenced project files, or none when the file does not exist.</returns>
let projectReferences path =
    match File.Exists(fullPath path) with
    | false -> []
    | true ->
        XDocument.Load(fullPath path).Descendants "ProjectReference"
        |> Seq.choose (fun reference -> reference.Attribute "Include" |> Option.ofObj)
        |> Seq.map (fun include' ->
            Path.GetRelativePath(root, Path.GetFullPath(Path.Combine(root, Path.GetDirectoryName path, include'.Value.Replace('\\', '/'))))
                .Replace('\\', '/'))
        |> Seq.toList

/// <summary>
/// Every project a project reaches through project references, each with the shortest path of references that reaches it.
/// </summary>
/// <param name="referencesOf">The projects a project references.</param>
/// <param name="start">The project to start from.</param>
/// <returns>The reached projects, the start excluded, each with the path from the start to it.</returns>
let referenceClosure referencesOf start =
    let rec widen found frontier =
        match frontier with
        | [] -> found
        | project :: rest ->
            let route = Map.find project found
            let fresh = referencesOf project |> List.distinct |> List.filter (fun reference -> not (Map.containsKey reference found))
            let grown = fresh |> List.fold (fun known reference -> Map.add reference (route @ [ reference ]) known) found
            widen grown (rest @ fresh)
    widen (Map.ofList [ (start, [ start ]) ]) [ start ] |> Map.remove start

/// <summary>
/// Findings for the references of the fitter's components and of the measures.
/// </summary>
/// <param name="forbidden">Whether a project must never be reached by a fitter component.</param>
/// <param name="referencesOf">The projects a project references.</param>
/// <param name="allowed">The (component, project) pairs guard/fitter-references.allowed allows.</param>
/// <param name="components">The fitter's components, by name.</param>
/// <returns>The findings.</returns>
/// <remarks>
/// A fitter component's closure of project references may hold no forbidden project and nothing the allowed pairs do not
/// name, a pair that is no longer reached is stale, and the measures may not reach a fitter component
/// (docs/spec/fitter-loss.md 2.4 and 4.3).
/// </remarks>
let fitterReferenceFindings forbidden referencesOf allowed components =
    let projectFile name = $"src/{name}/{name}.fsproj"
    let closures = components |> List.map (fun name -> name, referenceClosure referencesOf (projectFile name))
    let route path = path |> List.map projectName |> String.concat " -> "
    let reaching =
        closures
        |> List.collect (fun (name, closure) ->
            closure
            |> Map.toList
            |> List.collect (fun (reached, path) ->
                match forbidden reached, List.contains (name, projectName reached) allowed with
                | true, _ ->
                    [ finding
                          "Fitter independence"
                          (projectFile name)
                          $"{name} reaches {projectName reached} through {route path}: forbidden by docs/spec/fitter-loss.md 2.4 and 4.3, so remove the reference" ]
                | false, true -> []
                | false, false ->
                    [ finding
                          "Fitter independence"
                          (projectFile name)
                          $"{name} reaches {projectName reached} through {route path}, which guard/fitter-references.allowed does not allow: remove the reference, or add the row '{name} {projectName reached} <reason>' there as a reviewed change" ]))
    let stale =
        allowed
        |> List.filter (fun (name, reached) ->
            match closures |> List.tryFind (fun (known, _) -> known = name) with
            | None -> true
            | Some(_, closure) -> closure |> Map.toList |> List.forall (fun (path, _) -> projectName path <> reached))
        |> List.map (fun (name, reached) ->
            finding "Fitter independence" "guard/fitter-references.allowed" $"the row '{name} {reached}' is stale ({name} is not a fitter component or no longer reaches {reached}): delete the row")
    let measuresReach =
        referenceClosure referencesOf (projectFile measuresProject)
        |> Map.toList
        |> List.filter (fun (reached, _) -> components |> List.contains (projectName reached))
        |> List.map (fun (reached, path) ->
            finding
                "Fitter independence"
                (projectFile measuresProject)
                $"{measuresProject} reaches the fitter's {projectName reached} through {route path}: forbidden by docs/spec/fitter-loss.md 4.3, so remove the reference")
    reaching @ stale @ measuresReach

/// <summary>
/// Findings for fitter source text that names the measures or the acceptance harness, or reads an acceptance path or table.
/// </summary>
/// <param name="sources">The fitter source files' paths and texts.</param>
/// <returns>The findings.</returns>
/// <remarks>
/// A fitter component's source may not mention Fonia.Measures or Fonia.Acceptance, and may not read a path under
/// tests/acceptance other than fitted or the acceptance tables (docs/spec/fitter-loss.md 4.3).
/// </remarks>
let fitterSourceFindings sources =
    let forbiddenNames = Regex(@"Fonia\.(?:Measures|Acceptance)")
    let acceptancePath = Regex(@"tests[/\\]acceptance(?![/\\]fitted\b)")
    let acceptanceTables = Regex(@"\b(?:floors-by-recording|verdicts|pairs)\.tsv\b")
    sources
    |> List.collect (fun (path, text) ->
        lines text
        |> Array.toList
        |> List.mapi (fun index line -> index + 1, line)
        |> List.collect (fun (number, line) ->
            let names = forbiddenNames.Matches line |> Seq.map _.Value |> Seq.distinct |> String.concat ", "
            [ if names <> "" then
                  finding "Fitter independence" $"{path}:{number}" $"{names}: forbidden by docs/spec/fitter-loss.md 4.3 (the fitter never reads the measures or the acceptance harness)"
              if acceptancePath.IsMatch line || acceptanceTables.IsMatch line then
                  finding "Fitter independence" $"{path}:{number}" "reads the acceptance tables or a path under tests/acceptance other than fitted: forbidden by docs/spec/fitter-loss.md 4.3" ]))

/// <summary>
/// Findings for the fitter's components and their references.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// Every name in guard/fitter-components.txt must be a project under src, every planned fitter project under src must be
/// listed, every row of guard/fitter-references.allowed needs a reason, the references follow fitterReferenceFindings,
/// and the sources follow fitterSourceFindings.
/// The measures are named in the check and a test project is any project file under tests (docs/spec/fitter-loss.md 4.3).
/// </remarks>
let fitterIndependence () =
    let rows = optionalDataLines "guard/fitter-references.allowed" |> Array.map (fun line -> Regex.Split(line, @"\s+")) |> Array.toList
    let unexplained =
        rows
        |> List.filter (fun fields -> fields.Length < 3)
        |> List.map (fun fields ->
            let row = String.concat " " fields
            finding "Fitter independence" "guard/fitter-references.allowed" $"the row '{row}' has no reason: write '<component> <project> <reason>'")
    let exists name = File.Exists(fullPath $"src/{name}/{name}.fsproj")
    let missing =
        fitterComponents
        |> List.filter (exists >> not)
        |> List.map (fun name -> finding "Fitter independence" "guard/fitter-components.txt" $"{name} has no project at src/{name}/{name}.fsproj")
    let unlisted =
        plannedFitterComponents
        |> List.filter (fun name -> exists name && not (List.contains name fitterComponents))
        |> List.map (fun name -> finding "Fitter independence" "guard/fitter-components.txt" $"{name} is a fitter component of the plan and is not listed: add it")
    let forbidden path = projectName path = measuresProject || projectName path = "Fonia.Acceptance" || underFolder "tests" path
    let allowed = rows |> List.filter (fun fields -> fields.Length >= 3) |> List.map (fun fields -> fields[0], fields[1])
    let sources =
        fitterComponents
        |> List.filter exists
        |> List.collect (fun name ->
            repositoryFiles
            |> Array.filter (fun path -> underFolder $"src/{name}" path && withExtension [ ".fs"; ".fsi"; ".fsx" ] path)
            |> Array.toList
            |> List.map (fun path -> path, readText path))
    unexplained
    @ missing
    @ unlisted
    @ fitterReferenceFindings forbidden projectReferences allowed (fitterComponents |> List.filter exists)
    @ fitterSourceFindings sources

let private allocationProps = "AllocationSupport/Allocation.props"

/// <summary>
/// Findings for the test projects that hold an allocation test and do not import the props that make their host collect garbage non-concurrently.
/// </summary>
/// <returns>The findings.</returns>
/// <remarks>
/// A background collection's work is charged to the counter of a thread inside a window (PITFALLS T-028); the least of three readings forgives a stray charge, and a host that collects non-concurrently does not make one. A test project holds an allocation test when it links the helper (AllocationSupport/Allocation.fs), references the device contract (whose rules read the counter), or compiles a file that reads the counter itself; a project that is not a test host (IsTestProject false) is not asked.
/// </remarks>
let allocationHosts () =
    let projects = repositoryFiles |> Array.filter (fun path -> underFolder "tests" path && withExtension [ ".fsproj" ] path)

    projects
    |> Array.filter (fun project ->
        let text = xmlComments.Replace(readText project, "")
        let folder = project.Substring(0, project.LastIndexOf '/')

        let readsCounter () =
            repositoryFiles |> Array.exists (fun path -> underFolder folder path && withExtension [ ".fs" ] path && (readText path).Contains "GetAllocatedBytesForCurrentThread")

        let holdsAllocationTest = text.Contains "AllocationSupport/Allocation.fs" || text.Contains "Fonia.Device.Contract.fsproj" || readsCounter ()
        holdsAllocationTest && not (text.Contains "<IsTestProject>false</IsTestProject>") && not (text.Contains allocationProps))
    |> Array.toList
    |> List.map (fun project -> finding "Allocation hosts" project $"a project with an allocation test imports ../{allocationProps}")

let checks =
    [ "Accepted documents", acceptedDocuments
      "Append-only files", appendOnly
      "Baselines", baselines
      "British spelling", britishSpelling
      "Type annotations", annotations
      "Mutation", mutationOutsideAllowedFiles
      "Banned APIs in pure components", bannedApis
      "Kernel arithmetic", kernelArithmetic
      "System libraries", systemLibraries
      "Reference vectors", referenceVectors
      "Formatted strings", formattedStrings
      "Comments", comments
      "Object orientation", objects
      "Exception handlers", exceptions
      "Recursive tasks", recursiveTasks
      "Documentation", documentation
      "Tests", weakenedTests
      "Package versions", packageVersions
      "Tail calls", tailCalls
      "Fitter independence", fitterIndependence
      "Allocation hosts", allocationHosts ]

/// <summary>
/// Runs every check and reports the findings.
/// </summary>
/// <returns>Zero when the guard passed, otherwise one.</returns>
let guard () =
    let results = checks |> List.map (fun (name, check) -> name, check ())
    results
    |> List.iter (fun (name, found) ->
        match found with
        | [] -> printfn $"  ok    {name}"
        | _ ->
            printfn $"  FAIL  {name} ({found.Length})"
            found |> List.iter (fun item -> printfn $"          {item.Location}: {item.Problem}"))
    match results |> List.sumBy (fun (_, found) -> found.Length) with
    | 0 ->
        printfn "Guard passed."
        0
    | total ->
        printfn $"Guard refused: {total} findings. Fix them; never bypass the guard (CONTRIBUTING.md)."
        1

/// <summary>
/// Builds the solution in Release.
/// </summary>
/// <returns>The build's exit code.</returns>
let build () = run "dotnet" "build Fonia.slnx -c Release -nologo"

/// <summary>
/// Runs the tests without rebuilding.
/// </summary>
/// <returns>The test run's exit code.</returns>
let test () = run "dotnet" "test Fonia.slnx -c Release --no-build -nologo"

/// <summary>
/// Runs the acceptance harness on the built solution; it exits non-zero when a target of the baseline stopped passing.
/// </summary>
/// <returns>The harness's exit code.</returns>
let acceptance () =
    match Directory.Exists(fullPath "tests/Fonia.Acceptance") with
    | true -> run "dotnet" "run -c Release --no-build --project tests/Fonia.Acceptance"
    | false -> 0

/// <summary>
/// The trim and ahead-of-time warnings of a publish's output that do not come from FSharp.Core.
/// </summary>
/// <param name="output">The standard output of the publish.</param>
/// <returns>The warning lines whose source is any other assembly.</returns>
let foreignTrimWarnings output =
    lines output
    |> Array.filter (fun line -> Regex.IsMatch(line, @"warning IL[23]\d\d\d"))
    |> Array.filter (fun line -> not (line.Contains "FSharp.Core" || line.Contains @"\src\fsharp\"))
    |> Array.distinct

/// <summary>
/// Publishes the program of tests/Fonia.Trimmed for this system with full trimming, every assembly of every package kept whole so that the trimmer analyses all of it, and runs it; the program renders a phrase, writes a WAV file and checks its length.
/// </summary>
/// <returns>The publish's exit code, one when a trim warning comes from anywhere but FSharp.Core, or the program's exit code.</returns>
/// <remarks>The warnings inside FSharp.Core (its own printing and reflection code, kept by the trimmer through closures) are reported by the trimmer as errors under TreatWarningsAsErrors and cannot be avoided from here, so the trimmer's own errors are turned off and every other warning is judged by this function.</remarks>
let trimmed () =
    let folder = Path.Combine(Path.GetTempPath(), $"fonia-trimmed-{Environment.ProcessId}")
    let identifier = RuntimeInformation.RuntimeIdentifier

    let published, output =
        capture
            "dotnet"
            $"publish tests/Fonia.Trimmed -c Release -r {identifier} --self-contained -p:PublishTrimmed=true -p:TrimMode=full -p:TrimmerSingleWarn=false -p:ILLinkWarningLevel=9999 -p:ILLinkTreatWarningsAsErrors=false -p:EveryPackage=true -o \"{folder}\" -nologo"

    let foreign = foreignTrimWarnings output
    foreign |> Array.iter (fun line -> printfn $"{line}")

    match published, Array.length foreign with
    | 0, 0 ->
        let program = Path.Combine(folder, (match OperatingSystem.IsWindows() with | true -> "Fonia.Trimmed.exe" | false -> "Fonia.Trimmed"))
        let outcome = run program ""
        Directory.Delete(folder, true)
        outcome
    | 0, _ -> 1
    | failed, _ ->
        printfn "%s" output
        failed

let hookScript =
    [ "#!/bin/sh"
      "# Fonia guard, installed by `dotnet fsi build.fsx install-hook`. Never bypass it with --no-verify (CONTRIBUTING.md)."
      "# The guard judges the index being committed, materialised in a temporary tree, not the working copy."
      "gitdir=$(git rev-parse --absolute-git-dir) || exit 1"
      "common=$(cd \"$(git rev-parse --git-common-dir)\" && pwd) || exit 1"
      "index=${GIT_INDEX_FILE:-$gitdir/index}"
      "case $index in /*) ;; *) index=$PWD/$index ;; esac"
      "parent=${FONIA_GUARD_TREES:-$common/guard-trees}"
      "mkdir -p \"$parent\" || exit 1"
      "tree=$(mktemp -d \"$parent/tree.XXXXXX\") || exit 1"
      "trap 'rm -rf \"$tree\"' EXIT HUP INT TERM"
      "GIT_INDEX_FILE=$index git checkout-index --all --prefix=\"$tree/\" || exit 1"
      "cd \"$tree\" || exit 1"
      "GIT_DIR=$gitdir GIT_WORK_TREE=$tree GIT_INDEX_FILE=$index dotnet fsi build.fsx guard"
      "" ]
    |> String.concat "\n"

/// <summary>
/// Installs the guard as the pre-commit hook, in the hooks folder every worktree of the repository shares.
/// </summary>
/// <returns>Zero when the hook was installed.</returns>
let installHook () =
    let hook =
        match git "rev-parse --path-format=absolute --git-path hooks/pre-commit" with
        | 0, path -> path.Trim()
        | _ -> fullPath ".git/hooks/pre-commit"
    File.WriteAllText(hook, hookScript)
    match OperatingSystem.IsWindows() with
    | true -> ()
    | false ->
        File.SetUnixFileMode(
            hook,
            UnixFileMode.UserRead ||| UnixFileMode.UserWrite ||| UnixFileMode.UserExecute
            ||| UnixFileMode.GroupRead ||| UnixFileMode.GroupExecute ||| UnixFileMode.OtherRead ||| UnixFileMode.OtherExecute)
    printfn $"Installed {hook}"
    0

/// <summary>
/// Runs the steps in order, stopping at the first that fails.
/// </summary>
/// <param name="steps">The steps to run.</param>
/// <returns>The first non-zero exit code, or zero.</returns>
let inSequence steps = steps |> List.fold (fun code step -> match code with 0 -> step () | failed -> failed) 0

let exitCode =
    match fsi.CommandLineArgs |> Array.tryItem 1 |> Option.defaultValue "all" with
    | "guard" -> guard ()
    | "build" -> build ()
    | "test" -> test ()
    | "all" -> inSequence [ guard; build; test; acceptance; trimmed ]
    | "acceptance" -> acceptance ()
    | "trimmed" -> trimmed ()
    | "install-hook" -> installHook ()
    | other ->
        eprintfn $"Unknown target '{other}'. Targets: guard, build, test, acceptance, trimmed, all, install-hook."
        2

exit exitCode
