module Fonia.Examples.Tests.RealBlocksTests

open System
open System.IO
open System.Text.RegularExpressions
open Xunit
open Fonia.Tests
open Fonia.Examples.Tests.ExampleScan
open Fonia.Examples.Tests.Support

let private longestRunSeconds = 300

/// <summary>
/// The lines that load every assembly of the library, built beside the tests, into the interpreter.
/// </summary>
/// <returns>One reference line for each assembly.</returns>
let private references () =
    Directory.GetFiles(AppContext.BaseDirectory, "Fonia.*.dll")
    |> Array.map Path.GetFileName
    |> Array.filter (fun name -> not (name.EndsWith "Tests.dll"))
    |> Array.sort
    |> Array.map (fun name -> $"#r \"{name}\"")
    |> Array.toList

/// <summary>
/// Runs a script of the interpreter in a folder of its own, emptied first, against the built library.
/// </summary>
/// <param name="name">The name of the script and of its folder.</param>
/// <param name="lines">The lines of the script, after the references.</param>
/// <returns>The folder the script ran in, its exit code and what it printed.</returns>
let private interpret name lines =
    let folder = Path.Combine(AppContext.BaseDirectory, "examples-run", name)

    match Directory.Exists folder with
    | true -> Directory.Delete(folder, true)
    | false -> ()

    Directory.CreateDirectory folder |> ignore
    let script = Path.Combine(folder, $"{name}.fsx")
    File.WriteAllLines(script, references () @ lines)

    let code, output =
        ChildRun.run $"{name}.fsx" "dotnet" $"fsi --quiet --lib:\"{AppContext.BaseDirectory}\" \"{script}\"" folder [ "FONIA_DEVICE", "simulated:48000" ] longestRunSeconds

    folder, code, output

/// <summary>
/// The fenced blocks of a document that carry a given kind.
/// </summary>
/// <param name="path">The document, from the root of the repository.</param>
/// <param name="kind">The kind.</param>
/// <returns>The blocks, in the order of the document.</returns>
let private blocksOf path kind =
    fences (repositoryText path) |> List.filter (fun fence -> fence.Kind = kind)

/// <summary>
/// A block as a module of a script, followed by a line that says it ran.
/// </summary>
/// <param name="fence">The block.</param>
/// <returns>The lines of the module.</returns>
let private moduleOf fence =
    let body =
        Regex.Split(fence.Text, "\n")
        |> Array.toList
        |> List.map (fun line -> if line = "" then "" else "    " + line)

    [ $"module Block{fence.StartLine} =" ] @ body @ [ $"    printfn \"ran block {fence.StartLine}\"" ]

/// <summary>
/// Whether a script's output holds a failure of the interpreter.
/// </summary>
/// <param name="output">What the script printed.</param>
/// <returns>True when a line says error.</returns>
let private failed output = Array.length (Regex.Split(output, @"\berror\b")) > 1

/// <summary>
/// Fails the test, saying what the interpreter printed, when a script did not end with exit code zero or printed an error.
/// </summary>
/// <param name="code">The exit code.</param>
/// <param name="output">What the script printed.</param>
let private ranCleanly code output =
    if code <> 0 || failed output then
        Assert.Fail $"the script ended with {code} and printed: {output}"

let private playingLines = [ "song |> Score.play"; "Synth.sawNote A4 |> Audio.play" ]

/// <summary>
/// The two playing lines of the approved file compile and run: each plays over a simulated device and returns Ok.
/// </summary>
[<Fact>]
let ``the two playing lines compile and play over a simulated device`` () =
    let _, code, output =
        interpret
            "playing-lines"
            ([ "open Fonia"
               "open Fonia.Music"
               "let song = Phrase.note (Synth.saw Port.pitch) A4 1.0<beat> |> Phrase.tempo 120.0<bpm>"
               "song |> Score.play |> printfn \"song: %A\""
               "Synth.sawNote A4 |> Audio.play |> printfn \"sound: %A\"" ])

    ranCleanly code output
    same true (output.Contains "song: Ok ()")
    same true (output.Contains "sound: Ok ()")

/// <summary>
/// The approved file, with its two playing lines taken off and its song compiled and counted, compiles and runs as approved.
/// </summary>
[<Fact>]
let ``the approved piece compiles and runs but for its two playing lines`` () =
    let path = Path.Combine(repositoryRoot (), "docs", "examples", "surface", "being-built", "approved-piece.example")

    let lines =
        File.ReadAllLines path |> Array.toList |> List.rev |> List.skipWhile ((=) "") |> List.rev

    same playingLines (lines |> List.filter (fun line -> List.contains line playingLines))

    let kept = lines |> List.filter (fun line -> not (List.contains line playingLines))

    let report =
        [ "match Score.compile 48000<Hz> song with"
          "| Ok compiled ->"
          "    let starts ="
          "        compiled.Events"
          "        |> List.filter (fun timed ->"
          "            match timed.What with"
          "            | Fonia.Engine.Direct(Fonia.Engine.StartInstance _) -> true"
          "            | _ -> false)"
          "        |> List.length"
          ""
          "    printfn \"%d starts\" starts"
          "| Error faults -> printfn \"refused: %A\" faults" ]

    let _, code, output = interpret "approved-piece" (kept @ [ "" ] @ report)
    ranCleanly code output
    same true (output.Contains "38 starts")

/// <summary>
/// The approved file, with its two playing lines, runs over a simulated device from its first line to its last.
/// </summary>
[<Fact>]
let ``the approved piece runs with its two playing lines over a simulated device`` () =
    let path = Path.Combine(repositoryRoot (), "docs", "examples", "surface", "being-built", "approved-piece.example")
    let lines = File.ReadAllLines path |> Array.toList
    let _, code, output = interpret "approved-piece-played" lines
    ranCleanly code output

let private readmeRun =
    lazy
        (let blocks = fences (repositoryText "README.md") |> List.filter (fun fence -> fence.Kind = Untagged "fsharp")

         if List.length blocks < 5 then
             Assert.Fail $"only {List.length blocks} blocks in the README"

         let lines = blocks |> List.collect (fun fence -> Regex.Split(fence.Text, "\n") |> Array.toList)
         interpret "readme" lines)

/// <summary>
/// The blocks of the README are one script, in the order of the page: it compiles and runs, and it writes the file it says it writes.
/// </summary>
[<Fact>]
let ``the blocks of the README run in order and write the file they say`` () =
    let folder, code, output = readmeRun.Value
    ranCleanly code output

    for name in [ "song.wav"; "steered.wav"; "washed.wav" ] do
        let written = Path.Combine(folder, name)

        match File.Exists written with
        | true ->
            let bytes = File.ReadAllBytes written
            same "RIFF" (Text.Encoding.ASCII.GetString(bytes, 0, 4))
            same true (output.Contains $"{name}: {Array.length bytes} bytes")
        | false -> Assert.Fail $"the README says it writes {name} and nothing was written: {output}"

    same true (output.Contains "2 faults")

/// <summary>
/// The blocks of the README together are honest: every definition is used, and the layout is the house's.
/// </summary>
[<Fact>]
let ``the blocks of the README together use every definition and keep the layout of the house`` () =
    let text =
        fences (repositoryText "README.md")
        |> List.filter (fun fence -> fence.Kind = Untagged "fsharp")
        |> List.map _.Text
        |> String.concat "\n"

    same [] (findings Set.empty text)

/// <summary>
/// The project file the README shows for C#, with its one package line replaced by the assemblies built beside the tests.
/// </summary>
/// <returns>The text of the project file.</returns>
let private csharpProject () =
    let packageLine = "<PackageReference Include=\"Fonia\" Version=\"1.0.0-beta.2\" />"

    let shown =
        fencesIn "xml" (repositoryText "README.md")
        |> List.tryFind (fun fence -> fence.Text.StartsWith "<Project")

    let own =
        Directory.GetFiles(AppContext.BaseDirectory, "Fonia.*.dll")
        |> Array.filter (fun path -> not (path.EndsWith "Tests.dll"))
        |> Array.append [| Path.Combine(AppContext.BaseDirectory, "FSharp.Core.dll") |]
        |> Array.sort
        |> Array.map (fun path ->
            $"<Reference Include=\"{Path.GetFileNameWithoutExtension path}\"><HintPath>{path}</HintPath></Reference>")
        |> String.concat "\n    "

    match shown with
    | None ->
        Assert.Fail "the README shows no project file for C#"
        ""
    | Some fence ->
        same true (fence.Text.Contains packageLine)
        fence.Text.Replace(packageLine, own)

/// <summary>
/// Builds and runs a C# program in a project of its own, over a simulated device.
/// </summary>
/// <param name="name">The name of the project and of its folder.</param>
/// <param name="program">The text of the program.</param>
/// <returns>The folder the program ran in, its exit code and what it printed.</returns>
let private runCsharp name program =
    let folder = Path.Combine(AppContext.BaseDirectory, "examples-run", name)

    match Directory.Exists folder with
    | true -> Directory.Delete(folder, true)
    | false -> ()

    Directory.CreateDirectory folder |> ignore
    File.WriteAllText(Path.Combine(folder, $"{name}.csproj"), csharpProject ())
    File.WriteAllLines(Path.Combine(folder, "Program.cs"), Regex.Split(program, "\n"))

    let code, output =
        ChildRun.run
            $"{name}.csproj"
            "dotnet"
            "run -c Release"
            folder
            [ "FONIA_DEVICE", "simulated:48000"; "DOTNET_NOLOGO", "1"; "DOTNET_CLI_TELEMETRY_OPTOUT", "1" ]
            longestRunSeconds

    folder, code, output

/// <summary>
/// The C# blocks of the README that play compile and run, each as a program of its own, and the sound is played over a simulated device.
/// </summary>
[<Fact>]
let ``the C# blocks of the README that play compile and run over a simulated device`` () =
    let playing =
        fencesIn "csharp" (repositoryText "README.md")
        |> List.filter (fun fence -> fence.Kind = Untagged "csharp play")

    same 2 (List.length playing)

    for fence in playing do
        let _, code, output =
            runCsharp $"csharp-play-{fence.StartLine}" (fence.Text + "\nConsole.WriteLine($\"played: {played.IsOk}\");\n")

        ranCleanly code output
        same true (output.Contains "played: True")

/// <summary>
/// The other C# blocks of the README are one program, in the order of the page: it compiles and runs, and the song it writes is the song the F# blocks write, byte for byte.
/// </summary>
[<Fact>]
let ``the other C# blocks of the README run in order and write the song the F# blocks write`` () =
    let plain =
        fencesIn "csharp" (repositoryText "README.md")
        |> List.filter (fun fence -> fence.Kind = Untagged "csharp")

    same 2 (List.length plain)

    let program = plain |> List.map _.Text |> String.concat "\n\n"
    let folder, code, output = runCsharp "csharp-plain" program
    ranCleanly code output

    let written = File.ReadAllBytes(Path.Combine(folder, "song-csharp.wav"))
    same true (output.Contains $"song-csharp.wav: {Array.length written} bytes")
    same true (output.Contains "2 faults")
    same true (output.Contains "a port the sound does not have: True")

    let fsharpFolder, fsharpCode, fsharpOutput = readmeRun.Value
    ranCleanly fsharpCode fsharpOutput
    same (File.ReadAllBytes(Path.Combine(fsharpFolder, "song.wav"))) written

/// <summary>
/// The fenced blocks of the README of one language that carry the tag song.
/// </summary>
/// <param name="language">The language, fsharp or csharp.</param>
/// <returns>The blocks, in the order of the page.</returns>
let private songBlocks language =
    fencesIn language (repositoryText "README.md")
    |> List.filter (fun fence -> fence.Kind = Untagged $"{language} song")

/// <summary>
/// Every little song of the README in F# compiles and plays over a simulated device by itself, and returns Ok.
/// </summary>
[<Fact>]
let ``every little song of the README in F# plays over a simulated device`` () =
    let songs = songBlocks "fsharp"
    same 6 (List.length songs)

    for fence in songs do
        let lines = Regex.Split(fence.Text, "\n") |> Array.toList
        let _, code, output = interpret $"song-{fence.StartLine}" (lines @ [ "|> printfn \"played: %A\"" ])
        ranCleanly code output
        same true (output.Contains "played: Ok ()")

/// <summary>
/// Every little song of the README in C# compiles and plays over a simulated device as a program of its own.
/// </summary>
[<Fact>]
let ``every little song of the README in C# plays over a simulated device`` () =
    let songs = songBlocks "csharp"
    same 2 (List.length songs)

    for fence in songs do
        let _, code, output =
            runCsharp $"csharp-song-{fence.StartLine}" (fence.Text + "\nConsole.WriteLine($\"played: {played.IsOk}\");\n")

        ranCleanly code output
        same true (output.Contains "played: True")

/// <summary>
/// The placed sample of the README renders to the twelve channels of 7.1.4 and prints the line the page states.
/// </summary>
[<Fact>]
let ``the placed sample of the README prints thirty thousand frames of twelve channels`` () =
    let placed =
        fences (repositoryText "README.md") |> List.filter (fun fence -> fence.Kind = Untagged "fsharp placed")

    same 1 (List.length placed)
    let _, code, output = interpret "placed-sample" (Regex.Split(placed[0].Text, "\n") |> Array.toList)
    ranCleanly code output
    same true (output.Contains "30000 frames of 12 channels")

/// <summary>
/// The system sound lines of the README in F# run in order over a simulated device and every one plays.
/// </summary>
[<Fact>]
let ``the system sound lines of the README in F# play over a simulated device`` () =
    let systems =
        fencesIn "fsharp" (repositoryText "README.md")
        |> List.filter (fun fence -> fence.Kind = Untagged "fsharp system")

    same 1 (List.length systems)
    let lines = Regex.Split(systems[0].Text, "\n") |> Array.toList
    let _, code, output = interpret "system-sounds" (lines @ [ "printfn \"ran\"" ])
    ranCleanly code output
    same true (output.Contains "ran")

/// <summary>
/// The system sound lines of the README in C# compile and play over a simulated device as a program of their own.
/// </summary>
[<Fact>]
let ``the system sound lines of the README in C# play over a simulated device`` () =
    let systems =
        fencesIn "csharp" (repositoryText "README.md")
        |> List.filter (fun fence -> fence.Kind = Untagged "csharp system")

    same 1 (List.length systems)

    let _, code, output =
        runCsharp "csharp-system" (systems[0].Text + "\nConsole.WriteLine($\"played: {played.IsOk && soft.IsOk && hall.IsOk}\");\n")

    ranCleanly code output
    same true (output.Contains "played: True")

/// <summary>
/// The application lines of the README in F# run in order over a simulated device: the output opens, a sound is fired, a sound is fired from a control, the place and the pitch of the control are read.
/// </summary>
[<Fact>]
let ``the application lines of the README in F# run over a simulated device`` () =
    let blocks =
        fencesIn "fsharp" (repositoryText "README.md")
        |> List.filter (fun fence -> fence.Kind = Untagged "fsharp app")

    same 2 (List.length blocks)
    let lines = blocks |> List.collect (fun fence -> Regex.Split(fence.Text, "\n") |> Array.toList)
    let _, code, output = interpret "application-lines" (lines @ [ "printfn \"place %A cents %A\" place cents" ])
    ranCleanly code output
    same true (output.Contains "cents -34.0")

/// <summary>
/// The application lines of the README in C# compile and run as one program over a simulated device.
/// </summary>
[<Fact>]
let ``the application lines of the README in C# run over a simulated device`` () =
    let blocks =
        fencesIn "csharp" (repositoryText "README.md")
        |> List.filter (fun fence -> fence.Kind = Untagged "csharp app")
        |> List.filter (fun fence -> not (fence.Text.Contains "AppBuilder"))

    same 2 (List.length blocks)

    let program = (blocks |> List.map _.Text |> String.concat "\n\n") + "\nConsole.WriteLine(\"ran\");\n"
    let _, code, output = runCsharp "application-lines-csharp" program
    ranCleanly code output
    same true (output.Contains "ran")

/// <summary>
/// The instrument lines of the README in F# run in order over a simulated device and every one plays.
/// </summary>
[<Fact>]
let ``the instrument lines of the README in F# play over a simulated device`` () =
    let blocks =
        fencesIn "fsharp" (repositoryText "README.md")
        |> List.filter (fun fence -> fence.Kind = Untagged "fsharp instruments")

    same 1 (List.length blocks)

    let lines =
        Regex.Split(blocks[0].Text, "\n")
        |> Array.toList
        |> List.map (fun line -> line.Replace("|> Audio.play", "|> Audio.play |> printfn \"played: %A\""))

    let _, code, output = interpret "instruments" lines
    ranCleanly code output
    same 5 (Array.length (Regex.Split(output, "played: Ok \\(\\)")))

/// <summary>
/// The instrument lines of the README in C# compile and play over a simulated device as a program of their own.
/// </summary>
[<Fact>]
let ``the instrument lines of the README in C# play over a simulated device`` () =
    let blocks =
        fencesIn "csharp" (repositoryText "README.md")
        |> List.filter (fun fence -> fence.Kind = Untagged "csharp instruments")

    same 1 (List.length blocks)

    let _, code, output =
        runCsharp "csharp-instruments" (blocks[0].Text + "\nConsole.WriteLine($\"played: {grand.IsOk && bass.IsOk && snare.IsOk}\");\n")

    ranCleanly code output
    same true (output.Contains "played: True")
