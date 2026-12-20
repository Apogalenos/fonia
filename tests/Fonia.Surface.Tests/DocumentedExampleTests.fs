module Fonia.Surface.Tests.DocumentedExampleTests

open System
open System.IO
open System.Text.RegularExpressions
open Xunit
open Fonia.Surface.Tests.Support
open Fonia.Tests

let private files = [ "Movement.fs"; "Ease.fs"; "Flow.fs"; "Layer.fs"; "Act.fs"; "Steer.fs"; "Strength.fs" ]

/// <summary>
/// The folder of the repository, found by walking up from the test's own folder to the solution file.
/// </summary>
/// <returns>The folder that holds Fonia.slnx.</returns>
let private repositoryRoot () =
    AppContext.BaseDirectory
    |> Seq.unfold (fun folder -> Path.GetDirectoryName folder |> Option.ofObj |> Option.map (fun parent -> folder, parent))
    |> Seq.find (fun folder -> File.Exists(Path.Combine(folder, "Fonia.slnx")))

/// <summary>
/// The path of a source file of the surface.
/// </summary>
/// <param name="file">The file's name in src/Fonia.Surface.</param>
/// <returns>The path.</returns>
let private pathOf file =
    Path.Combine(repositoryRoot (), "src", "Fonia.Surface", file)

/// <summary>
/// The examples of a source file: the lines between each opening and closing code tag of the documentation, with the markers of a comment and the escapes of the markup taken off.
/// </summary>
/// <param name="file">The file's name in src/Fonia.Surface.</param>
/// <returns>One list of lines per example, in the order of the file.</returns>
let private examplesOf file =
    let documentation = File.ReadAllLines(pathOf file) |> Array.map _.TrimStart()

    let rec collect remaining found =
        match remaining with
        | [] -> List.rev found
        | "/// <code>" :: rest ->
            let body = rest |> List.takeWhile (fun line -> line <> "/// </code>")

            let text =
                body
                |> List.map (fun line -> (if String.length line > 4 then line.Substring 4 else "").Replace("&lt;", "<").Replace("&gt;", ">").Replace("&amp;", "&"))

            collect (List.skip (List.length body) rest) (text :: found)
        | _ :: rest -> collect rest found

    collect (List.ofArray documentation) []

/// <summary>
/// The count of public functions of a module in a source file: every let with a parameter at the first level of a module that is not private; a plain value has no documentation and no example.
/// </summary>
/// <param name="file">The file's name in src/Fonia.Surface.</param>
/// <returns>The count.</returns>
let private publicFunctions file =
    File.ReadAllLines(pathOf file)
    |> Array.filter (fun line -> Regex.IsMatch(line, @"^    let (?!private|rec private)\S+ (?!=)"))
    |> Array.length

/// <summary>
/// Checks that every public function of the new modules has one example in its documentation, and one only.
/// </summary>
[<Fact>]
let ``every public function of the flows and steering has one example`` () =
    for file in files do
        same (file, publicFunctions file) (file, List.length (examplesOf file))

/// <summary>
/// Checks that every example of the documentation compiles and runs against the built library, with only Fonia and Fonia.Music opened, in one script.
/// </summary>
[<Fact>]
let ``every documented example of the flows and steering compiles and runs`` () =
    let directory = AppContext.BaseDirectory

    let header =
        [ "#r \"Fonia.Primitives.dll\""
          "#r \"Fonia.Flow.dll\""
          "#r \"Fonia.Music.dll\""
          "#r \"Fonia.Place.dll\""
          "#r \"Fonia.Units.dll\""
          "#r \"Fonia.Kernels.dll\""
          "#r \"Fonia.Patch.dll\""
          "#r \"Fonia.Surface.dll\""
          "open Fonia"
          "open Fonia.Music" ]

    let body =
        files
        |> List.collect (fun file -> examplesOf file)
        |> List.mapi (fun index example -> $"module Example{index} =" :: List.map (fun line -> "    " + line) example)
        |> List.collect id

    let script = Path.Combine(directory, "negative", "documented-examples.fsx")
    File.WriteAllLines(script, header @ body @ [ "printfn \"accepted\"" ])
    let code, output = ChildRun.run "documented-examples.fsx" "dotnet" $"fsi --quiet --lib:\"{directory}\" \"{script}\"" directory [] 120
    same (0, true) (code, output.Contains "accepted" && not (output.Contains "error"))

/// <summary>
/// Checks that the example of the folder of examples that claims to compile today, the flows and the steering of the approved piece with a modulation in hertz, compiles and runs against the built library.
/// </summary>
[<Fact>]
let ``the real example of flows and steering compiles and runs`` () =
    let directory = AppContext.BaseDirectory
    let text = File.ReadAllText(Path.Combine(repositoryRoot (), "docs", "examples", "surface", "real", "flows-and-steering.example"))

    let header =
        "#r \"Fonia.Primitives.dll\"\n#r \"Fonia.Flow.dll\"\n#r \"Fonia.Music.dll\"\n#r \"Fonia.Place.dll\"\n#r \"Fonia.Units.dll\"\n#r \"Fonia.Kernels.dll\"\n#r \"Fonia.Patch.dll\"\n#r \"Fonia.Surface.dll\"\n"

    let script = Path.Combine(directory, "negative", "real-example.fsx")
    File.WriteAllText(script, header + text)
    let code, output = ChildRun.run "real-example.fsx" "dotnet" $"fsi --quiet --lib:\"{directory}\" \"{script}\"" directory [] 120
    same (0, true) (code, output.Contains "3 acts")
