module Fonia.Phrase.Tests.SteeringExampleTests

open System
open System.IO
open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support
open Fonia.Tests

/// <summary>
/// The folder of the repository, found by walking up from the test's own folder to the solution file.
/// </summary>
/// <returns>The folder that holds Fonia.slnx.</returns>
let private repositoryRoot () =
    AppContext.BaseDirectory
    |> Seq.unfold (fun folder -> Path.GetDirectoryName folder |> Option.ofObj |> Option.map (fun parent -> folder, parent))
    |> Seq.find (fun folder -> File.Exists(Path.Combine(folder, "Fonia.slnx")))

/// <summary>
/// Runs the examples of the documentation of steering and of a group, line for line.
/// </summary>
[<Fact>]
let ``the examples of steering and of a group run`` () =
    let tone = Synth.saw Port.pitch |> Filter.lowPass Port.cutoff (Q 0.8)
    let steered = Phrase.note tone A4 4.0<beat> |> Phrase.steer [ 1.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]
    let plain = Synth.saw Port.pitch
    let grouped = Phrase.note plain A4 1.0<beat> |> Phrase.through (Reverb.hall { Reverb.medium with Wet = 0.35 })
    same true (Phrase.length steered |> Result.isOk)
    same true (Phrase.length grouped |> Result.isOk)

/// <summary>
/// The example of steering and groups, the approved lines of the piece with their cents, compiles and runs against the built library, as a script of the interpreter.
/// </summary>
[<Fact>]
let ``the real example of steering and groups compiles and runs`` () =
    let directory = AppContext.BaseDirectory
    let text = File.ReadAllText(Path.Combine(repositoryRoot (), "docs", "examples", "surface", "real", "steering-and-groups.example"))

    let header =
        [ "Primitives"; "Flow"; "Music"; "Place"; "Units"; "Kernels"; "Patch"; "Engine"; "Surface"; "Phrase" ]
        |> List.map (fun name -> $"#r \"Fonia.{name}.dll\"")
        |> String.concat "\n"

    let script = Path.Combine(directory, "steering-and-groups.fsx")
    File.WriteAllText(script, header + "\n" + text)
    let code, output = ChildRun.run "steering-and-groups.fsx" "dotnet" $"fsi --quiet --lib:\"{directory}\" \"{script}\"" directory [] 120
    same (0, true) (code, output.Contains "74 events")
