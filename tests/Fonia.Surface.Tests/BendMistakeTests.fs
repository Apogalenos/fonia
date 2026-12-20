module Fonia.Surface.Tests.BendMistakeTests

open System
open System.IO
open Xunit
open Fonia.Surface.Tests.Support
open Fonia.Tests

/// <summary>
/// Runs a script of the fsharp interpreter against the built assemblies and gives its exit code and its output; a script still running at the limit is stopped and fails the test.
/// </summary>
/// <param name="script">The name of a script copied beside the test assembly.</param>
/// <returns>The exit code and the standard output and error.</returns>
/// <remarks>
/// The wait is the shared bounded one of `tests/ChildRunSupport`, with the limit of 120 seconds that `MistakeTests` measured.
/// </remarks>
let private interpret script =
    let directory = AppContext.BaseDirectory
    let path = Path.Combine(directory, "negative", script)
    ChildRun.run script "dotnet" $"fsi --quiet --lib:\"{directory}\" \"{path}\"" directory [] 120

/// <summary>
/// Checks that a bend of a port with no unit, of a flow in hertz or with no unit, and of a layer named by text is refused by the compiler when it stands alone.
/// </summary>
[<Fact>]
let ``each mistake of a bend is refused by the compiler`` () =
    let lines = File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "negative", "bend-mistakes.fsx"))
    let header = lines |> Array.filter (fun line -> not (line.StartsWith "let "))
    let mistakes = lines |> Array.filter _.StartsWith("let ")
    same 5 mistakes.Length

    mistakes
    |> Array.iteri (fun index mistake ->
        let name = $"bend-single-{index}.fsx"
        File.WriteAllLines(Path.Combine(AppContext.BaseDirectory, "negative", name), Array.append header [| mistake |])
        let code, output = interpret name
        same (true, true) (code <> 0, output.Contains "error FS"))

/// <summary>
/// Checks that the bends with the port in hertz, the flow in cents and the layer made with the layer's own maker are accepted.
/// </summary>
[<Fact>]
let ``the same bends with the port in hertz and the flow in cents are accepted`` () =
    let code, output = interpret "bend-accepted.fsx"
    same (0, true) (code, output.Contains "accepted" && not (output.Contains "error"))
