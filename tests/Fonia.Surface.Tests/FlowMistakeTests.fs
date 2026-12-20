module Fonia.Surface.Tests.FlowMistakeTests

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
/// Checks that each mistake of unit or of kind in a flow or a steering act is refused by the compiler when it stands alone.
/// </summary>
[<Fact>]
let ``each mistake of unit or of kind in a flow is refused by the compiler`` () =
    let lines = File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "negative", "flow-mistakes.fsx"))
    let header = lines |> Array.filter (fun line -> not (line.StartsWith "let "))
    let mistakes = lines |> Array.filter _.StartsWith("let ")
    same 5 mistakes.Length

    mistakes
    |> Array.iteri (fun index mistake ->
        let name = $"flow-single-{index}.fsx"
        File.WriteAllLines(Path.Combine(AppContext.BaseDirectory, "negative", name), Array.append header [| mistake |])
        let code, output = interpret name
        same (true, true) (code <> 0, output.Contains "error FS0001"))

/// <summary>
/// Checks that the lines with the units and the kinds right are accepted.
/// </summary>
[<Fact>]
let ``the same flow lines with the units and the kinds right are accepted`` () =
    let code, output = interpret "flow-accepted.fsx"
    same (0, true) (code, output.Contains "accepted" && not (output.Contains "error"))
