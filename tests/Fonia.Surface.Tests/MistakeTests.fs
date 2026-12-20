module Fonia.Surface.Tests.MistakeTests

open System
open System.IO
open Xunit
open Fonia.Surface.Tests.Support
open Fonia.Tests

let private limitSeconds = 120

/// <summary>
/// Runs a script of the fsharp interpreter against the built assemblies and gives its exit code and its output; a script still running at the limit is stopped and fails the test.
/// </summary>
/// <param name="script">The name of a script copied beside the test assembly.</param>
/// <returns>The exit code and the standard output and error.</returns>
/// <remarks>
/// The wait is the shared bounded one of `tests/ChildRunSupport`. The limit of 120 seconds is measured: on 18 December 2026 the ten scripts and the accepted one ran in 3 seconds when idle and in under 45 seconds during a full build on a busy machine; two minutes for one script is more than ten times the worst of them.
/// </remarks>
let private interpret script =
    let directory = AppContext.BaseDirectory
    let path = Path.Combine(directory, "negative", script)
    ChildRun.run script "dotnet" $"fsi --quiet --lib:\"{directory}\" \"{path}\"" directory [] 120

/// <summary>
/// Checks that each mistake of unit or of kind is refused by the compiler when it stands alone.
/// </summary>
[<Fact>]
let ``each mistake of unit or of kind is refused by the compiler`` () =
    let lines = File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "negative", "mistakes.fsx"))
    let header = lines |> Array.filter (fun line -> not (line.StartsWith "let "))
    let mistakes = lines |> Array.filter _.StartsWith("let ")
    same 10 mistakes.Length

    mistakes
    |> Array.iteri (fun index mistake ->
        let name = $"single-{index}.fsx"
        File.WriteAllLines(Path.Combine(AppContext.BaseDirectory, "negative", name), Array.append header [| mistake |])
        let code, output = interpret name
        same (true, true) (code <> 0, output.Contains "error FS0001"))

/// <summary>
/// Checks that the lines with the units and the kinds right are accepted.
/// </summary>
[<Fact>]
let ``the same lines with the units and the kinds right are accepted`` () =
    let code, output = interpret "accepted.fsx"
    same (0, true) (code, output.Contains "accepted" && not (output.Contains "error"))
