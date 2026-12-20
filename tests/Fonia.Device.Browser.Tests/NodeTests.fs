module Fonia.Device.Browser.Tests.NodeTests

open System
open System.IO
open Xunit
open Fonia.Tests
open Fonia.Device.Browser.Tests.FakePage

/// <summary>
/// The first executable called node in the folders of the search path.
/// </summary>
/// <returns>The full path, or nothing when no folder holds one.</returns>
let private nodeExecutable () =
    let names = [ "node"; "node.exe" ]

    Environment.GetEnvironmentVariable "PATH"
    |> Option.ofObj
    |> Option.defaultValue ""
    |> _.Split(Path.PathSeparator, StringSplitOptions.RemoveEmptyEntries)
    |> Seq.collect (fun folder -> names |> Seq.map (fun name -> Path.Combine(folder, name)))
    |> Seq.tryFind File.Exists

/// <summary>
/// The test file of the worklet's script in the repository's tree, found from the folder the tests run in.
/// </summary>
/// <returns>The full path, or nothing when no folder above holds the file.</returns>
let private workletTests () =
    let relative = Path.Combine("tests", "Fonia.Device.Browser.Tests", "js", "worklet.test.mjs")

    AppContext.BaseDirectory
    |> Seq.unfold (fun folder -> Option.ofObj folder |> Option.map (fun there -> there, Path.GetDirectoryName there))
    |> Seq.map (fun folder -> Path.Combine(folder, relative))
    |> Seq.tryFind File.Exists

/// <summary>
/// A fact that xunit reports as skipped, with the reason, when no node executable is found.
/// </summary>
/// <remarks>
/// The xunit used here has no way to skip from inside a test, so the reason is set when the attribute is made; a machine without node then lists the test as skipped and says why, and a filter that selects it does not run zero tests silently.
/// </remarks>
type NodeFactAttribute() as this =
    inherit FactAttribute()

    do
        match nodeExecutable () with
        | Some _ -> ()
        | None -> this.Skip <- "node was not found on the search path: the node tests of the worklet script were not run"

/// <summary>
/// The tests of the worklet's script, which are written for node, pass when node runs them.
/// </summary>
[<NodeFact>]
let ``the node tests of the worklet script all pass and at least one was run`` () =
    match nodeExecutable (), workletTests () with
    | Some node, Some file ->
        let code, output =
            ChildRun.run "node --test of the worklet script" node $"--test --test-reporter=tap \"{file}\"" (Path.GetDirectoryName file) [] 300

        same 0 code
        same true (output.Contains "\n# fail 0\n")
        same true (output.Contains "\n# cancelled 0\n")
        same false (output.Contains "\n# tests 0\n")
        same false (output.Contains "\n# skipped 1")
    | None, _ -> Assert.Fail "node was found when the attribute was made and is gone now"
    | _, None -> Assert.Fail "the test file of the worklet's script was not found above the folder the tests run in"
