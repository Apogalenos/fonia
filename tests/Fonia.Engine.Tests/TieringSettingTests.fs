[<Xunit.Collection("allocation")>]
module Fonia.Engine.Tests.TieringSettingTests

open System
open System.ComponentModel
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open Xunit
open Fonia.Tests
open Fonia.Engine.Tests.EventSupport

/// <summary>
/// What the child run of the frozen oracle reported.
/// </summary>
type ChildRun =
    {
        /// The exit code of the child.
        Exit: int
        /// The tests that failed.
        Failed: int
        /// The tests that passed.
        Passed: int
        /// The tests that ran.
        Total: int
    }

/// <summary>
/// The counts of the summary line the test runner prints.
/// </summary>
/// <param name="output">What the child printed.</param>
/// <returns>The failed, passed and total counts, or nothing when no summary line is there.</returns>
let private countsOf output =
    let found = Regex.Match(output, @"Failed:\s+(\d+), Passed:\s+(\d+), Skipped:\s+\d+, Total:\s+(\d+)")

    match found.Success with
    | true -> Some(int found.Groups[1].Value, int found.Groups[2].Value, int found.Groups[3].Value)
    | false -> None

/// <summary>
/// The frozen oracle run in a child process whose environment sets tiered compilation as given.
/// </summary>
/// <param name="setting">The value of DOTNET_TieredCompilation for the child: "0" or "1".</param>
/// <returns>What the child reported, or why it could not be run.</returns>
let private frozenOracleUnder setting =
    let assembly = Path.Combine(AppContext.BaseDirectory, "Fonia.Engine.Tests.dll")
    let arguments = $"test \"{assembly}\" --filter \"FullyQualifiedName~Fonia.Engine.Tests.FrozenOracleTests\""

    try
        let exit, text = ChildRun.run $"the frozen oracle under tiered compilation {setting}" "dotnet" arguments AppContext.BaseDirectory [ "DOTNET_TieredCompilation", setting ] 300

        match countsOf text with
        | Some(failed, passed, total) -> Ok { Exit = exit; Failed = failed; Passed = passed; Total = total }
        | None -> Error $"no summary line in the output of the child under {setting}: {text}"
    with
    | :? Win32Exception as failure -> Error $"the child could not be started: {failure.Message}"
    | :? InvalidOperationException as failure -> Error $"the child could not be started: {failure.Message}"

/// <summary>
/// The twenty-two tests of the frozen oracle (theories of seven, seven and six cases and two facts, counted by hand from the file) all run and pass in a child process with tiered compilation off and in another with it on, so the samples and the state hashes stored once are the bits of both settings.
/// </summary>
/// <remarks>
/// The environment variable of the child is read by the runtime before the project's own runtime configuration. This test has not shown that the on setting is in force in the child: it holds the bits to the stored hashes under both, which is what a documented setting for short renders needs.
/// </remarks>
[<Fact>]
let ``the frozen oracle passes with tiered compilation off and with it on`` () =
    let off = frozenOracleUnder "0"
    let on = frozenOracleUnder "1"
    let expected = Ok { Exit = 0; Failed = 0; Passed = 22; Total = 22 }
    same (expected, expected) (off, on)
