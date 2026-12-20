module Fonia.Units.Tests.UnitsTests

open System
open System.Diagnostics
open System.IO
open Xunit
open Fonia.Tests
open Fonia
open Fonia.Flow

/// <summary>
/// Fails with both values when they differ.
/// </summary>
/// <param name="expected">The value written by hand.</param>
/// <param name="actual">The value under test.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected {expected} but found {actual}"

/// <summary>
/// Checks that a literal in hertz makes the flows the wrappers make.
/// </summary>
[<Fact>]
let ``a literal in Hz is accepted where the flow wants hertz and is the same flow as the wrapper's`` () =
    same (Flow.sine (hertz 5.0)) (Flow.sine 5.0<Hz>)
    same (Flow.constant (hertz 440.0)) (Flow.constant 440.0<Hz>)

/// <summary>
/// Checks that a literal in seconds makes the leg the wrapper makes.
/// </summary>
[<Fact>]
let ``a literal in s is accepted where the flow wants seconds and is the same leg as the wrapper's`` () =
    same (Flow.forSeconds (seconds 0.3) (Flow.constant 1.0)) (Flow.forSeconds 0.3<s> (Flow.constant 1.0))

/// <summary>
/// Checks that a literal in metres is accepted where a place wants metres.
/// </summary>
[<Fact>]
let ``a literal in m is accepted where the place wants metres`` () =
    same (Fonia.Place.ReachOutsideRange 1.5<Fonia.Place.metre>) (Fonia.Place.ReachOutsideRange 1.5<m>)

/// <summary>
/// Checks that a literal in hertz keeps its number to the last bit.
/// </summary>
[<Fact>]
let ``a literal in Hz keeps its number to the last bit`` () =
    same (BitConverter.DoubleToInt64Bits 0.1) (BitConverter.DoubleToInt64Bits(float 0.1<Hz>))

/// <summary>
/// Checks that the new measures add among themselves.
/// </summary>
[<Fact>]
let ``quantities of one unit add and quantities of the new measures are their own types`` () =
    same 3.0<beat> (2.0<beat> + 1.0<beat>)
    same 125.0<bpm> (124.0<bpm> + 1.0<bpm>)
    same 2.0<cent> (1.0<cent> + 1.0<cent>)
    same 3.0<ms> (1.0<ms> + 2.0<ms>)
    same 3.0<dB> (1.0<dB> + 2.0<dB>)
    same 2.0<bar> (1.0<bar> + 1.0<bar>)

/// <summary>
/// Runs a script of the fsharp interpreter against the built assemblies and gives its exit code and its output.
/// </summary>
/// <param name="script">The name of a script copied beside the test assembly.</param>
/// <returns>The exit code and the standard output and error.</returns>
let private interpret script =
    let directory = AppContext.BaseDirectory
    let path = Path.Combine(directory, "negative", script)
    let arguments = $"fsi --quiet --lib:\"{directory}\" \"{path}\""

    ChildRun.run script "dotnet" arguments directory [] 120

/// <summary>
/// Checks that each mistake of unit is refused by the compiler in a script of its own.
/// </summary>
[<Fact>]
let ``each mistake of unit is refused by the compiler`` () =
    let lines = File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "negative", "mistakes.fsx"))
    let header = lines |> Array.take 6
    let mistakes = lines |> Array.skip 6 |> Array.filter (fun line -> line.StartsWith "let ")
    same 9 mistakes.Length

    mistakes
    |> Array.iteri (fun index mistake ->
        let name = $"single-{index}.fsx"
        File.WriteAllLines(Path.Combine(AppContext.BaseDirectory, "negative", name), Array.append header [| mistake |])
        let code, output = interpret name
        same (true, true) (code <> 0, output.Contains "error FS0001" || output.Contains "error FS0043"))

/// <summary>
/// Checks that the lines of the mistakes, with the units right, are accepted.
/// </summary>
[<Fact>]
let ``the same lines with the units right are accepted`` () =
    let code, output = interpret "accepted.fsx"
    same (0, true) (code, output.Contains "accepted" && not (output.Contains "error"))
