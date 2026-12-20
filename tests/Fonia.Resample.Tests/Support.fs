module Fonia.Resample.Tests.Support

open System
open System.IO
open Xunit
open Fonia.Resample
open Fonia.Vectors

/// <summary>
/// Fails the test when two values differ, saying both.
/// </summary>
/// <param name="expected">The value stated by hand or read from a stored reference.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A stored reference vector.
/// </summary>
/// <param name="name">The vector's name, such as resample/table-44100-48000.</param>
/// <returns>The values in the order stored.</returns>
let storedVector name =
    match Vector.load (Path.Combine(AppContext.BaseDirectory, "vectors")) name with
    | Ok values -> values
    | Error error -> failwith $"the vector {name} cannot be loaded: %A{error}"

/// <summary>
/// The Standard plan for a pair of rates, which the test expects to be made.
/// </summary>
/// <param name="inRate">The rate of the input.</param>
/// <param name="outRate">The rate of the output.</param>
/// <returns>The plan.</returns>
let standardPlan inRate outRate =
    match Plan.make Quality.standard inRate outRate with
    | Ok plan -> plan
    | Error fault -> failwith $"no plan for {inRate} to {outRate}: %A{fault}"

/// <summary>
/// The whole polyphase table of a plan, row after row.
/// </summary>
/// <param name="plan">The plan, not the identity.</param>
/// <returns>The coefficients of phase 0, then of phase 1, and so on.</returns>
let tableOf plan =
    Seq.init (Plan.upFactor plan) (fun phase ->
        match Plan.row plan phase with
        | ValueSome row -> row.ToArray()
        | ValueNone -> failwith $"no row for phase {phase}")
    |> Array.concat

let storedPairs =
    [ 44100, 48000
      48000, 44100
      44100, 96000
      96000, 44100
      24000, 48000
      48000, 24000 ]
