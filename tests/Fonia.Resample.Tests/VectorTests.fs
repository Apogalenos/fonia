module Fonia.Resample.Tests.VectorTests

open System
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Resample
open Fonia.Resample.Tests.Support

/// <summary>
/// The two forms' sums of a row and a window, as bit patterns.
/// </summary>
/// <param name="row">The coefficients.</param>
/// <param name="window">The inputs, as many as the coefficients.</param>
/// <returns>The scalar form's bits and the vector form's bits.</returns>
let private bothBits row window =
    BitConverter.DoubleToInt64Bits(Lanes.scalar (ReadOnlySpan<float32>(Array.copy row)) (ReadOnlySpan<float32>(Array.copy window))),
    BitConverter.DoubleToInt64Bits(Lanes.vector (ReadOnlySpan<float32>(Array.copy row)) (ReadOnlySpan<float32>(Array.copy window)))

/// <summary>
/// Values that spread over many magnitudes and both signs, made by hand and the same on every run.
/// </summary>
/// <param name="seed">A number that makes one array differ from another.</param>
/// <param name="length">The length.</param>
/// <returns>The values, as float32.</returns>
let private spread seed length =
    Array.init length (fun index ->
        let step = (index * 7919 + seed * 104729) % 2003 - 1001
        float32 step / 977.0f * float32 (1 <<< ((index * 5 + seed) % 12)) / 64.0f)

/// <summary>
/// The vector form equals the scalar form bit for bit on lengths around every width: zero, one, one less than, equal to
/// and one more than a vector of four float32 and a group of eight taps, two and three groups, the length of a real row,
/// and a length that is a multiple of neither.
/// </summary>
[<Fact>]
let ``the vector sum equals the scalar sum bit for bit on lengths around every width`` () =
    [ 0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 11; 12; 13; 15; 16; 17; 23; 24; 25; 31; 32; 33; 157; 158; 159; 172; 344; 345; 1001 ]
    |> List.iter (fun length ->
        [ 1; 2; 3 ]
        |> List.iter (fun seed ->
            let scalar, vector = bothBits (spread seed length) (spread (seed + 10) length)

            if scalar <> vector then
                Assert.Fail $"length {length}, seed {seed}: scalar {scalar}, vector {vector}"))

/// <summary>
/// The same for generated values and lengths: rows and windows of any length from zero to 400.
/// </summary>
[<Property>]
let ``the vector sum equals the scalar sum for any generated row and window`` () =
    let values = Gen.choose (-1000000, 1000000) |> Gen.map (fun whole -> float32 whole / 4096.0f)

    let pair =
        Gen.choose (0, 400)
        |> Gen.bind (fun length -> Gen.zip (Gen.arrayOfLength length values) (Gen.arrayOfLength length values))

    Prop.forAll (Arb.fromGen pair) (fun (row, window) ->
        let scalar, vector = bothBits row window
        scalar = vector)

/// <summary>
/// Values a float64 sum is sensitive to: a large value followed by many small ones, and a cancellation, give the same
/// bits in both forms.
/// </summary>
[<Fact>]
let ``the two forms agree where the order of a sum matters`` () =
    let row = Array.create 200 1.0f
    let window = Array.init 200 (fun index -> if index % 8 = 3 then 1.0e8f else 1.0e-3f * float32 (index % 7 + 1))
    let cancelling = Array.init 200 (fun index -> if index % 2 = 0 then 16777216.0f else -16777215.0f)
    let scalar, vector = bothBits row window
    same scalar vector
    let scalar, vector = bothBits row cancelling
    same scalar vector

/// <summary>
/// The vector form's sums, before the rounding, equal the independent Python's float64 sums bit for bit.
/// </summary>
[<Fact>]
let ``the vector sums equal the stored float64 sums bit for bit`` () =
    let signal = storedVector "resample/signal-300" |> Array.map float32

    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let taps, up, down = Plan.latency plan, Plan.upFactor plan, Plan.downFactor plan
        let stored = storedVector $"resample/unrounded-{inRate}-{outRate}"
        let padded = Array.concat [ Array.zeroCreate (2 * taps); signal; Array.zeroCreate (2 * taps) ]

        stored
        |> Array.iteri (fun output expected ->
            let centre, phase = output * down / up, output * down % up
            let start = centre - taps + 1 + 2 * taps
            let row = (Plan.table plan).Span.Slice(phase * 2 * taps, 2 * taps)
            let value = Lanes.vector row (ReadOnlySpan(padded, start, 2 * taps))

            if BitConverter.DoubleToInt64Bits expected <> BitConverter.DoubleToInt64Bits value then
                Assert.Fail $"{inRate} to {outRate}: output {output} sums to {value}, stored {expected}"))
