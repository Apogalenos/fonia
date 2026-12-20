module Fonia.Resample.Tests.ClosedFormTests

open System
open Xunit
open Fonia.Resample
open Fonia.Resample.Tests.Support
open Fonia.Resample.Tests.ConvertTests

let private delta = Math.Pow(10.0, -Quality.standard.StopBandDecibels / 20.0)

let private narrowing = Math.Pow(2.0, -24.0)

/// <summary>
/// The largest sum of the magnitudes of a row of the table, over the phases: the most a unit input can move an output.
/// </summary>
/// <param name="plan">The plan, not the identity.</param>
/// <returns>The sum, S.</returns>
let private rowMagnitude plan =
    tableOf plan
    |> Array.chunkBySize (2 * Plan.latency plan)
    |> Array.map (Array.sumBy (abs >> float))
    |> Array.max

/// <summary>
/// The bound on the difference between an output and the ideal output, for inputs whose amplitudes add to at most one.
/// </summary>
/// <param name="plan">The plan, not the identity.</param>
/// <returns>up delta + 2^-24 (2 S + 2).</returns>
/// <remarks>
/// Derived, not fitted. The design's stop band and pass band both deviate from the ideal by at most delta = 10^(-A/20) in
/// magnitude (Kaiser, 1974). A sine of amplitude one through the polyphase filter comes out as the ideal sine times the
/// pass-band response, plus one line for each image of the input the filter does not remove: at most up lines in all
/// (the sine and its up - 1 images between zero and half the intermediate rate), each of amplitude at most delta. That
/// is up delta. Then three roundings to float32, each a relative 2^-24 of a value: the input (moves an output by at most
/// 2^-24 S, S the largest sum of magnitudes of a row), the coefficients (the same, 2^-24 S), and the output (2^-24 of a value of at most 1 + up delta, below 2).
/// The sum of the three is 2^-24 (2 S + 2).
/// </remarks>
let private stageBound plan =
    float (Plan.upFactor plan) * delta + narrowing * (2.0 * rowMagnitude plan + 2.0)

/// <summary>
/// The error of the ideal sine's phase, from the rounding of its argument.
/// </summary>
/// <param name="frequency">The frequency in cycles per input sample.</param>
/// <param name="length">The length of the signal in samples.</param>
/// <returns>2 pi f L 2^-52: a relative 2^-53 of an argument that reaches 2 pi f L, twice for the product and the sum.</returns>
let private phaseError frequency length =
    2.0 * Math.PI * frequency * float length * Math.Pow(2.0, -52.0)

/// <summary>
/// The lower of the two Nyquist frequencies, in cycles per input sample.
/// </summary>
/// <param name="inRate">The input rate.</param>
/// <param name="outRate">The output rate.</param>
/// <returns>Half of the smaller rate over the input rate.</returns>
let private lowerNyquist inRate outRate =
    0.5 * min 1.0 (float outRate / float inRate)

/// <summary>
/// Whether the whole window of an output lies inside the signal, so that no edge of the signal reaches it.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="length">The length of the signal.</param>
/// <param name="output">The index of the output.</param>
/// <returns>Whether c - T + 1 is not below 0 and c + T is below the length.</returns>
let private interior plan length output =
    let centre = int (int64 output * int64 (Plan.downFactor plan) / int64 (Plan.upFactor plan))
    centre - Plan.latency plan + 1 >= 0 && centre + Plan.latency plan <= length - 1

/// <summary>
/// The time of an output in input samples, as a float64 of an exact fraction.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="output">The index of the output.</param>
/// <returns>output down / up.</returns>
let private timeOf plan output =
    float (int64 output * int64 (Plan.downFactor plan)) / float (Plan.upFactor plan)

/// <summary>
/// The largest difference, over the outputs whose windows lie inside the signal, between the converted signal and the
/// ideal values, and how many outputs were compared.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="length">The length of the input.</param>
/// <param name="ideal">The ideal output at a time in input samples.</param>
/// <param name="made">The converted signal.</param>
/// <returns>The largest difference and the count.</returns>
let private largestDifference plan length ideal made =
    made
    |> Array.indexed
    |> Array.filter (fst >> interior plan length)
    |> Array.fold
        (fun (largest, count) (output, value) -> max largest (abs (float value - ideal (timeOf plan output))), count + 1)
        (0.0, 0)

let private length = 1500

/// <summary>
/// A sine inside the pass band comes out the same sine, in amplitude, frequency and phase (the filter has no phase
/// shift), within the derived bound.
/// </summary>
/// <remarks>
/// Frequencies at a tenth, a half and nine tenths of the lower Nyquist frequency, which is the pass-band edge for the last.
/// The bound is stageBound plus the error of the ideal's argument.
/// </remarks>
[<Fact>]
let ``a sine inside the pass band comes out the same sine within the derived bound`` () =
    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate

        [ 0.1; 0.5; 0.9 ]
        |> List.iter (fun fraction ->
            let frequency = fraction * lowerNyquist inRate outRate
            let ideal time = sin (2.0 * Math.PI * frequency * time + 0.3)
            let signal = Array.init length (fun index -> float32 (ideal (float index)))
            let made = convertInPieces plan (cutAt plan signal [])
            let largest, count = largestDifference plan length ideal made
            let bound = stageBound plan + phaseError frequency length
            Assert.True(2 * count > Array.length made, $"{inRate} to {outRate}: only {count} outputs compared")

            if largest > bound then
                Assert.Fail $"{inRate} to {outRate} at {fraction} of the Nyquist frequency: difference {largest} above {bound}"))

/// <summary>
/// A sine above the lower Nyquist frequency, where the input has room for it, comes out as nothing: at most the derived
/// bound, which carries the stop-band figure.
/// </summary>
/// <remarks>
/// Only the pairs that lower the rate have such a sine. The frequencies lie at 5, 50 and 95 hundredths of the way from the
/// lower Nyquist frequency (the stop-band edge) to the input's.
/// </remarks>
[<Fact>]
let ``a sine above the lower Nyquist frequency is removed down to the derived bound`` () =
    [ 48000, 44100; 96000, 44100; 48000, 24000 ]
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let edge = lowerNyquist inRate outRate

        [ 0.05; 0.5; 0.95 ]
        |> List.iter (fun fraction ->
            let frequency = edge + (0.5 - edge) * fraction
            let signal = Array.init length (fun index -> float32 (sin (2.0 * Math.PI * frequency * float index + 0.3)))
            let made = convertInPieces plan (cutAt plan signal [])
            let largest, count = largestDifference plan length (fun _ -> 0.0) made
            let bound = stageBound plan + phaseError frequency length
            Assert.True(4 * count > Array.length made, $"{inRate} to {outRate}: only {count} outputs compared")

            if largest > bound then
                Assert.Fail $"{inRate} to {outRate} at {frequency}: {largest} above {bound}"))

/// <summary>
/// A constant comes out the same constant within the derived bound.
/// </summary>
/// <remarks>
/// A constant is the sine at zero frequency with a phase of a quarter turn: the same bound, with no phase error.
/// </remarks>
[<Fact>]
let ``a constant comes out the same constant within the derived bound`` () =
    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let made = convertInPieces plan (cutAt plan (Array.create length 1.0f) [])
        let largest, count = largestDifference plan length (fun _ -> 1.0) made
        Assert.True(2 * count > Array.length made, $"{inRate} to {outRate}: only {count} outputs compared")
        Assert.True(largest <= stageBound plan, $"{inRate} to {outRate}: difference {largest} above {stageBound plan}"))

/// <summary>
/// The rate raised and brought back by the same ratio returns the input, at the same sample indices, within a bound
/// derived from the two stages.
/// </summary>
/// <remarks>
/// The conversion has no phase shift: output j is the value at input time j down / up, so the second stage's outputs fall
/// on the first signal's own sample times, and the stated delay (T input samples before an output can be known) shows only
/// in when a sample is complete, which the flush settles. The input is two sines, of amplitudes a half and a half, at 0.05
/// and 0.31 cycles per sample, both below 0.9 of the lower Nyquist frequency (0.4135) of both stages. Stage one's error is
/// E1 = stageBound. Stage two sees the ideal plus an error of at most E1, which its filter multiplies by at most its S, and
/// adds its own E2; the total is S2 E1 + E2 plus the error of the ideal's argument. The comparison leaves out 2 (T1 + T2)
/// samples at each end, where the first stage's zero start reaches the second's windows.
/// </remarks>
[<Fact>]
let ``up and down by the same ratio returns the input within the derived bound`` () =
    let total = 2000
    let first = standardPlan 44100 48000
    let second = standardPlan 48000 44100
    let ideal time = 0.5 * sin (2.0 * Math.PI * 0.05 * time + 0.3) + 0.5 * sin (2.0 * Math.PI * 0.31 * time + 1.1)
    let signal = Array.init total (fun index -> float32 (ideal (float index)))
    let raised = convertInPieces first (cutAt first signal [])
    let back = convertInPieces second (cutAt second raised [])
    let margin = 2 * (Plan.latency first + Plan.latency second)
    Assert.True(Array.length back >= total)

    let largest =
        [ margin .. total - 1 - margin ]
        |> List.map (fun index -> abs (float back[index] - ideal (float index)))
        |> List.max

    let bound =
        rowMagnitude second * stageBound first + stageBound second + phaseError 0.31 total

    if largest > bound then
        Assert.Fail $"difference {largest} above {bound}"
