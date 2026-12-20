module Fonia.Resample.Tests.MeasureTests

open System
open Xunit
open Fonia.Resample
open Fonia.Resample.Tests.Support
open Fonia.Resample.Tests.ConvertTests

let private aimDecibels = 120.0

let private aimMagnitude = Math.Pow(10.0, -aimDecibels / 20.0)

/// <summary>
/// The prototype filter from offset zero to H - 1, read back out of the polyphase table.
/// </summary>
/// <param name="plan">The plan, not the identity.</param>
/// <returns>h[0] to h[H - 1] as float64.</returns>
let private halfPrototype plan =
    let up, taps = Plan.upFactor plan, Plan.latency plan
    let table = tableOf plan

    Array.init (taps * up) (fun offset ->
        let phase = offset % up
        float (Array.item (phase * 2 * taps + taps - 1 - (offset - phase) / up) table))

/// <summary>
/// The magnitude of the frequency response, with the gain of the up factor taken out, at a frequency.
/// </summary>
/// <param name="up">The up factor.</param>
/// <param name="half">The prototype from offset zero.</param>
/// <param name="frequency">The frequency in cycles per sample of the intermediate rate.</param>
/// <returns>The magnitude, 1 in the pass band, evaluated directly: (h0 + 2 sum of h[m] cos(2 pi f m)) / up.</returns>
let private magnitudeAt up half frequency =
    let omega = 2.0 * Math.PI * frequency

    let sum =
        half
        |> Array.indexed
        |> Array.skip 1
        |> Array.fold (fun total (offset, value) -> total + 2.0 * value * cos (omega * float offset)) (Array.item 0 half)

    abs sum / float up

/// <summary>
/// The largest deviation from one over a grid in the pass band, and the largest magnitude over a grid from the lower
/// Nyquist frequency to one and a half times it.
/// </summary>
/// <param name="plan">The plan.</param>
/// <returns>The pass-band ripple and the stop-band peak, both measured at the grid, and the lower Nyquist frequency.</returns>
/// <remarks>
/// The figures are AT THE GRID, plainly: a maximum over a finite grid reads a peak between two points low. The grid step is
/// 1/(256 H) cycles per sample, where H is the half length, so that 256 points fall in the period 1/H of the fastest
/// component the response has. A bound from that period alone does not hold for a peak against the steep edge of the
/// transition band (measured: the first lobe, at 0.15 percent of the lower Nyquist frequency above the edge, is read 0.9
/// percent low at a step of 1/(64 H)), so no margin is derived; the margin is the measured agreement with the independent
/// Python's grid of 2^22 points, which is finer, asserted to 0.3 percent. The whole stop band to the intermediate Nyquist
/// frequency is the Python's.
/// </remarks>
let private measureNearBand plan =
    let up, down = Plan.upFactor plan, Plan.downFactor plan
    let half = halfPrototype plan
    let ratio = max up down
    let nyquist = 0.5 / float ratio
    let step = 1.0 / (256.0 * float (Array.length half))
    let passPoints = int (0.9 * nyquist / step)
    let stopPoints = int (0.5 * nyquist / step)

    let ripple =
        [ 0..passPoints ]
        |> List.map (fun point -> abs (magnitudeAt up half (float point * step) - 1.0))
        |> List.max

    let peak =
        [ 0..stopPoints ]
        |> List.map (fun point -> magnitudeAt up half (nyquist + float point * step))
        |> List.max

    ripple, peak

/// <summary>
/// The stop band reaches the aim of 120 dB and the pass-band ripple the aim's magnitude, measured two ways: by the
/// independent Python's evaluation on a grid of 2^22 points over the whole band (stored), and by a direct evaluation here on
/// a finer grid near the edge; the two agree to the grid's margin.
/// </summary>
/// <remarks>
/// The stored vector holds the pass-band ripple (largest deviation of the magnitude from one from 0 to 0.90 of the lower
/// Nyquist frequency), the stop-band peak over the whole band from 1.00 of it to the intermediate Nyquist frequency, and the
/// peak from 1.00 to 1.50 of it. The aim is the figure the handoff states: at least 120 dB, that is 1e-6 in magnitude. The
/// measured pass-band ripple is the stop-band's figure to within the design's equal ripple (measured 0.94e-6 to 0.96e-6);
/// 1e-6 is asserted with the measured margin of about 4 percent named as measured, not derived. The agreement of two
/// evaluations is asserted to 0.3 percent, the margin measured above.
/// </remarks>
[<Fact>]
let ``the measured stop band reaches the aim and the ripple stays within the aim's magnitude`` () =
    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let stored = storedVector $"resample/measured-{inRate}-{outRate}"
        let storedRipple, storedStop, storedNear = stored[0], stored[1], stored[2]
        let ripple, peak = measureNearBand plan
        let decibels magnitude = -20.0 * Math.Log10 magnitude

        if storedStop > aimMagnitude then
            Assert.Fail $"{inRate} to {outRate}: stored stop band {decibels storedStop} dB is below the aim {aimDecibels}"

        if peak > aimMagnitude then
            Assert.Fail $"{inRate} to {outRate}: stop band at the grid {decibels peak} dB is below the aim {aimDecibels}"

        if storedRipple > aimMagnitude || ripple > aimMagnitude then
            Assert.Fail $"{inRate} to {outRate}: ripple {ripple} (stored {storedRipple}) above {aimMagnitude}"

        if abs (peak - storedNear) > 0.003 * storedNear then
            Assert.Fail $"{inRate} to {outRate}: the two measures of the stop-band edge disagree: {peak} and {storedNear}"

        if abs (ripple - storedRipple) > 0.003 * storedRipple then
            Assert.Fail $"{inRate} to {outRate}: the two measures of the ripple disagree: {ripple} and {storedRipple}")

/// <summary>
/// The delay is exactly T input samples: an impulse at input n is the centre of the output at j = n up / down, which is
/// the largest coefficient, and that output is complete when the input has reached n + T, not before.
/// </summary>
/// <remarks>
/// For up = 2 and down = 1, output 2 n is centred on input n with phase zero and takes the coefficient at offset zero,
/// the largest of the prototype. With n + T inputs (indices up to n + T - 1) it is not yet complete; with one more it is.
/// </remarks>
[<Fact>]
let ``the delay is exactly the latency in input samples`` () =
    let plan = standardPlan 24000 48000
    let taps = Plan.latency plan
    let n = 20
    let impulse length = Array.init length (fun index -> if index = n then 1.0f else 0.0f)
    let early = convertInPieces plan [ impulse (n + taps) ]
    let ready = convertInPieces plan [ impulse (n + taps + 1) ]
    Assert.True(Array.length early <= 2 * n)
    Assert.True(Array.length ready > 2 * n)
    let centre = (Plan.table plan).Span[taps - 1]
    same (BitConverter.SingleToInt32Bits centre) (BitConverter.SingleToInt32Bits ready[2 * n])
    Assert.True(Array.forall (fun value -> abs value <= centre) ready)

/// <summary>
/// The conversion agrees with SciPy's resample_poly given our own prototype as its filter, within a derived bound.
/// </summary>
/// <remarks>
/// SciPy's order of summation is not ours, so this is a second witness, never an oracle of bits. Both compute the same
/// sum of the same products. SciPy rounds in float64 (2T terms, at most 2 (2T) 2^-53 S for a unit signal, twice for the
/// division and multiplication of the filter by the up factor); ours rounds the float64 sum once to float32, at most
/// 2^-24 of the value. The bound is 2^-24 max|y| + 4 (2T) 2^-53 S with S the largest sum of magnitudes of a row.
/// </remarks>
[<Fact>]
let ``the conversion agrees with scipy's resample_poly within the derived bound`` () =
    let signal = storedVector "resample/signal-300" |> Array.map float32

    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let witness = storedVector $"resample/witness-{inRate}-{outRate}"
        let made = convertInPieces plan (cutAt plan signal [])
        same (Array.length witness) (Array.length made)
        let width = float (2 * Plan.latency plan)

        let magnitude =
            tableOf plan |> Array.chunkBySize (2 * Plan.latency plan) |> Array.map (Array.sumBy (abs >> float)) |> Array.max

        let largest = witness |> Array.map abs |> Array.max
        let bound = Math.Pow(2.0, -24.0) * largest + 4.0 * width * Math.Pow(2.0, -53.0) * magnitude

        Array.iteri
            (fun index value ->
                if abs (float value - witness[index]) > bound then
                    Assert.Fail $"{inRate} to {outRate}: output {index} differs from scipy by {abs (float value - witness[index])}, bound {bound}")
            made)
