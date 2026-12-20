module Fonia.Primitives.Tests.MovingReference

open System
open Fonia.Primitives

let sampleRate = 48000.0

let moveStart = 2400

let moveLength = 4800

let signalLength = 9600

let lowHertz = 200.0

let highHertz = 8000.0

let edgeLength = 2048

/// <summary>
/// The movements of the cut-off of the spike of P0.S21.
/// </summary>
type Movement =
    | RampUp
    | RampDown
    | Step

/// <summary>
/// The cut-off in hertz at a time in samples, not necessarily whole: still before the move, then a linear ramp in hertz or a step, then still.
/// </summary>
/// <param name="movement">The movement.</param>
/// <param name="time">The time in samples.</param>
/// <returns>The cut-off in hertz.</returns>
let hertzAtTime movement time =
    let progress = max 0.0 (min (float moveLength) (time - float moveStart)) / float moveLength

    match movement with
    | RampUp -> lowHertz + (highHertz - lowHertz) * progress
    | RampDown -> highHertz - (highHertz - lowHertz) * progress
    | Step when time < float moveStart -> lowHertz
    | Step -> highHertz

/// <summary>
/// The cut-off of a sample as a fraction of the rate: the quotient in float64 narrowed once.
/// </summary>
/// <param name="movement">The movement.</param>
/// <param name="index">The sample index.</param>
/// <returns>The fraction.</returns>
let fractionAt movement index = float32 (hertzAtTime movement (float index) / sampleRate)

/// <summary>
/// The noise of the spike: a counter hashed with an integer finaliser, in [-0.5, 0.5), exact in float32.
/// </summary>
/// <param name="index">The sample index.</param>
/// <returns>The value.</returns>
let noiseAt index =
    let mix value =
        let first = (value ^^^ (value >>> 16)) * 0x7feb352du
        let second = (first ^^^ (first >>> 15)) * 0x846ca68bu
        second ^^^ (second >>> 16)

    float32 (float (mix (uint32 index + 12345u) >>> 8) / 16777216.0 - 0.5)

/// <summary>
/// A sine of peak 0.5 at a time in samples, in float64.
/// </summary>
/// <param name="hertz">The frequency.</param>
/// <param name="time">The time in samples.</param>
/// <returns>The value.</returns>
let sineAt hertz time = 0.5 * Math.Sin(2.0 * Math.PI * hertz * time / sampleRate)

let private highestFraction = float32 BiquadCoefficients.highestCutOffFraction

let private edgeValues =
    [|
        Single.NaN
        Single.PositiveInfinity
        Single.NegativeInfinity
        -0.0f
        1.0e30f
        -1.0e30f
        BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits highestFraction + 1)
        highestFraction
    |]

/// <summary>
/// The cut-off driven from -0.3 to 0.8 of the rate over 2048 samples, with a special value at every 256th sample.
/// </summary>
/// <returns>The 2048 fractions.</returns>
let edgeFractions () =
    Array.init edgeLength (fun index ->
        match index % 256 with
        | 0 -> edgeValues[index / 256 % 8]
        | _ -> float32 (-0.3 + 1.1 * (float index / 2048.0)))

/// <summary>
/// The trapezoidal state-variable low-pass in float64 with the exact tangent and the gains of every sample, as the spike's reference.
/// </summary>
/// <param name="movement">The movement.</param>
/// <param name="damping">One over the quality.</param>
/// <param name="input">The samples in float64.</param>
/// <returns>The low-pass output of each sample.</returns>
let doubleLowPass movement damping input =
    input
    |> Array.mapi (fun index value -> index, value)
    |> Array.scan
        (fun (_, first, second) (index, value) ->
            let g = Math.Tan(hertzAtTime movement (float index) * (Math.PI / sampleRate))
            let weight1 = 1.0 / (1.0 + g * (g + damping))
            let weight2 = g * weight1
            let weight3 = g * weight2
            let difference = value - second
            let band = weight1 * first + weight2 * difference
            let low = (second + weight2 * first) + weight3 * difference
            low, (band + band) - first, (low + low) - second)
        (0.0, 0.0, 0.0)
    |> Array.skip 1
    |> Array.map (fun (low, _, _) -> low)

/// <summary>
/// The continuous-time state-variable low-pass with a moving cut-off driven by a sine, integrated by the fourth-order Runge-Kutta method at 32 steps per sample.
/// </summary>
/// <param name="movement">The movement.</param>
/// <param name="hertz">The frequency of the sine.</param>
/// <param name="damping">One over the quality.</param>
/// <returns>The low-pass output at each sample instant.</returns>
let continuousLowPass movement hertz damping =
    let step = 1.0 / 32.0

    let slope time (first, second) =
        let rate = 2.0 * Math.Tan(Math.PI * hertzAtTime movement time / sampleRate)
        rate * (sineAt hertz time - damping * first - second), rate * first

    let advance (first, second) time =
        let k1First, k1Second = slope time (first, second)
        let k2First, k2Second = slope (time + step / 2.0) (first + step / 2.0 * k1First, second + step / 2.0 * k1Second)
        let k3First, k3Second = slope (time + step / 2.0) (first + step / 2.0 * k2First, second + step / 2.0 * k2Second)
        let k4First, k4Second = slope (time + step) (first + step * k3First, second + step * k3Second)

        first + step / 6.0 * (k1First + 2.0 * k2First + 2.0 * k3First + k4First),
        second + step / 6.0 * (k1Second + 2.0 * k2Second + 2.0 * k3Second + k4Second)

    Array.scan
        (fun state index -> List.fold (fun inner part -> advance inner (float index + float part * step)) state [ 0..31 ])
        (0.0, 0.0)
        [| 0 .. signalLength - 2 |]
    |> Array.map snd
