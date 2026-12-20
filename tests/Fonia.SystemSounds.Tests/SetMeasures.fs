module Fonia.SystemSounds.Tests.SetMeasures

open System
open Fonia.Primitives
open Fonia.Analysis

let rate = 48000

/// <summary>
/// The samples of a sound of the surface rendered at the rate of the set, widened to double precision.
/// </summary>
/// <param name="seconds">The seconds to render.</param>
/// <param name="sound">The sound.</param>
/// <returns>The samples of the one channel.</returns>
let rendered seconds sound =
    Fonia.Tests.RenderSound.samples rate seconds sound |> Array.map float

/// <summary>
/// The largest absolute value among samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The peak, from nothing to the largest sample.</returns>
let peak samples =
    samples |> Array.fold (fun largest sample -> max largest (abs sample)) 0.0

/// <summary>
/// The root mean square of a stretch of samples.
/// </summary>
/// <param name="start">The first sample.</param>
/// <param name="count">The samples in the stretch, which must lie inside.</param>
/// <param name="samples">The samples.</param>
/// <returns>The root of the mean of the squares.</returns>
let rms start count samples =
    Array.sub samples start count
    |> Array.sumBy (fun sample -> sample * sample)
    |> fun total -> Math.Sqrt(total / float count)

/// <summary>
/// The windows of a length that start every step and lie wholly inside the samples.
/// </summary>
/// <param name="length">The window in samples.</param>
/// <param name="step">The step in samples.</param>
/// <param name="samples">The samples.</param>
/// <returns>The start of each window, in order.</returns>
let private starts length step samples =
    Seq.init (max 0 (1 + (Array.length samples - length) / step)) (fun index -> index * step) |> List.ofSeq

/// <summary>
/// The length of a sound: the end of the last window of ten milliseconds, stepped by one millisecond, whose root mean square is above 0.003, that is minus fifty decibels of full scale.
/// </summary>
/// <param name="samples">The samples of a render long enough for the sound to end.</param>
/// <returns>The milliseconds, or none when no window is above it.</returns>
let lengthMilliseconds samples =
    starts 480 48 samples
    |> List.filter (fun start -> rms start 480 samples > 0.003)
    |> List.tryLast
    |> Option.map (fun start -> float (start + 480) / float rate * 1000.0)

/// <summary>
/// The loudness of a sound: the largest root mean square of any window of a hundred milliseconds, stepped by ten milliseconds, in decibels of full scale.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The decibels; a sound shorter than the window is read as padded with silence.</returns>
let loudnessDecibels samples =
    let padded = Array.append samples (Array.zeroCreate 4800)

    starts 4800 480 padded
    |> List.map (fun start -> rms start 4800 padded)
    |> List.max
    |> fun level -> 20.0 * Math.Log10 level

/// <summary>
/// The size of the start: the largest absolute value in the first millisecond, as a share of the peak.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The share, from nothing to one.</returns>
let startShare samples =
    peak (Array.sub samples 0 48) / peak samples

/// <summary>
/// The largest absolute value among the samples from a time on.
/// </summary>
/// <param name="seconds">The time in seconds.</param>
/// <param name="samples">The samples.</param>
/// <returns>The peak of the rest.</returns>
let peakAfter seconds samples =
    peak (Array.skip (int (seconds * float rate)) samples)

let private edges =
    List.init 25 (fun index -> 100.0 * Math.Pow(160.0, float index / 24.0))

/// <summary>
/// The levels of the bands in each frame of 2048 samples, stepped by 480, in decibels of full scale, with energy below minus sixty decibels counted as minus sixty.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>For each frame, its root mean square and the levels of the twenty-four bands.</returns>
let bandFrames samples =
    match PointCount.create 2048, Hop.create 480 with
    | Ok size, Ok hop ->
        let padded = Array.append samples (Array.zeroCreate 2048)
        let magnitudes = Spectrogram.magnitudes size hop padded

        magnitudes
        |> Array.mapi (fun index frame ->
            let energy = rms (index * 480) 2048 padded

            let bands =
                edges
                |> List.pairwise
                |> List.map (fun (low, high) ->
                    let first = int (ceil (low * 2048.0 / float rate))
                    let last = int (floor (high * 2048.0 / float rate))

                    let power =
                        [ first..last ]
                        |> List.sumBy (fun bin -> (frame[bin] / 512.0) ** 2.0)

                    max -60.0 (10.0 * Math.Log10(power + 1e-12)))

            energy, bands)
        |> List.ofArray
    | _ -> []

/// <summary>
/// The distance between two sounds: the mean absolute difference in decibels between their band levels, over the frames in which either has a root mean square above 0.001 and over the twenty-four bands.
/// </summary>
/// <param name="left">The band frames of the first sound.</param>
/// <param name="right">The band frames of the second sound.</param>
/// <returns>The distance in decibels, zero for the same frames.</returns>
let distanceOfFrames left right =
    let length = min (List.length left) (List.length right)

    let active =
        List.zip (List.truncate length left) (List.truncate length right)
        |> List.filter (fun ((one, _), (other, _)) -> max one other > 0.001)

    match active with
    | [] -> 0.0
    | _ ->
        active
        |> List.sumBy (fun ((_, one), (_, other)) -> List.map2 (fun x y -> abs (x - y)) one other |> List.sum)
        |> fun total -> total / float (List.length active * 24)

/// <summary>
/// The distance between two sounds given as samples.
/// </summary>
/// <param name="first">The samples of the first sound.</param>
/// <param name="second">The samples of the second sound.</param>
/// <returns>The distance in decibels, zero for the same samples.</returns>
let distance first second =
    distanceOfFrames (bandFrames first) (bandFrames second)
