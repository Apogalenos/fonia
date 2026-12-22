module internal Fonia.Instruments.Signal

open System
open Fonia.Kernels
open Fonia.Instruments.Voice

let acceptedSoundsRate = 48000

let sampleRate = float acceptedSoundsRate

let tau = 2.0 * Math.PI

let controlSpan = 64

let engineRate =
    match Fonia.Primitives.SampleRate.create acceptedSoundsRate with
    | Ok rate -> rate
    | Error _ -> failwith "the rate of the accepted sounds was refused"

let tableBank = Fonia.Render.AdditiveTables.create engineRate

/// <summary>The frequency of a note number.</summary>
/// <param name="midi">The note number.</param>
/// <returns>The hertz.</returns>
let hertzOf midi = 440.0 * 2.0 ** ((midi - 69.0) / 12.0)

/// <summary>A gain from decibels.</summary>
/// <param name="decibels">The decibels.</param>
/// <returns>The gain.</returns>
let gainOf decibels = 10.0 ** (decibels / 20.0)

/// <summary>A value held between nothing and one.</summary>
/// <param name="value">The value.</param>
/// <returns>The held value.</returns>
let held value = min 1.0 (max 0.0 value)

/// <summary>A smooth rise from nothing to one.</summary>
/// <param name="value">The place, held between nothing and one.</param>
/// <returns>The height.</returns>
let smooth value =
    let x = held value
    x * x * (3.0 - 2.0 * x)

/// <summary>A value between two others.</summary>
/// <param name="low">The value at nothing.</param>
/// <param name="high">The value at one.</param>
/// <param name="place">The place between them.</param>
/// <returns>The value.</returns>
let between low high place = low + (high - low) * held place

/// <summary>A number drawn from a seed and a place, the same every time.</summary>
/// <param name="seed">The seed.</param>
/// <param name="index">The place.</param>
/// <returns>A number from minus one to one.</returns>
let drawn seed index =
    let first = (uint64 (int64 seed) * 0x9E3779B97F4A7C15UL) + (uint64 (int64 index) * 0xD1B54A32D192ED03UL) + 0x632BE59BD9B4E019UL
    let second = (first ^^^ (first >>> 30)) * 0xBF58476D1CE4E5B9UL
    let third = (second ^^^ (second >>> 27)) * 0x94D049BB133111EBUL
    float ((third ^^^ (third >>> 31)) >>> 11) / 9007199254740992.0 * 2.0 - 1.0

/// <summary>A slow random curve that never repeats.</summary>
/// <param name="seed">The seed.</param>
/// <param name="rate">The new values a second.</param>
/// <param name="t">The seconds.</param>
/// <returns>A number from minus one to one.</returns>
let wander seed rate t =
    let place = t * rate
    let step = floor place
    between (drawn seed (int step)) (drawn seed (int step + 1)) (smooth (place - step))

/// <summary>Seeded noise.</summary>
/// <param name="seed">The seed.</param>
/// <param name="count">The samples.</param>
/// <returns>The noise.</returns>
let noise seed count = Array.init count (drawn seed)

/// <summary>The number of samples in a time.</summary>
/// <param name="seconds">The seconds.</param>
/// <returns>The samples.</returns>
let samplesIn seconds = int (Math.Round(seconds * sampleRate))

/// <summary>A second-order section run over samples.</summary>
/// <param name="forward">The three forward coefficients.</param>
/// <param name="back">The two feedback coefficients.</param>
/// <param name="samples">The samples.</param>
/// <returns>The filtered samples.</returns>
let section forward back samples =
    let struct (b0, b1, b2) = forward
    let struct (a1, a2) = back
    samples
    |> Array.mapFold
        (fun struct (first, second) x ->
            let y = b0 * x + first
            y, struct (b1 * x - a1 * y + second, b2 * x - a2 * y))
        struct (0.0, 0.0)
    |> fst

/// <summary>A second-order low-pass without a peak.</summary>
/// <param name="hertz">The cut-off.</param>
/// <param name="samples">The samples.</param>
/// <returns>The filtered samples.</returns>
/// <remarks>The bilinear second-order Butterworth section.</remarks>
let lowPass hertz samples =
    let k = Math.Tan(Math.PI * min 22000.0 hertz / sampleRate)
    let norm = 1.0 / (1.0 + Math.Sqrt 2.0 * k + k * k)
    section
        struct (k * k * norm, 2.0 * k * k * norm, k * k * norm)
        struct (2.0 * (k * k - 1.0) * norm, (1.0 - Math.Sqrt 2.0 * k + k * k) * norm)
        samples

/// <summary>A second-order high-pass without a peak.</summary>
/// <param name="hertz">The cut-off.</param>
/// <param name="samples">The samples.</param>
/// <returns>The filtered samples.</returns>
/// <remarks>The bilinear second-order Butterworth section.</remarks>
let highPass hertz samples =
    let k = Math.Tan(Math.PI * hertz / sampleRate)
    let norm = 1.0 / (1.0 + Math.Sqrt 2.0 * k + k * k)
    section
        struct (norm, -2.0 * norm, norm)
        struct (2.0 * (k * k - 1.0) * norm, (1.0 - Math.Sqrt 2.0 * k + k * k) * norm)
        samples

/// <summary>The root mean square of samples.</summary>
/// <param name="samples">The samples.</param>
/// <returns>The level.</returns>
let levelOf samples = Math.Sqrt(Array.sumBy (fun x -> x * x) samples / float (max 1 (Array.length samples)))

/// <summary>The greatest magnitude of samples.</summary>
/// <param name="samples">The samples.</param>
/// <returns>The peak.</returns>
let peakOf samples = Array.fold (fun peak x -> max peak (abs x)) 0.0 samples

/// <summary>Noise in a band, at a level of one.</summary>
/// <param name="seed">The seed.</param>
/// <param name="low">The low edge in hertz.</param>
/// <param name="high">The high edge in hertz.</param>
/// <param name="count">The samples.</param>
/// <returns>The noise.</returns>
let bandNoise seed (low, high) count =
    let band = noise seed (count + 2400) |> highPass low |> lowPass high |> lowPass (high * 1.3) |> Array.skip 2400
    let level = levelOf band
    band |> Array.map (fun x -> x / max 1.0e-9 level)

/// <summary>Adds sounds of one length.</summary>
/// <param name="count">The length.</param>
/// <param name="sounds">The sounds.</param>
/// <returns>The sum.</returns>
let sumOf count sounds =
    Array.fold (Array.map2 (+)) (Array.zeroCreate count) sounds

/// <summary>Drives a set of resonances with an input.</summary>
/// <param name="rings">The resonances; those outside the range of the engine are left out.</param>
/// <param name="input">The input.</param>
/// <returns>What they ring.</returns>
let ring rings input =
    let blow = Array.map ((*) 1.0 >> float32) input
    rings
    |> List.filter (fun mode -> mode.Hertz > 15.0 && mode.Hertz < 20000.0)
    |> List.map (fun mode ->
        { ResonanceFrequency = float32 mode.Hertz
          ResonanceDecaySeconds = float32 (min 20.0 (max 0.002 mode.Decay))
          ResonanceGain = float32 mode.Level })
    |> List.chunkBySize 64
    |> Array.ofList
    |> Array.Parallel.map (fun specifications ->
        match ModalBank.create 48000.0f specifications with
        | Error _ -> failwith "a resonance outside the engine's range passed the filter"
        | Ok bank -> ModalBank.fillVector bank blow (ModalBank.silent bank) |> fst |> Array.map float)
    |> sumOf (Array.length input)
