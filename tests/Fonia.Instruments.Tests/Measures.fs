module Fonia.Instruments.Tests.Measures

open System
open Fonia
open Fonia.Music
open Fonia.Instruments

/// <summary>
/// The frequency of a note in the standard tuning, which is the oracle of every pitch test.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The hertz.</returns>
let hertzOf note =
    Note.frequency Tuning.standard note / 1.0<Hz>

/// <summary>
/// The distance in cents from one frequency to another.
/// </summary>
/// <param name="expected">The frequency that is right.</param>
/// <param name="found">The frequency found.</param>
/// <returns>The cents, positive when found is higher.</returns>
let centsFrom expected found =
    1200.0 * Math.Log2(found / expected)

/// <summary>
/// The normalised autocorrelation of a stretch of samples at a lag.
/// </summary>
/// <param name="start">The first sample of the stretch.</param>
/// <param name="count">The samples compared at each lag.</param>
/// <param name="lag">The lag in samples.</param>
/// <param name="samples">The samples, long enough to hold the stretch and the lag.</param>
/// <returns>The sum of products over the root of the product of the two energies.</returns>
let private correlation start count lag samples =
    let first = Array.sub samples start count
    let second = Array.sub samples (start + lag) count
    let product = Array.fold2 (fun total one other -> total + one * other) 0.0 first second
    let energy = Array.fold (fun total sample -> total + sample * sample) 0.0
    product / sqrt (energy first * energy second + 1e-30)

/// <summary>
/// The frequency of the steady part of a note: the period at which the stretch best repeats, searched within six per cent of the period the note should have, refined by a parabola through the three lags about the best.
/// </summary>
/// <param name="expected">The frequency the note should have, in hertz.</param>
/// <param name="start">The first sample of the stretch.</param>
/// <param name="count">The samples compared at each lag.</param>
/// <param name="samples">The samples.</param>
/// <returns>The frequency in hertz.</returns>
let periodHertz expected start count samples =
    let period = float NoteRender.rate / expected
    let low = int (floor (period * 0.94))
    let high = int (ceil (period * 1.06))
    let lags = [ low..high ]
    let scores = lags |> List.map (fun lag -> lag, correlation start count lag samples)
    let best, _ = scores |> List.maxBy snd
    let before = correlation start count (best - 1) samples
    let at = correlation start count best samples
    let after = correlation start count (best + 1) samples
    let denominator = before - 2.0 * at + after
    let shift = if denominator = 0.0 then 0.0 else 0.5 * (before - after) / denominator
    float NoteRender.rate / (float best + shift)

/// <summary>
/// The magnitude of the part of a stretch of samples at one frequency, by a direct sum against a sine and a cosine of that frequency.
/// </summary>
/// <param name="hertz">The frequency.</param>
/// <param name="start">The first sample.</param>
/// <param name="count">The samples in the stretch.</param>
/// <param name="samples">The samples.</param>
/// <returns>The amplitude of the sinusoid of that frequency that best fits the stretch.</returns>
let amplitudeAt hertz start count samples =
    let step = 2.0 * Math.PI * hertz / float NoteRender.rate

    let sine, cosine =
        Array.sub samples start count
        |> Array.mapi (fun index sample -> sample * sin (step * float index), sample * cos (step * float index))
        |> Array.fold (fun (sines, cosines) (one, other) -> sines + one, cosines + other) (0.0, 0.0)

    2.0 * sqrt (sine * sine + cosine * cosine) / float count

/// <summary>
/// The largest absolute difference between two successive samples of a stretch.
/// </summary>
/// <param name="start">The first sample.</param>
/// <param name="count">The samples in the stretch.</param>
/// <param name="samples">The samples.</param>
/// <returns>The largest step, or nothing for a stretch of fewer than two samples.</returns>
let largestStep start count samples =
    Array.sub samples start count
    |> Array.pairwise
    |> Array.fold (fun largest (one, other) -> max largest (abs (other - one))) 0.0

/// <summary>
/// The largest difference between two renderings of equal length.
/// </summary>
/// <param name="expected">The samples stated by hand.</param>
/// <param name="found">The samples rendered.</param>
/// <returns>The largest absolute difference over the shorter of the two.</returns>
let largestDifference expected found =
    Array.zip (Array.truncate (Array.length found) expected) (Array.truncate (Array.length expected) found)
    |> Array.fold (fun largest (one, other) -> max largest (abs (one - other))) 0.0

/// <summary>
/// The local root mean square of samples over a window of a period, centred on each sample.
/// </summary>
/// <param name="period">The window in samples.</param>
/// <param name="samples">The samples.</param>
/// <returns>The local level at each sample.</returns>
let localLevels period samples =
    let sums = Array.scan (fun total sample -> total + sample * sample) 0.0 samples
    let half = max 1 (period / 2)
    let last = Array.length samples - 1

    samples
    |> Array.mapi (fun index _ ->
        let low = max 0 (index - half)
        let high = min last (index + half)
        sqrt ((sums[high + 1] - sums[low]) / float (high - low + 1)))

/// <summary>
/// The frequency of a note as the steady part of its render shows it: the samples are divided by their local level so that a fall in loudness does not bend the autocorrelation, the stretch runs from a start to the last place where the local level is a twentieth of its greatest or to nineteen thousand two hundred samples, and the period is found as `periodHertz` finds it.
/// </summary>
/// <param name="expected">The frequency the note should have, in hertz.</param>
/// <param name="start">The first sample of the stretch.</param>
/// <param name="samples">The samples of the render.</param>
/// <returns>The frequency in hertz, or none when the sound is too short to show it: fewer than eight whole periods after the start and the lags searched. The stretch is a whole number of periods, so that the bias of the autocorrelation of a stretch that ends mid-cycle does not shift the peak.</returns>
let pitchOf expected start samples =
    let period = float NoteRender.rate / expected
    let levels = localLevels (int period) samples
    let loudest = Array.max levels
    let flat = Array.map2 (fun sample level -> if level < 1e-9 then 0.0 else sample / level) samples levels
    let audible = levels |> Array.findIndexBack (fun level -> level >= 0.05 * loudest)
    let lag = int (ceil (period * 1.06))
    let available = min 19200 (audible - start - lag)
    let whole = floor (float available / period)

    match whole >= 8.0 with
    | true -> Some(periodHertz expected start (int (round (whole * period))) flat)
    | false -> None

/// <summary>
/// The frequency of the carrier of a tone whose other partials are not whole multiples of it: the frequency within three per cent of the expected one at which a sinusoid fits the stretch best, searched in steps of a cent and refined by a parabola.
/// </summary>
/// <param name="expected">The frequency the note should have, in hertz.</param>
/// <param name="start">The first sample of the stretch.</param>
/// <param name="count">The samples in the stretch.</param>
/// <param name="samples">The samples.</param>
/// <returns>The frequency in hertz.</returns>
let carrierHertz expected start count samples =
    let at cents = amplitudeAt (expected * Math.Pow(2.0, float cents / 1200.0)) start count samples
    let scores = [ -50..50 ] |> List.map (fun cents -> cents, at cents)
    let best, _ = scores |> List.maxBy snd
    let before = at (best - 1)
    let centre = at best
    let after = at (best + 1)
    let denominator = before - 2.0 * centre + after
    let shift = if denominator = 0.0 then 0.0 else 0.5 * (before - after) / denominator
    expected * Math.Pow(2.0, (float best + shift) / 1200.0)

/// <summary>
/// The frequency of a note as the steady part of its render shows it, by the method its entry says: the period of the whole tone, or the frequency of its carrier.
/// </summary>
/// <param name="tuned">What the pitch is measured on.</param>
/// <param name="expected">The frequency the note should have, in hertz.</param>
/// <param name="start">The first sample of the stretch.</param>
/// <param name="samples">The samples of the render.</param>
/// <returns>The frequency in hertz, or none when the sound is too short to show it.</returns>
let tunedHertz tuned expected start samples =
    match tuned with
    | Tuned.Fundamental -> pitchOf expected start samples
    | Tuned.Carrier ->
        let period = float NoteRender.rate / expected
        let levels = localLevels (int period) samples
        let loudest = Array.max levels
        let flat = Array.map2 (fun sample level -> if level < 1e-9 then 0.0 else sample / level) samples levels
        let audible = levels |> Array.findIndexBack (fun level -> level >= 0.05 * loudest)
        let whole = floor (float (min 19200 (audible - start)) / period)

        match whole >= 8.0 with
        | true -> Some(carrierHertz expected start (int (round (whole * period))) flat)
        | false -> None

/// <summary>
/// The frequency of a sine near a time, from the distance between the first two rising zero crossings after it, each placed by a straight line between its two samples.
/// </summary>
/// <param name="time">The seconds from the strike.</param>
/// <param name="samples">The samples of a single sine.</param>
/// <returns>The hertz found and the second at the middle of the two crossings, where it is the frequency.</returns>
let localHertz time samples =
    let first = int (time * float NoteRender.rate)

    let crossing index =
        float index + Array.get samples index / (Array.get samples index - Array.get samples (index + 1))

    let rising =
        [ first .. first + 4000 ]
        |> List.filter (fun index -> Array.get samples index <= 0.0 && Array.get samples (index + 1) > 0.0)

    let earlier, later =
        match rising with
        | one :: other :: _ -> crossing one, crossing other
        | _ -> failwith "the stretch holds fewer than two rising crossings"

    float NoteRender.rate / (later - earlier), (earlier + later) / 2.0 / float NoteRender.rate
