module Fonia.Instruments.Tests.Fm4Tests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The Bessel function of the first kind of an integer order by its power series, the independent oracle of the sidebands of phase modulation.
/// </summary>
/// <param name="order">The order.</param>
/// <param name="argument">The argument.</param>
/// <returns>The value of the function.</returns>
let private bessel order argument =
    let factorial n = [ 1..n ] |> List.fold (fun product value -> product * float value) 1.0

    [ 0..14 ]
    |> List.sumBy (fun k ->
        let sign = if k % 2 = 0 then 1.0 else -1.0
        sign * Math.Pow(argument / 2.0, float (2 * k + order)) / (factorial k * factorial (k + order)))

/// <summary>
/// The samples of a four-operator instrument struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Two seconds of samples in double precision.</returns>
let private samplesOf note controls =
    Fm4.at note controls |> NoteRender.dying 2.0

/// <summary>
/// The amplitude envelope at a time: straight up to one over the attack, straight down to the sustain over the decay, the sustain after.
/// </summary>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The factor.</returns>
let private envelopeAt { Fm4.Attack = attack; Decay = decay; Sustain = sustain } time =
    let attackSeconds = attack / 1.0<s>
    let decaySeconds = decay / 1.0<s>

    match time < attackSeconds, time < attackSeconds + decaySeconds with
    | true, _ -> time / attackSeconds
    | false, true -> 1.0 - (1.0 - sustain) * (time - attackSeconds) / decaySeconds
    | false, false -> sustain

/// <summary>
/// The swell of the indices at a time: straight from the swell to one over the sweep, one after.
/// </summary>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The factor.</returns>
let private swellAt { Fm4.Swell = swell; Sweep = sweep } time =
    swell + (1.0 - swell) * min 1.0 (time / (sweep / 1.0<s>))

/// <summary>
/// The closed form of a four-operator tone at the rate of the library, by hand: four nested sines.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The samples by hand.</returns>
let private expectedSamples note controls length =
    let { Fm4.RatioB = ratioB; RatioC = ratioC; RatioD = ratioD; IndexB = indexB; IndexC = indexC; IndexD = indexD; Level = level } = controls
    let tone = hertzOf note

    Array.init length (fun sample ->
        let time = float sample / float NoteRender.rate
        let turn ratio = 2.0 * Math.PI * ratio * tone * time
        let swell = swellAt controls time
        let top = sin (turn ratioD)
        let third = sin (turn ratioC + swell * indexD * top)
        let second = sin (turn ratioB + swell * indexC * third)
        level * envelopeAt controls time * sin (turn 1.0 + swell * indexB * second))

/// <summary>
/// The centroid of a stretch of a tone whose partials are whole multiples of a frequency: the harmonics from one to thirty, each weighted by its energy.
/// </summary>
/// <param name="tone">The frequency in hertz.</param>
/// <param name="start">The first sample, chosen so that the stretch holds whole cycles.</param>
/// <param name="count">The samples in the stretch.</param>
/// <param name="samples">The samples.</param>
/// <returns>The mean harmonic number, which grows with the brightness of the tone.</returns>
let private centroid tone start count samples =
    let energies =
        [ 1..30 ]
        |> List.map (fun harmonic -> float harmonic, (amplitudeAt (float harmonic * tone) start count samples) ** 2.0)

    (energies |> List.sumBy (fun (harmonic, energy) -> harmonic * energy)) / (energies |> List.sumBy snd)

let private steady =
    { Lead.brassy with
        RatioB = 3.0
        RatioC = 2.0
        RatioD = 1.0
        IndexB = 0.2
        IndexC = 0.0
        IndexD = 0.0
        Swell = 1.0
        Sweep = 0.1<s>
        Attack = 0.01<s>
        Decay = 0.1<s>
        Sustain = 1.0
        Level = 0.3 }

let private examples =
    [ Lead.brassy
      Pad.copper
      { Lead.brassy with RatioB = 1.0; RatioC = 2.0; RatioD = 3.0; IndexB = 2.0; IndexC = 1.5; IndexD = 1.0; Swell = 0.2; Sweep = 0.3<s>; Sustain = 0.0 }
      { Lead.brassy with RatioB = 1.5; RatioC = 2.5; RatioD = 3.5; IndexB = 1.0; IndexC = 1.0; IndexD = 1.0; Swell = 1.0 } ]

/// <summary>
/// Checks that the rendered note is the closed form of its tone, at four notes and four sets of controls, to two thousandths of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    for controls in examples do
        for note in [ C2; C3; C4; C5 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks the first sidebands of the first modulator against the Bessel functions of its index, the others being nothing: the carrier is the first function, and the partials at one plus the ratio and, folded, one minus the ratio are the second.
/// </summary>
[<Fact>]
let ``the first modulator's sidebands are the Bessel functions of its index`` () =
    let samples = samplesOf C3 steady
    let tone = hertzOf C3
    let level = steady.Level
    let at multiple = amplitudeAt (multiple * tone) 24000 48000 samples
    Assert.InRange(at 1.0, level * bessel 0 0.2 * 0.98, level * bessel 0 0.2 * 1.02)
    Assert.InRange(at 4.0, level * bessel 1 0.2 * 0.97, level * bessel 1 0.2 * 1.03)
    Assert.InRange(at 2.0, level * bessel 1 0.2 * 0.97, level * bessel 1 0.2 * 1.03)

/// <summary>
/// Checks the second modulator against the Bessel functions: with a small first index, the partial at one plus the first ratio is J1 of the first index times J0 of the second index, and the one at one plus the first ratio plus the second ratio is J1 of the first index times J1 of the second, within three per cent.
/// </summary>
[<Fact>]
let ``the second modulator's sidebands are the Bessel functions of its index`` () =
    let controls = { steady with RatioB = 3.0; RatioC = 7.0; IndexB = 0.05; IndexC = 1.0 }
    let samples = samplesOf A3 controls
    let tone = hertzOf A3
    let at multiple = amplitudeAt (multiple * tone) 24000 48000 samples
    let expected order = controls.Level * bessel 1 0.05 * bessel order 1.0
    Assert.InRange(at 4.0, expected 0 * 0.97, expected 0 * 1.03)
    Assert.InRange(at 11.0, expected 1 * 0.97, expected 1 * 1.03)

/// <summary>
/// Checks that the third modulator moves the tone: switching its index from nothing to one and a half moves the centroid by at least a tenth.
/// </summary>
[<Fact>]
let ``the third modulator moves the spectrum`` () =
    let stack = { steady with RatioB = 1.0; RatioC = 2.0; RatioD = 3.0; IndexB = 1.5; IndexC = 1.0; IndexD = 0.0 }
    let measure controls = samplesOf A3 controls |> centroid (hertzOf A3) 24000 48000
    Assert.True(abs (measure { stack with IndexD = 1.5 } / measure stack - 1.0) >= 0.1)

/// <summary>
/// Checks the swell: a tone that starts at a tenth of its indices has a centroid in its first tenth of a second at most two thirds of the centroid after the sweep.
/// </summary>
[<Fact>]
let ``the indices swell over the sweep`` () =
    let swelling = { steady with RatioB = 1.0; RatioC = 2.0; IndexB = 3.0; IndexC = 1.0; Swell = 0.1; Sweep = 0.8<s> }
    let samples = samplesOf A3 swelling
    let tone = hertzOf A3
    Assert.True(centroid tone 480 4800 samples <= (2.0 / 3.0) * centroid tone 38400 4800 samples)

/// <summary>
/// Checks the sustain: a sustain of nothing is silent after the attack and decay, and a held sustain of a half has a root mean square of a half of the level over the square root of two, within two per cent.
/// </summary>
[<Fact>]
let ``the sustain is held or the note dies`` () =
    let dying = samplesOf C3 { steady with Sustain = 0.0 }
    let held = samplesOf C3 { steady with Sustain = 0.5; IndexB = 0.0 }
    Assert.True(dying |> Array.skip 6000 |> Array.map abs |> Array.max <= 1e-6)
    Assert.InRange(rms 48000 24000 held, 0.5 * steady.Level / sqrt 2.0 * 0.98, 0.5 * steady.Level / sqrt 2.0 * 1.02)

/// <summary>
/// Checks that the level scales every sample exactly, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C3 { Lead.brassy with Level = 0.125 }
    let whole = samplesOf C3 { Lead.brassy with Level = 0.25 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = Fm4.at C3 Lead.brassy |> NoteRender.samples None 1.0
    let other = Fm4.at C3 Lead.brassy |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
