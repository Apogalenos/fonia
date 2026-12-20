module Fonia.Instruments.Tests.AdditivePluckTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The samples of an additive pluck struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Two seconds of samples in double precision.</returns>
let private samplesOf note controls =
    AdditivePluck.at note controls |> NoteRender.dying 2.0

/// <summary>
/// The closed form of an additive pluck at the rate of the library, by hand: each harmonic under twenty thousand hertz, its amplitude the rolloff to the power of its place less one, its fall a straight line over the decay times the damping to the same power.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The samples by hand.</returns>
let private expectedSamples note controls length =
    let { AdditivePluck.Partials = partials; Rolloff = rolloff; Damping = damping; Attack = attackTime; Decay = decayTime; Level = level } = controls
    let tone = hertzOf note
    let attack = attackTime / 1.0<s>
    let decay = decayTime / 1.0<s>

    let harmonics =
        [ 1..partials ]
        |> List.filter (fun harmonic -> float harmonic * tone < 20000.0)
        |> List.map (fun harmonic ->
            let power = float (harmonic - 1)
            float harmonic, Math.Pow(rolloff, power), decay * Math.Pow(damping, power))

    Array.init length (fun index ->
        let time = float index / float NoteRender.rate

        let sum =
            harmonics
            |> List.sumBy (fun (harmonic, amplitude, fall) ->
                amplitude * max 0.0 (1.0 - time / fall) * sin (2.0 * Math.PI * harmonic * tone * time))

        level * min 1.0 (time / attack) * sum)

let private bright =
    { Pluck.glimmer with
        Partials = 8
        Rolloff = 0.8
        Damping = 1.0
        Attack = 0.003<s>
        Decay = 2.0<s>
        Level = 0.2 }

/// <summary>
/// Checks that the rendered note is the closed form of its tone, at four notes (one of them high enough to lose harmonics over twenty thousand hertz) and every instrument made of the model, to two thousandths of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    for controls in [ Pluck.glimmer; Pluck.shine; Arp.sparkle; Arp.cascade; { Arp.sparkle with Partials = 40 } ] do
        for note in [ C3; C4; C6; C7 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks the rolloff: at a note of whole cycles to the second, in the first stretch after the attack, each harmonic is the rolloff times the one below, within three per cent.
/// </summary>
[<Fact>]
let ``each harmonic is the rolloff times the one below`` () =
    let samples = samplesOf A3 bright
    let tone = hertzOf A3
    let at harmonic = amplitudeAt (harmonic * tone) 480 4800 samples

    for harmonic in [ 2.0; 3.0; 5.0; 8.0 ] do
        let expected = Math.Pow(0.8, harmonic - 1.0)
        Assert.InRange(at harmonic / at 1.0, expected * 0.97, expected * 1.03)

/// <summary>
/// Checks the partial count: harmonics above it are absent and those up to it are present.
/// </summary>
[<Fact>]
let ``only the asked harmonics are made`` () =
    let samples = samplesOf A3 { bright with Partials = 3 }
    let tone = hertzOf A3
    let at harmonic = amplitudeAt (harmonic * tone) 480 4800 samples

    for harmonic in [ 1.0; 2.0; 3.0 ] do
        Assert.True(at harmonic > 0.05 * bright.Level)

    for harmonic in [ 4.0; 5.0; 6.0; 8.0 ] do
        Assert.True(at harmonic < 1e-3 * bright.Level, $"harmonic {harmonic} is present at {at harmonic}")

/// <summary>
/// Checks the damping: in a stretch of a tenth of a second centred at 0.35 second, where the fifth harmonic has not yet fallen to nothing, each harmonic is its amplitude times the straight fall left of it, within three per cent of the first harmonic's amplitude, and a smaller damping leaves the fifth harmonic quieter against the first by at least a third.
/// </summary>
[<Fact>]
let ``a smaller damping makes the higher harmonics die sooner`` () =
    let tone = hertzOf A3
    let controls damping = { bright with Damping = damping; Decay = 1.0<s>; Level = 0.2 }

    let ratio damping =
        let samples = samplesOf A3 (controls damping)
        amplitudeAt (5.0 * tone) 14400 4800 samples / amplitudeAt tone 14400 4800 samples

    for damping in [ 0.85; 0.95 ] do
        let samples = samplesOf A3 (controls damping)
        let expected = Math.Pow(0.8, 4.0) * (1.0 - 0.35 / Math.Pow(damping, 4.0)) / (1.0 - 0.35)
        let found = amplitudeAt (5.0 * tone) 14400 4800 samples / amplitudeAt tone 14400 4800 samples
        Assert.InRange(found, expected - 0.03, expected + 0.03)

    Assert.True(ratio 0.85 <= ratio 0.95 * (2.0 / 3.0))

/// <summary>
/// Checks that a longer decay is louder late in the note.
/// </summary>
[<Fact>]
let ``a longer decay is louder late in the note`` () =
    let late decay = samplesOf C4 { bright with Decay = decay } |> rms 26400 4800
    Assert.True(late 1.2<s> >= 1.4 * late 0.8<s>)

/// <summary>
/// Checks that the note dies by itself: nothing is left after the decay.
/// </summary>
[<Fact>]
let ``the note dies after its decay`` () =
    let samples = samplesOf C4 { bright with Decay = 0.5<s> }
    Assert.True(samples |> Array.skip 26000 |> Array.map abs |> Array.max <= 1e-6)

/// <summary>
/// Checks that the level scales every sample exactly, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C4 { Pluck.shine with Level = 0.05 }
    let whole = samplesOf C4 { Pluck.shine with Level = 0.1 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = AdditivePluck.at C4 Pluck.shine |> NoteRender.samples None 1.0
    let other = AdditivePluck.at C4 Pluck.shine |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
