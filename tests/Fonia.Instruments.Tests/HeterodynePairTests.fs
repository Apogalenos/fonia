module Fonia.Instruments.Tests.HeterodynePairTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The Bessel function of the first kind of an integer order by its power series.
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
/// The samples of a heterodyne pair struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Three seconds of samples in double precision.</returns>
let private samplesOf note controls =
    HeterodynePair.at note controls |> NoteRender.dying 3.0

/// <summary>
/// The frequency of the tone at a time, before the waver: the note moved by the cents of the start, straight in pitch to the note over the glide, and then the note.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The hertz.</returns>
let private slideAt note { HeterodynePair.From = from; Glide = glideTime } time =
    let glide = glideTime / 1.0<s>
    hertzOf note * Math.Pow(2.0, from / 1.0<cent> / 1200.0 * max 0.0 (1.0 - time / glide))

/// <summary>
/// The frequency of the tone at a time: the slide plus the swing of the waver, which is the note's frequency times the swing in cents as a ratio less one, times a sine at the waver's rate.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The hertz.</returns>
let private frequencyAt note controls time =
    let slide = slideAt note controls time
    let swing = hertzOf note * (Math.Pow(2.0, controls.Vibrato / 1.0<cent> / 1200.0) - 1.0)
    slide + swing * sin (2.0 * Math.PI * (controls.VibratoRate / 1.0<Hz>) * time)

/// <summary>
/// The closed form of a heterodyne pair at the rate of the library, by hand. The engine's oscillators advance their phase by the frequency of each sample after the sample is made, so the phase of the tone at sample n is two pi times the sum, over the samples before it, of the tone's frequency over the rate.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The samples by hand.</returns>
let private expectedSamples note controls length =
    let step = 1.0 / float NoteRender.rate
    let times = Array.init length (fun index -> float index * step)

    let phases =
        times
        |> Array.scan (fun phase time -> phase + 2.0 * Math.PI * frequencyAt note controls time * step) 0.0

    let { HeterodynePair.Second = second; Third = third; Attack = attackTime; Level = level } = controls
    let attack = attackTime / 1.0<s>

    times
    |> Array.mapi (fun index time ->
        let phase = phases[index]
        level * min 1.0 (time / attack) * (cos phase + second * cos (2.0 * phase) + third * cos (3.0 * phase)))

let private plain =
    { Early.theremin with
        Second = 0.0
        Third = 0.0
        Vibrato = 0.0<cent>
        From = 0.0<cent>
        Glide = 0.01<s>
        Attack = 0.01<s>
        Level = 0.3 }

/// <summary>
/// Checks that the rendered note is the closed form of its tone, at three notes and four sets of controls, to two thousandths of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    let examples =
        [ Early.theremin
          Early.thereminDeep
          plain
          { Early.theremin with Vibrato = 40.0<cent>; From = 600.0<cent>; Second = 0.6; Third = 0.4 } ]

    for controls in examples do
        for note in [ C3; C4; C5 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks the beat: the tone is at the note and nothing is left at the fixed oscillator, at the variable one, at their sum or at zero.
/// </summary>
[<Fact>]
let ``only the difference of the two rates is left`` () =
    let samples = samplesOf A3 plain
    let tone = hertzOf A3
    let at hertz = amplitudeAt hertz 24000 48000 samples
    Assert.InRange(at tone, plain.Level * 0.99, plain.Level * 1.01)

    for hertz in [ 512.0; 512.0 + tone; 1024.0 + tone; 1024.0 - tone; 2.0 * tone; 3.0 * tone ] do
        Assert.True(at hertz < 2e-3 * plain.Level, $"{hertz} hertz is present at {at hertz}")

    Assert.True(abs (Array.average (Array.sub samples 24000 48000)) < 1e-3 * plain.Level)

/// <summary>
/// Checks the harmonics: the second and third are present at their shares of the tone.
/// </summary>
[<Fact>]
let ``the harmonics are the shares asked`` () =
    let samples = samplesOf A3 { plain with Second = 0.5; Third = 0.25 }
    let tone = hertzOf A3
    let at harmonic = amplitudeAt (harmonic * tone) 24000 48000 samples
    Assert.InRange(at 2.0, 0.15 * 0.99, 0.15 * 1.01)
    Assert.InRange(at 3.0, 0.075 * 0.99, 0.075 * 1.01)
    Assert.True(at 4.0 < 2e-3 * 0.3)

/// <summary>
/// Checks the waver against the Bessel functions of its index: the tone is the first function and the sidebands at the note plus and minus the rate are the second, within three per cent.
/// </summary>
[<Fact>]
let ``the waver sidebands are the Bessel functions of its index`` () =
    let controls = { plain with Vibrato = 40.0<cent>; VibratoRate = 5.0<Hz> }
    let samples = samplesOf A3 controls
    let tone = hertzOf A3
    let index = tone * (Math.Pow(2.0, 40.0 / 1200.0) - 1.0) / 5.0
    let at hertz = amplitudeAt hertz 24000 48000 samples
    Assert.InRange(at tone, controls.Level * abs (bessel 0 index) * 0.97, controls.Level * abs (bessel 0 index) * 1.03)
    Assert.InRange(at (tone + 5.0), controls.Level * abs (bessel 1 index) * 0.97, controls.Level * abs (bessel 1 index) * 1.03)
    Assert.InRange(at (tone - 5.0), controls.Level * abs (bessel 1 index) * 0.97, controls.Level * abs (bessel 1 index) * 1.03)

/// <summary>
/// Checks that the pitch slides straight in pitch to the note: the frequency found between two crossings, at the middle of the two, is the frequency the path states there to one per cent, and after the glide it is the note.
/// </summary>
[<Fact>]
let ``the pitch slides straight in pitch to the note`` () =
    let controls = { plain with From = -1200.0<cent>; Glide = 0.4<s> }
    let samples = samplesOf A3 controls

    for time in [ 0.05; 0.2; 0.35 ] do
        let found, middle = localHertz time samples
        Assert.InRange(found / slideAt A3 controls middle, 0.99, 1.01)

    Assert.InRange(fst (localHertz 0.8 samples) / hertzOf A3, 0.999, 1.001)

/// <summary>
/// Checks that the sound is held and then fades: the root mean square of the held tone is steady and two seconds after the release nothing is left.
/// </summary>
[<Fact>]
let ``the tone is held until the release`` () =
    let samples = NoteRender.held 1.0 4.0 (HeterodynePair.at C4 plain)
    Assert.InRange(rms 24000 12000 samples, plain.Level / sqrt 2.0 * 0.98, plain.Level / sqrt 2.0 * 1.02)
    Assert.True(samples |> Array.skip (48000 + 48000) |> Array.map abs |> Array.max <= 1e-6)

/// <summary>
/// Checks that the level scales every sample exactly, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C3 { Early.theremin with Level = 0.05 }
    let whole = samplesOf C3 { Early.theremin with Level = 0.1 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = HeterodynePair.at C3 Early.theremin |> NoteRender.samples None 1.0
    let other = HeterodynePair.at C3 Early.theremin |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
