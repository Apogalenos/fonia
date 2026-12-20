module Fonia.Instruments.Tests.OneOscTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The samples of a single-sine voice struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Three seconds of samples in double precision.</returns>
let private samplesOf note controls =
    OneOsc.at note controls |> NoteRender.dying 3.0

/// <summary>
/// The frequency of the voice at a time: the note moved by the cents of the start, straight in pitch to the note over the glide, and then the note.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The hertz.</returns>
let private frequencyAt note { OneOsc.From = from; Glide = glideTime } time =
    let glide = glideTime / 1.0<s>
    hertzOf note * Math.Pow(2.0, from / 1.0<cent> / 1200.0 * max 0.0 (1.0 - time / glide))

/// <summary>
/// The amplitude envelope at a time: straight up to one over the attack, straight down to the sustain over the decay, the sustain after.
/// </summary>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The factor.</returns>
let private envelopeAt { OneOsc.Attack = attack; Decay = decay; Sustain = sustain } time =
    let attackSeconds = attack / 1.0<s>
    let decaySeconds = decay / 1.0<s>

    match time < attackSeconds, time < attackSeconds + decaySeconds with
    | true, _ -> time / attackSeconds
    | false, true -> 1.0 - (1.0 - sustain) * (time - attackSeconds) / decaySeconds
    | false, false -> sustain

/// <summary>
/// The closed form of a single-sine voice at the rate of the library, by hand. The engine's oscillator advances its phase by the frequency of each sample after the sample is made, so the phase of sample n is two pi times the sum, over the samples before it, of their frequencies over the rate.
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

    times
    |> Array.mapi (fun index time ->
        let phase = phases[index]
        let breathing = 1.0 + controls.BreathDepth * sin (2.0 * Math.PI * (controls.Breath / 1.0<Hz>) * time)
        controls.Level * envelopeAt controls time * (sin phase + breathing * (controls.Harm2 * sin (2.0 * phase) + controls.Harm3 * sin (3.0 * phase))))

let private steady =
    { Bass.sub with
        Attack = 0.01<s>
        Decay = 0.1<s>
        Sustain = 1.0
        Level = 0.3 }

let private examples = [ Bass.sub; Bass.driveSub; Bass.mist; Bass.drone; Bass.droneDark; Bass.glide; Lead.slide ]

/// <summary>
/// Checks that the rendered note is the closed form of its tone, at three notes and every instrument made of the model, to two thousandths of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    for controls in examples do
        for note in [ C2; C3; C5 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks the harmonics: at a note of whole cycles to the second the second and third harmonics are present at their shares of the sine and no other partial is.
/// </summary>
[<Fact>]
let ``the harmonics are the shares asked`` () =
    let samples = samplesOf A3 { steady with Harm2 = 0.5; Harm3 = 0.25 }
    let tone = hertzOf A3
    let at harmonic = amplitudeAt (harmonic * tone) 24000 48000 samples
    Assert.InRange(at 1.0, 0.3 * 0.99, 0.3 * 1.01)
    Assert.InRange(at 2.0, 0.15 * 0.99, 0.15 * 1.01)
    Assert.InRange(at 3.0, 0.075 * 0.99, 0.075 * 1.01)

    for harmonic in [ 0.5; 4.0; 5.0 ] do
        Assert.True(at harmonic < 1e-3 * 0.3, $"harmonic {harmonic} is present at {at harmonic}")

/// <summary>
/// Checks the breathing: a harmonic at a depth of one is double its share a quarter of a cycle in and gone three quarters in.
/// </summary>
[<Fact>]
let ``the breathing swings the harmonics`` () =
    let samples = samplesOf A3 { steady with Harm2 = 0.5; Breath = 1.0<Hz>; BreathDepth = 1.0 }
    let tone = hertzOf A3
    let louder = amplitudeAt (2.0 * tone) 11520 2400 samples
    let softer = amplitudeAt (2.0 * tone) 35520 2400 samples
    Assert.True(louder >= 8.0 * softer, $"{louder} against {softer}")

/// <summary>
/// Checks that the pitch moves straight in pitch to the note: the frequency found between two crossings, at the middle of the two, is the frequency the path states there to one per cent, and after the glide it is the note.
/// </summary>
[<Fact>]
let ``the pitch glides straight in pitch to the note`` () =
    let controls = { steady with From = -1200.0<cent>; Glide = 0.4<s> }
    let samples = samplesOf A3 controls

    for time in [ 0.05; 0.2; 0.35 ] do
        let found, middle = localHertz time samples
        Assert.InRange(found / frequencyAt A3 controls middle, 0.99, 1.01)

    Assert.InRange(fst (localHertz 0.8 samples) / hertzOf A3, 0.999, 1.001)

/// <summary>
/// Checks the sustain: a sustain of nothing is silent after the attack and decay, and a held sustain of a half has a root mean square of a half of the level over the square root of two, within two per cent.
/// </summary>
[<Fact>]
let ``the sustain is held or the note dies`` () =
    let dying = samplesOf C3 { steady with Sustain = 0.0 }
    let held = samplesOf C3 { steady with Sustain = 0.5 }
    Assert.True(dying |> Array.skip 6000 |> Array.map abs |> Array.max <= 1e-6)
    Assert.InRange(rms 48000 24000 held, 0.5 * steady.Level / sqrt 2.0 * 0.98, 0.5 * steady.Level / sqrt 2.0 * 1.02)

/// <summary>
/// Checks that the level scales every sample exactly, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C3 { Bass.drone with Level = 0.125 }
    let whole = samplesOf C3 { Bass.drone with Level = 0.25 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = OneOsc.at C3 Bass.drone |> NoteRender.samples None 1.0
    let other = OneOsc.at C3 Bass.drone |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
