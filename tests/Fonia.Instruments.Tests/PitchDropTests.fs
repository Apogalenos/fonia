module Fonia.Instruments.Tests.PitchDropTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The samples of a pitch-drop struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Three seconds of samples in double precision.</returns>
let private samplesOf note controls =
    PitchDrop.at note controls |> NoteRender.dying 3.0

/// <summary>
/// The frequency of the gliding sine at a time: the note raised by the fall, moving to the note straight in pitch over the drop, and then the note.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The hertz.</returns>
let private frequencyAt note { PitchDrop.Fall = fall; Drop = dropTime } time =
    let drop = dropTime / 1.0<s>
    hertzOf note * Math.Pow(2.0, fall / 1.0<cent> / 1200.0 * max 0.0 (1.0 - time / drop))

/// <summary>
/// The amplitude envelope at a time: straight up to one over the attack, straight down to the sustain over the decay, the sustain after.
/// </summary>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The factor.</returns>
let private envelopeAt { PitchDrop.Attack = attack; Decay = decay; Sustain = sustain } time =
    let attackSeconds = attack / 1.0<s>
    let decaySeconds = decay / 1.0<s>

    match time < attackSeconds, time < attackSeconds + decaySeconds with
    | true, _ -> time / attackSeconds
    | false, true -> 1.0 - (1.0 - sustain) * (time - attackSeconds) / decaySeconds
    | false, false -> sustain

/// <summary>
/// The closed form of a pitch-drop at the rate of the library, by hand. The engine's oscillator advances its phase by the frequency of each sample after the sample is made, so the phase of sample n is two pi times the sum, over the samples before it, of their frequencies over the rate.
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
        controls.Level * envelopeAt controls time * (sin phases[index] + controls.Overtone * sin (2.0 * phases[index])))

let private steady =
    { Machine.zap with
        Fall = 0.0<cent>
        Overtone = 0.0
        Attack = 0.01<s>
        Decay = 0.2<s>
        Sustain = 1.0
        Level = 0.3 }

let private examples = [ Lead.drop; Arp.tracer; Chip.zip; Machine.zap; Transition.laser ]

/// <summary>
/// Checks that the rendered note is the closed form of its tone, at three notes and five instruments, to two thousandths of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    for controls in examples do
        for note in [ C3; C4; C5 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks that the pitch moves straight in pitch to the note: the frequency found between two crossings, at the middle of the two, is the frequency the path states there to one per cent, for a fall and for a rise; and after the drop it is the note.
/// </summary>
[<Fact>]
let ``the pitch moves straight in pitch to the note`` () =
    for fall in [ 1200.0<cent>; -1200.0<cent> ] do
        let controls = { steady with Fall = fall; Drop = 0.4<s>; Sustain = 1.0 }
        let samples = samplesOf A3 controls
        let tone = hertzOf A3

        for time in [ 0.05; 0.2; 0.35 ] do
            let found, middle = localHertz time samples
            let expected = frequencyAt A3 controls middle
            Assert.InRange(found / expected, 0.99, 1.01)

        Assert.InRange(fst (localHertz 0.8 samples) / tone, 0.999, 1.001)

/// <summary>
/// Checks the overtone: a sine an octave above the one that glides, at its loudness and no other partial.
/// </summary>
[<Fact>]
let ``the overtone is the sine an octave above`` () =
    let tone = hertzOf A3
    let samples = samplesOf A3 { steady with Overtone = 0.5; Level = 0.3 }
    let at harmonic = amplitudeAt (harmonic * tone) 24000 48000 samples
    Assert.InRange(at 1.0, 0.3 * 0.99, 0.3 * 1.01)
    Assert.InRange(at 2.0, 0.15 * 0.99, 0.15 * 1.01)
    Assert.True(at 3.0 < 1e-3 * 0.3)
    Assert.True(amplitudeAt (2.0 * tone) 24000 48000 (samplesOf A3 steady) < 1e-3 * 0.3)

/// <summary>
/// Checks the sustain: a sustain of nothing is silent after the attack and decay, and a held sustain of a half has a root mean square of a half of the level over the square root of two, within two per cent.
/// </summary>
[<Fact>]
let ``the sustain is held or the note dies`` () =
    let dying = samplesOf C3 { steady with Sustain = 0.0 }
    let held = samplesOf C3 { steady with Sustain = 0.5 }
    Assert.True(dying |> Array.skip 14400 |> Array.map abs |> Array.max <= 1e-6)
    Assert.InRange(rms 48000 24000 held, 0.5 * steady.Level / sqrt 2.0 * 0.98, 0.5 * steady.Level / sqrt 2.0 * 1.02)

/// <summary>
/// Checks that no variant's glide goes over twenty thousand hertz at the top of its range.
/// </summary>
[<Fact>]
let ``no glide reaches the edge of the band`` () =
    for controls, top in [ Lead.drop, C6; Arp.tracer, C6; Chip.zip, C6; Machine.zap, C6; Transition.laser, C5 ] do
        let found = PitchDrop.highest top controls
        Assert.True(found < 20000.0, $"{controls} reaches {found} hertz")

/// <summary>
/// Checks that the level scales every sample exactly, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C3 { Machine.zap with Level = 0.125 }
    let whole = samplesOf C3 { Machine.zap with Level = 0.25 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = PitchDrop.at C3 Machine.zap |> NoteRender.samples None 1.0
    let other = PitchDrop.at C3 Machine.zap |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
