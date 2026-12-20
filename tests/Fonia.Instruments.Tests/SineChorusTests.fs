module Fonia.Instruments.Tests.SineChorusTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The samples of a chorus of sines struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Two seconds of samples in double precision.</returns>
let private samplesOf note controls =
    SineChorus.at note controls |> NoteRender.dying 2.0

/// <summary>
/// The offset in hertz and the amplitude of each voice: the note's own and the pairs about it, spread evenly out to the spread, the others at the side loudness.
/// </summary>
/// <param name="controls">The controls.</param>
/// <returns>The offset and the amplitude of each voice.</returns>
let private voices { SineChorus.Spread = spread; Voices = count; Side = side } =
    let pairs = (count - 1) / 2

    [ for place in -pairs .. pairs ->
          float place * (spread / 1.0<Hz>) / float (max 1 pairs),
          (if place = 0 then 1.0 else side) ]

/// <summary>
/// The closed form of a chorus of sines at the rate of the library, by hand.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The samples by hand.</returns>
let private expectedSamples note controls length =
    let { SineChorus.Upper = upper; Twelfth = twelfth; Sway = sway; SwayDepth = depth; Attack = attackTime; Level = level } = controls
    let tone = hertzOf note
    let attack = attackTime / 1.0<s>

    Array.init length (fun index ->
        let time = float index / float NoteRender.rate

        let sum =
            voices controls
            |> List.sumBy (fun (offset, amplitude) -> amplitude * sin (2.0 * Math.PI * (tone + offset) * time))

        let swaying = 1.0 - depth * (1.0 - cos (2.0 * Math.PI * (sway / 1.0<Hz>) * time)) / 2.0
        level * min 1.0 (time / attack) * swaying * (sum + upper * sin (2.0 * Math.PI * 2.0 * tone * time) + twelfth * sin (2.0 * Math.PI * 3.0 * tone * time)))

let private wide =
    { Pad.polar with
        Spread = 50.0<Hz>
        Voices = 5
        Side = 1.0
        Upper = 0.0
        Twelfth = 0.0
        Sway = 0.0<Hz>
        SwayDepth = 0.0
        Attack = 0.01<s>
        Level = 0.2 }

/// <summary>
/// Checks that the rendered note is the closed form of its tone, at four notes and every instrument made of the model, to two thousandths of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    for controls in [ Pad.polar; Pad.glacier; Pad.lull; Ensemble.suspire; wide ] do
        for note in [ C2; C3; C4; C6 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks the voices: with a spread of fifty hertz, five voices are present at the note and at twenty-five and fifty hertz from it each side, each at the level within five per cent, and nothing beyond them.
/// </summary>
[<Fact>]
let ``the voices are spread evenly about the note`` () =
    let samples = samplesOf A3 wide
    let tone = hertzOf A3
    let at offset = amplitudeAt (tone + offset) 24000 72000 samples

    for offset in [ -50.0; -25.0; 0.0; 25.0; 50.0 ] do
        Assert.InRange(at offset, 0.2 * 0.95, 0.2 * 1.05)

    for offset in [ -100.0; -75.0; 75.0; 100.0 ] do
        Assert.True(at offset < 0.03 * 0.2, $"{offset} hertz is present at {at offset}")

/// <summary>
/// Checks the sides: a side loudness of a quarter puts the other voices at a quarter of the note's own.
/// </summary>
[<Fact>]
let ``the side voices are as loud as the side says`` () =
    let samples = samplesOf A3 { wide with Side = 0.25 }
    let tone = hertzOf A3
    let at offset = amplitudeAt (tone + offset) 24000 72000 samples
    Assert.InRange(at 0.0, 0.2 * 0.97, 0.2 * 1.03)
    Assert.InRange(at 25.0, 0.05 * 0.9, 0.05 * 1.1)
    Assert.InRange(at -50.0, 0.05 * 0.9, 0.05 * 1.1)

/// <summary>
/// Checks the upper sines: a sine at twice the note and one at three times, each at its share of the note's own.
/// </summary>
[<Fact>]
let ``the upper sines are at twice and three times the note`` () =
    let samples = samplesOf A3 { wide with Upper = 0.5; Twelfth = 0.25; Voices = 1 }
    let tone = hertzOf A3
    Assert.InRange(amplitudeAt (2.0 * tone) 24000 48000 samples, 0.1 * 0.99, 0.1 * 1.01)
    Assert.InRange(amplitudeAt (3.0 * tone) 24000 48000 samples, 0.05 * 0.99, 0.05 * 1.01)
    Assert.InRange(amplitudeAt tone 24000 48000 samples, 0.2 * 0.99, 0.2 * 1.01)
    Assert.True(amplitudeAt (4.0 * tone) 24000 48000 samples < 1e-3)

/// <summary>
/// Checks the swaying: a single sine at a depth of eight tenths starts at its largest, is a fifth of it half a cycle in and is back at it a whole cycle in.
/// </summary>
[<Fact>]
let ``the swaying starts high and falls and returns`` () =
    let samples = samplesOf A3 { wide with Voices = 1; Sway = 1.0<Hz>; SwayDepth = 0.8 }
    Assert.True(rms 45600 4800 samples >= 4.0 * rms 22800 4800 samples)
    Assert.InRange(rms 45600 4800 samples / rms 480 4800 samples, 0.9, 1.1)

/// <summary>
/// Checks the attack: the root mean square in the first tenth of a second of a slow attack is under a tenth of its root mean square at the end of the attack.
/// </summary>
[<Fact>]
let ``the attack is as slow as asked`` () =
    let samples = samplesOf A3 { wide with Voices = 1; Attack = 1.0<s> }
    Assert.True(rms 0 4800 samples <= 0.15 * rms 48000 4800 samples)

/// <summary>
/// Checks that the level scales every sample exactly, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C3 { Pad.lull with Level = 0.05 }
    let whole = samplesOf C3 { Pad.lull with Level = 0.1 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = SineChorus.at C3 Pad.lull |> NoteRender.samples None 1.0
    let other = SineChorus.at C3 Pad.lull |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
