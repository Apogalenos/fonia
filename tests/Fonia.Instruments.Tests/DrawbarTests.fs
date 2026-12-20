module Fonia.Instruments.Tests.DrawbarTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures

/// <summary>
/// The samples of a drawbar organ struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Two seconds of samples in double precision.</returns>
let private samplesOf note controls =
    Drawbar.at note controls |> NoteRender.dying 2.0

/// <summary>
/// The harmonics of the note, in the order of the fields, with the level of each bar from nothing to eight.
/// </summary>
/// <param name="controls">The controls.</param>
/// <returns>The harmonic and the level of each bar.</returns>
let private bars { Drawbar.Sub = sub; Quint = quint; Unison = unison; Octave = octave; Twelfth = twelfth; Fifteenth = fifteenth; Seventeenth = seventeenth; Nineteenth = nineteenth; TwentySecond = twentySecond } =
    [ 0.5, sub
      1.5, quint
      1.0, unison
      2.0, octave
      3.0, twelfth
      4.0, fifteenth
      5.0, seventeenth
      6.0, nineteenth
      8.0, twentySecond ]

/// <summary>
/// The closed form of a drawbar tone at the rate of the library, by hand.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The samples by hand.</returns>
let private expectedSamples note controls length =
    let { Drawbar.Attack = attackTime; PercussionDecay = decayTime; Percussion = percussionLevel; Level = level } = controls
    let tone = hertzOf note
    let attack = attackTime / 1.0<s>
    let decay = decayTime / 1.0<s>

    Array.init length (fun index ->
        let time = float index / float NoteRender.rate

        let additive =
            bars controls
            |> List.sumBy (fun (harmonic, level) -> float level / 8.0 * sin (2.0 * Math.PI * harmonic * tone * time))

        let percussion =
            percussionLevel * max 0.0 (1.0 - time / decay) * sin (2.0 * Math.PI * 3.0 * tone * time)

        level * min 1.0 (time / attack) * (additive + percussion))

let private registration =
    { Organ.drawbar with
        Sub = 0
        Quint = 0
        Unison = 8
        Octave = 0
        Twelfth = 0
        Fifteenth = 4
        Seventeenth = 0
        Nineteenth = 0
        TwentySecond = 8
        Percussion = 0.0
        Level = 0.1 }

/// <summary>
/// Checks that the rendered note is the closed form of its tone, at four notes and every organ, to two thousandths of the largest possible sum.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    for controls in [ Organ.drawbar; Organ.gospel; Organ.jazz; Organ.blues; Organ.perc ] do
        for note in [ C2; C3; C4; C5 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks that a registration claims the harmonics it says and no others: at a note of whole cycles to the second, the bars set are present at their level over eight and every other harmonic is below a thousandth of the level.
/// </summary>
[<Fact>]
let ``the harmonics present are the bars that are set`` () =
    let samples = samplesOf A3 registration
    let tone = hertzOf A3
    let at harmonic = amplitudeAt (harmonic * tone) 24000 48000 samples
    let level = registration.Level
    Assert.InRange(at 1.0, level * 0.99, level * 1.01)
    Assert.InRange(at 4.0, level * 0.5 * 0.99, level * 0.5 * 1.01)
    Assert.InRange(at 8.0, level * 0.99, level * 1.01)

    for harmonic in [ 0.5; 1.5; 2.0; 3.0; 5.0; 6.0; 7.0; 9.0 ] do
        Assert.True(at harmonic < 1e-3 * level, $"harmonic {harmonic} is present at {at harmonic}")

/// <summary>
/// Checks that the level of a bar scales its partial: a bar of four is half of a bar of eight, and a bar of two a quarter.
/// </summary>
[<Fact>]
let ``a bar's level scales its partial`` () =
    let tone = hertzOf A3
    let at bar = amplitudeAt (2.0 * tone) 24000 48000 (samplesOf A3 { registration with Octave = bar })
    Assert.InRange(at 4 / at 8, 0.495, 0.505)
    Assert.InRange(at 2 / at 8, 0.245, 0.255)

/// <summary>
/// Checks the percussion: the decaying third harmonic is present at its level in the first twenty milliseconds and gone after its decay.
/// </summary>
[<Fact>]
let ``the percussion is a third harmonic that dies away`` () =
    let controls = { registration with Percussion = 1.0; PercussionDecay = 0.2<s>; Level = 0.1 }
    let samples = samplesOf A3 controls
    let third = 3.0 * hertzOf A3
    Assert.True(amplitudeAt third 480 480 samples > 0.6 * controls.Level)
    Assert.True(amplitudeAt third 24000 48000 samples < 1e-3 * controls.Level)

/// <summary>
/// Checks that the level scales every sample exactly and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C3 { Organ.jazz with Level = 0.05 }
    let whole = samplesOf C3 { Organ.jazz with Level = 0.1 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = Drawbar.at C3 Organ.jazz |> NoteRender.samples None 1.0
    let other = Drawbar.at C3 Organ.jazz |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
