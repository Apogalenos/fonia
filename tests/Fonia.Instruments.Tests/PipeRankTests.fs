module Fonia.Instruments.Tests.PipeRankTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The samples of a stop struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Two seconds of samples in double precision.</returns>
let private samplesOf note controls =
    PipeRank.at note controls |> NoteRender.dying 2.0

/// <summary>
/// The sines of a stop by hand: for each rank its multiple of the note and its loudness, and for each harmonic the frequency, the amplitude and whether the swell box holds it back; the frequencies under twelve thousand hertz only.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>The frequency, the amplitude and the harmonic of each sine.</returns>
let private sines note { PipeRank.Bourdon = bourdon; Foundation = foundation; Principal = principal; Piccolo = piccolo; Mixture = mixture; Harmonics = count; Taper = taper; Hollow = hollow } =
    let tone = hertzOf note

    [ 0.5, bourdon; 1.0, foundation; 2.0, principal; 4.0, piccolo; 3.0, mixture; 6.0, mixture ]
    |> List.collect (fun (multiple, loudness) ->
        [ for harmonic in 1..count ->
              float harmonic * multiple * tone,
              loudness * Math.Pow(taper, float (harmonic - 1)) * (if harmonic % 2 = 0 then hollow else 1.0),
              harmonic ])
    |> List.filter (fun (frequency, amplitude, _) -> frequency < 12000.0 && amplitude <> 0.0)

/// <summary>
/// The closed form of a stop without wind at the rate of the library, by hand.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The samples by hand.</returns>
let private expectedSamples note controls length =
    let { PipeRank.Attack = attackTime; Opening = openingTime; Level = level } = controls
    let attack = attackTime / 1.0<s>
    let opening = openingTime / 1.0<s>
    let parts = sines note controls

    Array.init length (fun index ->
        let time = float index / float NoteRender.rate
        let box = if opening = 0.0 then 1.0 else min 1.0 (time / opening)

        level
        * min 1.0 (time / attack)
        * (parts
           |> List.sumBy (fun (frequency, amplitude, harmonic) ->
               (if harmonic >= 3 then box else 1.0) * amplitude * sin (2.0 * Math.PI * frequency * time))))

let private dry = { Organ.pipe with Wind = 0.0; Opening = 0.0<s>; Attack = 0.01<s>; Level = 0.1 }

let private single =
    { dry with
        Bourdon = 0.5
        Foundation = 1.0
        Principal = 0.25
        Piccolo = 0.125
        Mixture = 0.0625
        Harmonics = 1
        Taper = 1.0
        Hollow = 1.0 }

/// <summary>
/// Checks that the rendered note, without wind, is the closed form of its tone at four notes and for several sets of controls, to two thousandths of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    let others =
        [ dry
          { dry with Hollow = 0.2; Harmonics = 14; Taper = 0.8 }
          { dry with Opening = 0.5<s> }
          { dry with Bourdon = 0.0; Foundation = 0.0; Mixture = 0.7; Hollow = 0.0 }
          single ]

    for controls in others do
        for note in [ C2; C3; C4; C6 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks the ranks at a note of whole cycles: each of the five levels stands at its multiple of the note, the mixture at three and six times, and nothing is present at the others.
/// </summary>
[<Fact>]
let ``each rank stands at its own multiple and loudness`` () =
    let samples = samplesOf A3 single
    let tone = hertzOf A3
    let at multiple = amplitudeAt (multiple * tone) 24000 48000 samples
    let level = single.Level
    Assert.InRange(at 0.5, level * 0.5 * 0.99, level * 0.5 * 1.01)
    Assert.InRange(at 1.0, level * 0.99, level * 1.01)
    Assert.InRange(at 2.0, level * 0.25 * 0.99, level * 0.25 * 1.01)
    Assert.InRange(at 4.0, level * 0.125 * 0.99, level * 0.125 * 1.01)
    Assert.InRange(at 3.0, level * 0.0625 * 0.99, level * 0.0625 * 1.01)
    Assert.InRange(at 6.0, level * 0.0625 * 0.99, level * 0.0625 * 1.01)

    for multiple in [ 1.5; 2.5; 5.0; 7.0; 8.0 ] do
        Assert.True(at multiple < 1e-3 * level, $"{multiple} times the note is present at {at multiple}")

/// <summary>
/// Checks the voicing: with a hollowness of a fifth the even harmonics of a lone foundation are a fifth of what the taper alone would give, and with a hollowness of nothing they are absent.
/// </summary>
[<Fact>]
let ``the hollowness scales only the even harmonics`` () =
    let lone = { dry with Bourdon = 0.0; Principal = 0.0; Piccolo = 0.0; Mixture = 0.0; Harmonics = 4; Taper = 0.5 }
    let tone = hertzOf A3
    let at controls multiple = amplitudeAt (multiple * tone) 24000 48000 (samplesOf A3 { lone with Hollow = controls })
    Assert.InRange(at 0.2 2.0, 0.1 * 0.5 * 0.2 * 0.99, 0.1 * 0.5 * 0.2 * 1.01)
    Assert.InRange(at 0.2 3.0, 0.1 * 0.25 * 0.99, 0.1 * 0.25 * 1.01)
    Assert.InRange(at 0.2 4.0, 0.1 * 0.125 * 0.2 * 0.99, 0.1 * 0.125 * 0.2 * 1.01)
    Assert.True(at 0.0 2.0 < 1e-3 * 0.1)
    Assert.InRange(at 0.0 3.0, 0.1 * 0.25 * 0.99, 0.1 * 0.25 * 1.01)

/// <summary>
/// Checks the swell box: with an opening of a second the third harmonic is under a fifth of its final size in the first tenth of a second and at it after the second, while the first harmonic is the same throughout.
/// </summary>
[<Fact>]
let ``the swell box opens the upper harmonics over its time`` () =
    let lone = { dry with Bourdon = 0.0; Principal = 0.0; Piccolo = 0.0; Mixture = 0.0; Harmonics = 3; Taper = 1.0; Hollow = 1.0; Opening = 1.0<s> }
    let samples = samplesOf A3 lone
    let tone = hertzOf A3
    Assert.True(amplitudeAt (3.0 * tone) 480 4800 samples < 0.2 * amplitudeAt (3.0 * tone) 52800 4800 samples)
    Assert.InRange(amplitudeAt (3.0 * tone) 52800 4800 samples, 0.1 * 0.99, 0.1 * 1.01)
    Assert.InRange(amplitudeAt tone 480 4800 samples, 0.1 * 0.99, 0.1 * 1.01)
    Assert.InRange(amplitudeAt tone 52800 4800 samples, 0.1 * 0.99, 0.1 * 1.01)

/// <summary>
/// Checks the wind: it is the same bits every time, it scales with its control, it is a low passed noise, and a wind of nothing is exactly the dry sound.
/// </summary>
[<Fact>]
let ``the wind is seeded low passed noise that scales with its control`` () =
    let residual wind =
        let windy = samplesOf C3 { dry with Wind = wind }
        let clean = samplesOf C3 dry
        Array.map2 (fun one other -> one - other) windy clean

    let small = residual 0.05
    let large = residual 0.1
    let energy samples = rms 4800 24000 samples
    Assert.True(energy small > 1e-4, "the wind is silent")
    Assert.InRange(energy large / energy small, 1.98, 2.02)
    Assert.Equal<float[]>(small, residual 0.05)
    let change = Array.pairwise large |> Array.map (fun (one, other) -> other - one)
    Assert.True(rms 4800 24000 change < 0.7 * energy large, "the wind is not low passed")

/// <summary>
/// Checks that the level scales every sample exactly, wind included, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C3 { Organ.pipe with Level = 0.05 }
    let whole = samplesOf C3 { Organ.pipe with Level = 0.1 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = PipeRank.at C3 Organ.pipe |> NoteRender.samples None 1.0
    let other = PipeRank.at C3 Organ.pipe |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
