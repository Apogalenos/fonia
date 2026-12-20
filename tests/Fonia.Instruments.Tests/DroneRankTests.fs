module Fonia.Instruments.Tests.DroneRankTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The samples of a drone of ranks struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Two seconds of samples in double precision.</returns>
let private samplesOf note controls =
    DroneRank.at note controls |> NoteRender.dying 2.0

/// <summary>
/// The sines of a drone by hand: for each rank its multiple of the note, its added hertz and its loudness, and for each harmonic the frequency and the amplitude, the frequencies under twelve thousand hertz only.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>The frequency and amplitude of each sine.</returns>
let private sines note { DroneRank.Beat = beat; Below = below; Fifth = fifth; Above = above; Harmonics = count; Taper = taper } =
    let tone = hertzOf note

    [ 0.5, 0.0, below
      1.0, 0.0, 1.0
      1.5, 0.0, fifth
      2.0, beat / 1.0<Hz>, above ]
    |> List.collect (fun (multiple, added, loudness) ->
        [ for harmonic in 1..count ->
              float harmonic * (multiple * tone + added), loudness * Math.Pow(taper, float (harmonic - 1)) ])
    |> List.filter (fun (frequency, amplitude) -> frequency < 12000.0 && amplitude <> 0.0)

/// <summary>
/// The closed form of a drone without wind at the rate of the library, by hand.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The samples by hand.</returns>
let private expectedSamples note controls length =
    let { DroneRank.Attack = attackTime; Level = level } = controls
    let attack = attackTime / 1.0<s>
    let parts = sines note controls

    Array.init length (fun index ->
        let time = float index / float NoteRender.rate

        level
        * min 1.0 (time / attack)
        * (parts |> List.sumBy (fun (frequency, amplitude) -> amplitude * sin (2.0 * Math.PI * frequency * time))))

let private dry = { Organ.droneRank with Wind = 0.0; Attack = 0.01<s>; Level = 0.1 }

let private flat =
    { dry with
        Beat = 3.0<Hz>
        Below = 1.0
        Fifth = 1.0
        Above = 1.0
        Harmonics = 1
        Taper = 1.0 }

/// <summary>
/// Checks that the rendered note, without wind, is the closed form of its tone at four notes and for several sets of controls, to two thousandths of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    let others =
        [ dry
          { dry with Beat = 0.0<Hz>; Below = 0.0; Fifth = 0.0; Above = 0.0; Harmonics = 1 }
          { dry with Below = 1.0; Harmonics = 12; Taper = 0.9 }
          flat ]

    for controls in others do
        for note in [ C1; C2; C3; C5 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks the ranks at a note of whole cycles: the rank below, the note's own, the fifth and the upper octave each stand at their own loudness times the level, and the harmonics fall by the taper.
/// </summary>
[<Fact>]
let ``each rank stands at its own frequency and loudness`` () =
    let controls = { dry with Beat = 2.0<Hz>; Below = 0.5; Fifth = 0.25; Above = 0.125; Harmonics = 2; Taper = 0.5 }
    let samples = samplesOf A3 controls
    let tone = hertzOf A3
    let at hertz = amplitudeAt hertz 24000 48000 samples
    let level = controls.Level
    Assert.InRange(at (0.5 * tone), level * 0.5 * 0.99, level * 0.5 * 1.01)
    Assert.InRange(at (1.5 * tone), level * 0.25 * 0.99, level * 0.25 * 1.01)
    Assert.InRange(at (2.0 * tone + 2.0), level * 0.125 * 0.99, level * 0.125 * 1.01)
    Assert.InRange(at (3.0 * tone), level * 0.25 * 0.5 * 0.99, level * 0.25 * 0.5 * 1.01)
    Assert.InRange(at (2.0 * (2.0 * tone + 2.0)), level * 0.0625 * 0.97, level * 0.0625 * 1.03)
    Assert.True(at (5.0 * tone) < 1e-3 * level)

/// <summary>
/// Checks the beat: with one harmonic in each rank the upper octave stands at twice the note plus the beat, with nothing at twice the note.
/// </summary>
[<Fact>]
let ``the upper octave is off by the beat`` () =
    let samples = samplesOf A3 { flat with Beat = 3.0<Hz>; Below = 0.0; Fifth = 0.0 }
    let tone = hertzOf A3
    let at hertz = amplitudeAt hertz 24000 48000 samples
    Assert.InRange(at (2.0 * tone + 3.0), 0.1 * 0.99, 0.1 * 1.01)
    Assert.True(at (2.0 * tone) < 1e-3 * 0.1)
    Assert.InRange(at tone, 0.1 * 0.99, 0.1 * 1.01)

/// <summary>
/// Checks the wind: it is the same bits every time, it scales with its control, it is far below the tone in the residual's own change from sample to sample (a low-passed noise), and a wind of nothing is exactly the dry sound.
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
    Assert.Equal<float[]>(samplesOf C3 { dry with Wind = 0.0 }, samplesOf C3 dry)

/// <summary>
/// Checks the attack: the root mean square in the first tenth of a second of a slow attack is under a fifth of its root mean square at the end of the attack.
/// </summary>
[<Fact>]
let ``the attack is as slow as asked`` () =
    let samples = samplesOf A3 { dry with Attack = 1.0<s> }
    Assert.True(rms 0 4800 samples <= 0.2 * rms 48000 4800 samples)

/// <summary>
/// Checks that the level scales every sample exactly, wind included, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C2 { Organ.droneRank with Level = 0.05 }
    let whole = samplesOf C2 { Organ.droneRank with Level = 0.1 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = DroneRank.at C2 Organ.droneRank |> NoteRender.samples None 1.0
    let other = DroneRank.at C2 Organ.droneRank |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
