module Fonia.Instruments.Tests.CrystalAddTests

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
/// The samples of a sine with bell partials struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Two seconds of samples in double precision.</returns>
let private samplesOf note controls =
    CrystalAdd.at note controls |> NoteRender.dying 2.0

/// <summary>
/// The index of the vibrato in radians for a note: the swing in hertz over the rate.
/// </summary>
/// <param name="tone">The frequency of the note.</param>
/// <param name="controls">The controls.</param>
/// <returns>The index.</returns>
let private indexOf tone { CrystalAdd.Vibrato = vibrato; VibratoRate = rate } =
    tone * (Math.Pow(2.0, vibrato / 1.0<cent> / 1200.0) - 1.0) / (rate / 1.0<Hz>)

/// <summary>
/// The closed form of the tone at the rate of the library, by hand.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The samples by hand.</returns>
let private expectedSamples note controls length =
    let { CrystalAdd.Bell = bell; BellDecay = decayTime; VibratoRate = rate; Attack = attackTime; Level = level } = controls
    let tone = hertzOf note
    let attack = attackTime / 1.0<s>
    let decay = decayTime / 1.0<s>
    let index = indexOf tone controls

    Array.init length (fun sample ->
        let time = float sample / float NoteRender.rate

        let carrier =
            sin (2.0 * Math.PI * tone * time + index * sin (2.0 * Math.PI * (rate / 1.0<Hz>) * time))

        let partials =
            [ 2.76, 1.0; 5.40, 0.6; 8.93, 0.36 ]
            |> List.sumBy (fun (ratio, share) -> share * sin (2.0 * Math.PI * ratio * tone * time))

        level * min 1.0 (time / attack) * (carrier + bell * max 0.0 (1.0 - time / decay) * partials))

let private plain =
    { Lead.crystal with
        Bell = 0.0
        Vibrato = 0.0<cent>
        Attack = 0.01<s>
        Level = 0.3 }

/// <summary>
/// Checks that the rendered note is the closed form of its tone, at four notes and with the vibrato, to two thousandths of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    for controls in [ Lead.crystal; { Lead.crystal with Vibrato = 30.0<cent>; Bell = 1.0; BellDecay = 0.4<s> }; plain ] do
        for note in [ C3; C4; C5; C6 ] do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 2e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks the vibrato against the Bessel functions of its index: the carrier is the first function and the sidebands at the note plus and minus the rate are the second, within three per cent.
/// </summary>
[<Fact>]
let ``the vibrato sidebands are the Bessel functions of its index`` () =
    let controls = { plain with Vibrato = 40.0<cent>; VibratoRate = 5.0<Hz> }
    let samples = samplesOf A3 controls
    let tone = hertzOf A3
    let index = indexOf tone controls
    let at hertz = amplitudeAt hertz 24000 48000 samples
    let level = controls.Level
    Assert.InRange(at tone, level * abs (bessel 0 index) * 0.97, level * abs (bessel 0 index) * 1.03)
    Assert.InRange(at (tone + 5.0), level * abs (bessel 1 index) * 0.97, level * abs (bessel 1 index) * 1.03)
    Assert.InRange(at (tone - 5.0), level * abs (bessel 1 index) * 0.97, level * abs (bessel 1 index) * 1.03)

/// <summary>
/// Checks that the bell partials sit at their ratios with their shares, and nothing at the whole multiples (the stretch is not whole cycles of the bell partials, so a leak of a fiftieth of the level is allowed): at the strike the partial at 2.76 times the note is the bell's loudness and the one at 5.4 times is six tenths of it.
/// </summary>
[<Fact>]
let ``the bell partials are at their ratios and shares`` () =
    let controls = { plain with Bell = 0.5; BellDecay = 100.0<s> }
    let samples = samplesOf A3 controls
    let tone = hertzOf A3
    let at ratio = amplitudeAt (ratio * tone) 480 9600 samples
    Assert.InRange(at 2.76 / controls.Level, 0.5 * 0.97, 0.5 * 1.03)
    Assert.InRange(at 5.40 / controls.Level, 0.3 * 0.97, 0.3 * 1.03)
    Assert.InRange(at 8.93 / controls.Level, 0.18 * 0.97, 0.18 * 1.03)
    Assert.True(at 2.0 < 0.02 * controls.Level)
    Assert.True(at 3.0 < 0.02 * controls.Level)

/// <summary>
/// Checks that the bell partials die: the share of the sound at their ratios late in the note is under a twentieth of the share at the strike while the sine stays.
/// </summary>
[<Fact>]
let ``the bell partials fade and the sine stays`` () =
    let controls = { plain with Bell = 0.8; BellDecay = 0.5<s> }
    let samples = samplesOf A3 controls
    let tone = hertzOf A3
    Assert.True(amplitudeAt (2.76 * tone) 480 4800 samples > 0.5 * controls.Bell * controls.Level)
    Assert.True(amplitudeAt (2.76 * tone) 48000 24000 samples < 1e-3 * controls.Level)
    Assert.InRange(amplitudeAt tone 48000 24000 samples, controls.Level * 0.99, controls.Level * 1.01)

/// <summary>
/// Checks that the sound is held and then fades: the root mean square of the held sine is steady and a second after the release nothing is left.
/// </summary>
[<Fact>]
let ``the sine is held until the release`` () =
    let sound = CrystalAdd.at C4 plain
    let samples = NoteRender.held 1.0 2.5 sound
    Assert.InRange(rms 24000 12000 samples, plain.Level / sqrt 2.0 * 0.98, plain.Level / sqrt 2.0 * 1.02)
    Assert.True(samples |> Array.skip (48000 + 24000) |> Array.map abs |> Array.max <= 1e-6)

/// <summary>
/// Checks that the level scales every sample exactly, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C4 { Lead.crystal with Level = 0.05 }
    let whole = samplesOf C4 { Lead.crystal with Level = 0.1 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = CrystalAdd.at C4 Lead.crystal |> NoteRender.samples None 1.0
    let other = CrystalAdd.at C4 Lead.crystal |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
