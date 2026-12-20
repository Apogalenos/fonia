module Fonia.Instruments.Tests.Fm2Tests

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
/// <param name="order">The order, from nothing to a few.</param>
/// <param name="argument">The argument.</param>
/// <returns>The value of the function.</returns>
let private bessel order argument =
    let factorial n = [ 1..n ] |> List.fold (fun product value -> product * float value) 1.0

    [ 0..14 ]
    |> List.sumBy (fun k ->
        let sign = if k % 2 = 0 then 1.0 else -1.0
        sign * Math.Pow(argument / 2.0, float (2 * k + order)) / (factorial k * factorial (k + order)))

/// <summary>
/// The samples of a two-operator instrument struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Two seconds of samples in double precision.</returns>
let private samplesOf note controls =
    Fm2.at note controls |> NoteRender.dying 2.0

/// <summary>
/// The amplitude envelope at a time: straight up to one over the attack, straight down to the sustain over the decay, the sustain after.
/// </summary>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The factor.</returns>
let private envelopeAt { Fm2.Attack = attack; Decay = decay; Sustain = sustain } time =
    let attackSeconds = attack / 1.0<s>
    let decaySeconds = decay / 1.0<s>

    match time < attackSeconds, time < attackSeconds + decaySeconds with
    | true, _ -> time / attackSeconds
    | false, true -> 1.0 - (1.0 - sustain) * (time - attackSeconds) / decaySeconds
    | false, false -> sustain

/// <summary>
/// The modulation index at a time: straight from the index at the strike to the settled index over the sweep, then the settled index.
/// </summary>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The index in radians.</returns>
let private indexAt { Fm2.Index = index; Settled = settled; Sweep = sweep } time =
    let seconds = sweep / 1.0<s>
    index + (settled - index) * min 1.0 (time / seconds)

/// <summary>
/// The closed form of a two-operator tone at the rate of the library, by hand.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="length">The samples wanted.</param>
/// <returns>The samples by hand.</returns>
let private expectedSamples note controls length =
    let { Fm2.Level = level; Ratio = ratio } = controls
    let tone = hertzOf note

    Array.init length (fun index ->
        let time = float index / float NoteRender.rate

        level
        * envelopeAt controls time
        * sin (2.0 * Math.PI * tone * time + indexAt controls time * sin (2.0 * Math.PI * ratio * tone * time)))

/// <summary>
/// The share of a stretch's energy that is in its fast changes: the energy of the first differences over the energy, which grows with the brightness of the tone.
/// </summary>
/// <param name="start">The first sample.</param>
/// <param name="count">The samples in the stretch.</param>
/// <param name="samples">The samples.</param>
/// <returns>The ratio.</returns>
let private brightness start count samples =
    let stretch = Array.sub samples start count
    let energy = stretch |> Array.fold (fun total sample -> total + sample * sample) 0.0

    let changes =
        stretch |> Array.pairwise |> Array.fold (fun total (one, other) -> total + (other - one) ** 2.0) 0.0

    changes / energy

let private steady =
    { Key.fm with
        Ratio = 3.0
        Index = 0.2
        Settled = 0.2
        Sweep = 0.1<s>
        Attack = 0.01<s>
        Decay = 0.1<s>
        Sustain = 1.0
        Level = 0.3 }

let private examples = [ Key.fm; Pluck.spike; Bell.arc; Pad.plasma; Lead.whistle; Bass.growl ]

/// <summary>
/// Checks that the rendered note is the closed form of its tone, at four notes and six instruments, to two thousandths of its level.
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
/// Checks the first sidebands against the Bessel functions of the index: for a small index the carrier is J0, and the partials at the note times one plus the ratio and one minus the ratio, folded, are J1.
/// </summary>
[<Fact>]
let ``the sidebands are the Bessel functions of the index`` () =
    let samples = samplesOf C3 steady
    let tone = hertzOf C3
    let level = steady.Level * 1.0
    let at multiple = amplitudeAt (multiple * tone) 24000 48000 samples

    Assert.InRange(at 1.0, level * bessel 0 0.2 * 0.98, level * bessel 0 0.2 * 1.02)
    Assert.InRange(at 4.0, level * bessel 1 0.2 * 0.97, level * bessel 1 0.2 * 1.03)
    Assert.InRange(at 2.0, level * bessel 1 0.2 * 0.97, level * bessel 1 0.2 * 1.03)

/// <summary>
/// Checks that the ratio puts the sidebands where it says: a ratio of three has its first sidebands at four and, folded, at two times the note, and a ratio of seven at eight and, folded, at six, and not the other way.
/// </summary>
[<Fact>]
let ``the ratio puts the first sideband at one plus the ratio times the note`` () =
    let tone = hertzOf C3
    let three = samplesOf C3 steady
    let seven = samplesOf C3 { steady with Ratio = 7.0 }
    let at multiple samples = amplitudeAt (multiple * tone) 24000 48000 samples
    Assert.True(at 4.0 three > 20.0 * at 4.0 seven)
    Assert.True(at 8.0 seven > 20.0 * at 8.0 three)

/// <summary>
/// Checks that the index brightens the tone: a settled index of three is at least three times as bright as one of one.
/// </summary>
[<Fact>]
let ``a larger index is brighter`` () =
    let flat index = { steady with Index = index; Settled = index }
    let measured index = samplesOf C3 (flat index) |> brightness 24000 48000
    Assert.True(measured 3.0 >= 3.0 * measured 1.0)

/// <summary>
/// Checks that the sweep brings the index down over its seconds: the first tenth of a second is at least three times as bright as the stretch after it.
/// </summary>
[<Fact>]
let ``the index falls over the sweep`` () =
    let swept = { steady with Index = 4.0; Settled = 0.2; Sweep = 0.5<s> }
    let samples = samplesOf C3 swept
    Assert.True(brightness 0 4800 samples >= 3.0 * brightness 28800 4800 samples)

/// <summary>
/// Checks that a longer decay is louder late in a note that dies.
/// </summary>
[<Fact>]
let ``a longer decay is louder late in the note`` () =
    let dying decay = { steady with Sustain = 0.0; Decay = decay }
    let late controls = samplesOf C3 controls |> rms 14400 4800
    Assert.True(late (dying 0.6<s>) >= 1.4 * late (dying 0.4<s>))

/// <summary>
/// Checks the sustain: a sustain of nothing is silent after the attack and decay, and a held sustain of a half has a root mean square of a half of the level over the square root of two, within two per cent.
/// </summary>
[<Fact>]
let ``the sustain is held or the note dies`` () =
    let dying = samplesOf C3 { steady with Sustain = 0.0 }
    let held = samplesOf C3 { steady with Sustain = 0.5; Index = 0.0; Settled = 0.0 }
    Assert.True(dying |> Array.skip 6000 |> Array.map abs |> Array.max <= 1e-6)
    Assert.InRange(rms 48000 24000 held, 0.5 * steady.Level / sqrt 2.0 * 0.98, 0.5 * steady.Level / sqrt 2.0 * 1.02)

/// <summary>
/// Checks that the level scales every sample exactly, and that the same controls give the same bits.
/// </summary>
[<Fact>]
let ``the level scales exactly and the bits are the same`` () =
    let half = samplesOf C3 { Key.fm with Level = 0.125 }
    let whole = samplesOf C3 { Key.fm with Level = 0.25 }
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) half, whole)
    let one = Fm2.at C3 Key.fm |> NoteRender.samples None 1.0
    let other = Fm2.at C3 Key.fm |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
