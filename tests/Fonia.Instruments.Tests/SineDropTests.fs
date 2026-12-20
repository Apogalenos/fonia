module Fonia.Instruments.Tests.SineDropTests

open System
open Xunit
open Fonia
open Fonia.Music
open Fonia.Instruments
open Fonia.Instruments.Tests.Measures
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The samples of a sine-drop struck at a note and left alone.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <returns>Three seconds of samples in double precision.</returns>
let private samplesOf note controls =
    SineDrop.at note controls |> NoteRender.dying 3.0

/// <summary>
/// The frequency of the falling sine at a time: the note raised by the fall, falling straight in hertz to the note over the drop, and then the note.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The hertz.</returns>
let private frequencyAt note controls time =
    let tone = hertzOf note
    let start = tone * Math.Pow(2.0, controls.Fall / 1.0<cent> / 1200.0)
    let drop = controls.Drop / 1.0<s>

    match time < drop with
    | true -> start + (tone - start) * time / drop
    | false -> tone

/// <summary>
/// The amplitude envelope at a time: straight up to one over the attack, straight down to nothing over the decay, nothing after.
/// </summary>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The factor from nothing to one.</returns>
let private envelopeAt { SineDrop.Attack = attack; Decay = decay } time =

    let attackSeconds = attack / 1.0<s>
    let decaySeconds = decay / 1.0<s>

    match time < attackSeconds, time < attackSeconds + decaySeconds with
    | true, _ -> time / attackSeconds
    | false, true -> 1.0 - (time - attackSeconds) / decaySeconds
    | false, false -> 0.0

/// <summary>
/// The short high sine of the snap at a time, before the envelope: five times the note, falling straight to nothing in fifteen milliseconds, times the snap.
/// </summary>
/// <param name="note">The note.</param>
/// <param name="controls">The controls.</param>
/// <param name="time">The seconds from the strike.</param>
/// <returns>The value.</returns>
let private snapAt note controls time =
    controls.Snap * max 0.0 (1.0 - time / 0.015) * sin (2.0 * Math.PI * 5.0 * hertzOf note * time)

/// <summary>
/// The closed form of a sine-drop at the rate of the library, by hand. The engine's oscillator advances its phase by the frequency of each sample after the sample is made, so the phase of sample n is two pi times the sum, over the samples before it, of their frequencies over the rate.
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
        controls.Level * envelopeAt controls time * (sin phases[index] + snapAt note controls time))

let private examples =
    [ Bass.sampler
      Machine.click
      Machine.gated
      { Machine.boom with Fall = 0.0<cent>; Level = 0.5 }
      { Machine.blip with Snap = 1.0; Level = 0.25 } ]

let private notes = [ C1; C2; G3; C4; C6 ]

/// <summary>
/// Checks that the rendered note is the closed form of its remarks, at five notes and five sets of controls, to a thousandth of its level.
/// </summary>
[<Fact>]
let ``the sound is the closed form of its tone`` () =
    for controls in examples do
        for note in notes do
            let found = samplesOf note controls
            let expected = expectedSamples note controls (Array.length found)
            let worst = largestDifference expected found
            Assert.True(worst <= 1e-3 * controls.Level, $"{controls} at {note} differs by {worst}")

/// <summary>
/// Checks that the sound is silent after the attack and the decay, and that nothing is played before it starts.
/// </summary>
[<Fact>]
let ``the sound is silent after its attack and decay`` () =
    for controls in examples do
        let found = samplesOf C2 controls
        let ends = int (float NoteRender.rate * ((controls.Attack + controls.Decay) / 1.0<s>)) + 480
        Assert.True(Array.length found > ends)
        Assert.True((Array.skip ends found |> Array.map abs |> Array.max) <= 1e-6)

/// <summary>
/// Checks that doubling the level doubles every sample exactly.
/// </summary>
[<Fact>]
let ``the level scales every sample exactly`` () =
    let half = { Machine.sine with Level = 0.125 }
    let whole = { Machine.sine with Level = 0.25 }
    let low = samplesOf C2 half
    let high = samplesOf C2 whole
    Assert.Equal<float[]>(Array.map (fun sample -> sample * 2.0) low, high)

/// <summary>
/// Checks that the fall moves the pitch of the start: in the first twenty milliseconds the closed form completes 1.31 cycles with no fall and 4.58 with a fall of 2400 cents, so the rising zero crossings are one and four.
/// </summary>
[<Fact>]
let ``a larger fall begins on a higher pitch and settles on the note`` () =
    let settled controls = periodHertz (hertzOf C2) 24000 4800 (samplesOf C2 controls)
    let flat = { Machine.sine with Fall = 0.0<cent>; Decay = 1.0<s> }
    let fallen = { Machine.sine with Fall = 2400.0<cent>; Decay = 1.0<s> }
    Assert.True(abs (centsFrom (hertzOf C2) (settled flat)) < 1.0)
    Assert.True(abs (centsFrom (hertzOf C2) (settled fallen)) < 1.0)
    let crossings controls =
        samplesOf C2 controls
        |> Array.take 960
        |> Array.filter (fun sample -> abs sample > 1e-9)
        |> Array.pairwise
        |> Array.filter (fun (before, after) -> before < 0.0 && after > 0.0)
        |> Array.length

    Assert.Equal(1, crossings flat)
    Assert.Equal(4, crossings fallen)

/// <summary>
/// Checks that the decay moves the loudness late in the note: a decay one and a half times as long is louder half way through the shorter.
/// </summary>
[<Fact>]
let ``a longer decay is louder late in the note`` () =
    let shorter = { Machine.sine with Decay = 0.4<s> }
    let longer = { Machine.sine with Decay = 0.6<s> }
    let late controls = samplesOf C2 controls |> Array.skip 14400 |> Array.take 4800 |> rms 0 4800
    Assert.True(late longer >= 1.4 * late shorter)

/// <summary>
/// Checks that the snap is exactly the difference between the sound with it and without it: the short high sine under the envelope while it falls, and nothing from fifteen milliseconds on.
/// </summary>
[<Fact>]
let ``the snap adds the high sine at the start and nothing later`` () =
    let plain = { Machine.sine with Snap = 0.0; Fall = 0.0<cent>; Level = 0.3 }
    let snapped = { plain with Snap = 0.6 }
    let difference = Array.map2 (-) (samplesOf C2 snapped) (samplesOf C2 plain)

    let expected =
        Array.init 720 (fun index ->
            let time = float index / float NoteRender.rate
            snapped.Level * envelopeAt snapped time * snapAt C2 snapped time)

    Assert.True(largestDifference expected (Array.truncate 720 difference) <= 1e-3 * snapped.Level)
    Assert.True(difference |> Array.skip 800 |> Array.map abs |> Array.max <= 1e-6)

/// <summary>
/// Checks that the same controls give the same bits twice.
/// </summary>
[<Fact>]
let ``the same controls give the same bits`` () =
    let one = SineDrop.at A1 Machine.click |> NoteRender.samples None 1.0
    let other = SineDrop.at A1 Machine.click |> NoteRender.samples None 1.0
    Assert.Equal<float32[]>(one, other)
