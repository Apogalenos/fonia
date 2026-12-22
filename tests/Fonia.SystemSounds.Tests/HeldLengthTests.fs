module Fonia.SystemSounds.Tests.HeldLengthTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Tests
open Fonia.SystemSounds.Tests.SetMeasures

/// <summary>
/// The milliseconds a sound may be played beyond its measured length: 650 for a designed sound, and 1600 for a recreated one, whose reverberation falls for longer below the measure.
/// </summary>
/// <param name="sound">The sound.</param>
/// <returns>The margin.</returns>
let private marginMilliseconds sound =
    match Sound.origin sound with
    | Origin.Lasting _ -> 1600.0
    | Origin.Lifted _
    | Origin.Oscillator _ -> 650.0

/// <summary>
/// The frames a sound is played for at the rate of the set, with the settings Audio.play has.
/// </summary>
/// <param name="sound">The sound.</param>
/// <returns>The frames the player wants played.</returns>
let private framesPlayed sound =
    match Playing.preparedSound PlaySettings.standard sound rate with
    | Ok(_, length) -> length
    | Error fault -> failwith $"%A{fault}"

/// <summary>
/// Checks that no sound is played for more than the measured length of the rule of length and a stated margin, so that none is held for seconds; that none is cut is the next test.
/// </summary>
/// <remarks>
/// The measure of the length reads down to minus fifty decibels and the player plays to minus eighty of the sound's own level, so the longest ring-out (an echo of a feedback of 0.4, a hall) is a little over half a second longer than the measure; the dearest of the sixteen is 616 milliseconds over.
/// </remarks>
[<Fact>]
let ``no sound is played for more than its measured length and its margin`` () =
    for name, sound in SystemSound.all do
        let measured = (RenderSound.samples rate 8.0 sound |> Array.map float |> lengthMilliseconds |> Option.get)
        let played = float (framesPlayed sound) / float rate * 1000.0
        Assert.True(played <= measured + marginMilliseconds sound, $"{name} is played for {played} ms and measures {measured} ms")

/// <summary>
/// Checks that the length of every sound is known from the sound as a value, so that none is held for two seconds as a held note is.
/// </summary>
[<Fact>]
let ``every sound lasts and none holds`` () =
    for name, sound in SystemSound.all do
        match Sound.length sound with
        | SoundLength.Lasts seconds -> Assert.True(seconds > 0.0<s>, $"{name} lasts {seconds} s")
        | SoundLength.Holds -> Assert.Fail $"{name} holds"

/// <summary>
/// Checks that after the frames a sound is played for, the sound is silent to the floor of the rule of the end, so that the end of the playing cuts nothing that is heard.
/// </summary>
[<Fact>]
let ``every sound is silent after the frames it is played for`` () =
    for name, sound in SystemSound.all do
        let seconds = float (framesPlayed sound) / float rate
        let found = RenderSound.samples rate 8.0 sound |> Array.map float |> peakAfter seconds
        Assert.True(found <= 0.0001, $"{name} still sounds at {found} after {seconds} s")

/// <summary>
/// Checks that a note that is held is played as before: two seconds, its release and a quarter of a second, whether it has no envelope or a pad's.
/// </summary>
[<Fact>]
let ``a held note is played for two seconds, its release and a quarter of a second`` () =
    let expected release = int (ceil ((2.0 + release + 0.25) * float rate))

    Assert.Equal(expected (Score.defaultRelease / 1.0<s>), framesPlayed (Synth.sawNote A4))
    Assert.Equal(expected 1.0, framesPlayed (Synth.sawNote A4 |> Synth.envelope Envelope.pad))
    Assert.Equal(expected 0.05, framesPlayed (Synth.sawNote A4 |> Synth.envelope { Envelope.pluck with Sustain = 0.4 }))
