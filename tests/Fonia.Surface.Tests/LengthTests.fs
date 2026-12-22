module Fonia.Surface.Tests.LengthTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Surface.Tests.Support

/// <summary>
/// Fails unless a length is one that lasts the seconds stated, to a nanosecond.
/// </summary>
/// <param name="expected">The seconds worked out by hand.</param>
/// <param name="actual">The length of the sound.</param>
let private lasts expected actual =
    match actual with
    | SoundLength.Lasts seconds -> Assert.InRange(seconds / 1.0<s>, expected - 1e-9, expected + 1e-9)
    | SoundLength.Holds -> Assert.Fail $"expected a length of {expected} seconds but the sound holds"

let private pluck = { Envelope.pluck with Attack = 0.005<s>; Decay = 0.15<s> }

/// <summary>
/// Checks that a pluck lasts as long as its attack and its decay.
/// </summary>
[<Fact>]
let ``a pluck lasts its attack and its decay`` () =
    Synth.sawNote A4 |> Synth.envelope pluck |> Sound.length |> lasts 0.155

/// <summary>
/// Checks that a detune and a level add nothing to the end.
/// </summary>
[<Fact>]
let ``a level and a detune do not change the length`` () =
    Synth.triangleNote A4
    |> Synth.detune [ 0.0<cent>; 700.0<cent> ]
    |> Synth.envelope { pluck with Attack = 0.01<s>; Decay = 0.09<s> }
    |> Synth.level 0.3
    |> Sound.length
    |> lasts 0.1

/// <summary>
/// Checks that a low-pass filter adds the time its resonance takes to fall to the floor, which for a pair of poles of a quality and a corner is the natural logarithm of ten thousand, times the quality, over pi times the corner.
/// </summary>
[<Fact>]
let ``a low-pass filter adds the ring of its poles and a steered one holds`` () =
    Synth.triangleNote A4
    |> Synth.envelope { pluck with Attack = 0.01<s>; Decay = 0.09<s> }
    |> Filter.lowPassAt 2000.0<Hz> (Q 0.7)
    |> Sound.length
    |> lasts (0.1 + System.Math.Log 10000.0 * 0.7 / (System.Math.PI * 2000.0))

    same SoundLength.Holds (Synth.saw Port.pitch |> Synth.envelope pluck |> Filter.lowPass Port.cutoff (Q 0.7) |> Sound.length)

/// <summary>
/// Checks that an echo of a feedback of one half rings on for fourteen repeats, the first whose level of one half to the fourteenth is under the floor of a ten-thousandth, and the thirteenth is not.
/// </summary>
[<Fact>]
let ``an echo adds the repeats down to the floor`` () =
    Synth.sawNote A4
    |> Synth.envelope pluck
    |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.1<s>; Feedback = 0.5 }
    |> Sound.length
    |> lasts (0.155 + 14.0 * 0.1)

    Synth.sawNote A4
    |> Synth.envelope pluck
    |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.1<s>; Feedback = 0.1 }
    |> Sound.length
    |> lasts (0.155 + 4.0 * 0.1)

/// <summary>
/// Checks that an echo that feeds nothing back adds nothing, and one that feeds back everything or more never ends.
/// </summary>
[<Fact>]
let ``an echo with no feedback adds nothing and one with full feedback holds`` () =
    Synth.sawNote A4 |> Synth.envelope pluck |> Delay.echo { Delay.slapback with Feedback = 0.0 } |> Sound.length |> lasts 0.155
    same SoundLength.Holds (Synth.sawNote A4 |> Synth.envelope pluck |> Delay.echo { Delay.slapback with Feedback = 1.0 } |> Sound.length)

/// <summary>
/// Checks that a hall rings on for its decay, which falls sixty decibels, taken to eighty decibels, and a stated lead for its delay lines.
/// </summary>
[<Fact>]
let ``a hall adds its decay to the floor`` () =
    Synth.sawNote A4
    |> Synth.envelope pluck
    |> Reverb.hall { Reverb.small with Decay = 0.6<s> }
    |> Sound.length
    |> lasts (0.155 + 0.6 * 80.0 / 60.0 + 0.1)

/// <summary>
/// Checks that a sound that is held, or whose end is not known from the sound alone, holds.
/// </summary>
[<Fact>]
let ``a held saw, a pad, a sustained pluck and a lifted patch hold`` () =
    same SoundLength.Holds (Synth.sawNote A4 |> Sound.length)
    same SoundLength.Holds (Synth.sawNote A4 |> Synth.envelope Envelope.pad |> Sound.length)
    same SoundLength.Holds (Synth.sawNote A4 |> Synth.envelope { pluck with Sustain = 0.3 } |> Sound.length)
    same SoundLength.Holds (Synth.sawNote A4 |> Synth.envelope pluck |> Delay.echo { Delay.dotted with Feedback = 0.4 } |> Sound.length)
    same SoundLength.Holds (Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 220.0) |> Sound.ofPatch |> Sound.length)

/// <summary>
/// Checks that a patch that says how long it lasts gives that length, that a level keeps it and that an echo adds its repeats.
/// </summary>
[<Fact>]
let ``a patch that says how long it lasts has that length`` () =
    let sound = Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 220.0) |> Sound.lasting 0.4<s>
    same (SoundLength.Lasts 0.4<s>) (Sound.length sound)
    same (SoundLength.Lasts 0.4<s>) (sound |> Synth.level 0.5 |> Sound.length)

    match sound |> Delay.echo { Delay.slapback with Feedback = 0.1 } |> Sound.length with
    | SoundLength.Lasts seconds -> Assert.Equal(0.4 + 4.0 * 0.12, seconds / 1.0<s>, 9)
    | SoundLength.Holds -> Assert.Fail "the echo of a sound that ends holds"

/// <summary>
/// Checks that the earlier of two envelopes that end ends the sound, and that an envelope that ends after an echo cuts the echo off.
/// </summary>
[<Fact>]
let ``the first end among the envelopes is the end, and an envelope cuts what is before it`` () =
    Synth.sawNote A4
    |> Synth.envelope pluck
    |> Synth.envelope { pluck with Attack = 0.01<s>; Decay = 0.04<s> }
    |> Sound.length
    |> lasts 0.05

    Synth.sawNote A4
    |> Delay.echo { Delay.slapback with Time = Interval.Seconds 0.1<s>; Feedback = 0.5 }
    |> Synth.envelope pluck
    |> Sound.length
    |> lasts 0.155

    Synth.sawNote A4
    |> Synth.envelope pluck
    |> Synth.envelope { Envelope.pad with Sustain = 0.5 }
    |> Sound.length
    |> lasts 0.155
