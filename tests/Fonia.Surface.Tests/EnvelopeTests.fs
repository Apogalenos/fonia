module Fonia.Surface.Tests.EnvelopeTests

open Xunit
open Fonia
open Fonia.Patch
open Fonia.Surface.Tests.Support

let private pitch = Fonia.Synth.Synth.parameter "pitch" Frequency 440.0

/// <summary>
/// The segments the older functions write for an attack, a decay and a sustain, by hand.
/// </summary>
/// <param name="attack">The attack in seconds.</param>
/// <param name="decay">The decay in seconds.</param>
/// <param name="sustain">The sustain level.</param>
/// <returns>The two segments.</returns>
let private segments attack decay sustain =
    [ Fonia.Synth.Synth.straight 0.0 attack 0.0 1.0
      Fonia.Synth.Synth.straight attack (attack + decay) 1.0 sustain ]

/// <summary>
/// Checks that the pad and the pluck have the values the documentation gives.
/// </summary>
[<Fact>]
let ``the named envelopes have the values the documentation gives`` () =
    same (0.8<s>, 0.3<s>, 0.8) (Envelope.pad.Attack, Envelope.pad.Decay, Envelope.pad.Sustain)
    same (0.005<s>, 0.15<s>, 0.0) (Envelope.pluck.Attack, Envelope.pluck.Decay, Envelope.pluck.Sustain)

/// <summary>
/// Checks that an envelope is the older envelope over the two segments of its attack and decay.
/// </summary>
[<Fact>]
let ``an envelope compiles to the older envelope over two straight segments`` () =
    let expected = Fonia.Synth.Synth.sawAt pitch |> Fonia.Synth.Synth.envelope (segments 0.8 0.3 0.8)
    sameCompiled expected (Synth.saw Port.pitch |> Synth.envelope Envelope.pad |> Sound.toPatch)

/// <summary>
/// Checks that the approved copies of the settings change the values asked for.
/// </summary>
[<Fact>]
let ``a copy of an envelope with a value changed compiles with that value`` () =
    let expected = Fonia.Synth.Synth.sineAt pitch |> Fonia.Synth.Synth.envelope (segments 0.005 0.22 0.0)
    let sound = Synth.sine Port.pitch |> Synth.envelope { Envelope.pluck with Decay = 0.22<s> }
    sameCompiled expected (Sound.toPatch sound)

    let slow = Fonia.Synth.Synth.sawAt pitch |> Fonia.Synth.Synth.envelope (segments 1.4 0.3 0.8)
    sameCompiled slow (Synth.saw Port.pitch |> Synth.envelope { Envelope.pad with Attack = 1.4<s> } |> Sound.toPatch)

/// <summary>
/// Checks that the release changes nothing in the patch and is read as data.
/// </summary>
[<Fact>]
let ``the release is carried as data and changes nothing in the patch`` () =
    let quick = Synth.saw Port.pitch |> Synth.envelope { Envelope.pad with Release = 0.1<s> }
    let slow = Synth.saw Port.pitch |> Synth.envelope { Envelope.pad with Release = 3.0<s> }
    same (Sound.toPatch quick |> Result.map PatchHash.encode) (Sound.toPatch slow |> Result.map PatchHash.encode)
    same (Some 0.1<s>) (Sound.release quick)
    same (Some 3.0<s>) (Sound.release slow)
    same None (Sound.release (Synth.saw Port.pitch))

/// <summary>
/// Checks that the last envelope's release is the sound's release.
/// </summary>
[<Fact>]
let ``the release of a sound is the release of its last envelope`` () =
    let sound =
        Synth.saw Port.pitch
        |> Synth.envelope { Envelope.pad with Release = 0.1<s> }
        |> Synth.envelope { Envelope.pluck with Release = 0.7<s> }

    same (Some 0.7<s>) (Sound.release sound)

/// <summary>
/// Checks that the engine's release policy can express a release written in seconds.
/// </summary>
[<Fact>]
let ``the engine's release policy takes the release in seconds`` () =
    match Fonia.Primitives.SampleRate.create 48000 with
    | Error fault -> Assert.Fail $"rate refused: %A{fault}"
    | Ok rate -> same true (Result.isOk (Fonia.Engine.ReleasePolicy.fadeOutSeconds rate (float Envelope.pad.Release)))

/// <summary>
/// Checks the examples of the envelope functions.
/// </summary>
[<Fact>]
let ``the examples of the envelope functions run`` () =
    let sound = Synth.saw Port.pitch |> Synth.envelope Envelope.pad
    let release = sound |> Sound.release
    let segments = Envelope.pad |> Envelope.segments
    same true (Result.isOk (Sound.toPatch sound))
    same (Some 1.0<s>) release
    same 2 (List.length segments)
