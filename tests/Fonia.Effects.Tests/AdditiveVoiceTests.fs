module Fonia.Effects.Tests.AdditiveVoiceTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Effects
open Fonia.Synth
open Fonia.Effects.Tests.StoredHashTests

/// <summary>
/// The factor a detune of cents scales a frequency by.
/// </summary>
/// <param name="cents">The detune in cents.</param>
/// <returns>The ratio.</returns>
let private detuneRatio cents = 2.0 ** (cents / 1200.0)

let private warmBass =
    let sub = Synth.sine (Synth.hertz 27.5) |> Synth.gain 0.5
    let saw = Synth.additiveSaw (Synth.hertz 55.0) |> Synth.gain 0.3
    let detuned = Synth.additiveSaw (Synth.hertz (55.0 * detuneRatio 6.0)) |> Synth.gain 0.3

    (saw |> Synth.mix detuned)
    |> Synth.mix sub
    |> Synth.gain 1.6
    |> Distortion.shape HyperbolicTangentCurve
    |> Filter.lowPass (Synth.hertz 900.0) 1.0
    |> Synth.envelope [ Synth.exponential 0.0 0.4 1.0 -3.0 ]
    |> Reverberation.schroeder (Reverberation.settingsOfDecay 0.6)

/// <summary>
/// The warm saw bass renders through the engine as a non-silent voice whose level stays finite, the whole first-batch
/// chain in one patch of the older vocabulary. The engine does not normalise, so the peak is a level and not a promise
/// of headroom.
/// </summary>
[<Fact>]
let ``the warm saw bass chain renders a healthy voice`` () =
    let samples = renderedIn 48000L 1000 warmBass
    let peak = samples |> Array.fold (fun held sample -> max held (abs sample)) 0.0f
    Assert.True((peak > 0.01f), "the voice is silent")
    Assert.True((peak < 16.0f), $"the voice ran away to {peak}")
