module Fonia.Surface.Tests.LiftTests

open Xunit
open Fonia
open Fonia.Patch
open Fonia.Surface.Tests.Support

/// <summary>
/// Checks that lifting a patch of the older vocabulary and compiling it gives the same patch.
/// </summary>
[<Fact>]
let ``lifting a patch of the older vocabulary and compiling it returns the same patch`` () =
    let older =
        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 220.0)
        |> Fonia.Synth.Synth.gain 0.5
        |> Fonia.Effects.Echo.echo 0.25 0.4

    sameCompiled older (older |> Sound.ofPatch |> Sound.toPatch)

/// <summary>
/// Checks that the stages of the surface follow a lifted patch.
/// </summary>
[<Fact>]
let ``a stage of the surface follows a lifted patch`` () =
    let older = Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 220.0)
    let expected = older |> Fonia.Effects.Filter.lowPass (Fonia.Synth.Synth.hertz 1600.0) 0.7
    sameCompiled expected (older |> Sound.ofPatch |> Filter.lowPassAt 1600.0<Hz> (Q 0.7) |> Sound.toPatch)

/// <summary>
/// Checks the examples of the readers and of the lift.
/// </summary>
[<Fact>]
let ``the examples of the sound functions run`` () =
    let started = Origin.Oscillator(Waveform.Saw, Source.Held 440.0<Hz>) |> Sound.starting
    let followed = Synth.sawAt 440.0<Hz> |> Sound.followedBy (Stage.Detuned [ 8.0<cent> ])
    let origin = Synth.sawAt 440.0<Hz> |> Sound.origin
    let stages = Synth.sawAt 440.0<Hz> |> Sound.stages
    let lifted = Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 220.0) |> Sound.ofPatch
    let patch = Synth.sawAt 440.0<Hz> |> Sound.toPatch

    same (Origin.Oscillator(Waveform.Saw, Source.Held 440.0<Hz>)) (Sound.origin started)
    same [ Stage.Detuned [ 8.0<cent> ] ] (Sound.stages followed)
    same (Origin.Oscillator(Waveform.Saw, Source.Held 440.0<Hz>)) origin
    same [] stages
    same true (Result.isOk patch)
    same true (Result.isOk (Sound.toPatch lifted))
