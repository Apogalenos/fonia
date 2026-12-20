module Fonia.Surface.Tests.LevelTests

open Xunit
open Fonia
open Fonia.Patch
open Fonia.Surface.Tests.Support

let private pitch = Fonia.Synth.Synth.parameter "pitch" Frequency 440.0

/// <summary>
/// Checks that a level is the older gain.
/// </summary>
[<Fact>]
let ``a level compiles to the older gain`` () =
    sameCompiled (Fonia.Synth.Synth.sawAt pitch |> Fonia.Synth.Synth.gain 0.2) (Synth.saw Port.pitch |> Synth.level 0.2 |> Sound.toPatch)

/// <summary>
/// Checks the example of level.
/// </summary>
[<Fact>]
let ``the example of level runs`` () =
    let sound = Synth.saw Port.pitch |> Synth.level 0.2
    same true (Result.isOk (Sound.toPatch sound))
