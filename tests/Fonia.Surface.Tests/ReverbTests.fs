module Fonia.Surface.Tests.ReverbTests

open Xunit
open Fonia
open Fonia.Patch
open Fonia.Surface.Tests.Support

let private pitch = Fonia.Synth.Synth.parameter "pitch" Frequency 440.0

/// <summary>
/// Checks that the medium hall is the stored reverberation and the others only change the decay.
/// </summary>
[<Fact>]
let ``the medium hall is the stored reverberation and the others change only the decay`` () =
    same Fonia.Effects.Reverberation.storedSettings (Fonia.Effects.Reverberation.settingsOfDecay (float Reverb.medium.Decay))
    same true (Reverb.small.Decay < Reverb.medium.Decay)
    same true (Reverb.medium.Decay < Reverb.large.Decay)
    same (1.0, 1.0, 1.0) (Reverb.small.Wet, Reverb.medium.Wet, Reverb.large.Wet)

/// <summary>
/// Checks that a hall with the wet at one is the older Schroeder reverberation, for each size.
/// </summary>
[<Fact>]
let ``a hall with the wet at one is the older reverberation of its decay`` () =
    for hall in [ Reverb.small; Reverb.medium; Reverb.large ] do
        let expected =
            Fonia.Synth.Synth.sawAt pitch
            |> Fonia.Effects.Reverberation.schroeder (Fonia.Effects.Reverberation.settingsOfDecay (float hall.Decay))

        sameCompiled expected (Synth.saw Port.pitch |> Reverb.hall hall |> Sound.toPatch)

/// <summary>
/// Checks that a copy of a hall with the wet changed is blended with the dry sound by the stated rule.
/// </summary>
[<Fact>]
let ``a hall with another wet is the blend of the dry sound and the reverberation`` () =
    let wet = 0.35

    let expected =
        let effect = Fonia.Effects.Reverberation.schroeder Fonia.Effects.Reverberation.storedSettings Fonia.Patch.Patch.wire
        blend wet effect (Fonia.Synth.Synth.sawAt pitch)

    sameCompiled expected (Synth.saw Port.pitch |> Reverb.hall { Reverb.medium with Wet = wet } |> Sound.toPatch)

/// <summary>
/// Checks the examples of the reverb functions.
/// </summary>
[<Fact>]
let ``the examples of the reverb functions run`` () =
    let sound = Synth.saw Port.pitch |> Reverb.hall { Reverb.medium with Wet = 0.35 }
    same true (Result.isOk (Sound.toPatch sound))
