module Fonia.Synth.Tests.BusInputTests

open Xunit
open Fonia.Patch
open Fonia.Synth

/// <summary>
/// The maker's patch is one port of the role audio input named bus-in, whatever the caller writes.
/// </summary>
[<Fact>]
let ``the bus input is one port of the audio input role with a fixed name`` () =
    let expected = Patch.parameterPort "bus-in" AudioInput 0.0f

    Assert.Equal<string>(PatchHash.hash expected, PatchHash.hash Synth.busInput)
