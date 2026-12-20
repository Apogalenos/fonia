[<Xunit.Collection("allocation")>]
module Fonia.Engine.Tests.ReverberationCallAllocationTests

open System
open Xunit
open Fonia.Tests.Allocation
open Fonia.Effects
open Fonia.Patch
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Render.Tests.CallAllocationSupport

/// <summary>
/// A call over a voice with a reverberation, which has six delay lines and an inner block of 82 samples, allocates what the formula of `CallAllocationSupport` counts, whatever the number of inner blocks the call is cut into.
/// </summary>
/// <remarks>
/// The figure is counted from the source: the result, the record of the state, the array of its cells and of its six rings, and for each ring the blocks, the references, the tail and the two records of the ring of a call. The calls are of 1, 81, 82, 83, 164, 165, 512 and 4096 samples, from the first state and from the states after one and two calls, so that every ring is met with a tail, with kept blocks and with dropped ones. The project sets TieredCompilation to false (PITFALLS T-022).
/// </remarks>
[<Fact>]
let ``a call over a voice with a reverberation allocates what the formula counts for any number of inner blocks`` () =
    let plan = planOfPatch (sineOf "s" 440.0 |> Reverberation.schroeder (Reverberation.settingsOfDecay 2.0))

    Assert.Equal(6, List.length (Plan.rings plan))
    Assert.Equal(82, Plan.innerBlockCap plan)

    let differences = differencesOf "reverberation" 0 plan [ 1; 81; 82; 83; 164; 165; 512; 4096 ]

    Assert.True(List.isEmpty differences, String.concat "\n" differences)
