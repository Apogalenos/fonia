[<Xunit.Collection("allocation")>]
module Fonia.Render.Tests.DelayCallAllocationTests

open Xunit
open Fonia.Patch
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Render.Tests.EffectSupport
open Fonia.Render.Tests.CallAllocationSupport
open Fonia.Tests.Allocation

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A call over a voice with delay lines allocates its result, the record of its state, the array of its cells and of its rings, and for each ring what the ring of a call is counted to need once, whatever the number of inner blocks.
/// </summary>
/// <remarks>
/// The figure is counted from the source, by the formula of `CallAllocationSupport`, for a voice with one delay line (delays of 200, 3, 1, 130 and 1000 samples, whose inner block is the delay or 128), for two delay lines, at call lengths around each inner block and each block of a ring (1, 3, 127, 128, 129, 384, 389 and 4096), from the first state and from the states after one and two calls, so that rings with a tail, with kept blocks and with dropped ones are met. The project sets TieredCompilation to false (PITFALLS T-022).
/// </remarks>
[<Fact>]
let ``a call over a voice with delay lines allocates what the formula counts for any number of inner blocks`` () =
    let voices =
        [ "feedback delay of 200", echoOf "echo" 200 0.5f (sineOf "f" 440.0)
          "feedback delay of 3", echoOf "echo" 3 0.5f (sineOf "f" 440.0)
          "feedback delay of 1", echoOf "echo" 1 0.75f (sineOf "f" 440.0)
          "a delay of 130", delayedSine "d" 130
          "two delays", Operators.sequence (Operators.alongside (delayedSine "a" 5) (delayedSine "b" 130)) Patch.add
          "a delay of 1000", delayedSine "long" 1000 ]

    let differences =
        [ for name, patch in voices do
              yield! differencesOf name 0 (planOfPatch patch) [ 1; 3; 127; 128; 129; 384; 389; 4096 ] ]

    same [] differences
