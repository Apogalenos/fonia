[<Xunit.Collection("allocation")>]
module Fonia.Render.Tests.FlowStepAllocationTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.CallAllocationSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Tests.Allocation

let private movingFlow =
    Fonia.Flow.Flow.add
        (Fonia.Flow.Flow.between (Fonia.Flow.Units.hertz 220.0) (Fonia.Flow.Units.hertz 880.0) (Fonia.Flow.Units.seconds 0.1) Fonia.Flow.Ease.smooth)
        (Fonia.Flow.Flow.scale (Fonia.Flow.Units.hertz 12.0) (Fonia.Flow.Flow.sine (Fonia.Flow.Units.hertz 5.0)))

let private flowPatch = Patch.flow (Fonia.Flow.Flow.expression movingFlow)

let private lengths = [ 1; 127; 128; 129; 400; 4096 ]

/// <summary>
/// The bytes one call allocates and its first output.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="workspace">The workspace.</param>
/// <param name="state">The state before.</param>
/// <param name="length">The samples of the call.</param>
/// <returns>The bytes allocated by the second of two identical calls, and the block of the first output.</returns>
let private measured plan workspace state length =
    let first = Array.zeroCreate length
    let second = Array.zeroCreate length

    let bytes =
        bytesOf (fun () ->
            GC.KeepAlive(Stepping.run plan workspace state (Span<float32>(first)) (Span<float32>(second))))

    bytes, first

/// <summary>
/// A flow allocates nothing of its own in a call: a patch of a moving flow allocates exactly what a patch of a constant does, at every length around the inner block's cap and for a call of many inner blocks, and the flow does render, so that the figure is not that of a step that did nothing.
/// </summary>
/// <remarks>
/// The figure counts every allocation of the code. The project sets TieredCompilation to false so that no object is kept on the stack by the optimiser's profile-guided escape analysis (PITFALLS T-022). The test proves that the code allocates exactly what is counted when nothing is elided; under the default tiering the optimiser may keep some of these objects on the stack, so the engine then allocates the same or less, never more.
/// </remarks>
[<Fact>]
let ``a flow patch allocates exactly what a constant patch does`` () =
    let flowPlan = planOfPatch flowPatch
    let constantPlan = planOfPatch (Patch.constant 0.5f)
    let flowWorkspace = workspaceOf flowPlan
    let constantWorkspace = workspaceOf constantPlan
    let flowState = initialOf flowPlan
    let constantState = initialOf constantPlan

    let differences =
        [ for length in lengths do
              let flowBytes, rendered = measured flowPlan flowWorkspace flowState length
              let constantBytes, _ = measured constantPlan constantWorkspace constantState length

              if flowBytes <> constantBytes then
                  yield $"a call of {length}: {flowBytes} bytes over a flow, {constantBytes} over a constant"

              if not (Array.exists (fun sample -> sample <> 0.0f) rendered) then
                  yield $"a call of {length}: the flow rendered nothing" ]

    same [] differences

/// <summary>
/// A driven saw fed by a moving flow allocates exactly what the driven saw fed by a constant does, at the same lengths: the flow's values are written into a slot of the workspace and read in place; the saw's first sample is zero, so a call of one sample is not asked to be heard.
/// </summary>
/// <remarks>
/// The figure counts every allocation of the code; see the remarks of the test above.
/// </remarks>
[<Fact>]
let ``a flow feeding a driven saw allocates exactly what a constant feeding it does`` () =
    let driven = Patch.saw (NodeKey.named "saw") Tuning.Driven
    let flowPlan = planOfPatch (Operators.sequence flowPatch driven)
    let constantPlan = planOfPatch (Operators.sequence (Patch.constant 440.0f) driven)
    let flowWorkspace = workspaceOf flowPlan
    let constantWorkspace = workspaceOf constantPlan
    let flowState = initialOf flowPlan
    let constantState = initialOf constantPlan

    let differences =
        [ for length in lengths do
              let flowBytes, rendered = measured flowPlan flowWorkspace flowState length
              let constantBytes, _ = measured constantPlan constantWorkspace constantState length

              if flowBytes <> constantBytes then
                  yield $"a call of {length}: {flowBytes} bytes over a flow, {constantBytes} over a constant"

              if length > 1 && not (Array.exists (fun sample -> sample <> 0.0f) rendered) then
                  yield $"a call of {length}: the saw rendered nothing" ]

    same [] differences

/// <summary>
/// Allocation does not grow with the number of inner blocks: a call of 4096 allocates what a call of 128 does plus what the longer output block costs, which is none, for a flow patch.
/// </summary>
/// <remarks>
/// The call allocates one state and one result however many inner blocks it is cut into (`StepAllocationTests`); a flow adds nothing to that, so the two calls allocate the same.
/// </remarks>
[<Fact>]
let ``a flow patch allocates the same in a long call as in a short one`` () =
    let plan = planOfPatch flowPatch
    let workspace = workspaceOf plan
    let state = initialOf plan
    let shortBytes, _ = measured plan workspace state 128
    let longBytes, _ = measured plan workspace state 4096
    same shortBytes longBytes
