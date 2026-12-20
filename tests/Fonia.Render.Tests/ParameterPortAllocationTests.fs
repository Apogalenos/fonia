[<Xunit.Collection("allocation")>]
module Fonia.Render.Tests.ParameterPortAllocationTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.RenderSupport
open Fonia.Tests.Allocation

/// <summary>
/// Lending blocks for the ports adds nothing to what a step allocates: a call over a port allocates exactly what a call over a constant does, at every length around the inner block's cap, and a call with a long call cut into inner blocks as well.
/// </summary>
/// <remarks>
/// The figure counts every allocation of the code. The project sets TieredCompilation to false so that no object is kept on the stack by the optimiser's profile-guided escape analysis (PITFALLS T-022). The test proves that the code allocates exactly what is counted when nothing is elided; under the default tiering the optimiser may keep some of these objects on the stack, so the engine then allocates the same or less, never more.
/// </remarks>
[<Fact>]
let ``lent port blocks add nothing to the allocation of a step`` () =
    let constantPlan = planOfPatch (Patch.constant 0.5f)
    let portPlan = planOfPatch (Patch.parameterPort "x" Level 0.5f)
    let constantWorkspace = workspaceOf constantPlan
    let portWorkspace = workspaceOf portPlan
    let blocks = PortBlocks.defaults 400 portPlan
    let constantState = initialOf constantPlan
    let portState = initialOf portPlan

    let differences =
        [ for length in [ 1; 127; 128; 129; 400 ] do
              let first = Array.zeroCreate length
              let second = Array.zeroCreate length

              let withConstant =
                  bytesOf (fun () ->
                      GC.KeepAlive(Stepping.run constantPlan constantWorkspace constantState (Span<float32>(first)) (Span<float32>(second))))

              let withPort =
                  bytesOf (fun () ->
                      GC.KeepAlive(Stepping.runWith portPlan portWorkspace blocks portState (Span<float32>(first)) (Span<float32>(second))))

              if withConstant <> withPort then
                  yield $"a call of {length}: {withConstant} bytes over a constant, {withPort} over a port" ]

    same [] differences

/// <summary>
/// A driven oscillator reading a lent frequency block allocates what the steady oscillator allocates, at every length around the inner block's cap: the frequencies are read in place and no block is made for the increments.
/// </summary>
/// <remarks>
/// The figure counts every allocation of the code. The project sets TieredCompilation to false so that no object is kept on the stack by the optimiser's profile-guided escape analysis (PITFALLS T-022). The test proves that the code allocates exactly what is counted when nothing is elided; under the default tiering the optimiser may keep some of these objects on the stack, so the engine then allocates the same or less, never more.
/// </remarks>
[<Fact>]
let ``a driven oscillator allocates what a steady oscillator does`` () =
    let steadyPlan = planOfPatch (Patch.sine (NodeKey.named "o") (Tuning.Steady(Real64.ofNumber 440.25)))
    let drivenPlan = planOfPatch (Operators.sequence (Patch.parameterPort "pitch" Frequency 440.25f) (Patch.sine (NodeKey.named "o") Tuning.Driven))
    let steadyWorkspace = workspaceOf steadyPlan
    let drivenWorkspace = workspaceOf drivenPlan
    let blocks = PortBlocks.defaults 400 drivenPlan
    let steadyState = initialOf steadyPlan
    let drivenState = initialOf drivenPlan

    let differences =
        [ for length in [ 1; 127; 128; 129; 400 ] do
              let first = Array.zeroCreate length
              let second = Array.zeroCreate length

              let steadyBytes =
                  bytesOf (fun () ->
                      GC.KeepAlive(Stepping.run steadyPlan steadyWorkspace steadyState (Span<float32>(first)) (Span<float32>(second))))

              let drivenBytes =
                  bytesOf (fun () ->
                      GC.KeepAlive(Stepping.runWith drivenPlan drivenWorkspace blocks drivenState (Span<float32>(first)) (Span<float32>(second))))

              if steadyBytes <> drivenBytes then
                  yield $"a call of {length}: {steadyBytes} bytes steady, {drivenBytes} driven" ]

    same [] differences
