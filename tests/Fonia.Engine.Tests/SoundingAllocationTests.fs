[<Xunit.Collection("allocation")>]
module Fonia.Engine.Tests.SoundingAllocationTests

open System
open Xunit
open Fonia.Tests.Allocation
open Fonia.Primitives
open Fonia.Patch
open Fonia.Render
open Fonia.Engine
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Engine.Tests.SoundingSupport

/// <summary>
/// What a stretch allocates beyond the step it runs: the new sounding part (a record of five fields, 56 bytes (P7.S04 added the place); the result is a struct), at every length around the inner block's cap, with no port, with ports and with a line for a level.
/// </summary>
/// <remarks>
/// The figure counts every allocation of the code. The project sets TieredCompilation to false so that no object is kept on the stack by the optimiser's profile-guided escape analysis (PITFALLS T-022). The test proves that the code allocates exactly what is counted when nothing is elided; under the default tiering the optimiser may keep some of these objects on the stack, so the engine then allocates the same or less, never more.
/// </remarks>
[<Fact>]
let ``a stretch allocates the step's bytes and the next sounding part`` () =
    let product first second = Operators.sequence (Operators.alongside first second) Patch.multiply
    let ported = product (sineOf "s" 440.0) (Patch.parameterPort "gain" Level 0.5f)
    let plain = Operators.sequence (sineOf "s" 440.0) (Patch.delay (key "d") (float 129 / 48000.0))

    let differences =
        [ for patch in [ ported; plain ] do
              let plan = planOfPatch patch
              let workspace = workspaceOf plan
              let ports = PortBlocks.defaults 400 plan
              let levels = Array.zeroCreate 400

              for fading in [ false; true ] do
                  let sounding = if fading then fadeAt 10L 100L (startedOf plan []) else startedOf plan []

                  for length in [ 1; 127; 128; 129; 400 ] do
                      let first = Array.zeroCreate length
                      let second = Array.zeroCreate length
                      let state = Sounding.state sounding

                      let step () =
                          Stepping.runWith plan workspace ports state (Span<float32>(first)) (Span<float32>(second)) |> ignore

                      let stretch () =
                          Sounding.render workspace ports sharedFlows (Span<float32>(levels, 0, length)) 0L<sample> (Span<float32>(first)) (Span<float32>(second)) sounding
                          |> ignore

                      yield bytesOf stretch - bytesOf step ]

    same (List.replicate (List.length differences) 56L) differences
