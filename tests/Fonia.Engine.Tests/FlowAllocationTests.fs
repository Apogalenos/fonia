[<Xunit.Collection("allocation")>]
module Fonia.Engine.Tests.FlowAllocationTests

open System
open Xunit
open Fonia.Tests.Allocation
open Fonia.Primitives
open Fonia.Patch
open Fonia.Render
open Fonia.Flow
open Fonia.Engine
open Fonia.Patch.Tests.DraftSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.SoundingSupport

/// <summary>
/// A sounding part with a flow sent to each layer named at clock zero, in this order.
/// </summary>
/// <param name="plan">The plan, which has a port named gain with no unit.</param>
/// <param name="layers">The layers and the flow of each, with no unit.</param>
/// <returns>The sounding part.</returns>
let private flowing plan layers =
    layers
    |> List.fold
        (fun sounding (layer, flow) ->
            match Sounding.sendFlow (ParameterName "gain") layer (Flow.expressionIn UnitName.dimensionless flow) NoUnit 0L<sample> sounding with
            | Ok(changed, _) -> changed
            | Error refusal -> failwith $"a flow of the test is refused: %A{refusal}")
        (startedOf plan [])

/// <summary>
/// A flow on a port, and a base with two modulations on it, cost a stretch what a line costs it: the new sounding part and nothing else, at every length around the evaluation's own stretch of 256 samples.
/// </summary>
/// <remarks>
/// The figure is the 56 bytes of the new sounding part that `SoundingAllocationTests` counts for a constant and a line. A flow is evaluated into the port's own block with the buffers made with it, and each modulation into its own chunk and added, so no array of the stretch's length is made; the modulations are a list in the order of their names, which the sum walks without a closure or an enumerator. The project sets TieredCompilation to false (PITFALLS T-022). The two readings are taken one after the other and subtracted: the same figure written as one subtraction of two calls read 16 to 32 bytes lower in this project, for the optimiser's own reasons (T-022); the case with no flow is in the same test as the cases with flows, so that the harness itself is shown to read what the existing test reads.
/// </remarks>
[<Fact>]
let ``a flow and a layered port allocate what a line allocates, at every length`` () =
    let move = Flow.fromNow 0.8 (Units.seconds 0.01) Ease.smooth
    let vibrato = Flow.sine (Units.hertz 5.0) |> Flow.scale 0.1
    let drift = Flow.sine (Units.hertz 0.5) |> Flow.scale 0.05
    let product first second = Operators.sequence (Operators.alongside first second) Patch.multiply
    let ported = product (sineOf "s" 440.0) (Patch.parameterPort "gain" Level 0.5f)

    let differences =
        [ for patch in [ ported ] do
              let plan = planOfPatch patch
              let workspace = workspaceOf plan
              let ports = PortBlocks.defaults 600 plan
              let levels = Array.zeroCreate 600

              for name, layers in [ "none", []; "one flow", [ Base, move ]; "three layers", [ Base, move; Modulation(LayerName "vibrato"), vibrato; Modulation(LayerName "drift"), drift ] ] do
                  let sounding = flowing plan layers

                  for length in [ 1; 127; 128; 129; 255; 256; 257; 512; 513; 600 ] do
                      let first = Array.zeroCreate length
                      let second = Array.zeroCreate length
                      let state = Sounding.state sounding

                      let step () =
                          Stepping.runWith plan workspace ports state (Span<float32>(first)) (Span<float32>(second)) |> ignore

                      let stretch () =
                          Sounding.render workspace ports sharedFlows (Span<float32>(levels, 0, length)) 0L<sample> (Span<float32>(first)) (Span<float32>(second)) sounding
                          |> ignore

                      let stretched = bytesOf stretch
                      let stepped = bytesOf step
                      yield name, length, stretched - stepped ]

    same 30 (List.length differences)
    same [] (differences |> List.filter (fun (_, _, bytes) -> bytes <> 56L))

/// <summary>
/// A port of the role level that follows a flow, and one that has a base with a modulation, allocate the bytes of a port that holds a constant, at every length, whether or not the instance's own gain is fading.
/// </summary>
/// <remarks>
/// A level the caller hears as a swell is a parameter port and a source, evaluated with the lent storage: it is not the instance's gain (`VoiceGain`), which is a held value or a line and which no flow can reach. Each case is read as the bytes of a stretch less the bytes of the bare step, as in the test above, and compared with the constant port's reading of the same length, so that nothing is assumed about the figure itself. The project sets TieredCompilation to false (PITFALLS T-022).
/// </remarks>
[<Fact>]
let ``a level port that follows a flow allocates what a constant level port allocates`` () =
    let swell = Flow.fromNow 1.0 (Units.seconds 0.01) Ease.smooth
    let tremolo = Flow.sine (Units.hertz 6.0) |> Flow.scale 0.1
    let ported = Operators.sequence (Operators.alongside (sineOf "s" 440.0) (Patch.parameterPort "gain" Level 0.5f)) Patch.multiply
    let plan = planOfPatch ported
    let workspace = workspaceOf plan
    let ports = PortBlocks.defaults 600 plan
    let levels = Array.zeroCreate 600

    let costOf layers fading length =
        let held = flowing plan layers

        let sounding =
            match fading with
            | true ->
                match Sounding.fade 0L<sample> 1000L<sample> held with
                | Ok faded -> faded
                | Error fault -> failwith $"a fade of the test is refused: %A{fault}"
            | false -> held

        let first = Array.zeroCreate length
        let second = Array.zeroCreate length

        let stretch () =
            Sounding.render workspace ports sharedFlows (Span<float32>(levels, 0, length)) 0L<sample> (Span<float32>(first)) (Span<float32>(second)) sounding
            |> ignore

        bytesOf stretch

    let lengths = [ 1; 127; 128; 129; 255; 256; 257; 512; 513; 600 ]

    let differences =
        [ for fading in [ false; true ] do
              for length in lengths do
                  let constant = costOf [] fading length

                  for name, layers in [ "a flow", [ Base, swell ]; "a base and a modulation", [ Base, swell; Modulation(LayerName "tremolo"), tremolo ] ] do
                      yield name, fading, length, costOf layers fading length - constant ]

    same 40 (List.length differences)
    same [] (differences |> List.filter (fun (_, _, _, bytes) -> bytes <> 0L))
