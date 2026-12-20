[<Xunit.Collection("allocation")>]
module Fonia.Engine.Tests.RatioAllocationTests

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
/// The number of a float64 as an expression holds it.
/// </summary>
/// <param name="value">The float64.</param>
/// <returns>The number.</returns>
let private n value = Number.ofFloat value

/// <summary>
/// A sounding part with an expression sent to each layer named at clock zero, in this order, to the port named gain, which has no unit.
/// </summary>
/// <param name="plan">The plan, which has a port named gain with no unit.</param>
/// <param name="layers">The layers and the expression of each.</param>
/// <returns>The sounding part.</returns>
let private sending plan layers =
    layers
    |> List.fold
        (fun sounding (layer, expression) ->
            match Sounding.sendFlow (ParameterName "gain") layer expression NoUnit 0L<sample> sounding with
            | Ok(changed, _) -> changed
            | Error refusal -> failwith $"a flow of the test is refused: %A{refusal}")
        (startedOf plan [])

/// <summary>
/// A port with one ratio modulation, and a port with one additive and one ratio, cost a stretch what a port with a flow costs it, at every length around the evaluation's own stretch of 256 samples: the new sounding part and nothing else. The values are looked at too: the block a stretch writes is the gain times the port's value sample by sample, so that the ratio really was multiplied.
/// </summary>
/// <remarks>
/// The figure is the 56 bytes of the new sounding part that `FlowAllocationTests` counts for a flow and for three layers. A ratio is evaluated into the lent chunk and multiplied into the port's own block by the lanes of the multiplication, so no array of the stretch's length is made. The two readings are taken one after the other and subtracted, as there (PITFALLS T-022).
/// </remarks>
[<Fact>]
let ``a port with a ratio allocates what a layered port allocates, at every length`` () =
    let wobble = TwoToThe(Scaled(Sine(Constant(n 5.0), n 1.0), n 50.0), n 1200.0)
    let drift = Scaled(Sine(Constant(n 0.5), n 1.0), n 0.05)
    let product first second = Operators.sequence (Operators.alongside first second) Patch.multiply
    let ported = product (sineOf "s" 440.0) (Patch.parameterPort "gain" Level 0.5f)
    let plan = planOfPatch ported
    let workspace = workspaceOf plan
    let ports = PortBlocks.defaults 600 plan
    let levels = Array.zeroCreate 600

    let differences =
        [ for name, layers in
              [ "one ratio", [ Ratio(LayerName "bend"), wobble ]
                "a base, an addition and a ratio", [ Base, Constant(n 0.5); Modulation(LayerName "drift"), drift; Ratio(LayerName "bend"), wobble ]
                "two ratios", [ Base, Constant(n 0.5); Ratio(LayerName "a"), wobble; Ratio(LayerName "b"), TwoToThe(Constant(n 100.0), n 1200.0) ] ] do
              let sounding = sending plan layers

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
/// The port's block holds the ratio: with the gain of a port at 0.5 times a ratio of 1200 cents (exactly two), the ports' values the block is rendered from are the gain's, so the rendered stretch of a ported sine is twice the stretch of the same sine with the gain 0.5 and no ratio, sample by sample (a doubling of a float32 is exact).
/// </summary>
[<Fact>]
let ``a ratio of an octave doubles the rendered stretch exactly`` () =
    let product first second = Operators.sequence (Operators.alongside first second) Patch.multiply
    let plan = planOfPatch (product (sineOf "s" 440.0) (Patch.parameterPort "gain" Level 0.5f))
    let workspace = workspaceOf plan
    let ports = PortBlocks.defaults 600 plan
    let levels = Array.create 600 1.0f

    let render sounding =
        let first = Array.zeroCreate 600
        let second = Array.zeroCreate 600

        Sounding.render workspace ports sharedFlows (Span<float32>(levels, 0, 600)) 0L<sample> (Span<float32>(first)) (Span<float32>(second)) sounding |> ignore
        first

    let plain = render (sending plan [ Base, Constant(n 0.5) ])
    let doubled = render (sending plan [ Base, Constant(n 0.5); Ratio(LayerName "octave"), TwoToThe(Constant(n 1200.0), n 1200.0) ])
    same true (plain |> Array.exists (fun value -> value <> 0.0f))
    same (plain |> Array.map (fun value -> value * 2.0f) |> patternsOf) (patternsOf doubled)
