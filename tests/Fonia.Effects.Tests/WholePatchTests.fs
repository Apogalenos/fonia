module Fonia.Effects.Tests.WholePatchTests

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Effects
open Fonia.Synth
open Fonia.Effects.Tests.StoredHashTests

let private chains =
    let noise = Synth.noise 11UL
    let settings = { burstSettings with Detector = Branching }

    [ "a soft clip", noise |> Distortion.shape CubicCurve
      "a bit crusher", noise |> Distortion.bitCrush 6 (float 5 / 48000.0)
      "a compressor", noise |> Dynamics.compress 4.0 burstSettings
      "a branching compressor", noise |> Dynamics.compress 2.5 settings
      "a limiter", noise |> Dynamics.limit burstSettings
      "a low-pass", noise |> Filter.lowPass 900.0<hertz> 0.7071
      "a peaking filter", noise |> Filter.peaking 3000.0<hertz> 2.0 9.0
      "a shelf", noise |> Filter.highShelf 6000.0<hertz> -6.0
      "everything in one chain",
      Synth.saw (Synth.hertz 110.0)
      |> Filter.bandPassPeak 800.0<hertz> 1.5
      |> Distortion.bitCrush 10 (float 3 / 48000.0)
      |> Dynamics.limit burstSettings
      |> Filter.notch 2000.0<hertz> 3.0
      |> Distortion.shape HyperbolicTangentCurve ]

/// <summary>
/// Checks that any outer block length renders the same bits as one block.
/// </summary>
[<Fact>]
let ``every chain renders the same bits at every outer block length`` () =
    for name, patch in chains do
        let whole = bitsOf (renderedIn 3000L 3000 patch)

        for blockLength in [ 1; 2; 3; 7; 31; 32; 33; 127; 128; 129; 1000; 2999 ] do
            Assert.True((whole = bitsOf (renderedIn 3000L blockLength patch)), $"{name} at {blockLength}")

/// <summary>
/// Checks that a state taken in the middle and stepped to the end gives the same samples and final state as the straight run.
/// </summary>
[<Fact>]
let ``a state taken in the middle of a chain replays to the same end`` () =
    for name, patch in chains do
        let plan = planOfPatch patch
        let workspace = workspaceOf plan
        let straight, _, straightState = renderCuts plan 700 [ 700 ]

        for middle in [ 1; 2; 3; 31; 32; 33; 127; 128; 129; 333; 699 ] do
            let head, _, state = stepBlock plan workspace (initialOf plan) middle
            let tail, _, final = stepBlock plan workspace state (700 - middle)
            Assert.True((bitsOf straight = bitsOf (Array.append head tail)), $"{name} cut at {middle}")
            Assert.True(State.equal straightState final, $"{name} cut at {middle}: the final state differs")

/// <summary>
/// Checks that the same chain rendered twice gives the same bits.
/// </summary>
[<Fact>]
let ``a chain rendered twice gives the same bits`` () =
    for name, patch in chains do
        Assert.True((bitsOf (renderedIn 1000L 256 patch) = bitsOf (renderedIn 1000L 256 patch)), name)
