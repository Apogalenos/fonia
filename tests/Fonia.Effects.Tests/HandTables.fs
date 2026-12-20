module Fonia.Effects.Tests.HandTables

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport

/// <summary>
/// Fails the test unless two patches are one canonical table with one hash.
/// </summary>
/// <param name="expected">The patch built by hand.</param>
/// <param name="actual">The patch built with the surface.</param>
let sameTable expected actual =
    Assert.True((expected = actual), $"tables differ:\n{Print.patch expected}\n{Print.patch actual}")
    Assert.Equal(PatchHash.hash expected, PatchHash.hash actual)

/// <summary>
/// The feedback delay of reference-renders 12.1 written as its node list: the delayed output, its gain, and the sum with the input first.
/// </summary>
/// <param name="name">The name that keys the delay, which the operator names `name/0`.</param>
/// <param name="samples">The delay D in samples at 48000 hertz.</param>
/// <param name="gain">The gain g.</param>
/// <returns>The patch with one input and one output.</returns>
let feedbackByHand name samples gain =
    settled
        { Draft.Inputs = 1
          Outputs = [ 3 ]
          Nodes =
            [ node (Prim.Input 0) []
              node (Prim.Delay(key (name + "/0"), real64 (float samples / 48000.0))) [ 3 ]
              node (Prim.Gain(real32 (float32 (gain * 1.0)))) [ 1 ]
              node Prim.Add [ 0; 2 ] ] }

/// <summary>
/// A plain delay line written as its node list.
/// </summary>
/// <param name="samples">The delay in samples at 48000 hertz.</param>
/// <returns>The patch with one input and one output.</returns>
let delayByHand samples =
    settled
        { Draft.Inputs = 1
          Outputs = [ 1 ]
          Nodes =
            [ node (Prim.Input 0) []
              node (Prim.Delay(key "delay", real64 (float samples / 48000.0))) [ 0 ] ] }

/// <summary>
/// The composed all-pass of reference-renders 12.2 written as its node list.
/// </summary>
/// <param name="samples">The delay D in samples at 48000 hertz.</param>
/// <param name="gain">The gain g.</param>
/// <returns>The patch with one input and one output.</returns>
let allPassByHand samples gain =
    settled
        { Draft.Inputs = 1
          Outputs = [ 5 ]
          Nodes =
            [ node (Prim.Input 0) []
              node (Prim.Delay(key "allpass/0", real64 (float samples / 48000.0))) [ 3 ]
              node (Prim.Gain(real32 (float32 (gain * 1.0)))) [ 1 ]
              node Prim.Add [ 0; 2 ]
              node (Prim.Gain(real32 (float32 (-gain * 1.0)))) [ 3 ]
              node Prim.Add [ 4; 1 ] ] }

/// <summary>
/// The damped comb of reference-renders 12.3 written as its node list: the one-pole sits between the delay and the loop gain.
/// </summary>
/// <param name="samples">The delay D in samples at 48000 hertz.</param>
/// <param name="gain">The gain g.</param>
/// <param name="hertz">The cut-off of the one-pole in hertz.</param>
/// <returns>The patch with one input and one output.</returns>
let dampedByHand samples gain hertz =
    settled
        { Draft.Inputs = 1
          Outputs = [ 4 ]
          Nodes =
            [ node (Prim.Input 0) []
              node (Prim.Delay(key "damped/0", real64 (float samples / 48000.0))) [ 4 ]
              node (Prim.OnePole(key "damping", real32 (float32 (hertz * 1.0)))) [ 1 ]
              node (Prim.Gain(real32 (float32 (gain * 1.0)))) [ 2 ]
              node Prim.Add [ 0; 3 ] ] }

/// <summary>
/// The tremolo of reference-renders 12.4 written as its node list: an amplitude modulation of depth d over (2 - d), then a gain of one minus half d, both formed in double and narrowed once.
/// </summary>
/// <param name="depth">The depth d.</param>
/// <param name="hertz">The frequency of the sine.</param>
/// <returns>The patch with one input and one output.</returns>
let tremoloByHand depth hertz =
    settled
        { Draft.Inputs = 1
          Outputs = [ 3 ]
          Nodes =
            [ node (Prim.Input 0) []
              node (Prim.Sine(key "tremolo", steady hertz)) []
              node (Prim.AmplitudeModulate(real32 (float32 (depth / (2.0 - depth))))) [ 0; 1 ]
              node (Prim.Gain(real32 (float32 (1.0 - depth / 2.0)))) [ 2 ] ] }

/// <summary>
/// The driving signal of 12.5 as the first nodes of a table: the sine, its gain by the depth, the constant centre, and their sum with the constant first.
/// </summary>
/// <param name="hertz">The frequency of the sine.</param>
/// <param name="centre">The centre in samples at 48000 hertz.</param>
/// <param name="depth">The depth in samples at 48000 hertz.</param>
/// <returns>The nodes 1 to 4 of a table whose node 0 is the input; the sum is node 4.</returns>
let private drivingNodes hertz centre depth =
    let centreSeconds = float centre / 48000.0
    let depthSeconds = float depth / 48000.0

    [ node (Prim.Sine(key "sweep", steady hertz)) []
      node (Prim.Gain(real32 (float32 (depthSeconds * 1.0)))) [ 1 ]
      node (Prim.Constant(real32 (float32 (centreSeconds * 1.0)))) []
      node Prim.Add [ 3; 2 ] ]

/// <summary>
/// The vibrato of reference-renders 12.5 written as its node list.
/// </summary>
/// <param name="hertz">The frequency of the sine.</param>
/// <param name="centre">The centre in samples at 48000 hertz.</param>
/// <param name="depth">The depth in samples at 48000 hertz.</param>
/// <returns>The patch with one input and one output.</returns>
let vibratoByHand hertz centre depth =
    let centreSeconds = float centre / 48000.0
    let depthSeconds = float depth / 48000.0

    settled
        { Draft.Inputs = 1
          Outputs = [ 5 ]
          Nodes =
            node (Prim.Input 0) []
            :: drivingNodes hertz centre depth
            @ [ node (Prim.ModulatedDelay(key "vibrato", real64 (centreSeconds - depthSeconds), real64 (centreSeconds + depthSeconds))) [ 0; 4 ] ] }

/// <summary>
/// The chorus of reference-renders 12.6 written as its node list: a weight on the dry signal, a weight on the read, their sum with the dry first.
/// </summary>
/// <param name="hertz">The frequency of the sine.</param>
/// <param name="centre">The centre in samples at 48000 hertz.</param>
/// <param name="depth">The depth in samples at 48000 hertz.</param>
/// <param name="dry">The weight of the dry signal.</param>
/// <param name="wet">The weight of the read.</param>
/// <returns>The patch with one input and one output.</returns>
let chorusByHand hertz centre depth dry wet =
    let centreSeconds = float centre / 48000.0
    let depthSeconds = float depth / 48000.0

    settled
        { Draft.Inputs = 1
          Outputs = [ 8 ]
          Nodes =
            node (Prim.Input 0) []
            :: drivingNodes hertz centre depth
            @ [ node (Prim.ModulatedDelay(key "chorus", real64 (centreSeconds - depthSeconds), real64 (centreSeconds + depthSeconds))) [ 0; 4 ]
                node (Prim.Gain(real32 (float32 (dry * 1.0)))) [ 0 ]
                node (Prim.Gain(real32 (float32 (wet * 1.0)))) [ 5 ]
                node Prim.Add [ 6; 7 ] ] }

/// <summary>
/// The flanger of reference-renders 12.7 written as its node list: the read comes from the line, which holds the dry signal and the fed back read.
/// </summary>
/// <param name="hertz">The frequency of the sine.</param>
/// <param name="centre">The centre in samples at 48000 hertz.</param>
/// <param name="depth">The depth in samples at 48000 hertz.</param>
/// <param name="feedback">The feedback gain.</param>
/// <returns>The patch with one input and one output.</returns>
let flangerByHand hertz centre depth feedback =
    let centreSeconds = float centre / 48000.0
    let depthSeconds = float depth / 48000.0

    settled
        { Draft.Inputs = 1
          Outputs = [ 8 ]
          Nodes =
            node (Prim.Input 0) []
            :: drivingNodes hertz centre depth
            @ [ node (Prim.ModulatedDelay(key "flanger/0", real64 (centreSeconds - depthSeconds), real64 (centreSeconds + depthSeconds))) [ 7; 4 ]
                node (Prim.Gain(real32 (float32 (feedback * 1.0)))) [ 5 ]
                node Prim.Add [ 0; 6 ]
                node Prim.Add [ 0; 5 ] ] }

/// <summary>
/// The reverberation of reference-renders 12.8 from the operators and the hand-built pieces: the input split to the combs, their outputs merged, then the all-passes in sequence.
/// </summary>
/// <param name="combs">The comb delays in samples at 48000 hertz with their gains.</param>
/// <param name="allPasses">The all-pass delays in samples at 48000 hertz with their gains.</param>
/// <returns>The patch with one input and one output.</returns>
let reverberationByHand combs allPasses =
    let bank =
        combs
        |> List.map (fun (samples, gain) -> feedbackByHand "echo" samples gain)
        |> List.reduce Operators.alongside

    let tail =
        allPasses |> List.map (fun (samples, gain) -> allPassByHand samples gain) |> List.reduce Operators.sequence

    Operators.sequence (Operators.merge (Operators.split Patch.wire bank) Patch.wire) tail
