module Fonia.Render.Tests.OperatorLoopTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Render.Tests.EffectSupport

/// <summary>
/// The flanger of reference-renders 12.7 built with the five operators and the builders alone: the loop through a modulated delay, then the projection of the output that is the sum of the dry signal and the wet.
/// </summary>
/// <param name="name">The name that keys the nodes; the delay is named `name/0`.</param>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <param name="feedback">The feedback gain.</param>
/// <returns>The patch with one input and one output.</returns>
let private flangerByOperators name least greatest feedback =
    let centre = (least + greatest) / 2.0f
    let depth = (greatest - least) / 2.0f
    let position = positionOf (name + "p") 3.0 depth centre

    let wet = Patch.select 3 0
    let dry = Patch.select 3 2

    let signals =
        Operators.split
            (Patch.wires 3)
            (Operators.alongside (Operators.alongside (Operators.alongside dry (Operators.sequence wet (Patch.gain feedback))) dry) wet)

    let body = Operators.sequence signals (Operators.alongside Patch.add Patch.add)

    let loop =
        Operators.recursion (key name) (LoopThrough.ModulatedDelay(real64 (float (least * 1.0f) / 48000.0), real64 (float (greatest * 1.0f) / 48000.0))) body

    Operators.sequence (Operators.alongside position Patch.wire) (Operators.sequence loop (Patch.select 2 1))

/// <summary>
/// The flanger written as a table by hand, as `flangerOf` has it, with the delay named as the operator names it.
/// </summary>
/// <param name="name">The name that keys the nodes.</param>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <param name="feedback">The feedback gain.</param>
/// <returns>The patch with one input and one output.</returns>
let private flangerByHand name least greatest feedback =
    let centre = (least + greatest) / 2.0f
    let depth = (greatest - least) / 2.0f

    settled
        { Draft.Inputs = 1
          Outputs = [ 8 ]
          Nodes =
            [ node (Prim.Input 0) []
              node (Prim.Sine(key (name + "p"), steady 3.0)) []
              node (Prim.Gain(real32 (float32 (float (depth * 1.0f) / 48000.0)))) [ 1 ]
              node (Prim.Constant(real32 (float32 (float (centre * 1.0f) / 48000.0)))) []
              node Prim.Add [ 2; 3 ]
              node (Prim.ModulatedDelay(key (name + "/0"), real64 (float (least * 1.0f) / 48000.0), real64 (float (greatest * 1.0f) / 48000.0))) [ 7; 4 ]
              node (Prim.Gain(real32 feedback)) [ 5 ]
              node Prim.Add [ 0; 6 ]
              node Prim.Add [ 0; 5 ] ] }

/// <summary>
/// The composed all-pass of reference-renders 12.2 built with the five operators and the projection: the loop feeds v back and offers v and y, the projection keeps y.
/// </summary>
/// <param name="name">The name that keys the delay; it is named `name/0`.</param>
/// <param name="samples">The delay D.</param>
/// <param name="gain">The gain g.</param>
/// <returns>The patch with one input and one output.</returns>
/// <remarks>
/// A recursion feeds back as many outputs as the body has inputs, up to the outputs it has, so the body has three inputs: the
/// delayed v, an input that no node holds (where y would be fed back: an input with no node gets no delay) and the dry signal.
/// The patch that selects nothing, `Patch.select 1 1`, is the sink that leaves the middle input without a node.
/// </remarks>
let private allPassByOperators name samples gain =
    let delayed = Patch.select 2 0
    let incoming = Patch.select 2 1

    let sums =
        Operators.split
            (Patch.wires 2)
            (Operators.alongside incoming (Operators.sequence delayed (Patch.gain gain)))

    let forward = Operators.sequence sums Patch.add
    let pair = Operators.split (Patch.wires 2) (Operators.alongside forward delayed)

    let thrice =
        Operators.split
            (Patch.wires 2)
            (Operators.alongside
                (Operators.alongside (Patch.select 2 0) (Operators.sequence (Patch.select 2 0) (Patch.gain -gain)))
                (Patch.select 2 1))

    let withSink = Operators.alongside (Operators.alongside Patch.wire (Patch.select 1 1)) Patch.wire

    let body =
        Operators.sequence
            withSink
            (Operators.sequence pair (Operators.sequence thrice (Operators.alongside Patch.wire Patch.add)))

    Operators.sequence (Operators.recursion (key name) (LoopThrough.Delay(real64 (float samples / 48000.0))) body) (Patch.select 2 1)

/// <summary>
/// The all-pass written as a table by hand from the node list of reference-renders 12.2.
/// </summary>
/// <param name="name">The name that keys the delay.</param>
/// <param name="samples">The delay D.</param>
/// <param name="gain">The gain g.</param>
/// <returns>The patch with one input and one output.</returns>
let private allPassByHand name samples gain =
    settled
        { Draft.Inputs = 1
          Outputs = [ 5 ]
          Nodes =
            [ node (Prim.Input 0) []
              node (Prim.Delay(key (name + "/0"), real64 (float samples / 48000.0))) [ 3 ]
              node (Prim.Gain(real32 gain)) [ 1 ]
              node Prim.Add [ 0; 2 ]
              node (Prim.Gain(real32 -gain)) [ 3 ]
              node Prim.Add [ 4; 1 ] ] }

/// <summary>
/// The bits of the first output of a patch fed by noise, over a length and cut into blocks of the given lengths.
/// </summary>
/// <param name="patch">The patch with one input and one output.</param>
/// <param name="length">The number of samples.</param>
/// <param name="cuts">The lengths of the blocks.</param>
/// <returns>The bit pattern of each sample.</returns>
let private bitsOfNoiseThrough patch length cuts =
    let source = Patch.noise (NoiseKey.ofSeed 5UL 0UL)
    let plan = planOfPatch (Operators.sequence source patch)
    let first, _, _ = renderCuts plan length cuts
    first |> Array.map BitConverter.SingleToUInt32Bits

/// <summary>
/// The flanger the five operators build is, as a canonical table, the flanger written by hand.
/// </summary>
[<Fact>]
let ``a flanger built with the five operators has the table of the flanger written by hand`` () =
    for least, greatest, feedback in [ 32.0f, 160.0f, 0.5f; 1.0f, 5.0f, 0.75f; 96.0f, 96.0f, 0.0f ] do
        let built = flangerByOperators "f" least greatest feedback
        let written = flangerByHand "f" least greatest feedback
        same (Patch.inputCount written) (Patch.inputCount built)
        same (Patch.outputs written) (Patch.outputs built)
        same (Patch.nodes written) (Patch.nodes built)

/// <summary>
/// The flanger the operators build renders the bits of the flanger written by hand, at several block lengths.
/// </summary>
[<Fact>]
let ``a flanger built with the operators renders the bits of the flanger written by hand`` () =
    for cuts in [ [ 128 ]; [ 1 ]; [ 7; 31; 32; 33 ]; [ 300; 5 ] ] do
        same
            (bitsOfNoiseThrough (flangerByHand "f" 32.0f 160.0f 0.5f) 2000 cuts)
            (bitsOfNoiseThrough (flangerByOperators "f" 32.0f 160.0f 0.5f) 2000 cuts)

/// <summary>
/// The composed all-pass the operators and the projection build is, as a canonical table, the one written from the node list.
/// </summary>
[<Fact>]
let ``an all-pass built with the operators and a projection has the table of the node list`` () =
    for samples, gain in [ 100, 0.7f; 1, 0.5f; 82, -0.3f ] do
        let built = allPassByOperators "a" samples gain
        let written = allPassByHand "a" samples gain
        same (Patch.inputCount written) (Patch.inputCount built)
        same (Patch.outputs written) (Patch.outputs built)
        same (Patch.nodes written) (Patch.nodes built)

/// <summary>
/// The all-pass the operators build renders the bits of the one written by hand, and an impulse comes back as minus g first, as the stored laws say.
/// </summary>
[<Fact>]
let ``an all-pass built with the operators renders the bits of the one written by hand`` () =
    for cuts in [ [ 128 ]; [ 1 ]; [ 7; 31; 99; 100; 101 ] ] do
        same
            (bitsOfNoiseThrough (allPassByHand "a" 100 0.7f) 1000 cuts)
            (bitsOfNoiseThrough (allPassByOperators "a" 100 0.7f) 1000 cuts)

    let plan = planOfPatch (Operators.sequence impulse (allPassByOperators "a" 100 0.7f))
    let first, _, _ = renderCuts plan 300 [ 128 ]
    same (-0.7f) first[0]
