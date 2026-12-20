module Fonia.Render.Tests.NewPrimitiveBlockLengthTests

open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Render.Tests.EffectSupport

/// <summary>
/// The patches with one input and one output that the generators put after a signal: each new node, a compressor's three nodes in a row, a vibrato and a flanger.
/// </summary>
/// <param name="label">The label that keys what owns memory.</param>
/// <returns>The generator.</returns>
let private transforms label =
    Gen.elements
        [ Patch.biquad (key (label + "b")) (Lowpass(1000.0, 0.7071))
          Patch.biquad (key (label + "b")) (Peaking(3000.0, 2.0, -6.0))
          Patch.biquad (key (label + "b")) (Highshelf(8000.0, 4.0))
          Patch.onePole (key (label + "p")) 1000.0f
          Patch.onePole (key (label + "p")) 20000.0f
          Patch.shaper HyperbolicTangentCurve
          Patch.shaper HardClipCurve
          Patch.quantiser 6
          Patch.hold (key (label + "h")) (float 5 / 48000.0)
          Patch.hold (key (label + "h")) (float 1 / 48000.0)
          Patch.levelFollower (key (label + "f")) Branching 0.001f 0.05f
          compressorOf (label + "c")
          vibratoOf label 32.0f 160.0f 2.0
          vibratoOf label 1.0f 3.0f 5.0
          flangerOf label 32.0f 160.0f 0.5f
          flangerOf label 1.0f 5.0f 0.75f
          steadyFlangerOf label 33.0f 129.0f 64.5f 0.5f
          steadyFilterOf (label + "v") LowPassOutput 0.7071 9600.0f
          sweptFilterOf (label + "v") BandPassOutput 5.0 480.0 21120.0
          heldFilterOf (label + "v") HighPassOutput 1.0 40.0
          Patch.gain 0.5f ]

/// <summary>
/// The sources of the generated patches: patches with no input and one output.
/// </summary>
/// <param name="label">The label that keys what owns memory.</param>
/// <returns>The generator.</returns>
let private sources label =
    Gen.elements
        [ sineOf label 440.0
          Patch.noise (NoiseKey.ofSeed 3UL 1UL)
          Patch.saw (key label) (steady 220.0)
          impulse
          Patch.constant 0.5f ]

/// <summary>
/// A generator of patches with no input and one output made of sources, the new nodes in chains, feedback delays and sums, to a depth.
/// </summary>
/// <param name="label">The label, extended for each part.</param>
/// <param name="depth">The depth.</param>
/// <returns>The generator.</returns>
let rec private effected label depth =
    match depth with
    | 0 -> sources label
    | _ ->
        let inner suffix = effected (label + suffix) (depth - 1)

        Gen.frequency
            [ 1, sources label
              5, Gen.map2 Operators.sequence (inner "i") (transforms (label + "t"))
              2, Gen.map2 (fun left right -> Operators.sequence (Operators.alongside left right) Patch.add) (inner "l") (inner "r")
              2, Gen.map2 (fun source gain -> echoOf (label + "e") 7 gain source) (inner "x") (Gen.elements [ 0.5f; 0.75f ]) ]

/// <summary>
/// A rendering of a patch at 48000 hertz for a stated number of samples, in outer blocks of a stated length, which must be made.
/// </summary>
/// <param name="patch">The patch.</param>
/// <param name="length">The number of samples.</param>
/// <param name="blockLength">The outer block length.</param>
/// <returns>The rendering.</returns>
let private renderedIn patch length blockLength =
    match Render.inBlocks blockLength (specificationOf { draftFor patch with LengthSamples = length }) with
    | Ok rendering -> rendering
    | Error fault -> failwith $"a render of the test is refused: %A{fault}"

/// <summary>
/// The bit patterns of the outputs of a rendering.
/// </summary>
/// <param name="rendering">The rendering.</param>
/// <returns>The bits of each output, in order.</returns>
let private bitsOfOutputs rendering =
    [ for index in 0 .. Rendering.outputCount rendering - 1 ->
          match Rendering.output index rendering with
          | Some samples -> bitsOf (samples.ToArray())
          | None -> [||] ]

/// <summary>
/// Whether two renderings agree: every output bit for bit, and the final state by content.
/// </summary>
/// <param name="whole">The rendering in one block.</param>
/// <param name="other">The rendering in blocks.</param>
/// <returns>True when they agree.</returns>
let private agree whole other =
    bitsOfOutputs whole = bitsOfOutputs other
    && State.equal (Rendering.finalState whole) (Rendering.finalState other)

/// <summary>
/// The outer block lengths of a patch that disagree with the whole render: the pinned lengths and the reach of every delay and range.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <param name="patch">The patch.</param>
/// <returns>The lengths whose render differs from the whole.</returns>
let private disagreeing length patch =
    let whole = renderedIn patch length (int length)

    [ 1; 2; 3; 7; 64; 127; 128; 129; 1000 ] @ reachesOf patch @ [ int length ]
    |> List.distinct
    |> List.filter (fun blockLength -> not (agree whole (renderedIn patch length blockLength)))

let private fixedPatches =
    let noise = Patch.noise (NoiseKey.ofSeed 5UL 5UL)

    [ "a vibrato", Operators.sequence noise (vibratoOf "v" 32.0f 160.0f 2.0)
      "a vibrato of one sample", Operators.sequence noise (vibratoOf "v" 1.0f 1.0f 2.0)
      "a vibrato whose least is a block", Operators.sequence noise (vibratoOf "v" 128.0f 300.0f 2.0)
      "a vibrato one below a block", Operators.sequence noise (vibratoOf "v" 127.0f 300.0f 2.0)
      "a flanger", Operators.sequence noise (flangerOf "f" 32.0f 160.0f 0.5f)
      "a flanger near one sample", Operators.sequence noise (flangerOf "f" 1.0f 4.0f 0.9f)
      "a flanger of two samples, whole", Operators.sequence noise (steadyFlangerOf "f" 2.0f 2.0f 2.0f 0.5f)
      "a flanger and a feedback delay", Operators.sequence (echoOf "e" 31 0.75f noise) (flangerOf "f" 33.0f 129.0f 0.5f)
      "two flangers in series", Operators.sequence (Operators.sequence noise (flangerOf "a" 32.0f 160.0f 0.5f)) (flangerOf "b" 40.0f 90.0f 0.25f)
      "a filter after a flanger", Operators.sequence (Operators.sequence noise (flangerOf "f" 32.0f 160.0f 0.5f)) (Patch.biquad (key "q") (Lowpass(2000.0, 0.7071)))
      "a chain of every simple node",
      Operators.sequence
          noise
          (Operators.sequence
              (Operators.sequence (Patch.biquad (key "q") (Peaking(1000.0, 1.0, 6.0))) (Patch.onePole (key "p") 1000.0f))
              (Operators.sequence (Patch.shaper CubicCurve) (Operators.sequence (Patch.quantiser 8) (Patch.hold (key "h") (float 7 / 48000.0)))))
      "a compressor", Operators.sequence noise (compressorOf "c")
      "a low-pass swept over the first block", Operators.sequence noise (sweptFilterOf "s" LowPassOutput 0.7071 480.0 21120.0)
      "a high-pass whose cut-off leaves the range", Operators.sequence noise (heldFilterOf "s" HighPassOutput 2.0 40.0)
      "a band-pass at a constant cut-off", Operators.sequence noise (steadyFilterOf "s" BandPassOutput 10.0 14400.0f)
      "a swept filter after a flanger", Operators.sequence (Operators.sequence noise (flangerOf "f" 32.0f 160.0f 0.5f)) (sweptFilterOf "s" LowPassOutput 1.0 19200.0 960.0)
      "two filters in series", Operators.sequence (Operators.sequence noise (sweptFilterOf "a" LowPassOutput 0.7071 480.0 21120.0)) (steadyFilterOf "b" HighPassOutput 3.0 2400.0f) ]

/// <summary>
/// The fixed patches with the new nodes render to the same bits and the same final state at every outer block length that matters: the pinned ones and the reach of each ring and range.
/// </summary>
[<Fact>]
let ``fixed patches with the new nodes render the same at lengths around every reach`` () =
    for name, patch in fixedPatches do
        same (name, []) (name, disagreeing 1300L patch)

/// <summary>
/// A state taken in the middle and stepped to the end gives the same samples and the same final state as the straight run, for cuts at the edges of every
/// inner block and away from them.
/// </summary>
[<Fact>]
let ``a state taken in the middle of a patch with new nodes replays to the same end`` () =
    for name, patch in fixedPatches do
        let plan = planOfPatch patch
        let workspace = workspaceOf plan
        let straight, _, straightState = renderCuts plan 700 [ 700 ]

        for middle in [ 1; 2; 3; 31; 32; 33; 127; 128; 129; 161; 333; 699 ] do
            let head, _, state = stepBlock plan workspace (initialOf plan) middle
            let tail, _, final = stepBlock plan workspace state (700 - middle)
            same (name, middle, bitsOf straight) (name, middle, bitsOf (Array.append head tail))
            Assert.True(State.equal straightState final, $"{name} cut at {middle}: the final state differs")

/// <summary>
/// The state a step was given is unchanged by it, and the same step from it twice gives the same result: the rings and the cells of the new nodes are values.
/// </summary>
[<Fact>]
let ``a step leaves the state it was given as it was`` () =
    for name, patch in fixedPatches do
        let plan = planOfPatch patch
        let workspace = workspaceOf plan
        let _, _, before = stepBlock plan workspace (initialOf plan) 200
        let _, _, again = stepBlock plan workspace (initialOf plan) 200
        let first, _, afterOne = stepBlock plan workspace before 150
        let second, _, afterTwo = stepBlock plan workspace before 150
        Assert.True(State.equal before again, $"{name}: the first two states differ")
        same (name, bitsOf first) (name, bitsOf second)
        Assert.True(State.equal afterOne afterTwo, $"{name}: two steps from one state differ")
        Assert.True(State.equal before again, $"{name}: the old state was changed")

/// <summary>
/// Rendering a specification twice gives the same bits and the same final state.
/// </summary>
[<Fact>]
let ``a patch with new nodes renders the same twice`` () =
    for name, patch in fixedPatches do
        Assert.True(agree (renderedIn patch 900L 900) (renderedIn patch 900L 900), name)

/// <summary>
/// For generated patches that draw the new nodes, any single outer block length gives the same bits and final state as one block, and so do the
/// lengths around every reach.
/// </summary>
[<Property(MaxTest = 60)>]
let ``generated patches with new nodes render the same at any block length`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (effected "g" 3) (Gen.choose (1, 300)))) (fun (patch, blockLength) ->
        let whole = renderedIn patch 500L 500
        agree whole (renderedIn patch 500L blockLength) && List.isEmpty (disagreeing 500L patch))

/// <summary>
/// For generated patches that draw the new nodes, any list of block lengths taken in turn gives the same bits and final state as one block.
/// </summary>
[<Property(MaxTest = 80)>]
let ``generated patches with new nodes render the same in any cut`` () =
    let lengths = Gen.nonEmptyListOf (Gen.choose (1, 300))

    Prop.forAll (Arb.fromGen (Gen.zip (effected "g" 3) lengths)) (fun (patch, cut) ->
        let plan = planOfPatch patch
        let whole, _, wholeState = renderCuts plan 600 [ 600 ]
        let pieces, _, state = renderCuts plan 600 cut
        bitsOf whole = bitsOf pieces && State.equal wholeState state)

/// <summary>
/// For generated patches that draw the new nodes, a state taken at any point replays to the same end.
/// </summary>
[<Property(MaxTest = 60)>]
let ``generated patches with new nodes replay from any point`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (effected "g" 3) (Gen.choose (1, 399)))) (fun (patch, middle) ->
        let plan = planOfPatch patch
        let workspace = workspaceOf plan
        let straight, _, straightState = renderCuts plan 400 [ 400 ]
        let head, _, state = stepBlock plan workspace (initialOf plan) middle
        let tail, _, final = stepBlock plan workspace state (400 - middle)
        bitsOf straight = bitsOf (Array.append head tail) && State.equal straightState final)

/// <summary>
/// The generator reaches every new node and a loop through a modulated delay.
/// </summary>
[<Fact>]
let ``the generator draws every new primitive and a loop through a modulated delay`` () =
    let patches = Gen.sample 400 (effected "g" 3) |> List.ofArray
    let prims = patches |> List.collect Patch.nodes |> List.map _.Prim

    let drawn =
        [ "modulated-delay", prims |> List.exists _.IsModulatedDelay
          "biquad", prims |> List.exists _.IsBiquad
          "one-pole", prims |> List.exists _.IsOnePole
          "shaper", prims |> List.exists _.IsShaper
          "quantiser", prims |> List.exists _.IsQuantiser
          "hold", prims |> List.exists _.IsHold
          "level-follower", prims |> List.exists _.IsLevelFollower
          "gain-curve", prims |> List.exists _.IsGainCurve
          "decibel-level", prims |> List.exists _.IsDecibelLevel
          "decibel-gain", prims |> List.exists _.IsDecibelGain
          "state-variable", prims |> List.exists _.IsStateVariableFilter ]

    same [] (drawn |> List.filter (snd >> not) |> List.map fst)

    let looped patch =
        Patch.nodes patch
        |> List.indexed
        |> List.exists (fun (index, each) -> each.Prim.IsModulatedDelay && List.exists (fun source -> source > index) (Node.pastSources each))

    Assert.True(patches |> List.exists looped)
