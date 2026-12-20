module Fonia.Render.Tests.BlockLengthTests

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
open Fonia.Render.Tests.ClosedPatchGen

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
/// The bits of every output of a rendering and whether its final state is a given one.
/// </summary>
/// <param name="rendering">The rendering.</param>
/// <returns>The bit patterns of the outputs, in order.</returns>
let private bitsOfOutputs rendering =
    [ for index in 0 .. Rendering.outputCount rendering - 1 ->
          match Rendering.output index rendering with
          | Some samples -> bitsOf (samples.ToArray())
          | None -> [||] ]

/// <summary>
/// Whether two renderings of one specification are the same: every output bit for bit, and the final state by content.
/// </summary>
/// <param name="whole">The rendering in one block.</param>
/// <param name="other">The rendering in blocks.</param>
/// <returns>True when they agree.</returns>
let private agree whole other =
    bitsOfOutputs whole = bitsOfOutputs other
    && State.equal (Rendering.finalState whole) (Rendering.finalState other)

/// <summary>
/// The outer block lengths at which a patch whose delays are given is rendered: the pinned lengths, one less, equal and one more than
/// each delay and than its double, and the whole length.
/// </summary>
/// <param name="delays">The delays of the patch.</param>
/// <param name="length">The whole length.</param>
/// <returns>The lengths, at least one each, without repeats.</returns>
let private lengthsFor delays length =
    [ yield! [ 1; 2; 3; 7; 64; 127; 128; 129; 1000 ]
      for delay in delays do
          for around in [ delay - 1; delay; delay + 1; 2 * delay - 1; 2 * delay; 2 * delay + 1 ] do
              yield around
      yield int length ]
    |> List.filter (fun each -> each >= 1)
    |> List.distinct

/// <summary>
/// The delays of a patch.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The delay in samples of each delay node.</returns>
let private delaysOf patch =
    Patch.nodes patch |> List.choose (fun each -> delaySamplesOf each.Prim)

/// <summary>
/// Whether a patch renders to the same bits and the same final state at every outer block length of the list for it.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <param name="patch">The patch.</param>
/// <returns>The lengths that disagree with the whole.</returns>
let private disagreeing length patch =
    let whole = renderedIn patch length (int length)

    lengthsFor (delaysOf patch) length
    |> List.filter (fun blockLength -> not (agree whole (renderedIn patch length blockLength)))

let private nested =
    let inner = feedbackOf "inner" 2 0.25f
    let loop = Operators.sequence (Operators.alongside (Patch.gain 0.5f) Patch.wire) Patch.add
    let body = Operators.sequence loop inner
    Operators.sequence (sineOf "source" 330.0) (Operators.recursion (key "outer") (LoopThrough.Delay(real64 (float 3 / 48000.0))) body)

let private fixedPatches =
    [ "nested recursion", nested
      "a feedback of one sample", echoOf "one" 1 0.75f (sineOf "a" 440.0)
      "a feedback of one sample inside a feedback of two", Operators.sequence (sineOf "s" 330.0) (Operators.recursion (key "outer") (LoopThrough.Delay(real64 (float 1 / 48000.0))) (Operators.sequence (Operators.alongside (Patch.gain 0.5f) Patch.wire) (Operators.sequence Patch.add (feedbackOf "inner" 2 0.25f))))
      "two feedbacks in series", echoOf "two" 5 0.5f (echoOf "one" 129 0.5f (Patch.noise (NoiseKey.ofSeed 2UL 2UL)))
      "a feedback and a delay that feeds forward", Operators.sequence (echoOf "e" 31 0.75f (sineOf "a" 440.0)) (Patch.delay (key "d") (float 33 / 48000.0))
      "a feedback of 128 samples", echoOf "e" 128 0.5f (Patch.noise (NoiseKey.ofSeed 2UL 2UL))
      "a feedback of 129 samples", echoOf "e" 129 0.5f (Patch.noise (NoiseKey.ofSeed 2UL 2UL))
      "a feedback of 127 samples", echoOf "e" 127 0.5f (Patch.noise (NoiseKey.ofSeed 2UL 2UL)) ]

/// <summary>
/// Every primitive renders to the same bits and the same final state in outer blocks of every pinned length.
/// </summary>
[<Fact>]
let ``every primitive renders the same at every block length`` () =
    for name, patch in everyPrimitive do
        same (name, []) (name, disagreeing 1000L patch)

/// <summary>
/// The fixed patches (nested recursion, a feedback of one sample, one inside another, feedbacks in series, feedbacks around the
/// block length) render the same at lengths around every delay in them.
/// </summary>
[<Fact>]
let ``fixed patches with feedback render the same at lengths around every delay`` () =
    for name, patch in fixedPatches do
        same (name, []) (name, disagreeing 1300L patch)

/// <summary>
/// An outer block length of 1, the whole render in one block, and `run` give the same samples for a long render of a feedback of
/// one sample, where every inner block is one sample.
/// </summary>
[<Fact>]
let ``a feedback of one sample renders the same sample by sample as in one block`` () =
    let patch = echoOf "one" 1 0.75f (sineOf "a" 440.0)
    let whole = renderedIn patch 12000L 12000
    Assert.True(agree whole (renderedIn patch 12000L 1))
    Assert.True(agree whole (renderedIn patch 12000L Render.standardBlockLength))

/// <summary>
/// A state taken in the middle and stepped to the end gives the same samples and the same final state as the straight run, for
/// cuts at the edges of the inner blocks and away from them.
/// </summary>
[<Fact>]
let ``a state taken in the middle replays to the same samples and final state`` () =
    for name, patch in fixedPatches @ everyPrimitive do
        let plan = planOfPatch patch
        let workspace = workspaceOf plan
        let straight, _, straightState = renderCuts plan 700 [ 700 ]

        for middle in [ 1; 2; 3; 127; 128; 129; 333; 699 ] do
            let head, _, state = stepBlock plan workspace (initialOf plan) middle
            let tail, _, final = stepBlock plan workspace state (700 - middle)
            same (name, middle, bitsOf straight) (name, middle, bitsOf (Array.append head tail))
            Assert.True(State.equal straightState final, $"{name} cut at {middle}: the final state differs")

/// <summary>
/// For generated patches of the first wave's generator, closed with one or two outputs, any single outer block length gives the same
/// bits and final state as one block, and so do the lengths around every delay.
/// </summary>
[<Property(MaxTest = 120)>]
let ``generated patches render the same at any block length`` () =
    Prop.forAll (Arb.fromGen (Gen.zip wave1 (Gen.choose (1, 300)))) (fun (patch, blockLength) ->
        let whole = renderedIn patch 500L 500
        agree whole (renderedIn patch 500L blockLength) && List.isEmpty (disagreeing 500L patch))

/// <summary>
/// For generated echo patches (feedbacks of many lengths in series and in sums, with delays that feed forward) any list of block
/// lengths, taken in turn, gives the same bits and final state as one block.
/// </summary>
[<Property(MaxTest = 120)>]
let ``generated echo patches render the same in any cut`` () =
    let cuts = Gen.nonEmptyListOf (Gen.choose (1, 300))

    Prop.forAll (Arb.fromGen (Gen.zip (echoed "g" 3) cuts)) (fun (patch, cut) ->
        let plan = planOfPatch patch
        let whole, _, wholeState = renderCuts plan 600 [ 600 ]
        let pieces, _, state = renderCuts plan 600 cut
        bitsOf whole = bitsOf pieces && State.equal wholeState state)

/// <summary>
/// For generated echo patches the render at lengths around every delay is the same as one block.
/// </summary>
[<Property(MaxTest = 80)>]
let ``generated echo patches render the same around every delay`` () =
    Prop.forAll (Arb.fromGen (echoed "g" 3)) (fun patch -> List.isEmpty (disagreeing 600L patch))
