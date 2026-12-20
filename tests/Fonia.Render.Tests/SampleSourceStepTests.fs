module Fonia.Render.Tests.SampleSourceStepTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// A recording of distinct numbers at 48000 hertz with a minus zero and a not-a-number with a payload among them.
/// </summary>
/// <param name="count">The number of samples.</param>
/// <returns>The samples.</returns>
let private samplesOf count =
    Array.init count (fun index ->
        match index with
        | 3 -> -0.0f
        | 5 -> BitConverter.UInt32BitsToSingle 0x7FC00123u
        | other -> float32 other * 0.25f + 1.0f)

/// <summary>
/// What a recording played alone gives over a length, by the rendering of the engine in blocks of the given lengths.
/// </summary>
/// <param name="samples">The samples of the recording.</param>
/// <param name="length">The number of samples rendered.</param>
/// <param name="cuts">The lengths of the blocks.</param>
/// <returns>The first output.</returns>
let private rendered samples length cuts =
    let plan = planOfPatch (Patch.sampleSource (Clip.ofSamples 48000 samples))
    let first, _, _ = renderCuts plan length cuts
    first

/// <summary>
/// The recording by hand: its samples, then positive zero to the length.
/// </summary>
/// <param name="samples">The samples.</param>
/// <param name="length">The length.</param>
/// <returns>The block.</returns>
let private expected samples length =
    Array.init length (fun index ->
        match index < Array.length samples with
        | true -> samples[index]
        | false -> 0.0f)

/// <summary>
/// A patch of the source alone renders the recording bit for bit and silence after its end, at every block length and across the seams.
/// </summary>
[<Fact>]
let ``a recording renders bit for bit and is silent after its end at any block length`` () =
    let samples = samplesOf 300

    for cuts in [ [ 1 ]; [ 7 ]; [ 128 ]; [ 299; 1; 2 ]; [ 300 ]; [ 301 ]; [ 127; 129; 128; 1 ]; [ 500 ]; [ 4096 ] ] do
        same (patternsOf (expected samples 700)) (patternsOf (rendered samples 700 cuts))

/// <summary>
/// An empty recording is silence and one of a single sample is the sample then silence; a recording as long as the render is all of it.
/// </summary>
[<Fact>]
let ``an empty recording one sample and an exact fit render as they should`` () =
    same (Array.create 20 0u) (patternsOf (rendered [||] 20 [ 7 ]))
    same (patternsOf (expected [| 0.5f |] 9)) (patternsOf (rendered [| 0.5f |] 9 [ 4 ]))
    same (patternsOf (samplesOf 130)) (patternsOf (rendered (samplesOf 130) 130 [ 128; 2 ]))

/// <summary>
/// A sample source has no state: the plan has no cell and no ring, the state after a block is the same but for its clock, and a replay from the middle gives the same bits.
/// </summary>
[<Fact>]
let ``a sample source has no memory beyond the clock`` () =
    let samples = samplesOf 300
    let plan = planOfPatch (Patch.sampleSource (Clip.ofSamples 48000 samples))
    same [] (Plan.initialCells plan)
    same [] (Plan.rings plan)

    let workspace = workspaceOf plan
    let _, _, state = stepBlock plan workspace (initialOf plan) 150
    same [] (State.cells state)
    Assert.Empty(State.rings state)
    same 150L (int64 (State.clock state / 1L<sample>))

    let tail, _, _ = stepBlock plan workspace state 100
    same (patternsOf (Array.sub samples 150 100)) (patternsOf tail)

/// <summary>
/// A recording at another rate than the render's is refused by the whole render, with the typed fault of compile.
/// </summary>
[<Fact>]
let ``a render of a recording at another rate is refused by compile`` () =
    let patch = Patch.sampleSource (Clip.ofSamples 44100 (samplesOf 10))

    match Render.run (specificationOf (draftFor patch)) with
    | Error(PlanRefused [ ClipRateRefused(0, 44100, 48000) ]) -> ()
    | other -> Assert.Fail $"expected the rate refusal, got %A{other}"

/// <summary>
/// A recording through the echo of the reference renders as the echo does by the loop of its definition, from the recording by hand: the sum of the recording and the halved echo of what was written.
/// </summary>
[<Fact>]
let ``a recording through an echo is the recursion over the recording`` () =
    let samples = samplesOf 40 |> Array.map (fun value -> match Single.IsNaN value with | true -> 0.0f | false -> value)
    let plan = planOfPatch (echoOf "e" 8 0.5f (Patch.sampleSource (Clip.ofSamples 48000 samples)))
    let produced, _, _ = renderCuts plan 100 [ 128 ]

    let reference = Array.zeroCreate 100

    for index in 0 .. 99 do
        let dry = expected samples 100 |> Array.item index

        let delayed =
            match index >= 8 with
            | true -> reference[index - 8]
            | false -> 0.0f

        reference[index] <- 0.5f * delayed + dry

    same (patternsOf reference) (patternsOf produced)
