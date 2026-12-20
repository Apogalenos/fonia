module Fonia.Render.Tests.CutOffInHertzTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Primitives.Tests.MovingReference
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// The bit pattern of a single-precision number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The 32 bits.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

/// <summary>
/// Rule R8 by hand: a cut-off in hertz becomes the kernel's fraction of the rate as the float64 quotient narrowed once; the values come from a table made by the independent Python (numpy float32 of the float64 quotient), and the first four rows are a tenth and a hundredth, which no arithmetic can get wrong by a bit.
/// </summary>
[<Fact>]
let ``the cut-off in hertz becomes the fraction of the rate by the stored table`` () =
    let table =
        [ 4800.0f, 48000, 0x3dcccccdu
          9600.0f, 96000, 0x3dcccccdu
          19200.0f, 192000, 0x3dcccccdu
          441.0f, 44100, 0x3c23d70au
          1000.0f, 44100, 0x3cb9c278u
          1000.0f, 44101, 0x3cb9c164u
          1234.5f, 44101, 0x3ce550a9u
          20000.0f, 192000, 0x3dd55555u
          7.0f, 44100, 0x392670cdu
          333.25f, 96000, 0x3b637fa9u
          19845.0f, 44100, 0x3ee66666u
          21600.0f, 48000, 0x3ee66666u
          20000.0f, 44100, 0x3ee83315u
          440.0f, 88200, 0x3ba377eeu
          3000.0f, 8000, 0x3ec00000u
          1000.0f, 22050, 0x3d39c278u ]

    for hertz, rate, expected in table do
        let made = MovingStateVariableFilter.fractionOfHertz (rateOf rate) hertz
        same expected (bitsOf made)

/// <summary>
/// A not-a-number, the infinities and minus zero keep their kind through the conversion; the kernel holds them afterwards.
/// </summary>
[<Fact>]
let ``the conversion keeps the special values as they are`` () =
    let at = MovingStateVariableFilter.fractionOfHertz (rateOf 44100)
    Assert.True(Single.IsNaN(at Single.NaN))
    same Single.PositiveInfinity (at Single.PositiveInfinity)
    same Single.NegativeInfinity (at Single.NegativeInfinity)
    same 0x80000000u (bitsOf (at -0.0f))

let private signalLength = 2048

/// <summary>
/// The cut-off in hertz of a sample of the test's recording: the sweep from below zero to above the range, with a special value or an edge of the range at every 256th.
/// </summary>
/// <param name="rate">The rate of the render in hertz.</param>
/// <param name="index">The sample index.</param>
/// <returns>The cut-off in hertz.</returns>
let private edgeHertz rate index =
    match index % 256 with
    | 0 ->
        [| Single.NaN
           Single.PositiveInfinity
           Single.NegativeInfinity
           -0.0f
           1.0e30f
           float32 (0.45 * float rate)
           BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits(float32 (0.45 * float rate)) + 1)
           1.0f |].[index / 256 % 8]
    | _ -> float32 ((-0.1 + 0.7 * (float index / float signalLength)) * float rate)

/// <summary>
/// What the kernel gives for a signal and a block of fractions, from the first state in one call.
/// </summary>
/// <param name="output">The response written.</param>
/// <param name="quality">The quality.</param>
/// <param name="fractions">The cut-off of each sample as a fraction of the rate.</param>
/// <param name="signal">The signal.</param>
/// <returns>The block written.</returns>
let private throughKernel output quality fractions signal =
    let damping =
        match StateVariableDamping.create quality with
        | Ok made -> made
        | Error faults -> failwith $"a quality of the test is refused: %A{faults}"

    let heard = Array.append Array.empty<float32> signal
    let steps = Array.append Array.empty<float32> fractions
    let target = Array.zeroCreate<float32> (Array.length heard)

    MovingStateVariableFilter.fill
        output
        damping
        StateVariableFilter.initial
        (ReadOnlySpan<float32> steps)
        (Span<float32>(Array.zeroCreate<float32> (Array.length heard)))
        (ReadOnlySpan<float32> heard)
        (Span<float32> target)
    |> ignore

    target

/// <summary>
/// What a signal gives through the node over a patch cut-off, at a rate, in blocks of the given lengths.
/// </summary>
/// <param name="rate">The rate of the render and of the clips.</param>
/// <param name="cutOff">The patch of no input and one output that gives the cut-off in hertz.</param>
/// <param name="output">The response written.</param>
/// <param name="quality">The quality.</param>
/// <param name="signal">The signal, played from a clip.</param>
/// <param name="cuts">The lengths of the blocks.</param>
/// <returns>The block rendered.</returns>
let private throughNode rate cutOff output quality signal cuts =
    let patch =
        Operators.sequence
            (Operators.alongside (Patch.sampleSource (Clip.ofSamples rate signal)) cutOff)
            (Patch.stateVariableFilter (key "sv") output quality)

    match Compile.compile (specificationOf { draftFor patch with RateHertz = rate; LengthSamples = int64 (Array.length signal) }) with
    | Error faults -> failwith $"the patch of the test is refused: %A{faults}"
    | Ok plan ->
        let first, _, _ = renderCuts plan (Array.length signal) cuts
        first

let private pinnedRates = [ 44100; 48000; 88200; 96000; 192000; 44101; 22050 ]

let private cuts = [ [ signalLength ]; [ 1 ]; [ 7 ]; [ 127; 128; 129 ]; [ 31; 33; 64 ] ]

/// <summary>
/// The node driven by a recording of hertz, with every special value and both edges of the range among its samples, gives the kernel's output fed the fractions of rule R8, bit for bit, at every pinned rate and a rate that is no multiple of anything, in every response and every cut of the block.
/// </summary>
[<Fact>]
let ``the node in hertz is the kernel fed the fractions of the rule at every rate`` () =
    let noise = Array.init signalLength noiseAt

    for rate in pinnedRates do
        let hertz = Array.init signalLength (edgeHertz rate)
        let fractions = hertz |> Array.map (fun each -> float32 (float each / float rate))

        for output in [ LowPassOutput; BandPassOutput; HighPassOutput ] do
            let expected = throughKernel output 3.0 fractions noise |> Array.map bitsOf

            for cut in cuts do
                let produced =
                    throughNode rate (Patch.sampleSource (Clip.ofSamples rate hertz)) output 3.0 noise cut |> Array.map bitsOf

                same expected produced

/// <summary>
/// The node over a constant in hertz gives the kernel fed the one fraction of the rule, at every pinned rate.
/// </summary>
[<Fact>]
let ``a constant cut-off in hertz is the kernel fed one fraction at every rate`` () =
    let noise = Array.init signalLength noiseAt

    for rate in pinnedRates do
        let fraction = float32 (1000.0 / float rate)
        let expected = throughKernel LowPassOutput 0.7071067811865476 (Array.create signalLength fraction) noise |> Array.map bitsOf

        let produced =
            throughNode rate (Patch.constant 1000.0f) LowPassOutput 0.7071067811865476 noise [ 127; 128; 129 ] |> Array.map bitsOf

        same expected produced

/// <summary>
/// The same hertz at two rates is two different fractions: a cut-off of 1000 hertz at 44100 and at 96000 does not give one output.
/// </summary>
[<Fact>]
let ``the same cut-off in hertz is a different filter at a different rate`` () =
    let noise = Array.init signalLength noiseAt
    let at rate = throughNode rate (Patch.constant 1000.0f) LowPassOutput 3.0 noise [ 128 ]

    Assert.NotEqual<float32[]>(at 44100, at 96000)
