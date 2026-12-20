module Fonia.Render.Tests.RenderTests

open Xunit
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// The render specification of a patch at 48000 hertz for a stated number of samples.
/// </summary>
/// <param name="patch">The patch.</param>
/// <param name="length">The number of samples.</param>
/// <returns>The specification.</returns>
let private specificationOfLength patch length =
    specificationOf { draftFor patch with LengthSamples = length }

/// <summary>
/// A rendering that must be made.
/// </summary>
/// <param name="blockLength">The outer block length.</param>
/// <param name="specification">The specification.</param>
/// <returns>The rendering.</returns>
let private renderedIn blockLength specification =
    match Render.inBlocks blockLength specification with
    | Ok rendering -> rendering
    | Error fault -> failwith $"a render of the test is refused: %A{fault}"

/// <summary>
/// The bit patterns of an output of a rendering that must have it.
/// </summary>
/// <param name="index">The output.</param>
/// <param name="rendering">The rendering.</param>
/// <returns>The patterns.</returns>
let private bitsOfOutput index rendering =
    match Rendering.output index rendering with
    | Some samples -> bitsOf (samples.ToArray())
    | None -> failwith $"the rendering has no output {index}"

/// <summary>
/// A constant patch renders to as many samples as the specification's length, and the final clock is that length.
/// </summary>
[<Fact>]
let ``a render gives as many samples as the length and ends at that clock`` () =
    for length in [ 1L; 2L; 127L; 128L; 129L; 1000L; 5000L ] do
        let rendering = renderedIn 128 (specificationOfLength (Patch.constant 0.5f) length)
        same (Array.create (int length) 0.5f |> bitsOf) (bitsOfOutput 0 rendering)
        same length (int64 (State.clock (Rendering.finalState rendering)))
        same 1 (Rendering.outputCount rendering)

/// <summary>
/// A patch with two outputs gives two sets of samples.
/// </summary>
[<Fact>]
let ``two outputs give two sets of samples`` () =
    let patch = Operators.alongside (Patch.constant 1.0f) (Patch.constant 2.0f)

    match Render.run (specificationOfLength patch 300L) with
    | Error fault -> Assert.Fail $"refused: %A{fault}"
    | Ok rendering ->
        same 2 (Rendering.outputCount rendering)
        same (bitsOf (Array.create 300 1.0f)) (bitsOfOutput 0 rendering)
        same (bitsOf (Array.create 300 2.0f)) (bitsOfOutput 1 rendering)
        same true (Rendering.output 2 rendering |> Option.isNone)

/// <summary>
/// Rendering twice gives the same bits and the same final state: render is pure for its caller.
/// </summary>
[<Fact>]
let ``rendering twice gives the same bits and the same final state`` () =
    for name, patch in everyPrimitive do
        let specification = specificationOfLength patch 900L
        let one = renderedIn 128 specification
        let two = renderedIn 128 specification
        same (name, bitsOfOutput 0 one) (name, bitsOfOutput 0 two)
        Assert.True(State.equal (Rendering.finalState one) (Rendering.finalState two), name)

/// <summary>
/// `run` is `inBlocks` in the standard outer length.
/// </summary>
[<Fact>]
let ``run is the render in the standard outer block length`` () =
    let specification = specificationOfLength (echoOf "e" 200 0.5f (sineOf "a" 440.0)) 9000L

    match Render.run specification with
    | Error fault -> Assert.Fail $"refused: %A{fault}"
    | Ok rendering ->
        let same' = renderedIn Render.standardBlockLength specification
        same (bitsOfOutput 0 same') (bitsOfOutput 0 rendering)

/// <summary>
/// A block length below one is refused by value.
/// </summary>
[<Fact>]
let ``an outer block length below one is refused`` () =
    let specification = specificationOfLength (Patch.constant 1.0f) 10L

    for length in [ 0; -1; -100 ] do
        match Render.inBlocks length specification with
        | Error(OuterBlockLengthBelowOne found) -> same length found
        | other -> Assert.Fail $"expected OuterBlockLengthBelowOne for {length}, got %A{other}"

/// <summary>
/// A patch that does not compile is refused with the faults of compile.
/// </summary>
[<Fact>]
let ``a patch that does not compile is refused with the faults of compile`` () =
    let open' = Patch.wire
    let specification = specificationOfLength open' 10L

    match Render.run specification with
    | Error(PlanRefused faults) -> Assert.NotEmpty faults
    | other -> Assert.Fail $"expected PlanRefused, got %A{other}"

/// <summary>
/// A delay's source keeps its slot while the steps that follow it run: an echo on noise, then a gain, next to a chain of a sine, two
/// gains and a phase-modulated oscillator whose steps come after the echo's sum in the table and take a slot of their own, gives the
/// textbook loop and the kernels' own chain, bit for bit.
/// </summary>
[<Fact>]
let ``a delay's source keeps its slot while later steps run`` () =
    let noiseKey = Fonia.Primitives.NoiseKey.ofSeed 5UL 2UL
    let echo = Operators.sequence (echoOf "e" 3 0.75f (Patch.noise noiseKey)) (Patch.gain 0.5f)
    let gains = Operators.sequence (Patch.gain 0.5f) (Patch.gain 0.5f)
    let carrier = Patch.operator (key "o") (steady 220.0) 0.25f
    let chain = Operators.sequence (Operators.sequence (sineOf "c" 330.0) gains) carrier
    let plan = planOfPatch (Operators.alongside echo chain)

    let noise = Array.init 600 (fun index -> Fonia.Primitives.NoiseSample.sampleAt noiseKey (uint64 index))
    let expectedFirst = textbookLoop 3 0.75f noise |> Array.map (fun value -> value * 0.5f)
    let sine = Array.zeroCreate 600
    let rate = rateOf 48000
    let sinePitch = Fonia.Primitives.Pitch.held rate (330.0 * 1.0<Fonia.Primitives.hertz>)
    let carrierPitch = Fonia.Primitives.Pitch.held rate (220.0 * 1.0<Fonia.Primitives.hertz>)
    let zero = Fonia.Kernels.Phase.zero
    let start = 0L<Fonia.Primitives.sample>
    Fonia.Primitives.SineOscillator.fillLanes sinePitch zero start (System.Span<float32>(sine)) |> ignore
    let modulation = sine |> Array.map (fun value -> value * 0.5f * 0.5f)
    let expectedSecond = Array.zeroCreate 600

    Fonia.Primitives.PhaseModulation.fillLanes
        carrierPitch
        0.25f
        zero
        start
        (System.ReadOnlySpan<float32>(modulation))
        (System.Span<float32>(expectedSecond))
    |> ignore

    for cuts in [ [ 600 ]; [ 3 ]; [ 7 ]; [ 128 ] ] do
        let first, second, _ = renderCuts plan 600 cuts
        same (cuts, bitsOf expectedFirst) (cuts, bitsOf first)
        same (cuts, bitsOf expectedSecond) (cuts, bitsOf second)
