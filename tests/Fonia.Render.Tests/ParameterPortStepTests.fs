module Fonia.Render.Tests.ParameterPortStepTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// The test-only producer of a port's values: what a caller lends for a port at a sample of the whole call, with the awkward numbers among them.
/// </summary>
/// <param name="port">The port's number in the plan's canonical order.</param>
/// <param name="index">The index of the sample from the start of the whole call.</param>
/// <returns>A number: a minus zero, a not-a-number with a payload, an infinity, the smallest subnormal or a finite number that is different for each port and sample.</returns>
let private produced port index =
    match index % 13 with
    | 3 -> -0.0f
    | 5 -> BitConverter.UInt32BitsToSingle(0x7FC00123u + uint32 port)
    | 7 -> if port % 2 = 0 then Single.PositiveInfinity else Single.NegativeInfinity
    | 9 -> BitConverter.UInt32BitsToSingle(1u + uint32 port)
    | _ -> float32 (index * (port + 3)) * 0.37f - 5.0f

/// <summary>
/// The test-only producer without a not-a-number, an infinity or a zero.
/// </summary>
/// <param name="port">The port's number.</param>
/// <param name="index">The index of the sample from the start of the whole call.</param>
/// <returns>A finite number that differs for each port and sample.</returns>
let private finite port index = float32 (index * (port + 3) + port + 1) * 0.37f - 5.0f

/// <summary>
/// Lends blocks for a plan, each port written by a producer for the samples of a call that starts at a stated index of the whole.
/// </summary>
/// <param name="producer">The producer of a port's value at an index of the whole call.</param>
/// <param name="start">The index of the whole call where this call starts.</param>
/// <param name="capacity">The capacity of the blocks.</param>
/// <param name="plan">The plan.</param>
/// <returns>The blocks.</returns>
let private lent producer start capacity plan =
    let blocks = PortBlocks.defaults capacity plan

    for port in 0 .. PortBlocks.count blocks - 1 do
        let block = PortBlocks.written port blocks

        for index in 0 .. block.Length - 1 do
            block[index] <- producer port (start + index)

    blocks

/// <summary>
/// One call of the step with lent blocks, into outputs filled with the sentinel first.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="workspace">The workspace.</param>
/// <param name="blocks">The blocks lent.</param>
/// <param name="state">The state before.</param>
/// <param name="length">The samples of the call.</param>
/// <returns>The result of the step, the first output and the second.</returns>
let private called plan workspace blocks state length =
    let first = Array.create length sentinel
    let second = Array.create length sentinel
    Stepping.runWith plan workspace blocks state (Span<float32>(first)) (Span<float32>(second)), first, second

/// <summary>
/// A one-node patch of a port gives the lent block back bit for bit, whatever the length of the call, across the inner block's cap.
/// </summary>
[<Fact>]
let ``a lent block is given back bit for bit at any call length`` () =
    let plan = planOfPatch (Patch.parameterPort "x" Level 0.25f)
    same 128 (Plan.innerBlockCap plan)

    for length in [ 0; 1; 2; 127; 128; 129; 255; 256; 257; 300; 1000 ] do
        let blocks = lent produced 0 length plan

        match called plan (workspaceOf plan) blocks (initialOf plan) length with
        | Ok _, first, _ -> same (Array.init length (produced 0) |> bitsOf) (bitsOf first)
        | Error fault, _, _ -> Assert.Fail $"a step of length {length} was refused: %A{fault}"

/// <summary>
/// Blocks longer than the call serve it from their first sample.
/// </summary>
[<Fact>]
let ``blocks longer than the call are read from their first sample`` () =
    let plan = planOfPatch (Patch.parameterPort "x" Level 0.25f)
    let blocks = lent produced 0 500 plan

    for length in [ 1; 128; 129; 300; 500 ] do
        match called plan (workspaceOf plan) blocks (initialOf plan) length with
        | Ok _, first, _ -> same (Array.init length (produced 0) |> bitsOf) (bitsOf first)
        | Error fault, _, _ -> Assert.Fail $"a step of length {length} was refused: %A{fault}"

/// <summary>
/// A call cut anywhere into calls of its own, each lent blocks of the values of its own samples, gives the bits of the whole call.
/// </summary>
[<Fact>]
let ``a call cut anywhere gives the bits of the whole call`` () =
    let plan = planOfPatch (Patch.parameterPort "x" Level 0.25f)
    let whole = Array.init 700 (produced 0) |> bitsOf

    for cuts in [ [ 1 ]; [ 7 ]; [ 128 ]; [ 127; 129; 128; 1 ]; [ 300; 400 ]; [ 700 ]; [ 129 ]; [ 3; 250; 2 ] ] do
        let workspace = workspaceOf plan

        let rec go position pending state collected =
            match position >= 700, pending with
            | true, _ -> List.rev collected |> Array.concat
            | false, [] -> go position cuts state collected
            | false, cut :: rest ->
                let length = min cut (700 - position)

                match called plan workspace (lent produced position length plan) state length with
                | Ok next, first, _ -> go (position + length) rest next (first :: collected)
                | Error fault, _, _ -> failwith $"a step of the test is refused: %A{fault}"

        same whole (bitsOf (go 0 cuts (initialOf plan) []))

/// <summary>
/// The ports are laid out in the plan's order, by name, whatever the order the patch was built in.
/// </summary>
[<Fact>]
let ``a port's block is the one of its place in the canonical order`` () =
    for patch in [ Operators.alongside (Patch.parameterPort "b" Level 1.0f) (Patch.parameterPort "a" Level 2.0f)
                   Operators.alongside (Patch.parameterPort "b" Level 1.0f) (Patch.parameterPort "a" Level 2.0f) ] do
        let plan = planOfPatch patch
        let blocks = lent produced 0 300 plan

        match called plan (workspaceOf plan) blocks (initialOf plan) 300 with
        | Ok _, first, second ->
            same (Array.init 300 (produced 1) |> bitsOf) (bitsOf first)
            same (Array.init 300 (produced 0) |> bitsOf) (bitsOf second)
        | Error fault, _, _ -> Assert.Fail $"a step was refused: %A{fault}"

/// <summary>
/// Several ports feed the rest of a patch: the product of two ports is the product of their blocks.
/// </summary>
[<Fact>]
let ``two ports feed a product sample by sample`` () =
    let plan = planOfPatch (Operators.sequence (Operators.alongside (Patch.parameterPort "b" Level 1.0f) (Patch.parameterPort "a" Level 2.0f)) Patch.multiply)
    let blocks = lent finite 0 300 plan

    match called plan (workspaceOf plan) blocks (initialOf plan) 300 with
    | Ok _, first, _ -> same (Array.init 300 (fun index -> finite 0 index * finite 1 index) |> bitsOf) (bitsOf first)
    | Error fault, _, _ -> Assert.Fail $"a step was refused: %A{fault}"

/// <summary>
/// A step whose blocks do not fit its plan is refused, and one whose plan has no port runs as it did.
/// </summary>
[<Fact>]
let ``blocks that do not fit the plan are refused`` () =
    let plan = planOfPatch (Patch.parameterPort "x" Level 0.25f)
    let state = initialOf plan
    let workspace = workspaceOf plan
    let first = Array.zeroCreate 200

    let refused blocks length =
        match Stepping.runWith plan workspace blocks state (Span<float32>(first, 0, length)) (Span<float32>()) with
        | Error fault -> fault = PortsDoNotFit
        | Ok _ -> false

    Assert.True(refused PortBlocks.none 10)
    Assert.True(refused (PortBlocks.defaults 300 (planOfPatch (Operators.alongside (Patch.parameterPort "a" Level 0.0f) (Patch.parameterPort "b" Level 0.0f)))) 10)
    Assert.True(refused (PortBlocks.defaults 100 plan) 101)
    Assert.True(refused (PortBlocks.defaults 0 plan) 1)
    Assert.False(refused (PortBlocks.defaults 100 plan) 100)

    match Stepping.run plan workspace state (Span<float32>(first)) (Span<float32>()) with
    | Error PortsDoNotFit -> ()
    | other -> Assert.Fail $"run on a plan with a port gave %A{other}"

    let quiet = planOfPatch (Patch.constant 1.0f)
    let silent = Array.zeroCreate 50

    match Stepping.runWith quiet (workspaceOf quiet) (PortBlocks.defaults 0 quiet) (initialOf quiet) (Span<float32>(silent)) (Span<float32>()) with
    | Ok _ -> same (Array.create 50 1.0f |> bitsOf) (bitsOf silent)
    | Error fault -> Assert.Fail $"a plan with no port was refused: %A{fault}"

    same 0 (PortBlocks.count (PortBlocks.defaults 10 quiet))

/// <summary>
/// A call longer than the lent capacity is refused before anything is written, even when its first inner blocks would have fitted.
/// </summary>
[<Fact>]
let ``a call longer than the lent capacity is refused before any output is written`` () =
    let shortDelay = Operators.sequence (Patch.parameterPort "x" Level 0.25f) (Patch.delay (key "d") (float 1 / 48000.0))
    let twoOutputs = Operators.alongside (Patch.parameterPort "x" Level 0.25f) (Patch.parameterPort "y" Level 0.5f)
    same 1 (Plan.innerBlockCap (planOfPatch shortDelay))

    for patch, capacity, length in [ shortDelay, 100, 101; shortDelay, 100, 400; shortDelay, 0, 1; twoOutputs, 100, 200; Patch.parameterPort "x" Level 0.25f, 127, 129 ] do
        let plan = planOfPatch patch
        let first = Array.create length sentinel
        let second = Array.create length sentinel

        match Stepping.runWith plan (workspaceOf plan) (PortBlocks.defaults capacity plan) (initialOf plan) (Span<float32>(first)) (Span<float32>(second)) with
        | Error PortsDoNotFit ->
            same (Array.create length (BitConverter.SingleToUInt32Bits sentinel)) (bitsOf first)
            same (Array.create length (BitConverter.SingleToUInt32Bits sentinel)) (bitsOf second)
        | other -> Assert.Fail $"a call of {length} over blocks of {capacity} gave %A{other}"

/// <summary>
/// The blocks made for a plan hold each port's default in every sample, and a port the blocks do not have is an empty block.
/// </summary>
[<Fact>]
let ``blocks made for a plan hold the defaults`` () =
    let plan = planOfPatch (Operators.sequence (Operators.alongside (Patch.parameterPort "b" Level 1.5f) (Patch.parameterPort "a" Level -0.0f)) Patch.add)
    let blocks = PortBlocks.defaults 37 plan
    same 2 (PortBlocks.count blocks)
    same 37 (PortBlocks.capacity blocks)
    same (Array.create 37 (BitConverter.SingleToUInt32Bits -0.0f)) ((PortBlocks.written 0 blocks).ToArray() |> bitsOf)
    same (Array.create 37 (BitConverter.SingleToUInt32Bits 1.5f)) ((PortBlocks.written 1 blocks).ToArray() |> bitsOf)
    same 0 (PortBlocks.written 2 blocks).Length
    same 0 (PortBlocks.written -1 blocks).Length

/// <summary>
/// With no instance, a render gives every port its default, at any outer block length.
/// </summary>
[<Fact>]
let ``a render with no instance reads every default`` () =
    let patch = Operators.sequence (Operators.alongside (sineOf "s" 440.0) (Patch.parameterPort "g" Level 0.5f)) Patch.multiply
    let reference = Operators.sequence (sineOf "s" 440.0) (Patch.gain 0.5f)

    let outputOf blockLength made =
        match Render.inBlocks blockLength (specificationOf { draftFor made with LengthSamples = 1000L }) with
        | Ok rendering -> Rendering.output 0 rendering |> Option.get |> _.ToArray() |> bitsOf
        | Error fault -> failwith $"a render of the test is refused: %A{fault}"

    let expected = outputOf 4096 reference

    for blockLength in [ 1; 7; 127; 128; 129; 300; 1000; 4096 ] do
        same expected (outputOf blockLength patch)

    match Render.run (specificationOf { draftFor (Patch.parameterPort "g" Level 0.25f) with LengthSamples = 10L }) with
    | Ok rendering -> same (Array.create 10 (BitConverter.SingleToUInt32Bits 0.25f)) (Rendering.output 0 rendering |> Option.get |> _.ToArray() |> bitsOf)
    | Error fault -> Assert.Fail $"a render was refused: %A{fault}"

/// <summary>
/// The patch with each port replaced by a constant of its default.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The patch with the same table but for the replaced nodes.</returns>
let private withConstants patch =
    settled
        { draftOf patch with
            Nodes =
                Patch.nodes patch
                |> List.map (fun each ->
                    match each.Prim with
                    | Prim.ParameterPort(_, _, value) -> { each with Prim = Prim.Constant value }
                    | _ -> each) }

/// <summary>
/// On generated closed patches that draw ports, a render at the defaults gives the bits of the same patch with a constant for each port, at two outer block lengths.
/// </summary>
[<Property(MaxTest = 200)>]
let ``generated patches with ports render as the same patches with constants`` () =
    Prop.forAll (Arb.fromGen ClosedPatchGen.wave1) (fun patch ->
        let outputs made blockLength =
            Render.inBlocks blockLength (specificationOf { draftFor made with LengthSamples = 400L })
            |> Result.map (fun rendering ->
                [ for index in 0 .. Rendering.outputCount rendering - 1 ->
                      Rendering.output index rendering |> Option.get |> _.ToArray() |> bitsOf ])

        outputs patch 128 = outputs (withConstants patch) 4096 && outputs patch 1 = outputs patch 129)
