module Fonia.Render.Tests.FlowStepTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// A number of hertz as a typed flow value.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The frequency.</returns>
let private hz value = Fonia.Flow.Units.hertz value

/// <summary>
/// A number of seconds as a typed flow value.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The duration.</returns>
let private secs value = Fonia.Flow.Units.seconds value

/// <summary>
/// The bit patterns of a block.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The patterns.</returns>
let private patternsOf samples = Array.map BitConverter.SingleToUInt32Bits samples

let private sweep =
    Fonia.Flow.Flow.between (hz 220.0) (hz 880.0) (secs 0.1) Fonia.Flow.Ease.smooth

let private vibrato =
    Fonia.Flow.Flow.add
        (Fonia.Flow.Flow.constant (hz 440.0))
        (Fonia.Flow.Flow.scale (hz 12.0) (Fonia.Flow.Flow.sine (hz 5.0)))

let private legs =
    Fonia.Flow.Flow.sequence
        [ Fonia.Flow.Flow.forSeconds (secs 0.01) (Fonia.Flow.Flow.between (hz 100.0) (hz 200.0) (secs 0.01) Fonia.Flow.Ease.linear)
          Fonia.Flow.Flow.forSeconds (secs 0.02) (Fonia.Flow.Flow.constant (hz 250.0)) ]
        (Fonia.Flow.Flow.between (hz 300.0) (hz 50.0) (secs 0.05) Fonia.Flow.Ease.cubicInOut)

let private flowsUnderTest = [ "sweep", sweep; "vibrato", vibrato; "legs", legs ]

let private callLengths = [ 1; 64; 127; 128; 129; 4096 ]

let private total = 9000

/// <summary>
/// The patch of a flow: a leaf of no input and one output.
/// </summary>
/// <param name="flow">The flow.</param>
/// <returns>The patch.</returns>
let private flowPatch flow = Patch.flow (Fonia.Flow.Flow.expression flow)

/// <summary>
/// The values of a flow at the first samples of a sound at 48000 hertz, one sample at a time, by the flow's own scalar evaluation: the oracle of the vector form, itself held against the oracle's Python by the flow's tests.
/// </summary>
/// <param name="flow">The flow.</param>
/// <param name="count">The number of samples.</param>
/// <returns>The values.</returns>
let private expectedOf flow count =
    match Fonia.Flow.Plan.compile (rateOf 48000) (Fonia.Flow.Flow.expression flow) with
    | Error fault -> failwith $"the plan of the flow is refused: %A{fault}"
    | Ok made ->
        let target = Array.create count DelayRingSupport.sentinel
        Fonia.Flow.Evaluation.fillScalar made (Fonia.Flow.Evaluation.scratch made 128) 0L 0L 0 count target
        target

/// <summary>
/// A patch that is a flow renders the values of the flow at the instance's own clock from its start, at every call length: bit for bit the scalar evaluation, so that the vector form equals the scalar one and no cut of the call shows.
/// </summary>
[<Fact>]
let ``a flow renders its own values at any call length`` () =
    for name, flow in flowsUnderTest do
        let expected = patternsOf (expectedOf flow total)
        let plan = planOfPatch (flowPatch flow)

        for length in callLengths do
            let rendered, _, _ = renderCuts plan total [ length ]
            same (name, length, expected) (name, length, patternsOf rendered)

/// <summary>
/// Calls of unequal lengths in turn give the same bits as the one call: the flow is read from the clock and keeps nothing from one call to the next.
/// </summary>
[<Fact>]
let ``calls cut anywhere give the bits of one call`` () =
    for name, flow in flowsUnderTest do
        let plan = planOfPatch (flowPatch flow)
        let whole, _, _ = renderCuts plan total [ total ]
        let cut, _, _ = renderCuts plan total [ 1; 127; 129; 64; 128; 4096; 3 ]
        same (name, patternsOf whole) (name, patternsOf cut)
        Assert.True(Array.exists (fun pattern -> pattern <> 0u) (patternsOf whole), $"{name}: nothing was rendered")

/// <summary>
/// A flow that feeds a driven oscillator is the oscillator at the frequency the flow gives: a saw driven by the flow equals the saw driven by the same values lent as a constant-rate port block, at every call length.
/// </summary>
[<Fact>]
let ``a flow feeding a driven saw gives the saw of the flow's values`` () =
    let expectedFrequencies = expectedOf sweep total
    let driven = Patch.saw (NodeKey.named "saw") Tuning.Driven
    let flowPlan = planOfPatch (Operators.sequence (flowPatch sweep) driven)
    let portPlan = planOfPatch (Operators.sequence (Patch.parameterPort "pitch" Frequency 440.0f) driven)
    let blocks = PortBlocks.defaults total portPlan
    Array.blit expectedFrequencies 0 (PortBlocks.values blocks) 0 total

    let expected =
        let first = Array.zeroCreate total
        let second = Array.zeroCreate total

        match Stepping.runWith portPlan (workspaceOf portPlan) blocks (initialOf portPlan) (Span<float32>(first)) (Span<float32>(second)) with
        | Ok _ -> first
        | Error fault -> failwith $"the step is refused: %A{fault}"

    for length in callLengths do
        let rendered, _, _ = renderCuts flowPlan total [ length ]
        same (length, patternsOf expected) (length, patternsOf rendered)

/// <summary>
/// A flow that is static renders the bits of the number: a patch of a static flow and a patch of the constant it is give one block.
/// </summary>
[<Fact>]
let ``a static flow renders the bits of its number`` () =
    let constant = Fonia.Flow.Flow.constant (hz 220.0)
    let ofFlow, _, _ = renderCuts (planOfPatch (flowPatch constant)) 1000 [ 128 ]
    let ofNumber, _, _ = renderCuts (planOfPatch (Patch.constant 220.0f)) 1000 [ 128 ]
    same (patternsOf ofNumber) (patternsOf ofFlow)

/// <summary>
/// From one state a call run twice gives the same block and then, continuing from the state each gave, the same next block, which is also the block of the one long call: the state holds nothing the flow writes, and the workspace holds nothing that carries over.
/// </summary>
[<Fact>]
let ``a state continued twice gives the same blocks`` () =
    for name, flow in flowsUnderTest do
        let plan = planOfPatch (flowPatch flow)
        let workspace = workspaceOf plan
        let start = initialOf plan

        let call state length =
            let first = Array.zeroCreate length
            let second = Array.zeroCreate length

            match Stepping.run plan workspace state (Span<float32>(first)) (Span<float32>(second)) with
            | Ok next -> first, next
            | Error fault -> failwith $"the step is refused: %A{fault}"

        let a1, after1 = call start 1500
        let a2, after2 = call start 1500
        let b1, _ = call after1 1500
        let b2, _ = call after2 1500
        let long, _ = call start 3000
        same (name, patternsOf a1) (name, patternsOf a2)
        same (name, patternsOf b1) (name, patternsOf b2)
        same (name, patternsOf long) (name, patternsOf (Array.append a1 b1))
        Assert.True(Array.exists (fun pattern -> pattern <> 0u) (patternsOf long), $"{name}: nothing was rendered")

/// <summary>
/// A workspace made for a plan with no flow does not fit a plan that has one, though its slots are as many and as long: the step refuses it whole, before anything is written.
/// </summary>
[<Fact>]
let ``a workspace without the storage of a flow is refused`` () =
    let flowPlan = planOfPatch (flowPatch vibrato)
    let bare = workspaceOf (planOfPatch (Patch.constant 1.0f))
    let first = Array.create 64 DelayRingSupport.sentinel
    let second = Array.create 64 DelayRingSupport.sentinel

    match Stepping.run flowPlan bare (initialOf flowPlan) (Span<float32>(first)) (Span<float32>(second)) with
    | Error WorkspaceDoesNotFit -> same true (Array.forall (fun pattern -> pattern = BitConverter.SingleToUInt32Bits DelayRingSupport.sentinel) (patternsOf first))
    | other -> Assert.Fail $"expected a refusal of the workspace: %A{other}"

/// <summary>
/// A flow at the largest size a plan allows has a workspace of its own size: the storage lent follows the flow with the most nodes of the plan.
/// </summary>
[<Fact>]
let ``the workspace lends as many slots as the largest flow has nodes`` () =
    let plan = planOfPatch (flowPatch vibrato)

    match Fonia.Flow.Plan.compile (rateOf 48000) (Fonia.Flow.Flow.expression vibrato) with
    | Ok made -> same (Fonia.Flow.Plan.nodeCount made) (Workspace.flowSlotCount (workspaceOf plan))
    | Error fault -> failwith $"the plan of the flow is refused: %A{fault}"

    same 0 (Workspace.flowSlotCount (workspaceOf (planOfPatch (Patch.constant 1.0f))))
