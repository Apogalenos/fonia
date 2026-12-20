module Fonia.Patch.Tests.FlowPrimTests

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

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
/// The patch of a flow: a leaf of no input and one output.
/// </summary>
/// <param name="flow">The flow.</param>
/// <returns>The patch.</returns>
let private flowPatch flow = Patch.flow (Fonia.Flow.Flow.expression flow)

let private sweep =
    Fonia.Flow.Flow.between (hz 220.0) (hz 880.0) (secs 0.1) Fonia.Flow.Ease.smooth

let private driven = Patch.saw (key "saw") Tuning.Driven

/// <summary>
/// A flow in a patch is a leaf: no input, one output, no source, no memory.
/// </summary>
[<Fact>]
let ``a flow in a patch is a leaf with no input and one output`` () =
    let patch = flowPatch sweep
    same 0 (Patch.inputCount patch)
    same [ 0 ] (Patch.outputs patch)
    same 1 (List.length (Patch.nodes patch))

    match (List.item 0 (Patch.nodes patch)).Prim with
    | Prim.Flow expression ->
        same 0 (Prim.arity (Prim.Flow expression))
        same false (Prim.ownsMemory (Prim.Flow expression))
        same (Fonia.Flow.Flow.expression sweep) expression
    | other -> Assert.Fail $"not a flow: %A{other}"

/// <summary>
/// A flow prints as one line that names it by the hash of its encoding.
/// </summary>
[<Fact>]
let ``a flow prints as its word and the hash of its encoding`` () =
    let text = Print.patch (flowPatch sweep)
    Assert.Contains($"flow {Fonia.Flow.FlowEncoding.hash (Fonia.Flow.Flow.expression sweep)}", text)

/// <summary>
/// A flow that `compile` of the flow classes as static takes the code of the number it is: one constant step of its float32 value, and no flow step.
/// </summary>
[<Fact>]
let ``a static flow compiles to the constant step of its number`` () =
    let patch = Operators.sequence (flowPatch (Fonia.Flow.Flow.constant (hz 220.0))) driven
    let plan = planOf (compiled patch)
    same false (Plan.steps plan |> List.exists _.IsFlow)
    same 0 (Plan.flowNodes plan)

    let constants = Plan.steps plan |> List.choose (fun step -> match step with Step.Constant(value, _) -> Some value | _ -> None)
    same [ 220.0f ] constants

/// <summary>
/// A static flow made of several parts (a sum of two constants, a scaling, a clamp) is also the constant step of the one value it has, whatever the number of parts.
/// </summary>
[<Fact>]
let ``a static flow of several parts is one constant step of its value`` () =
    let flow =
        Fonia.Flow.Flow.add (Fonia.Flow.Flow.constant (hz 200.0)) (Fonia.Flow.Flow.constant (hz 20.5))
        |> Fonia.Flow.Flow.clamp (hz 0.0) (hz 210.0)

    let plan = planOf (compiled (Operators.sequence (flowPatch flow) driven))
    same false (Plan.steps plan |> List.exists _.IsFlow)
    same [ 210.0f ] (Plan.steps plan |> List.choose (fun step -> match step with Step.Constant(value, _) -> Some value | _ -> None))

/// <summary>
/// A moving flow takes the flow step, which holds the plan the flow's own `compile` makes at the render's rate, and the plan says how many slots of working storage a workspace lends.
/// </summary>
[<Fact>]
let ``a moving flow compiles to a flow step holding its plan`` () =
    let plan = planOf (compiled (Operators.sequence (flowPatch sweep) driven))

    let held =
        match Fonia.Flow.Plan.compile (rateOf 48000) (Fonia.Flow.Flow.expression sweep) with
        | Ok made -> made
        | Error fault -> failwith $"the plan of the flow is refused: %A{fault}"

    match Plan.steps plan |> List.filter _.IsFlow with
    | [ Step.Flow(found, _) ] ->
        same held found
        same (Fonia.Flow.Plan.nodeCount held) (Plan.flowNodes plan)
    | other -> Assert.Fail $"expected one flow step: %A{other}"

/// <summary>
/// A flow that is static on each leg or moving, the moving form throughout: a sequence of two constant legs is a flow step, not a constant.
/// </summary>
[<Fact>]
let ``a flow that is static on each leg takes the moving form`` () =
    let flow =
        Fonia.Flow.Flow.sequence
            [ Fonia.Flow.Flow.forSeconds (secs 0.01) (Fonia.Flow.Flow.constant (hz 220.0)) ]
            (Fonia.Flow.Flow.constant (hz 440.0))

    let plan = planOf (compiled (Operators.sequence (flowPatch flow) driven))
    same 1 (Plan.steps plan |> List.filter _.IsFlow |> List.length)

/// <summary>
/// The same flow feeding two oscillators is one node and one flow step.
/// </summary>
[<Fact>]
let ``a flow that feeds two oscillators is evaluated once`` () =
    let shared =
        Operators.sequence
            (Operators.split (flowPatch sweep) (Operators.alongside (Patch.sine (key "sine") Tuning.Driven) driven))
            Patch.add

    let plan = planOf (compiled shared)
    same 1 (Plan.steps plan |> List.filter _.IsFlow |> List.length)

/// <summary>
/// A move from where the parameter is now has no meaning in a patch, which has no previous value at a sound's start: it is refused with its own typed error, the index of the node, wherever it stands in the flow, and no other fault of the flow is added.
/// </summary>
[<Fact>]
let ``a move from where the parameter is now is refused in a patch`` () =
    let now = Fonia.Flow.Flow.fromNow (hz 440.0) (secs 1.0) Fonia.Flow.Ease.linear
    same [ FlowFromNowRefused 0 ] (faultsOf (compiled (flowPatch now)))

    let inside = Fonia.Flow.Flow.add (Fonia.Flow.Flow.constant (hz 100.0)) now
    same [ FlowFromNowRefused 0 ] (faultsOf (compiled (flowPatch inside)))

    let later =
        Fonia.Flow.Flow.sequence [ Fonia.Flow.Flow.forSeconds (secs 0.5) sweep ] now

    same [ FlowFromNowRefused 0 ] (faultsOf (compiled (flowPatch later)))

/// <summary>
/// An expression the flow's own `compile` refuses is refused with the plan's own error and the node.
/// </summary>
[<Fact>]
let ``a flow the plan refuses is refused with the plan's error`` () =
    let notANumber = Fonia.Flow.Flow.between (hz 1.0) (hz 2.0) (secs nan) Fonia.Flow.Ease.linear

    match faultsOf (compiled (flowPatch notANumber)) with
    | [ FlowPlanRefused(0, Fonia.Flow.DurationRefused _) ] -> ()
    | other -> Assert.Fail $"unexpected faults: %A{other}"

/// <summary>
/// A flow too large for a plan is refused with the plan's size error.
/// </summary>
/// <remarks>
/// The sum is balanced, 130 distinct moves under 129 sums, so that it is the size and not the depth bound (32) that refuses it.
/// </remarks>
[<Fact>]
let ``a flow beyond the plan's size is refused`` () =
    let moves =
        [ 1 .. 130 ]
        |> List.map (fun index -> Fonia.Flow.Flow.between (hz 1.0) (hz (float index + 2.0)) (secs 0.01) Fonia.Flow.Ease.linear)

    let rec balanced flows =
        match flows with
        | [ single ] -> single
        | _ ->
            let half = List.length flows / 2
            Fonia.Flow.Flow.add (balanced (List.take half flows)) (balanced (List.skip half flows))

    let huge = balanced moves

    match faultsOf (compiled (flowPatch huge)) with
    | [ FlowPlanRefused(0, Fonia.Flow.PlanTooLarge _) ] -> ()
    | [ FlowPlanRefused(0, Fonia.Flow.ExpressionTooLarge _) ] -> ()
    | other -> Assert.Fail $"unexpected faults: %A{other}"

/// <summary>
/// The faults of a flow are gathered with the faults of the other nodes, in the order of the table, not alone.
/// </summary>
[<Fact>]
let ``the faults of a flow come with the faults of the other nodes`` () =
    let now = Fonia.Flow.Flow.fromNow (hz 440.0) (secs 1.0) Fonia.Flow.Ease.linear
    let badDuty = Patch.pulse (key "p") 2.0 (steady 440.0)
    let faults = faultsOf (compiled (Operators.alongside badDuty (flowPatch now)))
    Assert.Contains(FlowFromNowRefused 1, faults)
    same true (faults |> List.exists _.IsDutyRefused)

/// <summary>
/// A static flow in hertz as the cut-off of a filter is refused out of range as the number is, with the same fault of the same filter; a moving one is held by the kernel and not refused.
/// </summary>
[<Fact>]
let ``a static flow as a cut-off out of range is refused as the number is`` () =
    let rate = rateOf 48000
    let filter = Patch.stateVariableFilter (key "f") LowPassOutput 4.0

    let over cutOff =
        Operators.sequence (Operators.alongside (Patch.noise (NoiseKey.ofSeed 1UL 0UL)) cutOff) filter

    for value in [ 30000.0; -0.1; 1.0e30 ] do
        let flow = over (flowPatch (Fonia.Flow.Flow.constant (hz value)))
        same [ CutOffRefused(2, 1, real32 (float32 value), rate) ] (faultsOf (compiled flow))

    let sweeping = Fonia.Flow.Flow.between (hz 100.0) (hz 30000.0) (secs 0.01) Fonia.Flow.Ease.linear
    Assert.True((compiled (over (flowPatch sweeping))).IsOk)
