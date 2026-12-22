namespace Fonia.Patch

open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// Which time constant of a level follower.
/// </summary>
type FollowerTime =
    | AttackTime
    | ReleaseTime

/// <summary>
/// Why a patch cannot be compiled: every case carries the facts, never a sentence.
/// </summary>
type CompileError =
    | InputsOpen of count: int
    | NoOutput
    | TooManyOutputs of count: int * limit: int
    | TableRefused of fault: DraftError
    | ForwardReference of node: int * source: int
    | LoopWithoutDelay of nodes: int list
    | ParameterRefused of node: int * fault: ParameterError
    | RampRefused of node: int * place: Place * fault: RampError
    | LineTimeRefused of node: int * place: Place * which: TimePoint * fault: TimeFault
    | SegmentTimeRefused of node: int * segment: int * which: TimePoint * fault: TimeFault
    | DelayTimeRefused of node: int * fault: TimeFault
    | DelayTooShort of node: int * rate: int * seconds: float
    | RangeTimeRefused of node: int * fault: TimeFault
    | HoldTimeRefused of node: int * fault: TimeFault
    | HoldTooShort of node: int * rate: int * seconds: float
    | EnvelopeSegmentRefused of node: int * segment: int * fault: EnvelopeError
    | EnvelopeOverlap of node: int * segment: int
    | EnvelopeGap of node: int * segment: int
    | MoveTargetMissing of move: int * node: int
    | MoveTargetAbsent of move: int * node: int * target: MoveTarget
    | MoveRepeated of move: int * node: int * target: MoveTarget
    | OverBudget of resource: Resource * limit: int * needed: int
    | ClipRateRefused of node: int * recorded: int * rendered: int
    | DelayLengthRefused of node: int * fault: DelayLengthError
    | DutyRefused of node: int * fault: DutyError
    | DelayRangeRefused of node: int * fault: DelayRangeError
    | BiquadRefused of node: int * faults: BiquadFault list
    | PoleRefused of node: int * fault: OnePoleError
    | BitDepthRefused of node: int * fault: BitDepthFault
    | HoldPeriodRefused of node: int * fault: HoldPeriodFault
    | TimeConstantRefused of node: int * time: FollowerTime * fault: TimeConstantFault
    | ThresholdRefused of node: int * fault: ThresholdFault
    | RatioRefused of node: int * fault: RatioFault
    | KneeRefused of node: int * fault: KneeFault
    | StateVariableRefused of node: int * faults: BiquadFault list
    | CutOffRefused of node: int * source: int * value: Real32 * rate: SampleRate
    | DrivenPartialRefused of node: int * partial: int
    | PortNameRefused of node: int * name: string * fault: PortNameFault
    | PortDefaultsDiffer of name: string * first: int * firstDefault: Real32 * second: int * secondDefault: Real32
    | PortRolesDiffer of name: string * first: int * firstRole: Role * second: int * secondRole: Role
    | FlowFromNowRefused of node: int
    | FlowPlanRefused of node: int * fault: Fonia.Flow.PlanError
    | StringRefused of node: int * faults: StringSettingFault list
    | ModalRefused of node: int * faults: ModalFault list
    | PickupRefused of node: int * faults: PickupFault list

module Validation =

    let mostOutputs = 2

    /// <summary>
    /// The faults of the ports of a patch that is rendered: nothing feeds it, and one or two signals leave it.
    /// </summary>
    /// <param name="draft">The patch as a table.</param>
    /// <returns>An open input port, no output, or more outputs than the limit.</returns>
    /// <remarks>
    /// The operators drop nothing, so a patch whose arities did not fit shows the surplus as a port; this is where it is refused.
    /// </remarks>
    let ports draft =
        let inputs =
            match draft.Inputs > 0 with
            | true -> [ InputsOpen draft.Inputs ]
            | false -> []

        let outputs =
            match List.length draft.Outputs with
            | 0 -> [ NoOutput ]
            | count when count > mostOutputs -> [ TooManyOutputs(count, mostOutputs) ]
            | _ -> []

        inputs @ outputs

    /// <summary>
    /// The nodes that lie on or between loops of same-instant sources, found by taking away every node that nothing
    /// reads or that reads nothing, until none can be taken.
    /// </summary>
    /// <param name="nodes">The nodes still in play.</param>
    /// <param name="edges">The same-instant reads among them, each as a source and the node that reads it.</param>
    /// <returns>The nodes left, in ascending order; empty when no loop remains.</returns>
    [<TailCall>]
    let rec private peel nodes edges =
        let reached = edges |> List.map snd |> Set.ofList
        let reading = edges |> List.map fst |> Set.ofList

        let kept = nodes |> Set.filter (fun node -> Set.contains node reached && Set.contains node reading)

        match Set.count kept = Set.count nodes with
        | true -> Set.toList nodes
        | false ->
            peel kept (edges |> List.filter (fun (source, node) -> Set.contains source kept && Set.contains node kept))

    /// <summary>
    /// The faults of the table of a patch: a source that is not earlier and is not a delay's, any other fault of a draft, and
    /// a loop of same-instant sources, which has no delay on it.
    /// </summary>
    /// <param name="draft">The patch as a table.</param>
    /// <returns>The faults, the draft's in the order of its nodes, then the loop.</returns>
    /// <remarks>
    /// A patch value is canonical and cannot hold these faults, so this is the one check that stands behind the private type:
    /// it is tested on drafts written by hand.
    /// </remarks>
    let table draft =
        let drafted =
            Patch.draftErrors draft
            |> List.map (fun fault ->
                match fault with
                | SourceNotEarlier(node, source) -> ForwardReference(node, source)
                | NegativeInputs _
                | SourceCountDiffers _
                | SourceOutOfRange _
                | PortOutOfRange _
                | OutputOutOfRange _
                | KeyRepeated _ -> TableRefused fault)

        let count = List.length draft.Nodes

        let edges =
            draft.Nodes
            |> List.indexed
            |> List.collect (fun (node, each) ->
                Node.presentSources each
                |> List.filter (fun source -> source >= 0 && source < count)
                |> List.map (fun source -> source, node))

        let loop =
            match peel (Set.ofList [ 0 .. count - 1 ]) edges with
            | [] -> []
            | looping -> [ LoopWithoutDelay looping ]

        drafted @ loop

    /// <summary>
    /// The faults of the segments of one envelope as a sequence: a segment that starts before the one before ends, and one that
    /// starts after it.
    /// </summary>
    /// <param name="rate">The sample rate the times are converted at.</param>
    /// <param name="node">The node's index.</param>
    /// <param name="segments">The segments in order, in seconds.</param>
    /// <returns>One fault for each pair that does not meet once converted to samples; where they meet the later one gives the value (reference decision D8) and a jump of value is allowed. A pair with a time that cannot be converted is left to that time's own fault.</returns>
    let envelopeSequence rate node segments =
        segments
        |> List.map (Times.segment rate)
        |> List.pairwise
        |> List.indexed
        |> List.collect (fun (position, pair) ->
            match pair with
            | Ok { EnvelopeSegment.EndSample = finished }, Ok { EnvelopeSegment.StartSample = started } ->
                match compare started finished with
                | 0 -> []
                | order when order < 0 -> [ EnvelopeOverlap(node, position + 1) ]
                | _ -> [ EnvelopeGap(node, position + 1) ]
            | _ -> [])

    /// <summary>
    /// The faults of one node that need nothing but its own parameters: values outside their specifications, clocks that do
    /// not fit, and segments that do not meet.
    /// </summary>
    /// <param name="rate">The sample rate, which bounds frequencies.</param>
    /// <param name="index">The node's index.</param>
    /// <param name="prim">The node's primitive.</param>
    /// <returns>Every fault found; empty when the makers of the primitives can be run.</returns>
    let node rate index prim =
        let values =
            Parameter.errors rate (Parameter.readings prim)
            |> List.map (fun fault -> ParameterRefused(index, fault))

        let clocks =
            Parameter.lines prim
            |> List.collect (fun (place, line) ->
                Parameter.lineClocks rate line
                |> List.map (fun fault ->
                    match fault with
                    | ClockRampRefused found -> RampRefused(index, place, found)
                    | ClockTimeRefused(which, found) -> LineTimeRefused(index, place, which, found)))

        let segments =
            match prim with
            | Prim.Envelope found -> found
            | Prim.ModulatedDelay _
            | Prim.Biquad _
            | Prim.StateVariableFilter _
            | Prim.OnePole _
            | Prim.Shaper _
            | Prim.Quantiser _
            | Prim.Hold _
            | Prim.StringLoop _
            | Prim.ShapedString _
            | Prim.BowedString _
            | Prim.Pickup _
            | Prim.ModalBank _
            | Prim.LevelFollower _
            | Prim.GainCurve _
            | Prim.DecibelLevel
            | Prim.DecibelGain -> []
            | Prim.Input _
            | Prim.ParameterPort _
            | Prim.Flow _
            | Prim.Constant _
            | Prim.Ramp _
            | Prim.Noise _
            | Prim.SampleSource _
            | Prim.Gain _
            | Prim.RampedGain _
            | Prim.Multiply
            | Prim.Add
            | Prim.AmplitudeModulate _
            | Prim.Sine _
            | Prim.Operator _
            | Prim.Saw _
            | Prim.Pulse _
            | Prim.Triangle _
            | Prim.AdditiveWave _
            | Prim.Bank _
            | Prim.Delay _ -> []

        let segmentClocks =
            segments
            |> List.indexed
            |> List.collect (fun (position, timed) ->
                match Times.segment rate timed with
                | Error faults ->
                    faults |> List.map (fun (which, fault) -> SegmentTimeRefused(index, position, which, fault))
                | Ok segment ->
                    let made =
                        match segment.Movement with
                        | Movement.Straight _ -> Envelope.linear segment.StartSample 0.0 segment.EndSample 0.0
                        | Movement.Exponential _ -> Envelope.exponential segment.StartSample 0.0 segment.EndSample 0.0

                    match made with
                    | Ok _ -> []
                    | Error fault -> [ EnvelopeSegmentRefused(index, position, fault) ])

        let primFaults =
            match prim with
            | Ports.PortOf(name, _, _) ->
                match Ports.nameFault name with
                | Some fault -> [ PortNameRefused(index, name, fault) ]
                | None -> []
            | Prim.Bank(_, partials) ->
                partials
                |> List.indexed
                |> List.choose (fun (position, partial) ->
                    match partial.Tuning with
                    | Tuning.Driven -> Some(DrivenPartialRefused(index, position))
                    | Tuning.Steady _
                    | Tuning.Sweeping _ -> None)
            | Prim.Flow expression when Fonia.Flow.Expressions.hasFromNow expression -> [ FlowFromNowRefused index ]
            | Prim.Flow _
            | Prim.Constant _
            | Prim.Input _
            | Prim.ParameterPort _
            | Prim.Ramp _
            | Prim.Noise _
            | Prim.SampleSource _
            | Prim.Envelope _
            | Prim.Gain _
            | Prim.RampedGain _
            | Prim.Multiply
            | Prim.Add
            | Prim.AmplitudeModulate _
            | Prim.Sine _
            | Prim.Operator _
            | Prim.Saw _
            | Prim.Pulse _
            | Prim.Triangle _
            | Prim.AdditiveWave _
            | Prim.Delay _
            | Prim.ModulatedDelay _
            | Prim.Biquad _
            | Prim.StateVariableFilter _
            | Prim.OnePole _
            | Prim.Shaper _
            | Prim.Quantiser _
            | Prim.Hold _
            | Prim.StringLoop _
            | Prim.ShapedString _
            | Prim.BowedString _
            | Prim.Pickup _
            | Prim.ModalBank _
            | Prim.LevelFollower _
            | Prim.GainCurve _
            | Prim.DecibelLevel
            | Prim.DecibelGain -> []

        values @ clocks @ segmentClocks @ envelopeSequence rate index segments @ primFaults

    /// <summary>
    /// Matches a primitive that is a constant whose value in hertz is not a cut-off: not inside 0 to 0.45 of the rate.
    /// </summary>
    /// <param name="rate">The sample rate of the render.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>The constant's value as the patch holds it, otherwise none.</returns>
    /// <remarks>The value is converted by R8 and judged as the kernel holds it, so 0.45 of the rate as a float32 is inside; a not-a-number and both infinities are outside; minus zero is inside.</remarks>
    let private (|OutsideCutOffRange|_|) rate prim =
        let highest = float32 BiquadCoefficients.highestCutOffFraction

        let outside held = not (held >= 0.0f && MovingStateVariableFilter.fractionOfHertz rate held <= highest)

        match prim with
        | Prim.Constant(Real32.Real32 held as value) when outside held -> Some value
        | Prim.Flow(Fonia.Flow.Expression.Constant(Fonia.Flow.Number.Number number)) when outside (float32 number) ->
            Some(Real32.ofNumber (float32 number))
        | Prim.Constant _
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _
        | Prim.Sine _
        | Prim.Operator _
        | Prim.Saw _
        | Prim.Pulse _
        | Prim.Triangle _
        | Prim.AdditiveWave _
        | Prim.Bank _
        | Prim.Delay _
        | Prim.ModulatedDelay _
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.Pickup _
        | Prim.ModalBank _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> None

    /// <summary>
    /// The faults of the constant cut-offs of the state-variable filters: a constant cut-off outside 0 to 0.45 of the rate.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="nodes">The nodes of the patch, after moves.</param>
    /// <returns>One fault for each state-variable filter whose cut-off is a constant outside the range, in the order of the table; a cut-off that is not a constant is held by the kernel and never refused here.</returns>
    let cutOffs rate nodes =
        nodes
        |> List.indexed
        |> List.choose (fun (index, each) ->
            match each.Prim.IsStateVariableFilter, each.Sources with
            | true, [ _; cutOff ] ->
                match (List.item cutOff nodes).Prim with
                | OutsideCutOffRange rate value -> Some(CutOffRefused(index, cutOff, value, rate))
                | _ -> None
            | _ -> None)

    /// <summary>
    /// The faults of the budgets: each resource the patch needs more of than its limit allows.
    /// </summary>
    /// <param name="rate">The sample rate the delays are converted at.</param>
    /// <param name="limits">The budgets.</param>
    /// <param name="nodes">The nodes of the patch, after moves.</param>
    /// <returns>One fault for each resource over its limit; a need equal to the limit passes.</returns>
    let budgets rate limits nodes =
        let primitives = nodes |> List.map (fun each -> each.Prim)

        [ Nodes, limits.MostNodes, List.length nodes
          DelayMemory, limits.MostDelaySamples, primitives |> List.sumBy (Footprint.delaySamples rate)
          StateCells, limits.MostStateCells, primitives |> List.sumBy (Footprint.stateCells rate >> List.length) ]
        |> List.filter (fun (_, limit, needed) -> needed > limit)
        |> List.map (fun (resource, limit, needed) -> OverBudget(resource, limit, needed))

    /// <summary>
    /// The faults of the parameter ports taken together: a name given two roles.
    /// </summary>
    /// <param name="nodes">The nodes of the patch, after moves.</param>
    /// <returns>One fault for each later node whose role is not the first node's of the same name, carrying both roles, in the order of the later nodes.</returns>
    let portRoles nodes =
        Ports.roleDisagreements nodes
        |> List.map (fun (name, (first, firstRole), (second, secondRole)) ->
            PortRolesDiffer(name, first, firstRole, second, secondRole))

    /// <summary>
    /// The faults of the parameter ports taken together: a name given two defaults.
    /// </summary>
    /// <param name="nodes">The nodes of the patch, after moves.</param>
    /// <returns>One fault for each later node whose default is not the first node's of the same name, carrying both defaults, in the order of the later nodes.</returns>
    let portDefaults nodes =
        Ports.disagreements nodes
        |> List.map (fun (name, (first, firstDefault), (second, secondDefault)) ->
            PortDefaultsDiffer(name, first, firstDefault, second, secondDefault))
