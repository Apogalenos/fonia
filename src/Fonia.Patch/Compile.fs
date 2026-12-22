namespace Fonia.Patch

module Compile =

    /// <summary>
    /// The primitive that follows a line instead of holding a frequency, when it has a steady one.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>The primitive with a sweeping tuning, or none when it has no steady frequency.</returns>
    let private sweepOf line prim =
        let sweeping tuning =
            match tuning with
            | Tuning.Steady _ -> Some(Tuning.Sweeping line)
            | Tuning.Sweeping _
            | Tuning.Driven -> None

        match prim with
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
        | Prim.Sine(key, tuning) -> sweeping tuning |> Option.map (fun moved -> Prim.Sine(key, moved))
        | Prim.Saw(key, tuning) -> sweeping tuning |> Option.map (fun moved -> Prim.Saw(key, moved))
        | Prim.Triangle(key, tuning) -> sweeping tuning |> Option.map (fun moved -> Prim.Triangle(key, moved))
        | Prim.Pulse(key, duty, tuning) -> sweeping tuning |> Option.map (fun moved -> Prim.Pulse(key, duty, moved))
        | Prim.AdditiveWave(key, shape, tuning) -> sweeping tuning |> Option.map (fun moved -> Prim.AdditiveWave(key, shape, moved))
        | Prim.Operator(key, tuning, index) ->
            sweeping tuning |> Option.map (fun moved -> Prim.Operator(key, moved, index))
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _
        | Prim.Bank _
        | Prim.Delay _ -> None

    /// <summary>
    /// The primitive that follows a line of gain instead of holding a factor.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>A ramped gain for a gain, none for any other primitive.</returns>
    let private rampOfGain line prim =
        match prim with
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
        | Prim.Gain _ -> Some(Prim.RampedGain line)
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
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
        | Prim.Delay _ -> None

    /// <summary>
    /// The state of the walk over the moves.
    /// </summary>
    type private Moving =
        {
            /// The nodes with the moves so far applied.
            Table: Node list
            /// The nodes and targets already moved.
            Seen: Set<int * MoveTarget>
            /// The faults found so far, last first.
            Found: CompileError list
        }

    /// <summary>
    /// Applies one move to the table.
    /// </summary>
    /// <param name="moving">The walk so far.</param>
    /// <param name="position">The move's position in the specification.</param>
    /// <param name="move">The move.</param>
    /// <returns>The walk after the move: the node's primitive replaced by the one that follows the line, or a fault.</returns>
    let private applyMove moving (position, move) =
        let count = List.length moving.Table

        let moved =
            match move.OfNode >= 0 && move.OfNode < count with
            | false -> Error(MoveTargetMissing(position, move.OfNode))
            | true ->
                let each = List.item move.OfNode moving.Table

                let replaced =
                    match move.Target with
                    | SteadyFrequency -> sweepOf move.Line each.Prim
                    | GainFactor -> rampOfGain move.Line each.Prim

                match Set.contains (move.OfNode, move.Target) moving.Seen, replaced with
                | true, _ -> Error(MoveRepeated(position, move.OfNode, move.Target))
                | false, None -> Error(MoveTargetAbsent(position, move.OfNode, move.Target))
                | false, Some prim -> Ok { each with Prim = prim }

        match moved with
        | Error fault -> { moving with Found = fault :: moving.Found }
        | Ok node ->
            { moving with
                Table = moving.Table |> List.mapi (fun index each -> if index = move.OfNode then node else each)
                Seen = Set.add (move.OfNode, move.Target) moving.Seen }

    /// <summary>
    /// Applies every move to the table.
    /// </summary>
    /// <param name="moves">The moves of the specification.</param>
    /// <param name="table">The patch's nodes.</param>
    /// <returns>The table with every move applied, or every fault of every move.</returns>
    let private applyMoves moves table =
        let walked =
            moves
            |> List.indexed
            |> List.fold applyMove { Table = table; Seen = Set.empty; Found = [] }

        match List.rev walked.Found with
        | [] -> Ok walked.Table
        | found -> Error found

    /// <summary>
    /// The state of the walk that lays steps out.
    /// </summary>
    type private Laying =
        {
            /// The next offset of state.
            Cell: int
            /// The next ring number.
            Ring: int
            /// The steps made so far, last first.
            Steps: Step list
        }

    /// <summary>
    /// Lays out the plan of a table whose every node has passed.
    /// </summary>
    /// <param name="specification">The specification.</param>
    /// <param name="nodes">The table, after moves.</param>
    /// <param name="makers">The maker of each node's step, in the order of the table.</param>
    /// <returns>The plan.</returns>
    let private assemble specification nodes makers =
        let rate = RenderSpecification.rate specification
        let outputs = Patch.outputs (RenderSpecification.patch specification)
        let allocation = Liveness.assign nodes outputs
        let slotOf node = Map.find node allocation.Slots
        let names = Ports.listed nodes |> List.map _.PortName

        let portOf prim =
            match prim with
            | Ports.PortOf(name, _, _) -> List.findIndex ((=) name) names
            | _ -> 0

        let layOut laying (index, (node, maker)) =
            let assignment =
                { SourceSlots = node.Sources |> List.map slotOf
                  Output = slotOf index
                  Scratch = Map.tryFind index allocation.Scratch |> Option.defaultValue []
                  Cell = laying.Cell
                  Ring = laying.Ring
                  Port = portOf node.Prim }

            { Cell = laying.Cell + (Footprint.stateCells rate node.Prim |> List.length)
              Ring =
                laying.Ring
                + (match Footprint.delaySamples rate node.Prim > 0 with
                   | true -> 1
                   | false -> 0)
              Steps =
                match maker with
                | Some make -> make assignment :: laying.Steps
                | None -> laying.Steps }

        let laid =
            List.zip nodes makers
            |> List.indexed
            |> List.fold layOut { Cell = 0; Ring = 0; Steps = [] }

        let primitives = nodes |> List.map (fun each -> each.Prim)
        let delays = primitives |> List.map (Footprint.delaySamples rate) |> List.filter (fun samples -> samples > 0)
        let limits = primitives |> List.map (Footprint.blockLimit rate) |> List.filter (fun samples -> samples > 0)

        Plan.make
            rate
            (RenderSpecification.length specification)
            (List.rev laid.Steps)
            (outputs |> List.map slotOf)
            allocation.Count
            (List.fold min Plan.largestInnerBlock limits)
            (primitives |> List.collect (Footprint.stateCells rate))
            delays
            (Feedback.delayPaths rate nodes)
            (RenderSpecification.budgets specification)
            (Ports.listed nodes)

    /// <summary>
    /// Compiles a render specification into a plan, or returns every fault found.
    /// </summary>
    /// <param name="specification">The render specification.</param>
    /// <returns>The plan, or the faults of the ports, the table, the moves, every node's parameters and the budgets, in that order.</returns>
    /// <remarks>
    /// Faults are collected, not stopped at the first. The inner block's cap is the least of the largest inner block and
    /// the shortest delay of the patch: in the canonical table every delay is read before its source is computed, so a
    /// delay shorter than the block would read samples not yet written, whether or not a path leads from its output to its
    /// source (ADR-0013 rule 3 names the shortest delay on a feedback path; this is the safe reading of it).
    /// </remarks>
    let compile specification =
        let patch = RenderSpecification.patch specification
        let rate = RenderSpecification.rate specification

        let draft =
            { Inputs = Patch.inputCount patch
              Outputs = Patch.outputs patch
              Nodes = Patch.nodes patch }

        let moved = applyMoves (RenderSpecification.moves specification) draft.Nodes

        let nodes =
            match moved with
            | Ok table -> table
            | Error _ -> draft.Nodes

        let built =
            nodes
            |> List.indexed
            |> Validated.traverse (fun (index, each) -> Build.node rate index each.Prim)

        let faults =
            Validation.ports draft
            @ Validation.table draft
            @ Validated.faults moved
            @ Validated.faults built
            @ Validation.cutOffs rate nodes
            @ Validation.portDefaults nodes
            @ Validation.portRoles nodes
            @ Validation.budgets rate (RenderSpecification.budgets specification) nodes

        match faults, built with
        | [], Ok makers -> Ok(assemble specification nodes makers)
        | [], Error found -> Error found
        | found, _ -> Error found
