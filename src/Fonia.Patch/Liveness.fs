namespace Fonia.Patch

module Liveness =

    /// <summary>
    /// How many scratch blocks the kernel of a primitive needs in the workspace.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>One for a ramped gain and the state-variable filter, two for an additive bank, none for the others.</returns>
    let scratchCount prim =
        match prim with
        | Prim.ModulatedDelay _
        | Prim.Biquad _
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
        | Prim.DecibelGain -> 0
        | Prim.RampedGain _
        | Prim.StateVariableFilter _ -> 1
        | Prim.Bank _ -> 2
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _
        | Prim.Sine _
        | Prim.Operator _
        | Prim.Saw _
        | Prim.Pulse _
        | Prim.Triangle _
        | Prim.AdditiveWave _
        | Prim.Delay _ -> 0

    /// <summary>
    /// The positions of the sources whose block the kernel of a primitive may overwrite with its output.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The positions: the gain, the ramped gain, and the three kernels over a pair of blocks work in place on every source (CONTRACTS.md, Fonia.Primitives); the phase-modulated oscillator does not say so and is given none; the filters, the shapers, the quantiser, the hold, the follower and the three conversions of the compressor work in place on their one source; the modulated delay reads its position block while it fills its output and is given none.</returns>
    let inPlace prim =
        match prim with
        | Prim.Biquad _
        | Prim.StateVariableFilter _
        | Prim.OnePole _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> [ 0 ]
        | Prim.ModulatedDelay _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.Pickup _
        | Prim.ModalBank _ -> []
        | Prim.Gain _
        | Prim.RampedGain _ -> [ 0 ]
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _ -> [ 0; 1 ]
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Sine _
        | Prim.Operator _
        | Prim.Saw _
        | Prim.Pulse _
        | Prim.Triangle _
        | Prim.AdditiveWave _
        | Prim.Bank _
        | Prim.Delay _ -> []

    /// <summary>
    /// The slots of a table.
    /// </summary>
    type Allocation =
        {
            /// The slot of each node's output.
            Slots: Map<int, int>
            /// The scratch slots of each node that needs any.
            Scratch: Map<int, int list>
            /// The number of slots the workspace needs.
            Count: int
        }

    /// <summary>
    /// The state of the walk over the table.
    /// </summary>
    type private Walk =
        {
            /// The slots free now.
            Free: Set<int>
            /// The slots made so far.
            Made: int
            /// The slot of each node walked.
            Placed: Map<int, int>
            /// The scratch slots of each node walked.
            Spare: Map<int, int list>
        }

    /// <summary>
    /// The step at which each node is last read.
    /// </summary>
    /// <param name="nodes">The table.</param>
    /// <param name="outputs">The nodes that leave the patch.</param>
    /// <returns>For each node that is read, the number of the last step that reads it; the number of nodes stands for the end of the block.</returns>
    let private lastReads nodes outputs =
        let end' = List.length nodes

        let reads =
            nodes
            |> List.indexed
            |> List.collect (fun (index, each) ->
                each.Sources
                |> List.indexed
                |> List.map (fun (position, source) ->
                    match Prim.readsPastAt position each.Prim with
                    | true -> source, end'
                    | false -> source, index))

        reads @ (outputs |> List.map (fun output -> output, end'))
        |> List.fold (fun found (source, at) -> Map.add source (max at (Map.tryFind source found |> Option.defaultValue 0)) found) Map.empty

    /// <summary>
    /// Places one node: its output slot, its scratch slots, and the slots that fall free after it.
    /// </summary>
    /// <param name="lasts">The last read of each node.</param>
    /// <param name="walk">The walk so far.</param>
    /// <param name="index">The node's index.</param>
    /// <param name="node">The node.</param>
    /// <returns>The walk after the node.</returns>
    let private place lasts walk (index, node) =
        let lastOf source = Map.tryFind source lasts |> Option.defaultValue source

        let read = Node.presentSources node

        let dying = read |> List.distinct |> List.filter (fun source -> lastOf source = index)

        let sharing =
            dying
            |> List.filter (fun source ->
                node.Sources
                |> List.indexed
                |> List.forall (fun (position, each) -> each <> source || List.contains position (inPlace node.Prim)))

        let slotOf source = Map.find source walk.Placed
        let candidates = Set.union walk.Free (sharing |> List.map slotOf |> Set.ofList)

        let output, made =
            match Set.isEmpty candidates with
            | false -> Set.minElement candidates, walk.Made
            | true -> walk.Made, walk.Made + 1

        let wanted = scratchCount node.Prim
        let spared = walk.Free |> Set.remove output |> Set.toList |> List.truncate wanted
        let fresh = List.init (wanted - List.length spared) (fun position -> made + position)
        let scratch = spared @ fresh

        let freed =
            walk.Free
            |> Set.union (dying |> List.map slotOf |> Set.ofList)
            |> Set.union (Set.ofList scratch)
            |> Set.remove output

        { Free =
            match lastOf index = index with
            | true -> Set.add output freed
            | false -> freed
          Made = made + List.length fresh
          Placed = Map.add index output walk.Placed
          Spare =
            match scratch with
            | [] -> walk.Spare
            | _ -> Map.add index scratch walk.Spare }

    /// <summary>
    /// Assigns every node a slot by the rule of this module.
    /// </summary>
    /// <param name="nodes">The table.</param>
    /// <param name="outputs">The nodes that leave the patch.</param>
    /// <returns>The slots, the scratch slots and the number of slots.</returns>
    /// <remarks>
    /// The rule. Steps run in table order, node 0 first. A node's output is written at its own step. It is last read by the
    /// highest-numbered node that lists it as a source, except that a delay's source is read after every node has run, and so
    /// is every output of the patch: those are read at the end. A node nothing reads is last read at its own step. At each
    /// step the output takes the lowest slot that is free; a slot is free from the step after the last read of the node that
    /// held it, or from the same step when the kernel works in place on that source (`inPlace`). A step that needs scratch
    /// blocks takes the lowest free slots other than its output. A new slot is made only when none is free.
    /// </remarks>
    let assign nodes outputs =
        let lasts = lastReads nodes outputs

        let walked =
            nodes
            |> List.indexed
            |> List.fold (place lasts) { Free = Set.empty; Made = 0; Placed = Map.empty; Spare = Map.empty }

        { Slots = walked.Placed
          Scratch = walked.Spare
          Count = walked.Made }
