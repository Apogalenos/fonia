namespace Fonia.Patch

open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// A table of nodes written by hand or by a reader, before it is made canonical.
/// </summary>
/// <remarks>
/// Every source except a delay's names an earlier node of the table. A delay's source may name any node: its output
/// does not depend on it at the same instant.
/// </remarks>
type Draft =
    {
        /// The number of input ports of the patch.
        Inputs: int
        /// The nodes whose signals leave the patch, in the order of its output ports.
        Outputs: int list
        /// The nodes, each reading earlier ones.
        Nodes: Node list
    }

/// <summary>
/// Why a draft is refused.
/// </summary>
type DraftError =
    | NegativeInputs of inputs: int
    | SourceCountDiffers of node: int * expected: int * found: int
    | SourceOutOfRange of node: int * source: int
    | SourceNotEarlier of node: int * source: int
    | PortOutOfRange of node: int * port: int
    | OutputOutOfRange of position: int * node: int
    | KeyRepeated of key: NodeKey * first: int * second: int

/// <summary>
/// A patch: a flat table of nodes in dependency order, with the number of its inputs and the nodes that are its outputs.
/// </summary>
/// <remarks>
/// The representation is private and every patch is canonical (ADR-0001 rules 1 to 3). A node that owns no memory is
/// interned: one node for one primitive on the same sources. A node that owns memory is never shared and carries its
/// key. The nodes stand in ascending order of their level (the longest chain of same-instant sources below them, a
/// delay counting as level zero), and within a level in ascending order of their primitive and sources, so two
/// patches with the same meaning are equal tables, whatever order they were built in. Every source except a delay's
/// names a node of a lower index.
/// </remarks>
type Patch =
    private
        {
            /// The number of input ports.
            InputCount: int
            /// The nodes that are the outputs, in the order of the output ports.
            OutputNodes: int list
            /// The nodes in canonical order.
            Table: Node list
        }

module Patch =

    /// <summary>
    /// The state of the interning pass over a draft.
    /// </summary>
    type private Interning =
        {
            /// The nodes kept so far, last first.
            Kept: Node list
            /// The number of nodes kept.
            Count: int
            /// The kept node that each node of the draft became.
            Mapped: Map<int, int>
            /// The kept nodes that own no memory, by primitive and sources.
            Found: Map<Prim * int list, int>
        }

    /// <summary>
    /// The sources of a node with the delay's left as they are and the others replaced through a map.
    /// </summary>
    /// <param name="mapping">The new index of each old index.</param>
    /// <param name="node">The node.</param>
    /// <returns>The node with its same-instant sources renamed.</returns>
    let private renameSameInstant mapping node =
        Node.mapPresent (fun source -> Map.find source mapping) node

    /// <summary>
    /// One step of the interning pass: keeps a node, or names the node it repeats.
    /// </summary>
    /// <param name="interning">The state so far.</param>
    /// <param name="index">The index of the node in the draft.</param>
    /// <param name="node">The node.</param>
    /// <returns>The next state.</returns>
    let private internNode interning (index, node) =
        let renamed = renameSameInstant interning.Mapped node
        let found = Map.tryFind (renamed.Prim, renamed.Sources) interning.Found

        match Prim.ownsMemory node.Prim, found with
        | false, Some existing ->
            { interning with
                Mapped = Map.add index existing interning.Mapped }
        | false, None ->
            { Kept = renamed :: interning.Kept
              Count = interning.Count + 1
              Mapped = Map.add index interning.Count interning.Mapped
              Found = Map.add (renamed.Prim, renamed.Sources) interning.Count interning.Found }
        | true, _ ->
            { interning with
                Kept = renamed :: interning.Kept
                Count = interning.Count + 1
                Mapped = Map.add index interning.Count interning.Mapped }

    /// <summary>
    /// The level of each node: zero for a leaf and for a delay, else one more than the highest level of its sources.
    /// </summary>
    /// <param name="nodes">The nodes, each reading earlier ones.</param>
    /// <returns>The level by index.</returns>
    let private levelsOf nodes =
        nodes
        |> List.indexed
        |> List.fold
            (fun levels (index, node) ->
                let level =
                    match Node.presentSources node with
                    | [] -> 0
                    | sources -> 1 + (sources |> List.map (fun source -> Map.find source levels) |> List.max)

                Map.add index level levels)
            Map.empty

    /// <summary>
    /// The canonical position of each node: by level, then by primitive, then by the positions of its sources.
    /// </summary>
    /// <param name="nodes">The nodes, each reading earlier ones.</param>
    /// <param name="levels">The level of each.</param>
    /// <returns>The position by index.</returns>
    /// <remarks>
    /// A delay's source is left out of the order: nodes that own memory differ by their key, and the source of a delay
    /// may stand at a higher level that has no positions yet.
    /// </remarks>
    let private positionsOf nodes levels =
        let orderedBy positions node =
            node.Prim, Node.presentSources node |> List.map (fun source -> Map.find source positions)

        nodes
        |> List.indexed
        |> List.groupBy (fun (index, _) -> Map.find index levels)
        |> List.sortBy fst
        |> List.fold
            (fun positions (_, group) ->
                group
                |> List.sortBy (fun (_, node) -> orderedBy positions node)
                |> List.fold (fun placed (index, _) -> Map.add index (Map.count placed) placed) positions)
            Map.empty

    /// <summary>
    /// Makes a valid draft canonical: interns the nodes that own no memory, orders the table and renumbers.
    /// </summary>
    /// <param name="draft">A draft that satisfies `draftErrors`.</param>
    /// <returns>The canonical patch.</returns>
    /// <remarks>
    /// Total on a valid draft, which is the callers' duty: the operators build valid drafts and `ofDraft` checks the
    /// others. Two drafts that differ only in the order of their nodes, or in repeated memoryless nodes, give equal patches.
    /// </remarks>
    let internal settle draft =
        let interned =
            draft.Nodes
            |> List.indexed
            |> List.fold internNode { Kept = []; Count = 0; Mapped = Map.empty; Found = Map.empty }

        let kept =
            interned.Kept
            |> List.rev
            |> List.map (Node.mapPast (fun source -> Map.find source interned.Mapped))

        let positions = positionsOf kept (levelsOf kept)

        let table =
            kept
            |> List.indexed
            |> List.sortBy (fun (index, _) -> Map.find index positions)
            |> List.map (fun (_, node) ->
                { node with
                    Sources = node.Sources |> List.map (fun source -> Map.find source positions) })

        { InputCount = draft.Inputs
          OutputNodes = draft.Outputs |> List.map (fun output -> Map.find (Map.find output interned.Mapped) positions)
          Table = table }

    /// <summary>
    /// Every fault of a draft, in the order of its nodes and then its outputs.
    /// </summary>
    /// <param name="draft">The draft.</param>
    /// <returns>The faults; empty when the draft is valid.</returns>
    let draftErrors draft =
        let count = List.length draft.Nodes
        let inRange index = index >= 0 && index < count

        let nodeErrors =
            draft.Nodes
            |> List.indexed
            |> List.collect (fun (index, node) ->
                let found = List.length node.Sources
                let expected = Prim.arity node.Prim

                let counting =
                    match found = expected with
                    | true -> []
                    | false -> [ SourceCountDiffers(index, expected, found) ]

                let sourcing =
                    node.Sources
                    |> List.indexed
                    |> List.choose (fun (position, source) ->
                        match inRange source, Prim.readsPastAt position node.Prim || source < index with
                        | false, _ -> Some(SourceOutOfRange(index, source))
                        | true, false -> Some(SourceNotEarlier(index, source))
                        | true, true -> None)

                let porting =
                    match Prim.portOf node.Prim with
                    | Some port when port < 0 || port >= draft.Inputs -> [ PortOutOfRange(index, port) ]
                    | Some _
                    | None -> []

                counting @ sourcing @ porting)

        let keyErrors =
            draft.Nodes
            |> List.indexed
            |> List.choose (fun (index, node) -> Prim.keyOf node.Prim |> Option.map (fun key -> key, index))
            |> List.groupBy fst
            |> List.collect (fun (key, group) ->
                match group with
                | (_, first) :: (_, second) :: _ -> [ KeyRepeated(key, first, second) ]
                | _ -> [])

        let outputErrors =
            draft.Outputs
            |> List.indexed
            |> List.choose (fun (position, node) ->
                match inRange node with
                | true -> None
                | false -> Some(OutputOutOfRange(position, node)))

        let inputErrors =
            match draft.Inputs >= 0 with
            | true -> []
            | false -> [ NegativeInputs draft.Inputs ]

        inputErrors @ nodeErrors @ keyErrors @ outputErrors

    /// <summary>
    /// The canonical patch of a draft.
    /// </summary>
    /// <param name="draft">The table written by hand or read.</param>
    /// <returns>The patch, or every fault of the draft.</returns>
    let ofDraft draft =
        match draftErrors draft with
        | [] -> Ok(settle draft)
        | errors -> Error errors

    let empty =
        { InputCount = 0
          OutputNodes = []
          Table = [] }

    /// <summary>
    /// The number of inputs of a patch.
    /// </summary>
    /// <param name="patch">The patch.</param>
    /// <returns>The number of input ports.</returns>
    let inputCount patch = patch.InputCount

    /// <summary>
    /// The nodes that are the outputs of a patch.
    /// </summary>
    /// <param name="patch">The patch.</param>
    /// <returns>The indices, in the order of the output ports.</returns>
    let outputs patch = patch.OutputNodes

    /// <summary>
    /// The nodes of a patch in canonical order.
    /// </summary>
    /// <param name="patch">The patch.</param>
    /// <returns>The nodes by index.</returns>
    let nodes patch = patch.Table

    /// <summary>
    /// The number of outputs of a patch.
    /// </summary>
    /// <param name="patch">The patch.</param>
    /// <returns>The number of output ports.</returns>
    let outputCount patch = List.length patch.OutputNodes

    /// <summary>
    /// The patch of one primitive: its sources are the patch's inputs, in order, and its signal the one output.
    /// </summary>
    /// <param name="prim">A primitive other than an input.</param>
    /// <returns>The patch with as many inputs as the primitive's arity and one output.</returns>
    let private ofPrim prim =
        let arity = Prim.arity prim
        let ports = List.init arity (fun port -> { Prim = Prim.Input port; Sources = [] })

        settle
            { Inputs = arity
              Outputs = [ arity ]
              Nodes = ports @ [ { Prim = prim; Sources = List.init arity id } ] }

    /// <summary>
    /// A bundle of wires: the identity of the sequence operator.
    /// </summary>
    /// <param name="count">The number of wires; a count below zero is no wire.</param>
    /// <returns>The patch whose every output is the input of the same number.</returns>
    let wires count =
        let ports = List.init (max count 0) id

        settle
            { Inputs = List.length ports
              Outputs = ports
              Nodes = ports |> List.map (fun port -> { Prim = Prim.Input port; Sources = [] }) }

    let wire = wires 1

    /// <summary>
    /// The projection of one wire out of a bundle: the patch whose one output is one of its inputs.
    /// </summary>
    /// <param name="count">The number of inputs; a count below zero is no input.</param>
    /// <param name="index">The input that is the output.</param>
    /// <returns>The patch with `count` inputs and one output, the input of that number; with no output when the number names no input.</returns>
    /// <remarks>
    /// The inputs that are not selected are left open and read by no node. Joined after a patch with several outputs it
    /// keeps one of them, as a recursion offers every output of its body and an effect wants one.
    /// </remarks>
    let select count index =
        let inputs = max count 0

        match index >= 0 && index < inputs with
        | true ->
            settle
                { Inputs = inputs
                  Outputs = [ 0 ]
                  Nodes = [ { Prim = Prim.Input index; Sources = [] } ] }
        | false ->
            settle
                { Inputs = inputs
                  Outputs = []
                  Nodes = [] }

    /// <summary>
    /// A constant signal.
    /// </summary>
    /// <param name="value">The value.</param>
    /// <returns>The patch with no input and one output.</returns>
    let constant value = ofPrim (Prim.Constant(Real32.ofNumber value))

    /// <summary>
    /// A ramp read from the clock.
    /// </summary>
    /// <param name="line">The ramp's specification.</param>
    /// <returns>The patch with no input and one output.</returns>
    let ramp line = ofPrim (Prim.Ramp line)

    /// <summary>
    /// A noise source, a pure function of its key and the clock.
    /// </summary>
    /// <param name="key">The key of the stream.</param>
    /// <returns>The patch with no input and one output.</returns>
    let noise key = ofPrim (Prim.Noise key)

    /// <summary>
    /// An envelope read from the clock.
    /// </summary>
    /// <param name="segments">The segments in the order of their start.</param>
    /// <returns>The patch with no input and one output.</returns>
    let envelope segments = ofPrim (Prim.Envelope segments)

    /// <summary>
    /// A constant gain.
    /// </summary>
    /// <param name="factor">The factor.</param>
    /// <returns>The patch with one input and one output.</returns>
    let gain factor = ofPrim (Prim.Gain(Real32.ofNumber factor))

    /// <summary>
    /// A gain that follows a ramp.
    /// </summary>
    /// <param name="line">The ramp's specification.</param>
    /// <returns>The patch with one input and one output.</returns>
    let rampedGain line = ofPrim (Prim.RampedGain line)

    let multiply = ofPrim Prim.Multiply

    let add = ofPrim Prim.Add

    /// <summary>
    /// Amplitude modulation: the carrier times one plus the depth times the modulator.
    /// </summary>
    /// <param name="depth">The depth.</param>
    /// <returns>The patch with two inputs, the carrier and the modulator, and one output.</returns>
    let amplitudeModulate depth = ofPrim (Prim.AmplitudeModulate(Real32.ofNumber depth))

    /// <summary>
    /// A sine oscillator.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="tuning">The frequency.</param>
    /// <returns>The patch with no input and one output.</returns>
    let sine key tuning = ofPrim (Prim.Sine(key, tuning))

    /// <summary>
    /// A phase-modulated operator.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="tuning">The carrier's frequency.</param>
    /// <param name="index">The index, in turns per unit of the modulating signal.</param>
    /// <returns>The patch with one input, the modulator, and one output.</returns>
    let operator key tuning index = ofPrim (Prim.Operator(key, tuning, Real32.ofNumber index))

    /// <summary>
    /// A band-limited saw.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="tuning">The frequency.</param>
    /// <returns>The patch with no input and one output.</returns>
    let saw key tuning = ofPrim (Prim.Saw(key, tuning))

    /// <summary>
    /// A band-limited pulse.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="fraction">The duty as a fraction of the period, strictly between nothing and one.</param>
    /// <param name="tuning">The frequency.</param>
    /// <returns>The patch with no input and one output.</returns>
    /// <remarks>
    /// The patch carries the steps the fraction rounds to (`Duty.create`); a fraction no duty has, a number outside the
    /// open interval or not a number, is carried as no steps and refused by `compile` with every other fault.
    /// </remarks>
    let pulse key fraction tuning =
        let steps =
            match Duty.create fraction with
            | Ok(Duty.Duty found) -> found
            | Error _ -> 0u

        ofPrim (Prim.Pulse(key, steps, tuning))

    /// <summary>
    /// A band-limited triangle.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="tuning">The frequency.</param>
    /// <returns>The patch with no input and one output.</returns>
    let triangle key tuning = ofPrim (Prim.Triangle(key, tuning))

    /// <summary>
    /// An additive saw, the note's saw as a sum of partials.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="tuning">The frequency.</param>
    /// <returns>The patch with no input and one output.</returns>
    let additiveSaw key tuning = ofPrim (Prim.AdditiveWave(key, AdditiveShape.AdditiveSaw, tuning))

    /// <summary>
    /// An additive pulse, the note's pulse as two readings of the saw sum plus its mean.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="fraction">The duty as a fraction of the period, strictly between nothing and one.</param>
    /// <param name="tuning">The frequency.</param>
    /// <returns>The patch with no input and one output.</returns>
    /// <remarks>
    /// The patch carries the steps the fraction rounds to (`Duty.create`); a fraction no duty has is carried as no steps and
    /// refused by `compile` with every other fault.
    /// </remarks>
    let additivePulse key fraction tuning =
        let steps =
            match Duty.create fraction with
            | Ok(Duty.Duty found) -> found
            | Error _ -> 0u

        ofPrim (Prim.AdditiveWave(key, AdditiveShape.AdditivePulse steps, tuning))

    /// <summary>
    /// An additive triangle, the note's triangle as its sum of odd partials.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="tuning">The frequency.</param>
    /// <returns>The patch with no input and one output.</returns>
    let additiveTriangle key tuning = ofPrim (Prim.AdditiveWave(key, AdditiveShape.AdditiveTriangle, tuning))

    /// <summary>
    /// An additive bank.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="partials">The partials in the order of their sum.</param>
    /// <returns>The patch with no input and one output.</returns>
    let bank key partials = ofPrim (Prim.Bank(key, partials))

    /// <summary>
    /// A delay line.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="seconds">The delay in seconds, at least one sample at the render's rate.</param>
    /// <returns>The patch with one input and one output.</returns>
    /// <remarks>A length that rounds below one sample, is negative or is not a number is carried in the patch and refused by `compile`.</remarks>
    let delay key seconds = ofPrim (Prim.Delay(key, Real64.ofNumber seconds))

    /// <summary>
    /// A delay line read at a position given by a signal, within a declared range.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="least">The least delay in seconds, at least one sample at the render's rate.</param>
    /// <param name="greatest">The greatest delay in seconds, at least the least.</param>
    /// <returns>The patch with two inputs, the signal written and the position in seconds, and one output.</returns>
    /// <remarks>A range outside the limits is carried in the patch and refused by `compile`.</remarks>
    let modulatedDelay key least greatest =
        ofPrim (Prim.ModulatedDelay(key, Real64.ofNumber least, Real64.ofNumber greatest))

    /// <summary>
    /// A biquad with fixed coefficients.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="kind">The kind with its parameters.</param>
    /// <returns>The patch with one input and one output.</returns>
    /// <remarks>A parameter outside its range is carried in the patch and refused by `compile`.</remarks>
    let biquad key kind = ofPrim (Prim.Biquad(key, BiquadResponse.ofKind kind))

    /// <summary>
    /// A one-pole low-pass of a cut-off in hertz.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="hertz">The cut-off in hertz, above zero and below half the rate of the render (rule R9 makes the pole once, in `compile`).</param>
    /// <returns>The patch with one input and one output.</returns>
    /// <remarks>A cut-off outside its range is carried in the patch and refused by `compile` with the hertz and the rate.</remarks>
    let onePole key hertz = ofPrim (Prim.OnePole(key, Real32.ofNumber hertz))

    /// <summary>
    /// A state-variable filter whose cut-off is a signal.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="output">The response written: low-pass, band-pass or high-pass.</param>
    /// <param name="quality">The quality, from 0.001 to 1000.</param>
    /// <returns>The patch with two inputs, the signal and the cut-off in hertz, and one output.</returns>
    /// <remarks>A quality outside its range is carried in the patch and refused by `compile`; so is a constant cut-off, in hertz, outside 0 to 0.45 of the rate (the cut-off is converted to a fraction of the rate by R8 of `docs/spec/phase-conversions.md`).</remarks>
    let stateVariableFilter key output quality = ofPrim (Prim.StateVariableFilter(key, output, Real64.ofNumber quality))

    /// <summary>
    /// A shaper.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <returns>The patch with one input and one output.</returns>
    let shaper curve = ofPrim (Prim.Shaper curve)

    /// <summary>
    /// A quantiser.
    /// </summary>
    /// <param name="bits">The bit depth, from one to twenty-four.</param>
    /// <returns>The patch with one input and one output.</returns>
    let quantiser bits = ofPrim (Prim.Quantiser bits)

    /// <summary>
    /// A sample and hold.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="period">The seconds each value is held, at least one sample at the render's rate.</param>
    /// <returns>The patch with one input and one output.</returns>
    let hold key period = ofPrim (Prim.Hold(key, Real64.ofNumber period))

    /// <summary>
    /// A string: a plucked-string loop that rings the burst it is given at the pitch it is given.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="read">How the delay line is read between two samples.</param>
    /// <param name="loss">The side tap of the loss filter, from nought to a quarter; a brighter string has less.</param>
    /// <param name="decay">What the loop's output is multiplied by before it is fed back, from nought to one.</param>
    /// <param name="lowest">The lowest pitch in hertz the string will be asked for, from 8 hertz to a quarter of the rate; it sets how long the line is.</param>
    /// <returns>The patch with two inputs, the burst that excites it and the pitch in hertz for each sample, and one output.</returns>
    /// <remarks>
    /// The loop owns its delay line and runs inside whatever block the patch has: it never shortens the block of the other nodes. The delay follows the pitch at every sample, read between two stored samples by a four-tap Lagrange read (or a two-tap linear read), so a pitch that moves while the string rings moves the sounding pitch with it and resamples what the line holds: the partials slide with the pitch, and the cubic read is a little duller than the linear at the top. The sounding pitch of a damped string is within a twentieth of a cent of the pitch given up to 1760 hertz. A pitch below the lowest, or above a third of the rate, is held at the nearest the loop can make. A setting outside its range is carried in the patch and refused by `compile`.
    /// </remarks>
    let stringLoop key read loss decay lowest =
        ofPrim (Prim.StringLoop(key, read, Real32.ofNumber loss, Real32.ofNumber decay, Real32.ofNumber lowest))

    /// <summary>
    /// A string whose loop saturates: a plucked-string loop that rings the burst it is given and cannot ring louder than the reciprocal of its drive.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="read">How the delay line is read between two samples.</param>
    /// <param name="loss">The side tap of the loss filter, from nought to a quarter; a brighter string has less.</param>
    /// <param name="decay">What the loop's output is multiplied by before it is fed back, from nought to one.</param>
    /// <param name="lowest">The lowest pitch in hertz the string will be asked for, from 8 hertz to a quarter of the rate; it sets how long the line is.</param>
    /// <param name="drive">How hard the loop is driven, from one sixteenth to 1024: the hyperbolic tangent of the drive times the filtered read, divided by the drive, is what the decay multiplies.</param>
    /// <returns>The patch with two inputs, the burst that excites it and the pitch in hertz for each sample, and one output.</returns>
    /// <remarks>
    /// The string of `stringLoop` with the engine's hyperbolic tangent kernel inside the loop, on the filtered read and before the decay (Sullivan 1990), so that the harmonics of the string interact. A sample after the burst has stopped is never above the reciprocal of the drive, for any read, loss, pitch signal and decay up to one: the curve's magnitude is at most one, and the decay at most one cannot raise it. A sample during the burst is within the burst's magnitude plus the reciprocal of the drive. Where the signal is small against the reciprocal of the drive the loop sounds as the unshaped string does. A drive outside its range is carried in the patch and refused by `compile`.
    /// </remarks>
    let shapedString key read loss decay lowest drive =
        ofPrim (Prim.ShapedString(key, read, Real32.ofNumber loss, Real32.ofNumber decay, Real32.ofNumber lowest, Real32.ofNumber drive))

    /// <summary>
    /// A string with a bow on it: a loop of two sides that a bow of a given velocity and grip drives into a note by friction, with no excitation.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="read">How the delay lines are read between two samples.</param>
    /// <param name="loss">The side tap of the loss filter on the bridge side, from nought to a quarter.</param>
    /// <param name="decay">What the wave back from the bridge is multiplied by, from nought to one.</param>
    /// <param name="lowest">The lowest pitch in hertz the string will be asked for, from 8 hertz to a quarter of the rate; it sets how long its lines are.</param>
    /// <param name="place">The distance of the bow from the bridge as a fraction of the string, from one thirty-second to one half.</param>
    /// <param name="contrast">The dynamic friction over the static, from nought to one: the less, the more the bow grips and lets go.</param>
    /// <param name="slip">The velocity, in the units of the waves, over which the friction falls from static to dynamic, from one 1024th to 1024.</param>
    /// <returns>The patch with three inputs, the bow's velocity, the bow's grip (its static friction in the units of the waves) and the pitch in hertz for each sample, and one output, the wave that travels towards the bridge.</returns>
    /// <remarks>
    /// The string of McIntyre, Schumacher and Woodhouse (1983) as a digital waveguide (Smith): the bow's friction curve and the string's load line meet where one square root says, with no iteration. While the bow's velocity less the waves that reach it is within the grip the bow sticks. With the linear read and a decay below one no sample is above twice the largest grip over one less the decay; when the grip is nought the string only rings down. A pitch is made exactly while both sides of the bow are at least two samples long, that is up to the rate times the place over three; above it the string is held at the nearest the loop can make. A setting outside its range is carried in the patch and refused by `compile`.
    /// </remarks>
    let bowedString key read loss decay lowest place contrast slip =
        ofPrim (
            Prim.BowedString(
                key,
                read,
                Real32.ofNumber loss,
                Real32.ofNumber decay,
                Real32.ofNumber lowest,
                Real32.ofNumber place,
                Real32.ofNumber contrast,
                Real32.ofNumber slip
            )
        )

    /// <summary>
    /// A pick-up: what a string gives at a place along it.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="read">How the line of past samples is read between two samples.</param>
    /// <param name="position">The place along the string as a fraction of its length, above nought and below one.</param>
    /// <param name="response">Whether it gives the displacement or the velocity.</param>
    /// <param name="lowest">The lowest pitch in hertz the string will be asked for, from 8 hertz to a quarter of the rate; it sets how long the line is.</param>
    /// <returns>The patch with two inputs, the sound of the string and the pitch of the string in hertz for each sample, and one output.</returns>
    /// <remarks>
    /// The displacement is the sound minus the sound one position times a period ago: a comb whose notches are the harmonics that have a node at the place, that is the harmonics whose number times the position is a whole number. The velocity is the displacement minus the displacement one sample before. Two pick-ups at two places mixed with an add are in phase; with a gain of minus one on the second, out of phase, which is the difference of the two bit for bit. The loop owns its line and does not shorten the block of the other nodes. A place or a pitch outside its range is carried in the patch and refused by `compile`.
    /// </remarks>
    let pickup key read position response lowest =
        ofPrim (Prim.Pickup(key, read, Real32.ofNumber position, response, Real32.ofNumber lowest))

    /// <summary>
    /// A bank of resonators: a body, or a bell, a bar or a drum head's modes when it is struck.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="modes">The resonances, each a frequency in hertz (above zero and below half the rate), the seconds it takes to fall by sixty decibels (a thousandth of a second to twenty seconds) and a gain.</param>
    /// <returns>The patch with one input and one output.</returns>
    /// <remarks>
    /// Each resonance rings when the input drives it and falls at its own rate; the output is the resonances' ringing summed from the first to the last. As a source, feed it a click or a burst; as a body, feed it the sound of a string, or of several voices on a bus. The state is two numbers a resonance, kept in the flat cells. A mode outside its range is carried in the patch and refused by `compile`.
    /// </remarks>
    let modalBank key modes =
        ofPrim (
            Prim.ModalBank(
                key,
                modes
                |> List.map (fun (each: ModeSpecification) ->
                    { ModeFrequency = Real32.ofNumber each.ResonanceFrequency
                      ModeDecaySeconds = Real32.ofNumber each.ResonanceDecaySeconds
                      ModeGain = Real32.ofNumber each.ResonanceGain })
            )
        )

    /// <summary>
    /// A level follower.
    /// </summary>
    /// <param name="key">The name of the node.</param>
    /// <param name="form">The form of the detector.</param>
    /// <param name="attack">The attack time in seconds.</param>
    /// <param name="release">The release time in seconds.</param>
    /// <returns>The patch with one input and one output.</returns>
    let levelFollower key form attack release =
        ofPrim (Prim.LevelFollower(key, form, Real32.ofNumber attack, Real32.ofNumber release))

    /// <summary>
    /// The static gain curve of a compressor: a level in decibels in, the reduction in decibels out.
    /// </summary>
    /// <param name="threshold">The threshold in decibels.</param>
    /// <param name="ratio">The ratio, or a limiter.</param>
    /// <param name="knee">The knee width in decibels.</param>
    /// <returns>The patch with one input and one output.</returns>
    let gainCurve threshold ratio knee =
        ofPrim (Prim.GainCurve(Real32.ofNumber threshold, ratio, Real32.ofNumber knee))

    let decibelLevel = ofPrim Prim.DecibelLevel

    let decibelGain = ofPrim Prim.DecibelGain

    /// <summary>
    /// A clip played from its first sample and silent after its end.
    /// </summary>
    /// <param name="clip">The clip, held by the patch as a value.</param>
    /// <returns>The patch with no input and one output.</returns>
    /// <remarks>
    /// Two patches that hold equal clips are equal and intern as one node, and the hash covers the samples. A clip at another rate than the render's is refused by `compile` (`ClipRateRefused`); the engine converts the clips of a definition to its own rate before it compiles (`Patch.mapClips`).
    /// </remarks>
    let sampleSource clip = ofPrim (Prim.SampleSource clip)

    /// <summary>
    /// A patch with every clip it holds replaced by what a function makes of it.
    /// </summary>
    /// <param name="change">The function of a clip.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The patch with the new clips, in the same shape.</returns>
    let mapClips change patch =
        let changed node =
            match node.Prim with
            | Prim.SampleSource clip -> { node with Prim = Prim.SampleSource(change clip) }
            | _ -> node

        settle
            { Inputs = patch.InputCount
              Outputs = patch.OutputNodes
              Nodes = patch.Table |> List.map changed }

    /// <summary>
    /// A parameter port: a named value that whoever renders the patch lends a block of, one value for each sample.
    /// </summary>
    /// <param name="name">The name; the patch carries it as given and `compile` refuses a name outside its legal form (`PortNameFault`). A null name is the empty name.</param>
    /// <param name="role">What the value is for: it gives the unit and the closed range an event's value and the default must lie in.</param>
    /// <param name="defaultValue">The value the port has when nothing is lent.</param>
    /// <returns>The patch with no input and one output.</returns>
    /// <remarks>
    /// The same name with the same role and default is one node and one port. Two defaults or two roles for one name, and a default outside the range of the role, are refused by `compile`.
    /// </remarks>
    let parameterPort name role defaultValue =
        ofPrim (Prim.ParameterPort(Option.ofObj name |> Option.defaultValue "", role, Real32.ofNumber defaultValue))

    /// <summary>
    /// A flow as a signal: the value of the flow at each sample of the instance's own clock, from its start.
    /// </summary>
    /// <param name="expression">The flow's expression, with no unit and no move from where the parameter is now.</param>
    /// <returns>The patch with no input and one output.</returns>
    /// <remarks>
    /// The expression is data of the patch: it is hashed, printed and interned like any primitive that holds no memory. A move from where the parameter is now has no meaning in a patch, which has no previous value at a sound's start; `compile` refuses it, and every expression a plan cannot be made of, with every other fault. The unit of the flow is not held: a signal is a float32 for each sample, and the stage it feeds says what it is read as.
    /// </remarks>
    let flow expression = ofPrim (Prim.Flow expression)
