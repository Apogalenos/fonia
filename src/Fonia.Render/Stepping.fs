namespace Fonia.Render

open System
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// Why a step is refused.
/// </summary>
/// <remarks>
/// None of these happens to a workspace and a state made from the plan that is stepped: they are the values that stand in for a
/// defect (a workspace or a state of another plan) and for a read of a delay line that the plan's inner block cap makes
/// impossible.
/// </remarks>
type StepFault =
    | WorkspaceDoesNotFit
    | StateDoesNotFit
    | DelayReadRefused of ring: int * outcome: ReadOutcome
    | FractionalReadRefused of ring: int * outcome: FractionalOutcome
    | PortsDoNotFit
    | RingWriteRefused of ring: int
    | StringKernelRefused of fault: StringFault
    | BowKernelRefused of fault: BowedFault
    | ModalKernelRefused of fault: ModalFault
    | PickupKernelRefused of fault: PickupFault

module Stepping =

    /// <summary>
    /// What the walk over the steps of one inner block gives: that every step ran and wrote its new cells, or the fault.
    /// </summary>
    [<Struct>]
    type private Walked =
        | Walked
        | Halted of fault: StepFault

    /// <summary>
    /// Runs the steps of one inner block in the order of the table, each by the kernel of its primitive.
    /// </summary>
    /// <param name="workspace">The workspace.</param>
    /// <param name="ports">The blocks lent for the parameter ports, advanced to this inner block.</param>
    /// <param name="state">The state being written: its cells and rings are those before the inner block and each step replaces its own.</param>
    /// <param name="clock">The clock of the inner block's first sample.</param>
    /// <param name="length">The samples of the inner block.</param>
    /// <param name="envelopes">The envelopes of the envelope steps not yet run.</param>
    /// <param name="steps">The steps not yet run.</param>
    /// <returns>That every step ran, or the fault.</returns>
    /// <remarks>
    /// One exhaustive match, no wildcard: a primitive added to the plan makes this function refuse to compile. Each kernel
    /// is called directly (ADR-0001 rule 9), its block the slot of the plan's assignment and its state the cells the plan
    /// names; each step reads its own cells and writes the new ones into the state being written, by the plan's offsets,
    /// before the next step runs. The cells of two steps never overlap. The walk is a loop (tail calls) and no list is made.
    /// A delay is read at its own step into its output slot and not written here: it is written after the whole walk
    /// (decisions D4 and D6).
    /// </remarks>
    [<TailCall>]
    let rec private walk workspace ports state clock length envelopes steps =
        match steps with
        | [] -> Walked
        | step :: rest ->
            match step with
            | Step.ModulatedDelay(rate, ring, range, driving, _, output) ->
                match
                    DelayRing.readFractional
                        rate
                        range
                        (Workspace.readMemory driving length workspace)
                        (State.ringAt ring state)
                        (Workspace.written output length workspace)
                with
                | Interpolated -> walk workspace ports state clock length envelopes rest
                | RingShorterThanRange -> Halted(FractionalReadRefused(ring, RingShorterThanRange))
                | BlockLongerThanLeast -> Halted(FractionalReadRefused(ring, BlockLongerThanLeast))
                | DrivingShorterThanBlock -> Halted(FractionalReadRefused(ring, DrivingShorterThanBlock))
            | Step.Biquad(coefficients, firstCell, source, output) ->
                let before =
                    { FirstState = Words.double (State.cellAt firstCell state) (State.cellAt (firstCell + 1) state)
                      SecondState =
                        Words.double (State.cellAt (firstCell + 2) state) (State.cellAt (firstCell + 3) state) }

                let next =
                    Biquad.fill
                        coefficients
                        before
                        (Workspace.read source length workspace)
                        (Workspace.written output length workspace)

                State.writeCell firstCell (Words.lowOfDouble next.FirstState) state
                State.writeCell (firstCell + 1) (Words.highOfDouble next.FirstState) state
                State.writeCell (firstCell + 2) (Words.lowOfDouble next.SecondState) state
                State.writeCell (firstCell + 3) (Words.highOfDouble next.SecondState) state
                walk workspace ports state clock length envelopes rest
            | Step.OnePole(coefficient, cell, source, output) ->
                let next =
                    OnePole.apply
                        coefficient
                        (Words.single (State.cellAt cell state))
                        (Workspace.read source length workspace)
                        (Workspace.written output length workspace)

                State.writeCell cell (Words.ofSingle next) state
                walk workspace ports state clock length envelopes rest
            | Step.StateVariable(rate, response, damping, firstCell, cutOffs, scratch, source, output) ->
                let before =
                    { Integrator1 = Words.single (State.cellAt firstCell state)
                      Integrator2 = Words.single (State.cellAt (firstCell + 1) state) }

                let next =
                    MovingStateVariableFilter.fillHertz
                        rate
                        response
                        damping
                        before
                        (Workspace.read cutOffs length workspace)
                        (Workspace.written scratch length workspace)
                        (Workspace.read source length workspace)
                        (Workspace.written output length workspace)

                State.writeCell firstCell (Words.ofSingle next.Integrator1) state
                State.writeCell (firstCell + 1) (Words.ofSingle next.Integrator2) state
                walk workspace ports state clock length envelopes rest
            | Step.Shaper(curve, source, output) ->
                Shaper.apply curve (Workspace.read source length workspace) (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.Quantiser(quantiser, source, output) ->
                Quantiser.apply quantiser (Workspace.read source length workspace) (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.Pickup(setting, capacity, firstCell, signal, pitch, output) ->
                let held =
                    Pickup.restore
                        (Array.init capacity (fun offset -> Words.single (State.cellAt (firstCell + offset) state)))
                        (Words.count (State.cellAt (firstCell + capacity) state) (State.cellAt (firstCell + capacity + 1) state))
                        (Words.single (State.cellAt (firstCell + capacity + 2) state))

                let heard = (Workspace.read signal length workspace).ToArray()
                let pitches = (Workspace.read pitch length workspace).ToArray()

                match held |> Result.mapError PickupKernelRefused |> Result.bind (fun each -> Pickup.fill setting heard pitches each |> Result.mapError PickupKernelRefused) with
                | Error fault -> Halted fault
                | Ok(block, next) ->
                    let line, written, last = Pickup.parts next
                    block.AsSpan().CopyTo(Workspace.written output length workspace)
                    line |> Array.iteri (fun offset value -> State.writeCell (firstCell + offset) (Words.ofSingle value) state)
                    State.writeCell (firstCell + capacity) (Words.lowOfCount written) state
                    State.writeCell (firstCell + capacity + 1) (Words.highOfCount written) state
                    State.writeCell (firstCell + capacity + 2) (Words.ofSingle last) state
                    walk workspace ports state clock length envelopes rest
            | Step.ModalBank(bank, firstCell, source, output) ->
                let count = ModalBank.size bank
                let real = Array.init count (fun offset -> Words.single (State.cellAt (firstCell + offset) state))
                let imaginary = Array.init count (fun offset -> Words.single (State.cellAt (firstCell + count + offset) state))

                match ModalBank.restore bank real imaginary with
                | Error fault -> Halted(ModalKernelRefused fault)
                | Ok held ->
                    let block, next = ModalBank.fill bank ((Workspace.read source length workspace).ToArray()) held
                    let nextReal, nextImaginary = ModalBank.parts next
                    block.AsSpan().CopyTo(Workspace.written output length workspace)
                    nextReal |> Array.iteri (fun offset value -> State.writeCell (firstCell + offset) (Words.ofSingle value) state)
                    nextImaginary |> Array.iteri (fun offset value -> State.writeCell (firstCell + count + offset) (Words.ofSingle value) state)
                    walk workspace ports state clock length envelopes rest
            | Step.StringLoop(setting, capacity, firstCell, excitation, pitch, output) ->
                let held =
                    StringLoop.restore
                        (Array.init capacity (fun offset -> Words.single (State.cellAt (firstCell + offset) state)))
                        (Words.count (State.cellAt (firstCell + capacity) state) (State.cellAt (firstCell + capacity + 1) state))
                        (Words.single (State.cellAt (firstCell + capacity + 2) state))
                        (Words.single (State.cellAt (firstCell + capacity + 3) state))

                let burst = (Workspace.read excitation length workspace).ToArray()
                let pitches = (Workspace.read pitch length workspace).ToArray()

                match held |> Result.mapError StringKernelRefused |> Result.bind (fun each -> StringLoop.fill setting burst pitches each |> Result.mapError StringKernelRefused) with
                | Error fault -> Halted fault
                | Ok(block, next) ->
                    let line, written, last, beforeLast = StringLoop.parts next
                    block.AsSpan().CopyTo(Workspace.written output length workspace)
                    line |> Array.iteri (fun offset value -> State.writeCell (firstCell + offset) (Words.ofSingle value) state)
                    State.writeCell (firstCell + capacity) (Words.lowOfCount written) state
                    State.writeCell (firstCell + capacity + 1) (Words.highOfCount written) state
                    State.writeCell (firstCell + capacity + 2) (Words.ofSingle last) state
                    State.writeCell (firstCell + capacity + 3) (Words.ofSingle beforeLast) state
                    walk workspace ports state clock length envelopes rest
            | Step.BowedString(setting, capacity, firstCell, velocity, grip, pitch, output) ->
                let held =
                    BowedString.restore
                        (Array.init (2 * capacity) (fun offset -> Words.single (State.cellAt (firstCell + offset) state)))
                        (Words.count (State.cellAt (firstCell + 2 * capacity) state) (State.cellAt (firstCell + 2 * capacity + 1) state))
                        (Words.single (State.cellAt (firstCell + 2 * capacity + 2) state))
                        (Words.single (State.cellAt (firstCell + 2 * capacity + 3) state))

                let velocities = (Workspace.read velocity length workspace).ToArray()
                let grips = (Workspace.read grip length workspace).ToArray()
                let pitches = (Workspace.read pitch length workspace).ToArray()

                match held |> Result.mapError BowKernelRefused |> Result.bind (fun each -> BowedString.fill setting velocities grips pitches each |> Result.mapError BowKernelRefused) with
                | Error fault -> Halted fault
                | Ok(block, next) ->
                    let line, written, last, beforeLast = BowedString.parts next
                    block.AsSpan().CopyTo(Workspace.written output length workspace)
                    line |> Array.iteri (fun offset value -> State.writeCell (firstCell + offset) (Words.ofSingle value) state)
                    State.writeCell (firstCell + 2 * capacity) (Words.lowOfCount written) state
                    State.writeCell (firstCell + 2 * capacity + 1) (Words.highOfCount written) state
                    State.writeCell (firstCell + 2 * capacity + 2) (Words.ofSingle last) state
                    State.writeCell (firstCell + 2 * capacity + 3) (Words.ofSingle beforeLast) state
                    walk workspace ports state clock length envelopes rest
            | Step.Hold(period, firstCell, source, output) ->
                let before =
                    { Held = Words.single (State.cellAt firstCell state)
                      Position = Words.whole (State.cellAt (firstCell + 1) state) }

                let next =
                    Hold.apply period before (Workspace.readMemory source length workspace) (Workspace.written output length workspace)

                State.writeCell firstCell (Words.ofSingle next.Held) state
                State.writeCell (firstCell + 1) (Words.ofWhole next.Position) state
                walk workspace ports state clock length envelopes rest
            | Step.DecoupledFollower(settings, firstCell, source, output) ->
                let before =
                    { DecoupledPeak = Words.single (State.cellAt firstCell state)
                      DecoupledLevel = Words.single (State.cellAt (firstCell + 1) state) }

                let next =
                    LevelFollower.applyDecoupled
                        settings
                        before
                        (Workspace.read source length workspace)
                        (Workspace.written output length workspace)

                State.writeCell firstCell (Words.ofSingle next.DecoupledPeak) state
                State.writeCell (firstCell + 1) (Words.ofSingle next.DecoupledLevel) state
                walk workspace ports state clock length envelopes rest
            | Step.BranchingFollower(settings, cell, source, output) ->
                let before = { BranchingLevel = Words.single (State.cellAt cell state) }

                let next =
                    LevelFollower.applyBranching
                        settings
                        before
                        (Workspace.read source length workspace)
                        (Workspace.written output length workspace)

                State.writeCell cell (Words.ofSingle next.BranchingLevel) state
                walk workspace ports state clock length envelopes rest
            | Step.GainCurve(curve, source, output) ->
                GainCurve.reductions curve (Workspace.read source length workspace) (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.DecibelLevel(source, output) ->
                GainCurve.levels (Workspace.read source length workspace) (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.DecibelGain(source, output) ->
                GainCurve.gains (Workspace.read source length workspace) (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.Constant(value, output) ->
                BlockApplication.fillLanes { ConstantFill.Value = value } (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.Ramp(ramp, output) ->
                Ramp.fillLanes ramp clock (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.ParameterPort(port, output) ->
                BlockApplication.mapLanes CopyFill (PortBlocks.read port length ports) (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.Flow(flowPlan, output) ->
                match Workspace.evaluateFlow flowPlan clock output length workspace with
                | FlowWritten -> walk workspace ports state clock length envelopes rest
                | NoStorageForFlows -> Halted WorkspaceDoesNotFit
            | Step.SampleSource(recording, output) ->
                SampleSource.fillLanes recording clock (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.Noise(key, output) ->
                Noise.fillLanes key (uint64 clock * 1UL<sample>) (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.Envelope(_, output) ->
                match envelopes with
                | envelope :: others ->
                    Envelope.fillLanes envelope clock (Workspace.written output length workspace)
                    walk workspace ports state clock length others rest
                | [] -> Halted WorkspaceDoesNotFit
            | Step.Gain(factor, source, output) ->
                Product.gainLanes factor (Workspace.read source length workspace) (Workspace.written output length workspace)
                walk workspace ports state clock length envelopes rest
            | Step.RampedGain(ramp, scratch, source, output) ->
                Product.rampedGainLanes
                    ramp
                    clock
                    (Workspace.written scratch length workspace)
                    (Workspace.read source length workspace)
                    (Workspace.written output length workspace)

                walk workspace ports state clock length envelopes rest
            | Step.Multiply(first, second, output) ->
                Product.multiplyLanes
                    (Workspace.read first length workspace)
                    (Workspace.read second length workspace)
                    (Workspace.written output length workspace)

                walk workspace ports state clock length envelopes rest
            | Step.Add(first, second, output) ->
                Sum.addLanes
                    (Workspace.read first length workspace)
                    (Workspace.read second length workspace)
                    (Workspace.written output length workspace)

                walk workspace ports state clock length envelopes rest
            | Step.AmplitudeModulate(depth, carrier, modulator, output) ->
                Product.amplitudeModulateLanes
                    depth
                    (Workspace.read carrier length workspace)
                    (Workspace.read modulator length workspace)
                    (Workspace.written output length workspace)

                walk workspace ports state clock length envelopes rest
            | Step.Sine(pitch, cell, output) ->
                let next =
                    SineOscillator.fillLanes pitch (State.cellAt cell state) clock (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.Operator(pitch, index, modulator, cell, output) ->
                let next =
                    PhaseModulation.fillLanes
                        pitch
                        index
                        (State.cellAt cell state)
                        clock
                        (Workspace.read modulator length workspace)
                        (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.Saw(pitch, cell, output) ->
                let next = Saw.fillLanes pitch (State.cellAt cell state) clock (Workspace.written output length workspace)
                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.Pulse(duty, pitch, cell, output) ->
                let next =
                    Pulse.fillLanes duty pitch (State.cellAt cell state) clock (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.Triangle(pitch, cell, output) ->
                let next =
                    Triangle.fillLanes pitch (State.cellAt cell state) clock (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.DrivenSine(rate, frequency, cell, output) ->
                let next =
                    SineOscillator.fillDrivenLanes
                        rate
                        (Workspace.readMemory frequency length workspace)
                        (State.cellAt cell state)
                        (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.DrivenOperator(rate, index, modulator, frequency, cell, output) ->
                let next =
                    PhaseModulation.fillDrivenLanes
                        rate
                        (Workspace.readMemory frequency length workspace)
                        index
                        (State.cellAt cell state)
                        (Workspace.read modulator length workspace)
                        (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.DrivenSaw(rate, frequency, cell, output) ->
                let next =
                    Saw.fillDrivenLanes
                        rate
                        (Workspace.readMemory frequency length workspace)
                        (State.cellAt cell state)
                        (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.DrivenPulse(duty, rate, frequency, cell, output) ->
                let next =
                    Pulse.fillDrivenLanes
                        duty
                        rate
                        (Workspace.readMemory frequency length workspace)
                        (State.cellAt cell state)
                        (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.DrivenTriangle(rate, frequency, cell, output) ->
                let next =
                    Triangle.fillDrivenLanes
                        rate
                        (Workspace.readMemory frequency length workspace)
                        (State.cellAt cell state)
                        (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.AdditiveWave(shape, rate, frequency, cell, output) ->
                let next =
                    AdditiveWave.fillLanes
                        shape
                        rate
                        frequency
                        (State.cellAt cell state)
                        clock
                        (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.DrivenAdditiveWave(shape, rate, frequency, cell, output) ->
                let next =
                    AdditiveWave.fillDrivenLanes
                        shape
                        rate
                        (Workspace.readMemory frequency length workspace)
                        (State.cellAt cell state)
                        (Workspace.written output length workspace)

                State.writeCell cell next state
                walk workspace ports state clock length envelopes rest
            | Step.Bank(bank, firstCell, firstScratch, secondScratch, output) ->
                let next =
                    AdditiveBank.fillLanes
                        bank
                        (State.cellsFrom firstCell (List.length bank.Partials) state)
                        clock
                        (Workspace.written firstScratch length workspace)
                        (Workspace.written secondScratch length workspace)
                        (Workspace.written output length workspace)

                State.writeCells firstCell next state
                walk workspace ports state clock length envelopes rest
            | Step.Delay(ring, samples, _, output) ->
                match DelayRing.read samples (State.ringAt ring state) (Workspace.written output length workspace) with
                | Filled -> walk workspace ports state clock length envelopes rest
                | AgoOutsideRing -> Halted(DelayReadRefused(ring, AgoOutsideRing))
                | BlockLongerThanAgo -> Halted(DelayReadRefused(ring, BlockLongerThanAgo))

    /// <summary>
    /// Writes the source of every delay line into its ring, the cut-off applied to what a delay on a feedback path writes.
    /// </summary>
    /// <param name="workspace">The workspace, whose slots hold the inner block whole.</param>
    /// <param name="state">The state being written, whose rings were made ready for the whole call.</param>
    /// <param name="length">The samples of the inner block.</param>
    /// <param name="writes">The writes of the plan not yet made, in the order of the ring numbers.</param>
    /// <returns>That every ring was written, or the fault of the first that could not be.</returns>
    /// <remarks>
    /// Every delay is written after every step of the inner block has run and not at its own step, so a delay reads only
    /// samples written by an earlier inner block, which the cap of the inner block makes complete (ADR-0013 rule 3). A ring is
    /// read and written by the one write that names it, and no other write reads it.
    /// </remarks>
    [<TailCall>]
    let rec private writeRings workspace state length writes =
        match writes with
        | [] -> Walked
        | { DelayWrite.Ring = ring; Source = source; Path = path } :: rest ->
            let storage =
                match path with
                | OnFeedbackPath -> Cut
                | OffFeedbackPath -> Verbatim

            match DelayRing.writeInPlace storage (Workspace.read source length workspace) (State.ringAt ring state) with
            | Stored -> writeRings workspace state length rest
            | BeyondTheCall -> Halted(RingWriteRefused ring)

    /// <summary>
    /// Moves the outputs of the plan from their slots into the blocks the caller owns.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="workspace">The workspace.</param>
    /// <param name="length">The samples of the inner block.</param>
    /// <param name="first">The block of the first output.</param>
    /// <param name="second">The block of the second output.</param>
    /// <remarks>
    /// The copy is the identity applied through the block application, like every other write of a block.
    /// </remarks>
    let private copyOutputs plan workspace length first second =
        match Plan.outputs plan with
        | [] -> ()
        | one :: others ->
            BlockApplication.mapLanes CopyFill (Workspace.read one length workspace) first

            match others with
            | [] -> ()
            | two :: _ -> BlockApplication.mapLanes CopyFill (Workspace.read two length workspace) second

    /// <summary>
    /// Renders one inner block: every step in order, the outputs moved out, then the delay lines written.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="workspace">The workspace.</param>
    /// <param name="ports">The blocks lent for the parameter ports, advanced to this inner block.</param>
    /// <param name="state">The state being written, holding the cells and rings before this inner block; each step reads its own cells and then writes them.</param>
    /// <param name="clock">The clock of the inner block's first sample.</param>
    /// <param name="length">The samples of the inner block, at most the plan's cap.</param>
    /// <param name="first">The block of the first output, as long as the inner block.</param>
    /// <param name="second">The block of the second output, as long as the inner block or shorter.</param>
    /// <returns>That the inner block ran, or the fault.</returns>
    let private innerBlock plan workspace ports state clock length first second =
        match walk workspace ports state clock length (Workspace.envelopes workspace) (Plan.steps plan) with
        | Halted fault -> Halted fault
        | Walked ->
            copyOutputs plan workspace length first second
            writeRings workspace state length (Plan.delayWrites plan)

    /// <summary>
    /// Renders a block in inner blocks of at most the plan's cap, one after the other, each reading what the one before wrote.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="workspace">The workspace.</param>
    /// <param name="ports">The blocks lent for the parameter ports, advanced to the rest of the block.</param>
    /// <param name="first">The rest of the block of the first output.</param>
    /// <param name="second">The rest of the block of the second output.</param>
    /// <param name="clock">The clock of the first sample of the rest of the block.</param>
    /// <param name="given">The state before the call, which is never written.</param>
    /// <param name="writing">The state being written, made by `State.beginWriting` at the first inner block that fits its ports, or nothing before that.</param>
    /// <returns>The state after the whole block, which is the state being written with its rings finished, the state given when the block has no sample, or the first fault.</returns>
    [<TailCall>]
    let rec private advance plan workspace ports (first: Span<float32>) (second: Span<float32>) clock given writing =
        match first.Length with
        | 0 ->
            match writing with
            | ValueNone -> Ok given
            | ValueSome written ->
                match State.finish written with
                | Ok finished -> Ok finished
                | Error ring -> Error(RingWriteRefused ring)
        | remaining ->
            let length = min (Plan.innerBlockCap plan) remaining
            let secondLength = min length second.Length

            match PortBlocks.holds remaining ports with
            | false -> Error PortsDoNotFit
            | true ->
                let being =
                    match writing with
                    | ValueNone -> State.beginWriting remaining given
                    | ValueSome written -> written

                match innerBlock plan workspace ports being clock length (first.Slice(0, length)) (second.Slice(0, secondLength)) with
                | Halted fault -> Error fault
                | Walked ->
                    advance
                        plan
                        workspace
                        (PortBlocks.advance length ports)
                        (first.Slice length)
                        (second.Slice secondLength)
                        (clock + int64 length * 1L<sample>)
                        given
                        (ValueSome being)

    /// <summary>
    /// Renders a block of samples from a state, the parameter ports given the blocks lent for them.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="workspace">The workspace lent to the step, made from the same plan; what it held before means nothing.</param>
    /// <param name="ports">The blocks lent for the parameter ports, made for the same plan; each port's first samples are the values of the call's samples, in order.</param>
    /// <param name="state">The state before the block, made from the same plan; it is not changed.</param>
    /// <param name="first">The block written for the first output; its length is the number of samples rendered.</param>
    /// <param name="second">The block written for the second output when the plan has one, as long as the first; a shorter one is written as far as it goes and an empty one is left alone.</param>
    /// <returns>The state after the block, whose clock is the clock of the next sample, or the fault.</returns>
    /// <remarks>
    /// The step is pure in what it returns: the output and the next state depend on the plan, the state, the lent port blocks and the block's length
    /// and on nothing else, and the state it was given is unchanged. The workspace is written, by convention one evaluation at
    /// a time uses it; the port blocks are only read. The block is cut into inner blocks of at most the plan's cap (ADR-0013 rule 3),
    /// each reading the port blocks from where the one before ended, so the output does not depend on how the caller cuts it (rule 4).
    /// The blocks must hold a stretch for each of the plan's ports, and a call longer than the capacity is refused whole (`PortsDoNotFit`) at the first inner block, before anything is written, so a refused call has written no output. The
    /// next state is written in place: the call copies the cells and the rings of the state it is given into arrays of its own, once, and every
    /// inner block reads and writes those by the plan's offsets, so what the call allocates is that one state, the new blocks and rings of the
    /// delay lines, and one result, however many inner blocks the block is cut into (rule 7; `StepAllocationTests` has the formula); the port
    /// blocks add nothing. What is returned shares no array with the state given or with any state another call returns.
    /// </remarks>
    let runWith plan workspace ports state first second =
        let workspaceFits =
            Workspace.slotCount workspace = Plan.slotCount plan
            && Workspace.slotLength workspace = Plan.slotLength plan
            && Workspace.envelopeCount workspace = List.length (Plan.envelopeSegments plan)
            && Workspace.flowSlotCount workspace = Plan.flowNodes plan

        let stateFits =
            State.cellCount state = List.length (Plan.initialCells plan)
            && State.ringCount state = List.length (Plan.rings plan)

        let portsFit = PortBlocks.count ports = List.length (Plan.ports plan)

        match workspaceFits, stateFits, portsFit with
        | false, _, _ -> Error WorkspaceDoesNotFit
        | true, false, _ -> Error StateDoesNotFit
        | true, true, false -> Error PortsDoNotFit
        | true, true, true -> advance plan workspace ports first second (State.clock state) state ValueNone

    /// <summary>
    /// Renders a block of samples from a state, for a plan that has no parameter port.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="workspace">The workspace lent to the step, made from the same plan; what it held before means nothing.</param>
    /// <param name="state">The state before the block, made from the same plan; it is not changed.</param>
    /// <param name="first">The block written for the first output; its length is the number of samples rendered.</param>
    /// <param name="second">The block written for the second output when the plan has one, as long as the first; a shorter one is written as far as it goes and an empty one is left alone.</param>
    /// <returns>The state after the block, or the fault; a plan that has a parameter port is refused with `PortsDoNotFit`, as no block was lent for it.</returns>
    /// <remarks>
    /// `runWith` with no port blocks: everything its remarks say holds.
    /// </remarks>
    let run plan workspace state first second = runWith plan workspace PortBlocks.none state first second
