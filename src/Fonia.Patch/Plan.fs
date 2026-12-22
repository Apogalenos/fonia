namespace Fonia.Patch

open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// One step of a plan: one case for each primitive that renders, holding exactly what that primitive needs.
/// </summary>
/// <remarks>
/// Every `int` named output, source, carrier, modulator, first, second or scratch is a slot of the workspace, a block of one
/// inner block's length. A cell is an offset into the flat state; a ring is the number of a delay line. The values the
/// kernels take (a ramp, a pitch, a bank, a duty) are made once by `compile`, so no step checks them again. An input is
/// not a step: a patch that is rendered has no input port. An envelope's segments are checked by `compile` and made into
/// an envelope by the step's reader, from explicit start values (reference decision D8). A delay reads its ring at its
/// own step and writes its source into the ring after every step of the inner block has run, the cut-off applied to
/// the value written when the delay is on a feedback path and not otherwise (reference decisions D4, D6 and D12).
/// </remarks>
[<RequireQualifiedAccess>]
type Step =
    | Constant of value: float32 * output: int
    | Ramp of ramp: Ramp * output: int
    | Noise of key: NoiseKey * output: int
    | Envelope of segments: EnvelopeSegment list * output: int
    | Gain of factor: float32 * source: int * output: int
    | RampedGain of ramp: Ramp * scratch: int * source: int * output: int
    | Multiply of first: int * second: int * output: int
    | Add of first: int * second: int * output: int
    | AmplitudeModulate of depth: float32 * carrier: int * modulator: int * output: int
    | Sine of pitch: Pitch * cell: int * output: int
    | Operator of pitch: Pitch * index: float32 * modulator: int * cell: int * output: int
    | Saw of pitch: Pitch * cell: int * output: int
    | Pulse of duty: Duty * pitch: Pitch * cell: int * output: int
    | Triangle of pitch: Pitch * cell: int * output: int
    | AdditiveWave of shape: AdditiveShape * rate: SampleRate * frequency: PartialFrequency * cell: int * output: int
    | DrivenSine of rate: SampleRate * frequency: int * cell: int * output: int
    | DrivenOperator of rate: SampleRate * index: float32 * modulator: int * frequency: int * cell: int * output: int
    | DrivenSaw of rate: SampleRate * frequency: int * cell: int * output: int
    | DrivenPulse of duty: Duty * rate: SampleRate * frequency: int * cell: int * output: int
    | DrivenTriangle of rate: SampleRate * frequency: int * cell: int * output: int
    | DrivenAdditiveWave of shape: AdditiveShape * rate: SampleRate * frequency: int * cell: int * output: int
    | Bank of bank: Bank * firstCell: int * firstScratch: int * secondScratch: int * output: int
    | Delay of ring: int * length: int * source: int * output: int
    | ModulatedDelay of rate: SampleRate * ring: int * range: DelayRange * driving: int * source: int * output: int
    | Biquad of coefficients: BiquadCoefficients * firstCell: int * source: int * output: int
    | OnePole of coefficient: OnePoleCoefficient * cell: int * source: int * output: int
    | StateVariable of rate: SampleRate * response: StateVariableOutput * damping: StateVariableDamping * firstCell: int * cutOffs: int * scratch: int * source: int * output: int
    | Shaper of curve: ShaperCurve * source: int * output: int
    | Quantiser of quantiser: Quantiser * source: int * output: int
    | Hold of period: HoldPeriod * firstCell: int * source: int * output: int
    | Pickup of setting: PickupSetting * capacity: int * firstCell: int * signal: int * pitch: int * output: int
    | ModalBank of bank: ModalBank * firstCell: int * source: int * output: int
    | StringLoop of setting: StringSetting * capacity: int * firstCell: int * excitation: int * pitch: int * output: int
    | BowedString of setting: BowedSetting * capacity: int * firstCell: int * velocity: int * grip: int * pitch: int * output: int
    | DecoupledFollower of settings: FollowerSettings * firstCell: int * source: int * output: int
    | BranchingFollower of settings: FollowerSettings * cell: int * source: int * output: int
    | GainCurve of curve: GainCurve * source: int * output: int
    | DecibelLevel of source: int * output: int
    | DecibelGain of source: int * output: int
    | SampleSource of clip: Clip * output: int
    | ParameterPort of port: int * output: int
    | Flow of plan: Fonia.Flow.Plan * output: int

/// <summary>
/// Whether a delay lies on a feedback path.
/// </summary>
/// <remarks>
/// A delay is on a feedback path when its source depends, through any chain of nodes, on the delay's own output (a delay
/// whose source is the delay itself included). The cut-off is applied to what such a delay writes and to nothing else
/// (ADR-0009 rule 3; decision D12 of the reference renders).
/// </remarks>
type DelayPath =
    | OnFeedbackPath
    | OffFeedbackPath

/// <summary>
/// The write of a delay line at the end of an inner block: which ring takes which slot, and whether the cut-off is applied.
/// </summary>
type DelayWrite =
    {
        /// The number of the delay line.
        Ring: int
        /// The slot that holds the values to write, whole for the inner block.
        Source: int
        /// Whether the delay is on a feedback path, so that what is written is cut.
        Path: DelayPath
    }

/// <summary>
/// A patch checked and laid out for rendering: the proof that it is valid. Nothing that renders checks again.
/// </summary>
/// <remarks>
/// Its representation is private and `compile` is its only maker. It is immutable.
/// </remarks>
type Plan =
    private
        {
            /// The sample rate of every conversion.
            Rate: SampleRate
            /// The number of samples to render.
            Length: int64<sample>
            /// The steps in the order they run, one for each node that renders.
            Steps: Step list
            /// The slot of each output of the patch, in the order of its output ports.
            Outputs: int list
            /// The number of slots of the workspace.
            Slots: int
            /// The length of each slot in samples: the inner block's cap.
            SlotLength: int
            /// The longest inner block, in samples.
            InnerBlockCap: int
            /// The initial value of each cell of the flat state.
            Cells: Phase list
            /// The length in samples of each delay line, by ring number.
            Rings: int list
            /// The budgets the patch was held to.
            Budgets: Budgets
            /// The write of each delay line, by ring number.
            DelayWrites: DelayWrite list
            /// The segments of each envelope step, in the order of the steps.
            EnvelopeSegments: EnvelopeSegment list list
            /// The parameter ports, in the canonical order: by name.
            Ports: PortSpec list
            /// The most nodes of the plan of any flow step: the slots of working storage the workspace lends for flows.
            FlowNodes: int
        }

module Plan =

    let largestInnerBlock = 128

    /// <summary>
    /// The write of the delay line a step makes, if it is a delay.
    /// </summary>
    /// <param name="paths">The path of each delay line, by ring number.</param>
    /// <param name="step">The step.</param>
    /// <returns>The ring, the source slot and the path of a delay, none for every other step.</returns>
    let private delayWriteOf paths step =
        match step with
        | Step.ModulatedDelay(_, ring, _, _, source, _) ->
            Some
                { Ring = ring
                  Source = source
                  Path = List.item ring paths }
        | Step.Biquad _
        | Step.StateVariable _
        | Step.OnePole _
        | Step.Shaper _
        | Step.Quantiser _
        | Step.Hold _
        | Step.StringLoop _
        | Step.BowedString _
        | Step.Pickup _
        | Step.ModalBank _
        | Step.DecoupledFollower _
        | Step.BranchingFollower _
        | Step.GainCurve _
        | Step.DecibelLevel _
        | Step.DecibelGain _ -> None
        | Step.Delay(ring, _, source, _) ->
            Some
                { Ring = ring
                  Source = source
                  Path = List.item ring paths }
        | Step.Constant _
        | Step.Ramp _
        | Step.Noise _
        | Step.SampleSource _
        | Step.ParameterPort _
        | Step.Flow _
        | Step.Envelope _
        | Step.Gain _
        | Step.RampedGain _
        | Step.Multiply _
        | Step.Add _
        | Step.AmplitudeModulate _
        | Step.Sine _
        | Step.Operator _
        | Step.Saw _
        | Step.Pulse _
        | Step.Triangle _
        | Step.AdditiveWave _
        | Step.DrivenSine _
        | Step.DrivenOperator _
        | Step.DrivenSaw _
        | Step.DrivenPulse _
        | Step.DrivenTriangle _
        | Step.DrivenAdditiveWave _
        | Step.Bank _ -> None

    /// <summary>
    /// The segments of the envelope a step makes, if it is an envelope.
    /// </summary>
    /// <param name="step">The step.</param>
    /// <returns>The segments of an envelope step, none for every other step.</returns>
    let private segmentsOf step =
        match step with
        | Step.ModulatedDelay _
        | Step.Biquad _
        | Step.StateVariable _
        | Step.OnePole _
        | Step.Shaper _
        | Step.Quantiser _
        | Step.Hold _
        | Step.StringLoop _
        | Step.BowedString _
        | Step.Pickup _
        | Step.ModalBank _
        | Step.DecoupledFollower _
        | Step.BranchingFollower _
        | Step.GainCurve _
        | Step.DecibelLevel _
        | Step.DecibelGain _ -> None
        | Step.Envelope(segments, _) -> Some segments
        | Step.Constant _
        | Step.Ramp _
        | Step.Noise _
        | Step.SampleSource _
        | Step.ParameterPort _
        | Step.Flow _
        | Step.Gain _
        | Step.RampedGain _
        | Step.Multiply _
        | Step.Add _
        | Step.AmplitudeModulate _
        | Step.Sine _
        | Step.Operator _
        | Step.Saw _
        | Step.Pulse _
        | Step.Triangle _
        | Step.AdditiveWave _
        | Step.DrivenSine _
        | Step.DrivenOperator _
        | Step.DrivenSaw _
        | Step.DrivenPulse _
        | Step.DrivenTriangle _
        | Step.DrivenAdditiveWave _
        | Step.Bank _
        | Step.Delay _ -> None

    /// <summary>
    /// The nodes of the plan of the flow a step evaluates, if it is a flow.
    /// </summary>
    /// <param name="step">The step.</param>
    /// <returns>The count of nodes of the flow's plan for a flow step, none for every other step.</returns>
    let private flowNodesOf step =
        match step with
        | Step.Flow(flow, _) -> Some(Fonia.Flow.Plan.nodeCount flow)
        | Step.ModulatedDelay _
        | Step.Biquad _
        | Step.StateVariable _
        | Step.OnePole _
        | Step.Shaper _
        | Step.Quantiser _
        | Step.Hold _
        | Step.StringLoop _
        | Step.BowedString _
        | Step.Pickup _
        | Step.ModalBank _
        | Step.DecoupledFollower _
        | Step.BranchingFollower _
        | Step.GainCurve _
        | Step.DecibelLevel _
        | Step.DecibelGain _
        | Step.Constant _
        | Step.Ramp _
        | Step.Noise _
        | Step.SampleSource _
        | Step.ParameterPort _
        | Step.Envelope _
        | Step.Gain _
        | Step.RampedGain _
        | Step.Multiply _
        | Step.Add _
        | Step.AmplitudeModulate _
        | Step.Sine _
        | Step.Operator _
        | Step.Saw _
        | Step.Pulse _
        | Step.Triangle _
        | Step.AdditiveWave _
        | Step.DrivenSine _
        | Step.DrivenOperator _
        | Step.DrivenSaw _
        | Step.DrivenPulse _
        | Step.DrivenTriangle _
        | Step.DrivenAdditiveWave _
        | Step.Bank _
        | Step.Delay _ -> None

    /// <summary>
    /// The only maker of a plan; used by `compile` after every check has passed.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="length">The number of samples to render.</param>
    /// <param name="steps">The steps.</param>
    /// <param name="outputs">The slots of the outputs.</param>
    /// <param name="slots">The number of slots.</param>
    /// <param name="cap">The inner block's cap.</param>
    /// <param name="cells">The initial cells of state.</param>
    /// <param name="rings">The lengths of the delay lines.</param>
    /// <param name="paths">Whether each delay line is on a feedback path, by ring number.</param>
    /// <param name="budgets">The budgets.</param>
    /// <param name="ports">The parameter ports in the canonical order.</param>
    /// <returns>The plan.</returns>
    let internal make rate length steps outputs slots cap cells rings paths budgets ports =
        { Rate = rate
          Length = length
          Steps = steps
          Outputs = outputs
          Slots = slots
          SlotLength = cap
          InnerBlockCap = cap
          Cells = cells
          Rings = rings
          Budgets = budgets
          DelayWrites = List.choose (delayWriteOf paths) steps
          EnvelopeSegments = List.choose segmentsOf steps
          Ports = ports
          FlowNodes = steps |> List.choose flowNodesOf |> List.fold max 0 }

    /// <summary>
    /// The steps of a plan.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The steps in the order they run.</returns>
    let steps plan = plan.Steps

    /// <summary>
    /// The slots of a plan's outputs.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The slot of each output port, in order.</returns>
    let outputs plan = plan.Outputs

    /// <summary>
    /// The number of slots of the workspace a plan needs.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The slot count.</returns>
    let slotCount plan = plan.Slots

    /// <summary>
    /// The length of each slot of the workspace.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The samples in a slot.</returns>
    let slotLength plan = plan.SlotLength

    /// <summary>
    /// The longest inner block a step may be asked for.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The shortest delay of the patch, or the largest inner block (`Plan.largestInnerBlock`, 128 samples) when it is shorter.</returns>
    /// <remarks>
    /// 128 samples is the block the spikes measured: a slot stays at half a kilobyte and a vector pass is long enough to pay; a longer block gains little and widens every slot.
    /// </remarks>
    let innerBlockCap plan = plan.InnerBlockCap

    /// <summary>
    /// The initial cells of the state.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The initial phase of each cell, by offset.</returns>
    let initialCells plan = plan.Cells

    /// <summary>
    /// The lengths of the delay lines.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The length in samples of each ring, by ring number.</returns>
    let rings plan = plan.Rings

    /// <summary>
    /// The sample rate of a plan.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The rate.</returns>
    let rate plan = plan.Rate

    /// <summary>
    /// The number of samples a plan renders.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The length; the first sample has the clock 0.</returns>
    let length plan = plan.Length

    /// <summary>
    /// The budgets a plan was held to.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The budgets of the specification it was made from.</returns>
    let budgets plan = plan.Budgets

    /// <summary>
    /// The writes of the delay lines, in the order of the ring numbers.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>For each delay line the slot written into it after every step of an inner block has run.</returns>
    let delayWrites plan = plan.DelayWrites

    /// <summary>
    /// The segments of each envelope step, in the order of the steps.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>One list of checked segments for each envelope step.</returns>
    let envelopeSegments plan = plan.EnvelopeSegments

    /// <summary>
    /// The parameter ports of a plan.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>One port for each distinct name of the patch's parameter nodes, in the canonical order: by name, compared as code units; a step reads its port by its position in this list.</returns>
    let ports plan = plan.Ports

    /// <summary>
    /// The most nodes the plan of any flow step has.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The count of slots of working storage a workspace lends for flows: zero for a plan with no flow step.</returns>
    let flowNodes plan = plan.FlowNodes
