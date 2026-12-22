namespace Fonia.Patch

open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// What `compile` has decided for one node: where its sources, its output and its scratch blocks live, and where its state is.
/// </summary>
type Assignment =
    {
        /// The slot of each source, in the order of the node's sources.
        SourceSlots: int list
        /// The slot of the node's output.
        Output: int
        /// The slots of its scratch blocks.
        Scratch: int list
        /// The offset of its first cell of state.
        Cell: int
        /// The number of its delay line.
        Ring: int
        /// The number of its parameter port, in the plan's canonical order; zero for a node that is not one.
        Port: int
    }

module Build =

    /// <summary>
    /// The slot of the source at a position.
    /// </summary>
    /// <param name="position">The position among the node's sources.</param>
    /// <param name="assignment">The assignment.</param>
    /// <returns>The slot.</returns>
    /// <remarks>Total on every table `compile` lets through: the table check has refused any node whose sources differ in number from its primitive's arity.</remarks>
    let private source position assignment = List.item position assignment.SourceSlots

    /// <summary>
    /// Makes the ramp of a line.
    /// </summary>
    /// <param name="rate">The sample rate the two times are converted at (rule R5).</param>
    /// <param name="index">The node.</param>
    /// <param name="place">The place that holds the line.</param>
    /// <param name="line">The line.</param>
    /// <returns>The ramp, or the refusal of each time that cannot be converted, or the maker's refusal.</returns>
    let private rampOf rate index place line =
        match line with
        | { Line.StartTime = first
            StartValue = Real64.Real64 startValue
            EndTime = last
            EndValue = Real64.Real64 endValue } ->
            match Times.clock rate first, Times.clock rate last with
            | Ok started, Ok finished ->
                Ramp.create started startValue finished endValue
                |> Result.mapError (fun fault -> [ RampRefused(index, place, fault) ])
            | Error startFault, Ok _ -> Error [ LineTimeRefused(index, place, AtStart, startFault) ]
            | Ok _, Error endFault -> Error [ LineTimeRefused(index, place, AtEnd, endFault) ]
            | Error startFault, Error endFault ->
                Error [ LineTimeRefused(index, place, AtStart, startFault); LineTimeRefused(index, place, AtEnd, endFault) ]

    /// <summary>
    /// Makes the maker of an oscillator's step from its tuning: the step with a held or gliding pitch, or the step whose pitch is a signal.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="index">The node.</param>
    /// <param name="tuning">The tuning.</param>
    /// <param name="played">The maker of the step from a held or a gliding pitch.</param>
    /// <param name="driven">The maker of the step whose pitch is the signal of the node's last source.</param>
    /// <returns>The maker for the tuning, or the refusal of the ramp of a sweep.</returns>
    let private oscillatorOf rate index tuning played driven =
        match tuning with
        | Tuning.Steady(Real64.Real64 hertz) -> Ok(played (Pitch.held rate (hertz * 1.0<hertz>)))
        | Tuning.Sweeping line -> rampOf rate index Whole line |> Result.map (fun ramp -> played (Pitch.gliding rate ramp))
        | Tuning.Driven -> Ok driven

    /// <summary>
    /// Makes one partial of a bank.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="index">The node.</param>
    /// <param name="position">The partial's position.</param>
    /// <param name="spec">The specification.</param>
    /// <returns>The partial, or every refusal of its two ramps.</returns>
    let private partialOf rate index (position, spec) =
        let place = InPartial position

        let frequency =
            match spec.Tuning with
            | Tuning.Steady(Real64.Real64 hertz) -> Ok(PartialFrequency.Steady(hertz * 1.0<hertz>))
            | Tuning.Sweeping line -> rampOf rate index place line |> Result.map PartialFrequency.Sweeping
            | Tuning.Driven -> Error [ DrivenPartialRefused(index, position) ]

        let level =
            match spec.Loudness with
            | Loudness.Constant(Real32.Real32 value) -> Ok(PartialLevel.Constant value)
            | Loudness.Moving line -> rampOf rate index place line |> Result.map PartialLevel.Moving

        Validated.map2
            (fun moving loud ->
                { Frequency = moving
                  Level = loud
                  StartPhase = Phase.ofSteps spec.StartSteps })
            frequency
            level

    /// <summary>
    /// The segments of an envelope in samples, or the faults of the segments that cannot be made.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="index">The node.</param>
    /// <param name="segments">The segments in seconds.</param>
    /// <returns>The segments in samples, or one fault for each time that cannot be converted and for each exponential segment whose end value leaves the single-precision range.</returns>
    let private envelopeOf rate index segments =
        segments
        |> List.indexed
        |> Validated.traverse (fun (position, timed) ->
            match Times.segment rate timed with
            | Error found ->
                Error(found |> List.map (fun (which, fault) -> SegmentTimeRefused(index, position, which, fault)))
            | Ok segment ->
                match segment.Movement with
                | Movement.Straight _ -> Ok segment
                | Movement.Exponential(Real64.Real64 startValue, Real64.Real64 octaves) ->
                    match Envelope.exponential segment.StartSample startValue segment.EndSample octaves with
                    | Ok _ -> Ok segment
                    | Error fault -> Error [ EnvelopeSegmentRefused(index, position, fault) ])

    /// <summary>
    /// Makes the two smoothings of a level follower from its two times.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="index">The node.</param>
    /// <param name="attack">The attack time in seconds.</param>
    /// <param name="release">The release time in seconds.</param>
    /// <returns>The settings, or every refused time, attack first.</returns>
    let private followerSettings rate index attack release =
        let attackConstant =
            TimeConstant.create attack
            |> Result.mapError (fun fault -> [ TimeConstantRefused(index, AttackTime, fault) ])

        let releaseConstant =
            TimeConstant.create release
            |> Result.mapError (fun fault -> [ TimeConstantRefused(index, ReleaseTime, fault) ])

        Validated.map2
            (fun attackSmoothing releaseSmoothing ->
                { FollowerAttack = Smoothing.create rate attackSmoothing
                  FollowerRelease = Smoothing.create rate releaseSmoothing })
            attackConstant
            releaseConstant

    /// <summary>
    /// Makes the curve of a gain curve from its threshold, ratio and knee.
    /// </summary>
    /// <param name="index">The node.</param>
    /// <param name="threshold">The threshold in decibels.</param>
    /// <param name="ratio">The ratio setting.</param>
    /// <param name="knee">The knee width in decibels.</param>
    /// <returns>The curve, or every refused parameter, in the order threshold, ratio, knee.</returns>
    let private gainCurveOf index threshold ratio knee =
        let madeThreshold =
            Threshold.create threshold
            |> Result.mapError (fun fault -> [ ThresholdRefused(index, fault) ])

        let madeRatio =
            match ratio with
            | RatioSetting.Limiting -> Ok Limiting
            | RatioSetting.Finite(Real32.Real32 value) ->
                Ratio.create value
                |> Result.mapError (fun fault -> [ RatioRefused(index, fault) ])
                |> Result.map Finite

        let madeKnee =
            KneeWidth.create knee
            |> Result.mapError (fun fault -> [ KneeRefused(index, fault) ])

        Validated.map3 GainCurve.make madeThreshold madeRatio madeKnee

    /// <summary>
    /// The value a flow that is static has at every sample, as the float32 the evaluation gives.
    /// </summary>
    /// <param name="flowPlan">The plan of a flow that `compile` of the flow classes as static.</param>
    /// <returns>The value at the flow's first sample, which is its value at every sample.</returns>
    /// <remarks>
    /// The evaluation is the flow's own, run once on one sample into a block made here, so the number is exactly what the moving form would write.
    /// </remarks>
    let private staticValue flowPlan =
        let block = Array.zeroCreate 1
        Fonia.Flow.Evaluation.fill flowPlan (Fonia.Flow.Evaluation.scratch flowPlan 1) 0L 0L 0 1 block
        Array.item 0 block

    /// <summary>
    /// The maker of the step of a flow from its plan: the constant step of its number when the flow is static, the evaluation of the plan otherwise.
    /// </summary>
    /// <param name="flowPlan">The plan of the flow.</param>
    /// <returns>The maker of the step from an assignment.</returns>
    /// <remarks>
    /// A flow that is static on each leg takes the evaluation, like a moving one: the moving form throughout is right in bits and costs one evaluation of the plan for each inner block.
    /// </remarks>
    let private flowStepOf flowPlan =
        match Fonia.Flow.Plan.flowClass flowPlan with
        | Fonia.Flow.FlowClass.Static ->
            let value = staticValue flowPlan
            fun a -> Step.Constant(value, a.Output)
        | Fonia.Flow.FlowClass.StaticByLeg
        | Fonia.Flow.FlowClass.Moving -> fun a -> Step.Flow(flowPlan, a.Output)

    /// <summary>
    /// The step of a node, as a function of the assignment, once the node's parameters have passed.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="index">The node.</param>
    /// <param name="prim">The primitive.</param>
    /// <returns>The maker of the step, none for an input, which a patch that is rendered has none of; or every refusal of a maker.</returns>
    let private make rate index prim =
        let always build = Ok(Some build)

        match prim with
        | Prim.ModulatedDelay(_, least, greatest) ->
            match Times.range rate least greatest with
            | Error fault -> Error [ RangeTimeRefused(index, fault) ]
            | Ok(first, second) ->
                DelayRange.create first second
                |> Result.mapError (fun fault -> [ DelayRangeRefused(index, fault) ])
                |> Result.map (fun range ->
                    Some(fun a -> Step.ModulatedDelay(rate, a.Ring, range, source 1 a, source 0 a, a.Output)))
        | Prim.SampleSource clip ->
            match rate with
            | SampleRate.Hertz rendered when Clip.rate clip = rendered ->
                always (fun a -> Step.SampleSource(clip, a.Output))
            | SampleRate.Hertz rendered -> Error [ ClipRateRefused(index, Clip.rate clip, rendered) ]
        | Prim.Biquad(_, response) ->
            BiquadCoefficients.make rate (BiquadResponse.toKind response)
            |> Result.mapError (fun faults -> [ BiquadRefused(index, faults) ])
            |> Result.map (fun coefficients -> Some(fun a -> Step.Biquad(coefficients, a.Cell, source 0 a, a.Output)))
        | Prim.OnePole(_, Real32.Real32 hertz) ->
            OnePole.ofHertz rate hertz
            |> Result.mapError (fun fault -> [ PoleRefused(index, fault) ])
            |> Result.map (fun coefficient -> Some(fun a -> Step.OnePole(coefficient, a.Cell, source 0 a, a.Output)))
        | Prim.StateVariableFilter(_, output, Real64.Real64 quality) ->
            StateVariableDamping.create quality
            |> Result.mapError (fun faults -> [ StateVariableRefused(index, faults) ])
            |> Result.map (fun damping ->
                Some(fun a -> Step.StateVariable(rate, output, damping, a.Cell, source 1 a, List.item 0 a.Scratch, source 0 a, a.Output)))
        | Prim.Shaper curve -> always (fun a -> Step.Shaper(curve, source 0 a, a.Output))
        | Prim.Quantiser bits ->
            BitDepth.create bits
            |> Result.mapError (fun fault -> [ BitDepthRefused(index, fault) ])
            |> Result.map (fun depth -> Some(fun a -> Step.Quantiser(Quantiser.ofBitDepth depth, source 0 a, a.Output)))
        | Prim.Hold(_, period) ->
            match Times.count rate period with
            | Error(CountTime fault) -> Error [ HoldTimeRefused(index, fault) ]
            | Error(CountBelowOne seconds) ->
                let (SampleRate.Hertz hertz) = rate
                Error [ HoldTooShort(index, hertz, seconds) ]
            | Ok samples ->
                HoldPeriod.create samples
                |> Result.mapError (fun fault -> [ HoldPeriodRefused(index, fault) ])
                |> Result.map (fun held -> Some(fun a -> Step.Hold(held, a.Cell, source 0 a, a.Output)))
        | Prim.StringLoop(_, read, Real32.Real32 loss, Real32.Real32 decay, Real32.Real32 lowest) ->
            let (SampleRate.Hertz hertz) = rate

            StringLoop.setting (float32 hertz) read loss decay lowest
            |> Result.mapError (fun faults -> [ StringRefused(index, faults) ])
            |> Result.map (fun (setting, capacity) ->
                Some(fun a -> Step.StringLoop(setting, capacity, a.Cell, source 0 a, source 1 a, a.Output)))
        | Prim.ShapedString(_, read, Real32.Real32 loss, Real32.Real32 decay, Real32.Real32 lowest, Real32.Real32 drive) ->
            let (SampleRate.Hertz hertz) = rate

            StringLoop.shapedSetting (float32 hertz) read loss decay lowest drive
            |> Result.mapError (fun faults -> [ StringRefused(index, faults) ])
            |> Result.map (fun (setting, capacity) ->
                Some(fun a -> Step.StringLoop(setting, capacity, a.Cell, source 0 a, source 1 a, a.Output)))
        | Prim.BowedString(_,
                           read,
                           Real32.Real32 loss,
                           Real32.Real32 decay,
                           Real32.Real32 lowest,
                           Real32.Real32 place,
                           Real32.Real32 contrast,
                           Real32.Real32 slip) ->
            let (SampleRate.Hertz hertz) = rate

            BowedString.setting (float32 hertz) read loss decay lowest place contrast slip
            |> Result.mapError (fun faults -> [ StringRefused(index, faults) ])
            |> Result.map (fun (setting, capacity) ->
                Some(fun a -> Step.BowedString(setting, capacity, a.Cell, source 0 a, source 1 a, source 2 a, a.Output)))
        | Prim.Pickup(_, read, Real32.Real32 position, response, Real32.Real32 lowest) ->
            let (SampleRate.Hertz hertz) = rate

            Pickup.setting (float32 hertz) read position response lowest
            |> Result.mapError (fun faults -> [ PickupRefused(index, faults) ])
            |> Result.map (fun (setting, capacity) ->
                Some(fun a -> Step.Pickup(setting, capacity, a.Cell, source 0 a, source 1 a, a.Output)))
        | Prim.ModalBank(_, modes) ->
            let (SampleRate.Hertz hertz) = rate

            modes
            |> List.map (fun each ->
                let (Real32.Real32 frequency) = each.ModeFrequency
                let (Real32.Real32 decay) = each.ModeDecaySeconds
                let (Real32.Real32 gain) = each.ModeGain

                { ResonanceFrequency = frequency
                  ResonanceDecaySeconds = decay
                  ResonanceGain = gain })
            |> ModalBank.create (float32 hertz)
            |> Result.mapError (fun faults -> [ ModalRefused(index, faults) ])
            |> Result.map (fun bank -> Some(fun a -> Step.ModalBank(bank, a.Cell, source 0 a, a.Output)))
        | Prim.LevelFollower(_, form, Real32.Real32 attack, Real32.Real32 release) ->
            followerSettings rate index attack release
            |> Result.map (fun settings ->
                match form with
                | FollowerForm.Decoupled ->
                    Some(fun a -> Step.DecoupledFollower(settings, a.Cell, source 0 a, a.Output))
                | FollowerForm.Branching ->
                    Some(fun a -> Step.BranchingFollower(settings, a.Cell, source 0 a, a.Output)))
        | Prim.GainCurve(Real32.Real32 threshold, ratio, Real32.Real32 knee) ->
            gainCurveOf index threshold ratio knee
            |> Result.map (fun curve -> Some(fun a -> Step.GainCurve(curve, source 0 a, a.Output)))
        | Prim.DecibelLevel -> always (fun a -> Step.DecibelLevel(source 0 a, a.Output))
        | Prim.DecibelGain -> always (fun a -> Step.DecibelGain(source 0 a, a.Output))
        | Prim.Input _ -> Ok None
        | Prim.ParameterPort _ -> always (fun a -> Step.ParameterPort(a.Port, a.Output))
        | Prim.Flow expression ->
            Fonia.Flow.Plan.compile rate expression
            |> Result.mapError (fun fault -> [ FlowPlanRefused(index, fault) ])
            |> Result.map (fun flowPlan -> Some(flowStepOf flowPlan))
        | Prim.Constant(Real32.Real32 value) -> always (fun a -> Step.Constant(value, a.Output))
        | Prim.Ramp line ->
            rampOf rate index Whole line
            |> Result.map (fun ramp -> Some(fun a -> Step.Ramp(ramp, a.Output)))
        | Prim.Noise key -> always (fun a -> Step.Noise(key, a.Output))
        | Prim.Envelope segments ->
            envelopeOf rate index segments
            |> Result.map (fun converted -> Some(fun a -> Step.Envelope(converted, a.Output)))
        | Prim.Gain(Real32.Real32 factor) -> always (fun a -> Step.Gain(factor, source 0 a, a.Output))
        | Prim.RampedGain line ->
            rampOf rate index Whole line
            |> Result.map (fun ramp -> Some(fun a -> Step.RampedGain(ramp, List.item 0 a.Scratch, source 0 a, a.Output)))
        | Prim.Multiply -> always (fun a -> Step.Multiply(source 0 a, source 1 a, a.Output))
        | Prim.Add -> always (fun a -> Step.Add(source 0 a, source 1 a, a.Output))
        | Prim.AmplitudeModulate(Real32.Real32 depth) ->
            always (fun a -> Step.AmplitudeModulate(depth, source 0 a, source 1 a, a.Output))
        | Prim.Sine(_, tuning) ->
            oscillatorOf
                rate
                index
                tuning
                (fun pitch a -> Step.Sine(pitch, a.Cell, a.Output))
                (fun a -> Step.DrivenSine(rate, source 0 a, a.Cell, a.Output))
            |> Result.map Some
        | Prim.Operator(_, tuning, Real32.Real32 modulation) ->
            oscillatorOf
                rate
                index
                tuning
                (fun pitch a -> Step.Operator(pitch, modulation, source 0 a, a.Cell, a.Output))
                (fun a -> Step.DrivenOperator(rate, modulation, source 0 a, source 1 a, a.Cell, a.Output))
            |> Result.map Some
        | Prim.Saw(_, tuning) ->
            oscillatorOf
                rate
                index
                tuning
                (fun pitch a -> Step.Saw(pitch, a.Cell, a.Output))
                (fun a -> Step.DrivenSaw(rate, source 0 a, a.Cell, a.Output))
            |> Result.map Some
        | Prim.Pulse(_, steps, tuning) ->
            let duty =
                Duty.ofThreshold steps
                |> Result.mapError (fun fault -> [ DutyRefused(index, fault) ])

            let maker =
                oscillatorOf
                    rate
                    index
                    tuning
                    (fun pitch made a -> Step.Pulse(made, pitch, a.Cell, a.Output))
                    (fun made a -> Step.DrivenPulse(made, rate, source 0 a, a.Cell, a.Output))

            Validated.map2 (fun made each -> Some(each made)) duty maker
        | Prim.Triangle(_, tuning) ->
            oscillatorOf
                rate
                index
                tuning
                (fun pitch a -> Step.Triangle(pitch, a.Cell, a.Output))
                (fun a -> Step.DrivenTriangle(rate, source 0 a, a.Cell, a.Output))
            |> Result.map Some
        | Prim.AdditiveWave(_, shape, tuning) ->
            let duty =
                match shape with
                | AdditiveShape.AdditivePulse steps ->
                    Duty.ofThreshold steps
                    |> Result.mapError (fun fault -> [ DutyRefused(index, fault) ])
                    |> Result.map ignore
                | AdditiveShape.AdditiveSaw
                | AdditiveShape.AdditiveTriangle -> Ok()

            let maker =
                match tuning with
                | Tuning.Steady(Real64.Real64 hertz) ->
                    Ok(fun a -> Step.AdditiveWave(shape, rate, PartialFrequency.Steady(hertz * 1.0<hertz>), a.Cell, a.Output))
                | Tuning.Sweeping line ->
                    rampOf rate index Whole line
                    |> Result.map (fun ramp -> fun a -> Step.AdditiveWave(shape, rate, PartialFrequency.Sweeping ramp, a.Cell, a.Output))
                | Tuning.Driven ->
                    Ok(fun a -> Step.DrivenAdditiveWave(shape, rate, source 0 a, a.Cell, a.Output))

            Validated.map2 (fun () made -> Some made) duty maker
        | Prim.Bank(_, partials) ->
            partials
            |> List.indexed
            |> Validated.traverse (partialOf rate index)
            |> Result.map (fun made ->
                Some(fun a ->
                    Step.Bank(
                        { Rate = rate; Partials = made },
                        a.Cell,
                        List.item 0 a.Scratch,
                        List.item 1 a.Scratch,
                        a.Output
                    )))
        | Prim.Delay(_, seconds) ->
            match Times.count rate seconds with
            | Error(CountTime fault) -> Error [ DelayTimeRefused(index, fault) ]
            | Error(CountBelowOne tooShort) ->
                let (SampleRate.Hertz hertz) = rate
                Error [ DelayTooShort(index, hertz, tooShort) ]
            | Ok requested ->
                DelayLength.create requested
                |> Result.mapError (fun fault -> [ DelayLengthRefused(index, fault) ])
                |> Result.map (fun (DelayLength.DelayLength samples) ->
                    Some(fun a -> Step.Delay(a.Ring, samples, source 0 a, a.Output)))

    /// <summary>
    /// Checks a node and makes its step's maker.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="index">The node's index in the table.</param>
    /// <param name="prim">The node's primitive.</param>
    /// <returns>The maker of the step from an assignment, none for an input; or every fault of the node.</returns>
    let node rate index prim =
        match Validation.node rate index prim with
        | [] -> make rate index prim
        | found -> Error found
