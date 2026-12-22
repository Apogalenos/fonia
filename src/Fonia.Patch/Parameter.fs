namespace Fonia.Patch

open System
open Fonia.Primitives

/// <summary>
/// The unit a parameter is measured in.
/// </summary>
/// <remarks>
/// Units of measure live at this edge (ADR-0001 rule 17): the specification says which unit a number is in and the
/// kernels receive numbers with the unit erased.
/// </remarks>
type ParameterUnit =
    | Hertz
    | LinearGain
    | Unitless
    | ModulationRatio
    | TurnsPerUnit
    | Octaves
    | PhaseSteps

/// <summary>
/// Which part of a primitive a parameter belongs to.
/// </summary>
type Place =
    | Whole
    | InPartial of partial: int
    | InSegment of segment: int

/// <summary>
/// Why the clocks of a line are refused.
/// </summary>
type LineClockFault =
    | ClockTimeRefused of which: TimePoint * fault: TimeFault
    | ClockRampRefused of fault: RampError

/// <summary>
/// One parameter of a primitive: what it is for and where in the primitive it stands.
/// </summary>
type ParameterField =
    {
        /// What the number is for.
        Role: Role
        /// The partial or the segment that holds it, or the whole primitive.
        Place: Place
    }

/// <summary>
/// The closed interval a parameter must lie in.
/// </summary>
type Interval =
    {
        /// The least value allowed.
        Lowest: float
        /// The greatest value allowed.
        Highest: float
    }

/// <summary>
/// Where a parameter is stored once a patch is compiled.
/// </summary>
type Storage =
    | InStep
    | InitialState

/// <summary>
/// What a parameter of a role must satisfy: its unit, its range and where it is stored (ADR-0001 rule 7).
/// </summary>
type ParameterSpecification =
    {
        /// What the number is for.
        Role: Role
        /// The unit it is measured in.
        Unit: ParameterUnit
        /// The interval it must lie in.
        Range: Interval
        /// Where it is kept in the plan.
        Storage: Storage
    }

/// <summary>
/// How a value fails its specification.
/// </summary>
type Violation =
    | NotANumber
    | BelowLowest of lowest: float
    | AboveHighest of highest: float

/// <summary>
/// A parameter refused: which one, what it was and which bound it broke.
/// </summary>
type ParameterError =
    {
        /// The parameter.
        Parameter: ParameterField
        /// The value found.
        Found: float
        /// The bound it broke.
        Violation: Violation
    }

/// <summary>
/// A parameter with the value a patch holds for it.
/// </summary>
type Reading =
    {
        /// The parameter.
        Field: ParameterField
        /// The value, as a double whatever its precision in the patch.
        Value: float
    }

module Parameter =

    /// <summary>
    /// The field of a role in the whole of a primitive.
    /// </summary>
    /// <param name="role">The role.</param>
    /// <returns>The field.</returns>
    let whole role = { ParameterField.Role = role; Place = Whole }

    /// <summary>
    /// The specification of a role at a sample rate.
    /// </summary>
    /// <param name="rate">The sample rate, which bounds every frequency to half of it in magnitude.</param>
    /// <param name="role">The role.</param>
    /// <returns>The unit, the range and the storage of the role.</returns>
    let specification rate role =
        let finiteSingle =
            { Lowest = -(float Single.MaxValue)
              Highest = float Single.MaxValue }

        let finiteDouble =
            { Lowest = -Double.MaxValue
              Highest = Double.MaxValue }

        let nyquist =
            match rate with
            | SampleRate.Hertz hertz -> float hertz / 2.0

        let audible =
            { Lowest = -nyquist
              Highest = nyquist }

        let make unit range storage =
            { Role = role
              Unit = unit
              Range = range
              Storage = storage }

        match role with
        | Level
        | Factor
        | LevelFrom
        | LevelTo -> make LinearGain finiteSingle InStep
        | Depth -> make ModulationRatio finiteSingle InStep
        | ModulationIndex -> make TurnsPerUnit finiteSingle InStep
        | Frequency
        | FrequencyFrom
        | FrequencyTo -> make Hertz audible InStep
        | ValueFrom
        | ValueTo -> make Unitless finiteDouble InStep
        | AudioInput -> make Unitless finiteSingle InStep
        | OctaveSpan ->
            make
                Octaves
                { Lowest = -Envelope.octaveLimit
                  Highest = Envelope.octaveLimit }
                InStep
        | StartSteps ->
            make
                PhaseSteps
                { Lowest = 0.0
                  Highest = float UInt32.MaxValue }
                InitialState

    /// <summary>
    /// The one maker of a checked parameter value.
    /// </summary>
    /// <param name="specification">What the value must satisfy.</param>
    /// <param name="field">Which parameter it is, for the error.</param>
    /// <param name="value">The value.</param>
    /// <returns>The value, or the bound it broke with the field and the value.</returns>
    let check specification field value =
        let refuse violation =
            Error
                { Parameter = field
                  Found = value
                  Violation = violation }

        match Double.IsNaN value, value < specification.Range.Lowest, value > specification.Range.Highest with
        | true, _, _ -> refuse NotANumber
        | false, true, _ -> refuse (BelowLowest specification.Range.Lowest)
        | false, false, true -> refuse (AboveHighest specification.Range.Highest)
        | false, false, false -> Ok value

    /// <summary>
    /// The faults of a list of readings.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="readings">The parameters and their values.</param>
    /// <returns>One error for each reading outside its specification, in order.</returns>
    let errors rate readings =
        readings
        |> List.collect (fun reading ->
            match check (specification rate reading.Field.Role) reading.Field reading.Value with
            | Ok _ -> []
            | Error found -> [ found ])

    /// <summary>
    /// The faults of the clocks of a line, apart from its values.
    /// </summary>
    /// <param name="rate">The sample rate the two times are converted at (rule R5).</param>
    /// <param name="line">The line.</param>
    /// <returns>The fault of each end that cannot be converted, the start first; when both convert, the first fault of the start before the clock and the end before the start; none for a line whose clocks fit.</returns>
    let lineClocks rate line =
        match line with
        | { Line.StartTime = first; EndTime = last } ->
            match Times.clock rate first, Times.clock rate last with
            | Ok started, Ok finished ->
                match Ramp.create started 0.0 finished 0.0 with
                | Ok _ -> []
                | Error found -> [ ClockRampRefused found ]
            | Error startFault, Ok _ -> [ ClockTimeRefused(AtStart, startFault) ]
            | Ok _, Error endFault -> [ ClockTimeRefused(AtEnd, endFault) ]
            | Error startFault, Error endFault -> [ ClockTimeRefused(AtStart, startFault); ClockTimeRefused(AtEnd, endFault) ]

    /// <summary>
    /// The readings of the two ends of a line.
    /// </summary>
    /// <param name="place">The place that holds the line.</param>
    /// <param name="from">The role of the value at the start.</param>
    /// <param name="until">The role of the value at the end.</param>
    /// <param name="line">The line.</param>
    /// <returns>The two readings.</returns>
    let lineReadings place from until line =
        match line with
        | { Line.StartValue = Real64.Real64 startValue
            EndValue = Real64.Real64 endValue } ->
            [ { Field = { Role = from; Place = place }
                Value = startValue }
              { Field = { Role = until; Place = place }
                Value = endValue } ]

    /// <summary>
    /// The readings of a tuning.
    /// </summary>
    /// <param name="place">The place that holds the tuning.</param>
    /// <param name="tuning">The tuning.</param>
    /// <returns>One reading for a steady frequency, two for a sweep, none for a driven one: its frequency is a signal and is held to the range by the engine.</returns>
    let tuningReadings place tuning =
        match tuning with
        | Tuning.Steady(Real64.Real64 hertz) -> [ { Field = { Role = Frequency; Place = place }; Value = hertz } ]
        | Tuning.Sweeping line -> lineReadings place FrequencyFrom FrequencyTo line
        | Tuning.Driven -> []

    /// <summary>
    /// The readings of a loudness.
    /// </summary>
    /// <param name="place">The place that holds the loudness.</param>
    /// <param name="loudness">The loudness.</param>
    /// <returns>One reading for a constant level, two for a moving one.</returns>
    let loudnessReadings place loudness =
        match loudness with
        | Loudness.Constant(Real32.Real32 level) -> [ { Field = { Role = Level; Place = place }; Value = float level } ]
        | Loudness.Moving line -> lineReadings place LevelFrom LevelTo line

    /// <summary>
    /// The readings of one partial of a bank.
    /// </summary>
    /// <param name="position">The partial's position in the bank.</param>
    /// <param name="partial">The partial.</param>
    /// <returns>Its frequency, its level and its start phase.</returns>
    let partialReadings position partial =
        let place = InPartial position

        tuningReadings place partial.Tuning
        @ loudnessReadings place partial.Loudness
        @ [ { Field = { Role = StartSteps; Place = place }
              Value = float partial.StartSteps } ]

    /// <summary>
    /// The readings of one segment of an envelope.
    /// </summary>
    /// <param name="position">The segment's position in the envelope.</param>
    /// <param name="segment">The segment.</param>
    /// <returns>Its start value and its end value or its octaves.</returns>
    let segmentReadings position segment =
        let place = InSegment position

        match segment with
        | { TimedSegment.Movement = Movement.Straight(Real64.Real64 startValue, Real64.Real64 endValue) } ->
            [ { Field = { Role = LevelFrom; Place = place }
                Value = startValue }
              { Field = { Role = LevelTo; Place = place }
                Value = endValue } ]
        | { TimedSegment.Movement = Movement.Exponential(Real64.Real64 startValue, Real64.Real64 octaves) } ->
            [ { Field = { Role = LevelFrom; Place = place }
                Value = startValue }
              { Field = { Role = OctaveSpan; Place = place }
                Value = octaves } ]

    /// <summary>
    /// Every parameter of a primitive with the value the patch holds.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The readings, in the order the primitive lists its parameters; a delay's length is checked by its type.</returns>
    let readings prim =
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
        | Prim.DecibelGain -> []
        | Prim.Input _
        | Prim.Flow _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Multiply
        | Prim.Add
        | Prim.Delay _ -> []
        | Prim.ParameterPort(_, role, Real32.Real32 value) -> [ { Field = whole role; Value = float value } ]
        | Prim.Constant(Real32.Real32 value) -> [ { Field = whole Level; Value = float value } ]
        | Prim.Ramp line -> lineReadings Whole ValueFrom ValueTo line
        | Prim.Envelope segments -> segments |> List.indexed |> List.collect (fun (position, segment) -> segmentReadings position segment)
        | Prim.Gain(Real32.Real32 factor) -> [ { Field = whole Factor; Value = float factor } ]
        | Prim.RampedGain line -> lineReadings Whole LevelFrom LevelTo line
        | Prim.AmplitudeModulate(Real32.Real32 depth) -> [ { Field = whole Depth; Value = float depth } ]
        | Prim.Sine(_, tuning)
        | Prim.Saw(_, tuning)
        | Prim.Triangle(_, tuning)
        | Prim.Pulse(_, _, tuning)
        | Prim.AdditiveWave(_, _, tuning) -> tuningReadings Whole tuning
        | Prim.Operator(_, tuning, Real32.Real32 index) ->
            tuningReadings Whole tuning @ [ { Field = whole ModulationIndex; Value = float index } ]
        | Prim.Bank(_, partials) -> partials |> List.indexed |> List.collect (fun (position, partial) -> partialReadings position partial)

    /// <summary>
    /// Every line a primitive holds, with the place that holds it.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The lines of a ramp, a ramped gain, a sweeping tuning and a moving loudness, in the order of the readings.</returns>
    let lines prim =
        let ofTuning place tuning =
            match tuning with
            | Tuning.Steady _
            | Tuning.Driven -> []
            | Tuning.Sweeping line -> [ place, line ]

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
        | Prim.DecibelGain -> []
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.Multiply
        | Prim.Add
        | Prim.AmplitudeModulate _
        | Prim.Delay _ -> []
        | Prim.Ramp line
        | Prim.RampedGain line -> [ Whole, line ]
        | Prim.Sine(_, tuning)
        | Prim.Saw(_, tuning)
        | Prim.Triangle(_, tuning)
        | Prim.Pulse(_, _, tuning)
        | Prim.AdditiveWave(_, _, tuning)
        | Prim.Operator(_, tuning, _) -> ofTuning Whole tuning
        | Prim.Bank(_, partials) ->
            partials
            |> List.indexed
            |> List.collect (fun (position, partial) ->
                let place = InPartial position

                let moving =
                    match partial.Loudness with
                    | Loudness.Constant _ -> []
                    | Loudness.Moving line -> [ place, line ]

                ofTuning place partial.Tuning @ moving)
