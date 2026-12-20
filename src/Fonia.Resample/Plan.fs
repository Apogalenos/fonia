namespace Fonia.Resample

open System

/// <summary>
/// Why a plan cannot be made.
/// </summary>
type PlanFault =
    | RateNotPositive of rate: int
    | RatioTooLarge of ratio: int
    | QualityOutOfRange of beta: float

/// <summary>
/// The conversion of one rate to another, made once: the factors and the polyphase table of the filter.
/// </summary>
/// <remarks>
/// The representation is private and the one maker validates, so a plan always holds a table made for its factors.
/// </remarks>
[<NoEquality; NoComparison>]
type Plan =
    private
    | Identity
    | Polyphase of up: int * down: int * halfTaps: int * rows: float32 array

module Plan =

    let private largestRatio = 1024

    let private largestBeta = 30.0

    let private designMargin = 1.0

    /// <summary>
    /// The greatest common divisor of two positive whole numbers.
    /// </summary>
    /// <param name="first">The first number.</param>
    /// <param name="second">The second number, or zero.</param>
    /// <returns>The greatest common divisor.</returns>
    [<TailCall>]
    let rec private divisor first second =
        match second with
        | 0 -> first
        | _ -> divisor second (first % second)

    /// <summary>
    /// The value of the prototype filter at an offset of zero or more of the intermediate rate, before the sum is
    /// taken: the Kaiser window times the sine cardinal of the cut-off.
    /// </summary>
    /// <param name="quality">What the conversion promises.</param>
    /// <param name="ratio">The larger of the two factors.</param>
    /// <param name="halfLength">The half length H of the filter, in samples of the intermediate rate.</param>
    /// <param name="beta">The window parameter.</param>
    /// <param name="scale">The window at its centre, the Bessel function of order zero of beta.</param>
    /// <param name="offset">The offset m, from 0 to H - 1.</param>
    /// <returns>The window times sin(c pi m / (40 M)) / (pi m), with its limit at zero.</returns>
    /// <remarks>
    /// c is the cut-off in units of a fortieth of the lower Nyquist frequency: the pass-band edge in twentieths plus
    /// twenty, that is the middle of the transition band, 38 for the Standard setting.
    /// </remarks>
    let private unnormalised quality ratio halfLength beta scale offset =
        let cutOff = int64 (quality.PassBandTwentieths + 20)
        let unitsPerHalfTurn = 40L * int64 ratio
        let position = float offset / float halfLength
        let window = Series.besselZero (beta * sqrt (1.0 - position * position)) / scale

        let cardinal =
            match offset with
            | 0 -> float cutOff / float unitsPerHalfTurn
            | _ -> Series.sineOfUnits unitsPerHalfTurn (cutOff * int64 offset) / (3.14159265358979323846 * float offset)

        window * cardinal

    /// <summary>
    /// The polyphase table of a ratio: the prototype divided by its sum and multiplied by up, rounded once to float32,
    /// laid out by phase.
    /// </summary>
    /// <param name="quality">What the conversion promises.</param>
    /// <param name="up">The up factor.</param>
    /// <param name="down">The down factor.</param>
    /// <param name="beta">The window parameter.</param>
    /// <returns>The plan of the ratio.</returns>
    /// <remarks>
    /// The sum is taken in ascending order of the offset, the centre once and each side's terms together (twice), so
    /// that it is the same on every target. Row r holds, for i from 0 to 2T - 1, the coefficient at the offset
    /// r + (T - 1 - i) up, and zero where the offset reaches H or minus H.
    /// </remarks>
    let private polyphase quality up down beta =
        let ratio = max up down
        let halfTaps = (quality.HalfLengthPerRatio * ratio + up - 1) / up
        let halfLength = halfTaps * up
        let scale = Series.besselZero beta
        let values = Array.init halfLength (unnormalised quality ratio halfLength beta scale)
        let total = values[0] + 2.0 * Array.fold (+) 0.0 values[1..]
        let gain = float up / total
        let coefficients = values |> Array.map (fun value -> float32 (value * gain))
        let width = 2 * halfTaps

        let rows =
            Array.init (up * width) (fun index ->
                let offset = index / width + (halfTaps - 1 - index % width) * up

                match abs offset < halfLength with
                | true -> coefficients[abs offset]
                | false -> 0.0f)

        Polyphase(up, down, halfTaps, rows)

    /// <summary>
    /// Makes the plan that converts one rate to another.
    /// </summary>
    /// <param name="quality">What the conversion promises.</param>
    /// <param name="inRate">The rate of the input in hertz.</param>
    /// <param name="outRate">The rate of the output in hertz.</param>
    /// <returns>The plan, or why it cannot be made.</returns>
    /// <remarks>
    /// The window parameter is beta = 0.1102 (A + 1 - 8.7) (Kaiser, 1974) for the aim A of the quality, the float64
    /// product as written. The aim is what the conversion must measure; Kaiser's formula is an empirical fit, and at the
    /// aim 120 it gives 119.56 dB measured in float64 (the fit's own error, not the narrowing to float32), at 121 it gives
    /// 120.5 dB with the same half length. So the maker designs for the aim plus one decibel. That rule was measured for
    /// the one setting that exists (the Standard one, 79 M) and is not generalised: a later setting measures its own.
    /// Equal rates make the identity whatever the quality.
    /// </remarks>
    let make quality inRate outRate =
        let common = divisor (abs inRate) (abs outRate)
        let beta = 0.1102 * (quality.StopBandDecibels + designMargin - 8.7)

        match inRate, outRate with
        | rate, _ when rate <= 0 -> Error(RateNotPositive rate)
        | _, rate when rate <= 0 -> Error(RateNotPositive rate)
        | _ ->
            match outRate / common, inRate / common with
            | 1, 1 -> Ok Identity
            | up, down when max up down > largestRatio -> Error(RatioTooLarge(max up down))
            | _ when beta > largestBeta -> Error(QualityOutOfRange beta)
            | up, down -> Ok(polyphase quality up down beta)

    /// <summary>
    /// The factor by which the rate is raised before the filter, the output rate over the greatest common divisor.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The up factor.</returns>
    let upFactor plan =
        match plan with
        | Identity -> 1
        | Polyphase(up, _, _, _) -> up

    /// <summary>
    /// The factor by which the filtered stream is thinned, the input rate over the greatest common divisor.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The down factor.</returns>
    let downFactor plan =
        match plan with
        | Identity -> 1
        | Polyphase(_, down, _, _) -> down

    /// <summary>
    /// How many input samples ahead of an output sample the conversion has to see.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The latency in input samples; zero for the identity.</returns>
    let latency plan =
        match plan with
        | Identity -> 0
        | Polyphase(_, _, halfTaps, _) -> halfTaps

    /// <summary>
    /// The whole polyphase table, row after row.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The coefficients of phase 0, then of phase 1, and so on, 2T each; nothing for the identity.</returns>
    let table plan =
        match plan with
        | Identity -> ReadOnlyMemory.Empty
        | Polyphase(_, _, _, rows) -> ReadOnlyMemory rows

    /// <summary>
    /// One row of the polyphase table.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="phase">The phase, from 0 to one less than the up factor.</param>
    /// <returns>The coefficients applied to the inputs from c - T + 1 to c + T, or nothing for the identity or a phase out of range.</returns>
    let row plan phase =
        match plan with
        | Identity -> ValueNone
        | Polyphase(up, _, halfTaps, rows) when phase >= 0 && phase < up ->
            ValueSome(ReadOnlyMemory(rows, phase * 2 * halfTaps, 2 * halfTaps))
        | Polyphase _ -> ValueNone
