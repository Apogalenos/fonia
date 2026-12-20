namespace Fonia

open System
open Fonia.Music

/// <summary>
/// Where a move starts: from where the parameter is now, or from a value the user states.
/// </summary>
[<RequireQualifiedAccess>]
type Beginning<[<Measure>] 'u> =
    | Now
    | From of float<'u>

/// <summary>
/// A move being specified, one property a step: where it ends, where it starts, how long it lasts and the shape of its ease. It is not yet a flow, because a length may be missing or may be in beats.
/// </summary>
/// <remarks>
/// Defaults: a move made by `Flow.towards` starts from where the parameter is now, has no length and is linear. A move with no length is refused when it is completed, with `FlowFault.DurationMissing`: a jump is `Steer.set`. A step that is given twice replaces the first (`Flow.lasting` after `Flow.lastingBeats` leaves the length in seconds). A length in beats stays in beats until `Flow.completeAt` is given a tempo.
/// </remarks>
type Movement<[<Measure>] 'u> =
    {
        /// The value the move ends at, which is then kept.
        Aim: float<'u>
        /// Where the move starts.
        Beginning: Beginning<'u>
        /// How long the move lasts, none while no length has been given.
        Lasting: Interval option
        /// The shape of the move on the unit interval.
        Easing: Fonia.Flow.Ease
    }

/// <summary>
/// A fault of a move found when it is completed; every one found is reported.
/// </summary>
[<RequireQualifiedAccess>]
type FlowFault =
    | DurationMissing
    | DurationNotPositive of lasting: Interval
    | BeatsRefused of fault: TimeFault
    | TempoMissing
    | AimNotFinite of aim: float
    | StartNotFinite of start: float

/// <summary>
/// A move being specified with its unit erased: what a steering act holds, so that acts in hertz, in cents and with no unit are one type.
/// </summary>
/// <remarks>
/// Its numbers are kept by their bits, so that two journeys are equal when the numbers the user wrote are.
/// </remarks>
type Journey =
    {
        /// The value the move ends at.
        JourneyAim: Fonia.Flow.Number
        /// The value the move starts from, or none when it starts from where the parameter is now.
        JourneyStart: Fonia.Flow.Number option
        /// How long the move lasts, none while no length has been given.
        JourneyLasting: Interval option
        /// The shape of the move on the unit interval.
        JourneyEasing: Fonia.Flow.Ease
    }

module Journey =

    /// <summary>
    /// The journey of a move: the same move with its unit erased.
    /// </summary>
    /// <param name="movement">The move.</param>
    /// <returns>The journey, with the numbers kept as written.</returns>
    /// <example>
    /// <code>
    /// let journey = Flow.towards 4000.0&lt;Hz&gt; |> Flow.lasting 2.0&lt;s&gt; |> Journey.ofMovement
    /// </code>
    /// </example>
    let ofMovement movement =
        { JourneyAim = Fonia.Flow.Number.ofFloat (float movement.Aim)
          JourneyStart =
            match movement.Beginning with
            | Beginning.Now -> None
            | Beginning.From start -> Some(Fonia.Flow.Number.ofFloat (float start))
          JourneyLasting = movement.Lasting
          JourneyEasing = movement.Easing }

    /// <summary>
    /// Refuses a length that is not above nothing in seconds, or a number that is not finite.
    /// </summary>
    /// <param name="lasting">The length as the user wrote it, for the fault.</param>
    /// <param name="seconds">The length in seconds.</param>
    /// <returns>The seconds, or the fault.</returns>
    let private positive lasting seconds =
        if seconds > 0.0 && Double.IsFinite seconds then Ok seconds else Error(FlowFault.DurationNotPositive lasting)

    /// <summary>
    /// The float64 of an exact fraction, rounded once.
    /// </summary>
    /// <param name="fraction">The fraction, taken apart.</param>
    /// <returns>The numerator over the denominator, from the two nearest float64 numbers.</returns>
    let private floatOf fraction =
        match fraction with
        | Rational.Fraction(numerator, denominator) -> float numerator / float denominator

    /// <summary>
    /// The seconds a length in beats lasts from a position.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="position">The position the move starts at.</param>
    /// <param name="beats">The length as the user wrote it.</param>
    /// <returns>The seconds, computed exactly between the two boundaries and rounded once, or the fault.</returns>
    let private secondsFrom map position beats =
        match Beats.length beats with
        | Error fault -> Error(FlowFault.BeatsRefused fault)
        | Ok length ->
            let exact = Rational.subtract (TempoMap.seconds map (Beats.add position length)) (TempoMap.seconds map position)
            positive (Interval.Beats beats) (floatOf exact)

    /// <summary>
    /// The seconds a journey lasts, given a tempo map and a position or none.
    /// </summary>
    /// <param name="tempo">The tempo map and the position the move starts at, if they are known.</param>
    /// <param name="journey">The journey.</param>
    /// <returns>The seconds, or the fault.</returns>
    let private secondsOf tempo journey =
        match journey.JourneyLasting, tempo with
        | None, _ -> Error FlowFault.DurationMissing
        | Some(Interval.Seconds length), _ -> positive (Interval.Seconds length) (length / 1.0<s>)
        | Some(Interval.Beats _), None -> Error FlowFault.TempoMissing
        | Some(Interval.Beats beats), Some(map, position) -> secondsFrom map position beats

    /// <summary>
    /// The faults of a number that must be finite.
    /// </summary>
    /// <param name="fault">What a fault of that number is.</param>
    /// <param name="number">The number.</param>
    /// <returns>No fault, or the one fault.</returns>
    let private finite fault number =
        match number with
        | Fonia.Flow.Number.Number value -> if Double.IsFinite value then [] else [ fault value ]

    /// <summary>
    /// The expression of a journey whose length is known.
    /// </summary>
    /// <param name="journey">The journey.</param>
    /// <param name="seconds">The length in seconds.</param>
    /// <returns>A move from where the parameter is now, or from a stated value.</returns>
    let private expressionOf journey seconds =
        let length = Fonia.Flow.Number.ofFloat seconds

        match journey.JourneyStart with
        | None -> Fonia.Flow.Expression.FromNow(journey.JourneyAim, length, journey.JourneyEasing)
        | Some start -> Fonia.Flow.Expression.Move(start, journey.JourneyAim, length, journey.JourneyEasing)

    /// <summary>
    /// Completes a journey into an expression, every fault gathered.
    /// </summary>
    /// <param name="tempo">The tempo map and the position the move starts at, if they are known.</param>
    /// <param name="journey">The journey.</param>
    /// <returns>The expression, or every fault found: the aim, the start, then the length.</returns>
    let private completed tempo journey =
        let seconds = secondsOf tempo journey

        let found =
            finite FlowFault.AimNotFinite journey.JourneyAim
            @ (journey.JourneyStart |> Option.map (finite FlowFault.StartNotFinite) |> Option.defaultValue [])
            @ (match seconds with
               | Ok _ -> []
               | Error fault -> [ fault ])

        match seconds, found with
        | Ok length, [] -> Ok(expressionOf journey length)
        | Ok _, faults
        | Error _, faults -> Error faults

    /// <summary>
    /// The expression of a journey whose length is in seconds, with no tempo.
    /// </summary>
    /// <param name="journey">The journey.</param>
    /// <returns>The expression with no unit, or every fault found; a length in beats is `FlowFault.TempoMissing`.</returns>
    /// <example>
    /// <code>
    /// let faults = Flow.towards 4000.0&lt;Hz&gt; |> Flow.lastingBeats 8.0&lt;beat&gt; |> Journey.ofMovement |> Journey.expression
    /// </code>
    /// </example>
    let expression journey = completed None journey

    /// <summary>
    /// The expression of a journey at a position of a tempo map.
    /// </summary>
    /// <param name="map">The tempo map.</param>
    /// <param name="position">The position in beats the move starts at.</param>
    /// <param name="journey">The journey.</param>
    /// <returns>The expression with no unit, or every fault found; a length in beats is the exact seconds between its two boundaries, rounded once.</returns>
    /// <example>
    /// <code>
    /// let expression =
    ///     TempoMap.make 120.0&lt;bpm&gt; []
    ///     |> Result.map (fun map ->
    ///         Flow.towards 4000.0&lt;Hz&gt;
    ///         |> Flow.lastingBeats 8.0&lt;beat&gt;
    ///         |> Journey.ofMovement
    ///         |> Journey.expressionAt map Beats.zero)
    /// </code>
    /// </example>
    let expressionAt map position journey = completed (Some(map, position)) journey
