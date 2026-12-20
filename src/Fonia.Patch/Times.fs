namespace Fonia.Patch

open System
open Fonia.Primitives

/// <summary>
/// Which end of a line, or of an envelope's segment, a time belongs to.
/// </summary>
type TimePoint =
    | AtStart
    | AtEnd

/// <summary>
/// Why a duration that must be at least one whole sample cannot be one.
/// </summary>
type CountFault =
    | CountTime of fault: TimeFault
    | CountBelowOne of seconds: float

/// <summary>
/// One segment of an envelope as the plan holds it: its clock in whole samples.
/// </summary>
type EnvelopeSegment =
    {
        /// The clock where the segment starts.
        StartSample: int64
        /// The clock where the segment ends.
        EndSample: int64
        /// What it does in between.
        Movement: Movement
    }

module Times =

    /// <summary>
    /// Turns a time of a patch into a whole number of samples by rule R5.
    /// </summary>
    /// <param name="rate">The render's sample rate.</param>
    /// <param name="seconds">The time in seconds.</param>
    /// <returns>The samples, or the fault of a time that is not a number, is negative or is too long.</returns>
    let clock rate (Real64.Real64 seconds) = Duration.samples rate seconds

    /// <summary>
    /// Turns the length of a delay or the period of a hold into a count of at least one sample that fits an int, by rule R5.
    /// </summary>
    /// <param name="rate">The render's sample rate.</param>
    /// <param name="seconds">The time in seconds.</param>
    /// <returns>The count, or the time's own fault, or that it rounds below one sample at this rate.</returns>
    let count rate (Real64.Real64 seconds) =
        Duration.samples rate seconds
        |> Result.mapError CountTime
        |> Result.bind (fun samples ->
            match samples < 1L<sample>, samples > int64 Int32.MaxValue * 1L<sample> with
            | true, _ -> Error(CountBelowOne seconds)
            | false, true -> Error(CountTime(TimeTooLong seconds))
            | false, false -> Ok(int (samples / 1L<sample>)))

    /// <summary>
    /// Turns the two ends of a modulated delay's range into fractional samples by rule R6.
    /// </summary>
    /// <param name="rate">The render's sample rate.</param>
    /// <param name="least">The least delay in seconds.</param>
    /// <param name="greatest">The greatest delay in seconds.</param>
    /// <returns>The two ends narrowed once each, or the fault of the first that cannot be converted.</returns>
    let range rate (Real64.Real64 least) (Real64.Real64 greatest) =
        Duration.fractional rate least
        |> Result.bind (fun first -> Duration.fractional rate greatest |> Result.map (fun second -> first, second))

    /// <summary>
    /// Turns a segment of an envelope into the plan's, converting both of its times by rule R5.
    /// </summary>
    /// <param name="rate">The render's sample rate.</param>
    /// <param name="timed">The segment in seconds.</param>
    /// <returns>The segment in samples, or the fault of each end that cannot be converted, the start first.</returns>
    let segment rate timed =
        match timed with
        | { TimedSegment.StartTime = first
            EndTime = last
            Movement = movement } ->
            match clock rate first, clock rate last with
            | Ok started, Ok finished ->
                Ok
                    { StartSample = started / 1L<sample>
                      EndSample = finished / 1L<sample>
                      Movement = movement }
            | Error startFault, Ok _ -> Error [ AtStart, startFault ]
            | Ok _, Error endFault -> Error [ AtEnd, endFault ]
            | Error startFault, Error endFault -> Error [ AtStart, startFault; AtEnd, endFault ]
