namespace Fonia.Primitives

open System

/// <summary>
/// Why a duration in seconds cannot be turned into samples.
/// </summary>
type TimeFault =
    | TimeNotNumber
    | TimeNegative of seconds: float
    | TimeTooLong of seconds: float

module Duration =

    [<Literal>]
    let private longest = 4611686018427387904.0

    /// <summary>
    /// The product of a duration and a rate, the one double operation that rules R5 and R6 share.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="seconds">The duration in seconds.</param>
    /// <returns>The product, or the fault of a duration that is not a number, is negative or is too long.</returns>
    let private product rate seconds =
        let (SampleRate.Hertz hertz) = rate

        match Double.IsNaN seconds, seconds < 0.0, seconds * float hertz >= longest with
        | true, _, _ -> Error TimeNotNumber
        | false, true, _ -> Error(TimeNegative seconds)
        | false, false, true -> Error(TimeTooLong seconds)
        | false, false, false -> Ok(seconds * float hertz)

    /// <summary>
    /// Turns a duration in seconds into a whole number of samples (docs/spec/phase-conversions.md, R5).
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="seconds">The duration in seconds.</param>
    /// <returns>The product of the two rounded to the nearest sample, halves to even; or the fault.</returns>
    let samples rate seconds =
        product rate seconds
        |> Result.map (fun samples -> LanguagePrimitives.Int64WithMeasure<sample> (int64 (round samples)))

    /// <summary>
    /// Turns a duration in seconds into a fractional number of samples (docs/spec/phase-conversions.md, R6).
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="seconds">The duration in seconds.</param>
    /// <returns>The product of the two narrowed once to single precision, not rounded to a whole sample; or the fault.</returns>
    let fractional rate seconds = product rate seconds |> Result.map float32

    /// <summary>
    /// Turns a single-precision signal value in seconds into samples, as the step of a modulated delay does for each position.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="seconds">The position in seconds.</param>
    /// <returns>The value widened, multiplied once by the rate and narrowed once; a not-a-number stays one.</returns>
    let narrowedPosition rate seconds =
        let (SampleRate.Hertz hertz) = rate

        match Single.IsNaN seconds with
        | true -> seconds
        | false -> float32 (float seconds * float hertz)
