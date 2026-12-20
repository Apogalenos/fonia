namespace Fonia.Primitives

[<Measure>]
type hertz

[<Measure>]
type sample

/// <summary>
/// Why a sample rate is refused.
/// </summary>
type SampleRateError = RateNotPositive of rate: int

/// <summary>
/// The number of samples in one second, a positive whole number of hertz.
/// </summary>
/// <remarks>
/// Any positive rate is native (ADR-0001); the one maker checks it, so no later function needs a result for it.
/// </remarks>
type SampleRate =
    private
        {
            /// The samples in one second.
            Rate: int
        }

module SampleRate =

    /// <summary>
    /// The one maker of a sample rate.
    /// </summary>
    /// <param name="hertz">The rate in hertz.</param>
    /// <returns>The rate, or the refusal of one that is not positive.</returns>
    let create hertz =
        match hertz > 0 with
        | true -> Ok { Rate = hertz }
        | false -> Error(RateNotPositive hertz)

    /// <summary>
    /// The hertz of a rate, for matching in place of an accessor.
    /// </summary>
    /// <param name="rate">The rate.</param>
    /// <returns>The rate in hertz.</returns>
    let (|Hertz|) rate = rate.Rate
