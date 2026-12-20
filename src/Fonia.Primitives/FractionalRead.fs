namespace Fonia.Primitives

/// <summary>
/// Why a range of delays is refused.
/// </summary>
type DelayRangeError =
    | LeastBelowOne of least: float32
    | GreatestBelowLeast of least: float32 * greatest: float32
    | GreatestBeyondLimit of greatest: float32

/// <summary>
/// The least and the greatest delay, in samples, at which a delay line may be read at a moving position.
/// </summary>
/// <remarks>
/// The least delay is at least one sample and the greatest is at least the least and at most 2 to the power 24, so the whole
/// part of any position in the range is an integer that float32 holds exactly and the capacity of a ring fits an integer.
/// </remarks>
type DelayRange =
    private
        {
            /// The least delay in samples.
            LeastDelay: float32
            /// The greatest delay in samples.
            GreatestDelay: float32
        }

/// <summary>
/// A position in a delay line as a whole number of samples back and the fraction of a sample beyond it.
/// </summary>
[<Struct>]
type ReadPosition =
    {
        /// The whole part of the position held within the range.
        WholeSamples: int
        /// The position minus its whole part, in float32.
        FractionOfSample: float32
    }

module DelayRange =

    [<Literal>]
    let greatestLimit = 16777216.0f

    /// <summary>
    /// Makes a range of delays.
    /// </summary>
    /// <param name="least">The least delay in samples.</param>
    /// <param name="greatest">The greatest delay in samples.</param>
    /// <returns>The range, or the first fault.</returns>
    let create least greatest =
        match least >= 1.0f, greatest >= least, greatest > greatestLimit with
        | false, _, _ -> Error(LeastBelowOne least)
        | true, false, _ -> Error(GreatestBelowLeast(least, greatest))
        | true, true, true -> Error(GreatestBeyondLimit greatest)
        | true, true, false ->
            Ok
                { LeastDelay = least
                  GreatestDelay = greatest }

    /// <summary>
    /// The least and the greatest delay of a range.
    /// </summary>
    /// <param name="range">The range.</param>
    /// <returns>The two delays.</returns>
    let (|DelayRange|) range = (range.LeastDelay, range.GreatestDelay)

    /// <summary>
    /// The capacity a ring needs for reads in a range.
    /// </summary>
    /// <param name="range">The range.</param>
    /// <returns>The capacity.</returns>
    let ringCapacity range = int range.GreatestDelay + 1

    /// <summary>
    /// The longest block that may be read in a range.
    /// </summary>
    /// <param name="range">The range.</param>
    /// <returns>The length.</returns>
    let longestBlock range = int range.LeastDelay

module FractionalRead =

    /// <summary>
    /// The position a driving value gives in a range.
    /// </summary>
    /// <param name="range">The range.</param>
    /// <param name="driving">The driving value.</param>
    /// <returns>The position.</returns>
    let position range driving =
        let held =
            match driving >= range.LeastDelay, driving <= range.GreatestDelay with
            | false, _ -> range.LeastDelay
            | true, false -> range.GreatestDelay
            | true, true -> driving

        let whole = int held

        { WholeSamples = whole
          FractionOfSample = held - float32 whole }

    /// <summary>
    /// The linear interpolation between two samples.
    /// </summary>
    /// <param name="nearer">The sample the whole part back.</param>
    /// <param name="further">The sample one more back.</param>
    /// <param name="fraction">The fraction of the way from the first to the second.</param>
    /// <returns>The interpolated value.</returns>
    let inline interpolate nearer further fraction =
        let difference = further - nearer
        let scaled = fraction * difference
        nearer + scaled
