namespace Fonia.Kernels

/// <summary>
/// One of the four quarters of a period.
/// </summary>
type Quadrant =
    | First
    | Second
    | Third
    | Fourth

module Quadrant =

    /// <summary>
    /// The number of a quadrant, counted from zero.
    /// </summary>
    /// <param name="quadrant">The quadrant.</param>
    /// <returns>0 for the first quadrant to 3 for the fourth.</returns>
    let index quadrant =
        match quadrant with
        | First -> 0u
        | Second -> 1u
        | Third -> 2u
        | Fourth -> 3u

/// <summary>
/// A position within one period of a wave, as a 32-bit integer: a period is 2 to the power 32 steps.
/// </summary>
/// <remarks>
/// Every 32-bit pattern is a phase, so the one maker is total. Adding wraps, which is exactly the reduction to one
/// period (ADR-0002 rule 5), and the top two bits are the quadrant.
/// </remarks>
[<Struct>]
type Phase =
    private
        {
            /// The steps since the start of the period.
            Steps: uint32
        }

module Phase =

    /// <summary>
    /// The phase of a given number of steps.
    /// </summary>
    /// <param name="steps">The steps since the start of the period.</param>
    /// <returns>The phase.</returns>
    let ofSteps steps = { Steps = steps }

    /// <summary>
    /// The steps of a phase, for matching in place of an accessor.
    /// </summary>
    /// <param name="phase">The phase.</param>
    /// <returns>The steps since the start of the period.</returns>
    let (|Phase|) phase = phase.Steps

    let zero = ofSteps 0u

    /// <summary>
    /// Moves a phase on, wrapping past the end of the period.
    /// </summary>
    /// <param name="increment">The steps to move by.</param>
    /// <param name="steps">The steps of the phase moved.</param>
    /// <returns>The phase after the move.</returns>
    let add (Phase increment) (Phase steps) = ofSteps (steps + increment)

    /// <summary>
    /// The quarter of the period that a phase lies in.
    /// </summary>
    /// <param name="steps">The steps of the phase.</param>
    /// <returns>The quadrant.</returns>
    let quadrant (Phase steps) =
        match steps >>> 30 with
        | 0u -> First
        | 1u -> Second
        | 2u -> Third
        | _ -> Fourth

    /// <summary>
    /// The distance of a phase from the start of its quadrant, exactly.
    /// </summary>
    /// <param name="steps">The steps of the phase.</param>
    /// <returns>The steps within the quadrant, below 2 to the power 30.</returns>
    let remainder (Phase steps) = steps &&& 0x3FFFFFFFu

    /// <summary>
    /// The quadrant whose start a phase lies nearest to, so that the distance from it is at most an eighth of a period.
    /// </summary>
    /// <param name="steps">The steps of the phase.</param>
    /// <returns>The first quadrant for a phase within an eighth of the start of the period, and so on round; a phase exactly
    /// an eighth beyond a quadrant's start belongs to the next quadrant.</returns>
    let nearestQuadrant (Phase steps) =
        match (steps + 0x20000000u) >>> 30 with
        | 0u -> First
        | 1u -> Second
        | 2u -> Third
        | _ -> Fourth

    /// <summary>
    /// The signed distance of a phase from the start of its nearest quadrant, exactly.
    /// </summary>
    /// <param name="steps">The steps of the phase.</param>
    /// <returns>The steps from that start, from minus 2 to the power 29 up to just below 2 to the power 29.</returns>
    let offsetFromNearestQuadrant (Phase steps) =
        int (steps - (((steps + 0x20000000u) >>> 30) <<< 30))
