namespace Fonia.Place

/// <summary>
/// A direction in the listener's horizontal plane, a unit vector in the plane of the front and left axes.
/// </summary>
[<Struct>]
type Planar =
    {
        /// The share of the direction in front of the listener.
        PlanarFront: float
        /// The share of the direction to the left of the listener.
        PlanarLeft: float
    }

/// <summary>
/// Why a pair of loudspeakers makes no base.
/// </summary>
type BaseFault = BaseIsSingular of determinant: float

/// <summary>
/// A vector base of loudspeakers: the channels of the loudspeakers and the inverse of the matrix whose rows are their directions.
/// </summary>
/// <remarks>
/// Pulkki, JAES 45(6), 1997, equations (8) and (9) for a pair and (17) and (18) for a triplet: the inverse is made once,
/// when a layout is made. The channels and the square inverse are of one length, so that a triplet is later another base
/// of this type, made by another maker, and not another shape.
/// </remarks>
type Base =
    private
        {
            /// The channel of each loudspeaker, in the order of the rows of the matrix.
            BaseChannels: int array
            /// The inverse of the matrix, row by row.
            BaseInverse: float array
        }

/// <summary>
/// A gap between two neighbouring loudspeakers that is half a turn or more, where the pair makes no base.
/// </summary>
/// <remarks>
/// ADR-0017 rule 7a, ours: the paper gives no rule for a direction no base covers.
/// </remarks>
type Gap =
    private
        {
            /// The channel of the loudspeaker the gap starts at, counter-clockwise.
            GapFrom: int
            /// The channel of the loudspeaker the gap ends at.
            GapTo: int
            /// The direction of the loudspeaker the gap starts at.
            GapEdge: Planar
            /// The angle of the gap in turns.
            GapSpan: float
        }

/// <summary>
/// Where a direction stands in a gap.
/// </summary>
[<Struct>]
type GapPlace =
    {
        /// How far inside the gap the direction is, in turns of the gap's angle; negative outside it.
        Depth: float
        /// The fraction of the gap's angle from its start, from zero to one.
        Fraction: float
    }

module Base =

    /// <summary>
    /// Makes the base of a pair of loudspeakers.
    /// </summary>
    /// <param name="firstChannel">The channel of the first loudspeaker.</param>
    /// <param name="first">The direction of the first loudspeaker.</param>
    /// <param name="secondChannel">The channel of the second loudspeaker.</param>
    /// <param name="second">The direction of the second loudspeaker, counter-clockwise from the first.</param>
    /// <returns>The base, or the determinant when it is not above 1e-6 and the matrix cannot be inverted.</returns>
    let pair firstChannel first secondChannel second =
        let det = first.PlanarFront * second.PlanarLeft - first.PlanarLeft * second.PlanarFront

        if det <= 1e-6 then
            Error(BaseIsSingular det)
        else
            Ok
                { BaseChannels = [| firstChannel; secondChannel |]
                  BaseInverse =
                    [| second.PlanarLeft / det
                       (-first.PlanarLeft) / det
                       (-second.PlanarFront) / det
                       first.PlanarFront / det |] }

    /// <summary>
    /// The channels of the loudspeakers of a base.
    /// </summary>
    /// <param name="spanned">The base.</param>
    /// <returns>The channels in the order of the rows.</returns>
    let channels spanned = spanned.BaseChannels

    /// <summary>
    /// Makes the base of a triplet of loudspeakers.
    /// </summary>
    /// <param name="firstChannel">The channel of the first loudspeaker.</param>
    /// <param name="first">The direction of the first loudspeaker.</param>
    /// <param name="secondChannel">The channel of the second loudspeaker.</param>
    /// <param name="second">The direction of the second loudspeaker.</param>
    /// <param name="thirdChannel">The channel of the third loudspeaker.</param>
    /// <param name="third">The direction of the third loudspeaker.</param>
    /// <returns>The base, or the determinant when its size is not above 1e-6 and the matrix cannot be inverted.</returns>
    /// <remarks>
    /// Pulkki, JAES 45(6), 1997, equations (17) and (18): the inverse of the matrix whose rows are the three directions, by cofactors, in a fixed order of arithmetic that tools/hashes/raised_hashes.py repeats: each cofactor is a product minus a product, the determinant is the first row times its cofactors added from left to right, and each entry of the inverse is a cofactor divided by the determinant.
    /// </remarks>
    let triplet firstChannel first secondChannel second thirdChannel third =
        let c00 = second.CornerFront * third.CornerLift - second.CornerLift * third.CornerFront
        let c01 = second.CornerLift * third.CornerRight - second.CornerRight * third.CornerLift
        let c02 = second.CornerRight * third.CornerFront - second.CornerFront * third.CornerRight
        let c10 = first.CornerLift * third.CornerFront - first.CornerFront * third.CornerLift
        let c11 = first.CornerRight * third.CornerLift - first.CornerLift * third.CornerRight
        let c12 = first.CornerFront * third.CornerRight - first.CornerRight * third.CornerFront
        let c20 = first.CornerFront * second.CornerLift - first.CornerLift * second.CornerFront
        let c21 = first.CornerLift * second.CornerRight - first.CornerRight * second.CornerLift
        let c22 = first.CornerRight * second.CornerFront - first.CornerFront * second.CornerRight
        let det = (first.CornerRight * c00 + first.CornerFront * c01) + first.CornerLift * c02

        if abs det <= 1e-6 then
            Error(BaseIsSingular det)
        else
            Ok
                { BaseChannels = [| firstChannel; secondChannel; thirdChannel |]
                  BaseInverse = [| c00 / det; c10 / det; c20 / det; c01 / det; c11 / det; c21 / det; c02 / det; c12 / det; c22 / det |] }

    /// <summary>
    /// The unscaled gain of a loudspeaker of a triplet base for a direction.
    /// </summary>
    /// <param name="spanned">The base.</param>
    /// <param name="index">The row of the loudspeaker, from zero to two.</param>
    /// <param name="direction">The direction of the source.</param>
    /// <returns>The entry of g = p^T L^-1 of that row, the products added from right to lift.</returns>
    let tripletGain spanned index direction =
        (direction.CornerRight * spanned.BaseInverse[index] + direction.CornerFront * spanned.BaseInverse[3 + index])
        + direction.CornerLift * spanned.BaseInverse[6 + index]

    /// <summary>
    /// The unscaled gain of the first loudspeaker of a base for a direction.
    /// </summary>
    /// <param name="spanned">The base.</param>
    /// <param name="direction">The direction of the source.</param>
    /// <returns>The first entry of g = p^T L^-1, the gain of the loudspeaker of the first row.</returns>
    let firstGain spanned direction =
        direction.PlanarFront * spanned.BaseInverse[0] + direction.PlanarLeft * spanned.BaseInverse[2]

    /// <summary>
    /// The unscaled gain of the second loudspeaker of a base for a direction.
    /// </summary>
    /// <param name="spanned">The base.</param>
    /// <param name="direction">The direction of the source.</param>
    /// <returns>The second entry of g = p^T L^-1, the gain of the loudspeaker of the second row.</returns>
    let secondGain spanned direction =
        direction.PlanarFront * spanned.BaseInverse[1] + direction.PlanarLeft * spanned.BaseInverse[3]

    /// <summary>
    /// The gains of a direction on a base before any scaling.
    /// </summary>
    /// <param name="spanned">The base.</param>
    /// <param name="direction">The direction of the source.</param>
    /// <returns>One gain for each loudspeaker of the base, g = p^T L^-1, in the order of the rows.</returns>
    let unscaled spanned direction =
        [| firstGain spanned direction; secondGain spanned direction |]

module Gap =

    /// <summary>
    /// Makes the gap between two neighbouring loudspeakers.
    /// </summary>
    /// <param name="fromChannel">The channel of the loudspeaker the gap starts at, counter-clockwise.</param>
    /// <param name="starting">The direction of that loudspeaker.</param>
    /// <param name="toChannel">The channel of the loudspeaker the gap ends at.</param>
    /// <param name="ending">The direction of that loudspeaker.</param>
    /// <returns>The gap.</returns>
    let across fromChannel starting toChannel ending =
        let cross = starting.PlanarFront * ending.PlanarLeft - starting.PlanarLeft * ending.PlanarFront
        let dot = starting.PlanarFront * ending.PlanarFront + starting.PlanarLeft * ending.PlanarLeft

        { GapFrom = fromChannel
          GapTo = toChannel
          GapEdge = starting
          GapSpan = Arc.turns cross dot }

    /// <summary>
    /// The channel of the loudspeaker a gap starts at.
    /// </summary>
    /// <param name="gap">The gap.</param>
    /// <returns>The channel.</returns>
    let fromChannel gap = gap.GapFrom

    /// <summary>
    /// The channel of the loudspeaker a gap ends at.
    /// </summary>
    /// <param name="gap">The gap.</param>
    /// <returns>The channel.</returns>
    let toChannel gap = gap.GapTo

    /// <summary>
    /// The channels at the two edges of a gap.
    /// </summary>
    /// <param name="gap">The gap.</param>
    /// <returns>The channel the gap starts at and the channel it ends at.</returns>
    let channels gap = gap.GapFrom, gap.GapTo

    /// <summary>
    /// Where a direction stands in a gap.
    /// </summary>
    /// <param name="gap">The gap.</param>
    /// <param name="direction">The direction of the source.</param>
    /// <returns>How deep inside the gap the direction is, and its fraction of the gap's angle.</returns>
    let locate gap direction =
        let a = gap.GapEdge
        let phi = Arc.turns (a.PlanarFront * direction.PlanarLeft - a.PlanarLeft * direction.PlanarFront) (a.PlanarFront * direction.PlanarFront + a.PlanarLeft * direction.PlanarLeft)
        let depth = gap.GapSpan - phi
        let fraction = min 1.0 (phi / gap.GapSpan)

        { Depth = depth
          Fraction = fraction }
