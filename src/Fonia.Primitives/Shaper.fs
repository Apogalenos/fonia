namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// The curves a shaper can apply to a block.
/// </summary>
type ShaperCurve =
    | HyperbolicTangentCurve
    | RationalCurve
    | CubicCurve
    | HardClipCurve

module Shaper =

    /// <summary>
    /// The rational curve on one number.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The number divided by one plus its magnitude, or one or minus one at infinity.</returns>
    /// <remarks>
    /// A magnitude of positive infinity gives plus or minus one with the sign of the number, a not-a-number gives a
    /// not-a-number, and zero keeps its sign.
    /// </remarks>
    let private rationalNumber value =
        match value = Single.PositiveInfinity, value = Single.NegativeInfinity with
        | true, _ -> 1.0f
        | _, true -> -1.0f
        | _ -> value / (1.0f + abs value)

    /// <summary>
    /// The rational curve on four lanes, each as the scalar form gives it.
    /// </summary>
    /// <param name="values">The four numbers.</param>
    /// <returns>The four results.</returns>
    /// <remarks>
    /// The sum and the quotient are computed in every lane and the infinity lanes select the sign of the number at the end.
    /// </remarks>
    let private rationalLanes values =
        let one = Vector128.Create 1.0f
        let atInfinity = Vector128.Equals(Vector128.Abs values, Vector128.Create Single.PositiveInfinity)
        let sign = Vector128.ConditionalSelect(Vector128.GreaterThan(values, Vector128<float32>.Zero), one, -one)
        let formula = values / (one + Vector128.Abs values)
        Vector128.ConditionalSelect(atInfinity, sign, formula)

    /// <summary>
    /// The cubic curve on one number.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>One above one, minus one below minus one, and x * (1.5 - 0.5 * (x * x)) otherwise.</returns>
    /// <remarks>
    /// The formula is evaluated in the order square, times a half, subtract from 1.5, times the number; a not-a-number
    /// falls to the formula and gives a not-a-number.
    /// </remarks>
    let private cubicNumber value =
        match value > 1.0f, value < -1.0f with
        | true, _ -> 1.0f
        | _, true -> -1.0f
        | _ -> value * (1.5f - 0.5f * (value * value))

    /// <summary>
    /// The cubic curve on four lanes, each as the scalar form gives it.
    /// </summary>
    /// <param name="values">The four numbers.</param>
    /// <returns>The four results.</returns>
    /// <remarks>
    /// The formula is computed in every lane and the comparison masks select one or minus one at the end.
    /// </remarks>
    let private cubicLanes values =
        let one = Vector128.Create 1.0f
        let minusOne = -one
        let above = Vector128.GreaterThan(values, one)
        let below = Vector128.LessThan(values, minusOne)
        let formula = values * (Vector128.Create 1.5f - Vector128.Create 0.5f * (values * values))
        Vector128.ConditionalSelect(above, one, Vector128.ConditionalSelect(below, minusOne, formula))

    /// <summary>
    /// The hard clip curve on one number.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>One above one, minus one below minus one, and the number itself otherwise.</returns>
    /// <remarks>
    /// A zero keeps its sign and a not-a-number stays.
    /// </remarks>
    let private hardClipNumber value =
        match value > 1.0f, value < -1.0f with
        | true, _ -> 1.0f
        | _, true -> -1.0f
        | _ -> value

    /// <summary>
    /// The hard clip curve on four lanes, each as the scalar form gives it.
    /// </summary>
    /// <param name="values">The four numbers.</param>
    /// <returns>The four results.</returns>
    /// <remarks>
    /// The comparison masks select one or minus one at the end and every other lane keeps its number.
    /// </remarks>
    let private hardClipLanes values =
        let one = Vector128.Create 1.0f
        let minusOne = -one
        let above = Vector128.GreaterThan(values, one)
        let below = Vector128.LessThan(values, minusOne)
        Vector128.ConditionalSelect(above, one, Vector128.ConditionalSelect(below, minusOne, values))

    /// <summary>
    /// The hyperbolic tangent curve as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type HyperbolicTangentBody =
        | HyperbolicTangentBody

        interface IMapBody with
            /// <summary>The hyperbolic tangent kernel on one number.</summary>
            /// <param name="value">The number.</param>
            /// <returns>The shaped number.</returns>
            member _.Number value = HyperbolicTangent.number value
            /// <summary>The hyperbolic tangent kernel on four lanes.</summary>
            /// <param name="values">The numbers.</param>
            /// <returns>The shaped numbers.</returns>
            member _.Lanes values = HyperbolicTangent.lanes values

    /// <summary>
    /// The rational curve as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type RationalBody =
        | RationalBody

        interface IMapBody with
            /// <summary>The rational curve on one number.</summary>
            /// <param name="value">The number.</param>
            /// <returns>The shaped number.</returns>
            member _.Number value = rationalNumber value
            /// <summary>The rational curve on four lanes.</summary>
            /// <param name="values">The numbers.</param>
            /// <returns>The shaped numbers.</returns>
            member _.Lanes values = rationalLanes values

    /// <summary>
    /// The cubic curve as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type CubicBody =
        | CubicBody

        interface IMapBody with
            /// <summary>The cubic curve on one number.</summary>
            /// <param name="value">The number.</param>
            /// <returns>The shaped number.</returns>
            member _.Number value = cubicNumber value
            /// <summary>The cubic curve on four lanes.</summary>
            /// <param name="values">The numbers.</param>
            /// <returns>The shaped numbers.</returns>
            member _.Lanes values = cubicLanes values

    /// <summary>
    /// The hard clip curve as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type HardClipBody =
        | HardClipBody

        interface IMapBody with
            /// <summary>The hard clip curve on one number.</summary>
            /// <param name="value">The number.</param>
            /// <returns>The shaped number.</returns>
            member _.Number value = hardClipNumber value
            /// <summary>The hard clip curve on four lanes.</summary>
            /// <param name="values">The numbers.</param>
            /// <returns>The shaped numbers.</returns>
            member _.Lanes values = hardClipLanes values

    /// <summary>
    /// A curve applied to one number.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="value">The number.</param>
    /// <returns>The shaped number.</returns>
    /// <remarks>
    /// The hyperbolic tangent curve is the kernel HyperbolicTangent.number, nothing added: a magnitude at or above the
    /// kernel's limit gives one or minus one, a not-a-number stays a not-a-number, and the kernel's rational form is used below
    /// it.
    ///
    /// The rational curve is x / (1 + |x|) with the sum rounded and then the quotient; a magnitude of positive infinity gives
    /// plus or minus one with the sign of the number, a not-a-number gives a not-a-number, and zero keeps its sign.
    ///
    /// The cubic curve is one above one and minus one below minus one (the infinities give one and minus one); otherwise it is
    /// x * (1.5 - 0.5 * (x * x)) in that order, and a not-a-number falls to the formula and gives a not-a-number.
    ///
    /// The hard clip curve is one above one, minus one below minus one, and the number itself otherwise, so a zero keeps its
    /// sign and a not-a-number stays.
    /// </remarks>
    let number curve value =
        match curve with
        | HyperbolicTangentCurve -> HyperbolicTangent.number value
        | RationalCurve -> rationalNumber value
        | CubicCurve -> cubicNumber value
        | HardClipCurve -> hardClipNumber value

    /// <summary>
    /// A curve applied to four numbers.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="values">The numbers.</param>
    /// <returns>The shaped numbers.</returns>
    let lanes curve values =
        match curve with
        | HyperbolicTangentCurve -> HyperbolicTangent.lanes values
        | RationalCurve -> rationalLanes values
        | CubicCurve -> cubicLanes values
        | HardClipCurve -> hardClipLanes values

    /// <summary>
    /// A curve applied to a block four numbers at a time.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written; it may be the source.</param>
    let apply curve (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        match curve with
        | HyperbolicTangentCurve -> BlockApplication.mapLanes HyperbolicTangent.Body source target
        | RationalCurve -> BlockApplication.mapLanes RationalBody source target
        | CubicCurve -> BlockApplication.mapLanes CubicBody source target
        | HardClipCurve -> BlockApplication.mapLanes HardClipBody source target

    /// <summary>
    /// A curve applied to a block one number at a time.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written; it may be the source.</param>
    let applyNumbers curve (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        match curve with
        | HyperbolicTangentCurve -> BlockApplication.mapNumbers HyperbolicTangent.Body source target
        | RationalCurve -> BlockApplication.mapNumbers RationalBody source target
        | CubicCurve -> BlockApplication.mapNumbers CubicBody source target
        | HardClipCurve -> BlockApplication.mapNumbers HardClipBody source target
