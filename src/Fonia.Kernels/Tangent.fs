namespace Fonia.Kernels

open System.Runtime.Intrinsics
open Fonia.Kernels.TangentCoefficients

module Tangent =

    /// <summary>
    /// A number as the same number in every lane of a vector.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>Four lanes of it.</returns>
    /// <remarks>
    /// The conversion to float32 is the identity on a float32; it is what lets the overload of Create be settled with no
    /// annotation.
    /// </remarks>
    let inline private inLanes value = Vector128.Create(float32 value)

    /// <summary>
    /// The tangent of pi y on one number or on four lanes, for y between minus a quarter and a quarter: the same operations
    /// in the same order, as the coefficient file's evaluation line states them.
    /// </summary>
    /// <param name="lift">Turns a coefficient into the number type of the argument.</param>
    /// <param name="y">The argument in half turns, of magnitude at most a quarter.</param>
    /// <returns>y * (c1 + y2 * (c3 + y2 * (... + y2 * c15))) with y2 = y * y.</returns>
    let inline private reduced lift y =
        let y2 = y * y
        let through13 = lift tangentCoefficientOfPower13 + y2 * lift tangentCoefficientOfPower15
        let through11 = lift tangentCoefficientOfPower11 + y2 * through13
        let through9 = lift tangentCoefficientOfPower9 + y2 * through11
        let through7 = lift tangentCoefficientOfPower7 + y2 * through9
        let through5 = lift tangentCoefficientOfPower5 + y2 * through7
        let through3 = lift tangentCoefficientOfPower3 + y2 * through5
        y * (lift tangentCoefficientOfPower1 + y2 * through3)

    /// <summary>
    /// The tangent of pi q for one number q: the filter's gain for a cut-off q times the sample rate.
    /// </summary>
    /// <param name="value">The cut-off as a fraction of the sample rate, q.</param>
    /// <returns>tan(pi q).</returns>
    /// <remarks>
    /// Above a quarter the tangent is the cotangent of the distance from one half, and one half minus q is exact in float32
    /// for q from a quarter to one (Sterbenz), so the kernel takes the polynomial of that distance and divides one by it.
    /// The range: q from 0 up to 3/4 (a distance from one half that stays within a quarter either way), and the same for
    /// negative q down to -1/4; beyond it the value is not a tangent. At q = 1/2 the distance is positive zero and the result
    /// is positive infinity; above 1/2 the distance is negative and the result is large, negative and finite, as the tangent
    /// is. A not-a-number stays a not-a-number. Odd bit for bit up to a quarter in magnitude.
    /// </remarks>
    let number value =
        match value > 0.25f with
        | true -> 1.0f / reduced id (0.5f - value)
        | false -> reduced id value

    /// <summary>
    /// The tangent of pi q for four lanes, each as the scalar form gives it.
    /// </summary>
    /// <param name="values">The four cut-offs as fractions of the sample rate.</param>
    /// <returns>The four results.</returns>
    /// <remarks>
    /// The same ordered selection as the scalar form: the complement where the argument is above a quarter, the division
    /// taken there; every lane computes the reciprocal, which a lane that is not above a quarter does not use.
    /// </remarks>
    let lanes values =
        let complement = Vector128.GreaterThan(values, Vector128.Create 0.25f)
        let argument = Vector128.ConditionalSelect(complement, Vector128.Create 0.5f - values, values)
        let direct = reduced inLanes argument
        Vector128.ConditionalSelect(complement, Vector128.Create 1.0f / direct, direct)

    /// <summary>
    /// The tangent of pi q as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type Body =
        | Body

        interface IMapBody with
            /// <summary>The kernel on one number.</summary>
            /// <param name="value">The cut-off as a fraction of the sample rate.</param>
            /// <returns>The result.</returns>
            member _.Number value = number value
            /// <summary>The kernel on four lanes.</summary>
            /// <param name="values">The cut-offs as fractions of the sample rate.</param>
            /// <returns>The results.</returns>
            member _.Lanes values = lanes values
