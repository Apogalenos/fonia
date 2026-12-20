namespace Fonia.Kernels

open System.Runtime.Intrinsics
open Fonia.Kernels.HyperbolicTangentCoefficients

module HyperbolicTangent =

    let limit = hyperbolicTangentIntervalEnd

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
    /// The rational form on one number or on four lanes: the same operations in the same order, as the coefficient file's
    /// evaluation line states them.
    /// </summary>
    /// <param name="lift">Turns a coefficient into the number type of the argument.</param>
    /// <param name="x">The argument, of magnitude below the limit.</param>
    /// <returns>x * (c1 + x2 * (c3 + ...)) divided by (d0 + x2 * (d2 + ...)) with x2 = x * x.</returns>
    let inline private rational lift x =
        let x2 = x * x

        let numerator =
            x
            * (lift hyperbolicTangentNumeratorCoefficientOfPower1
               + x2
                 * (lift hyperbolicTangentNumeratorCoefficientOfPower3
                    + x2
                      * (lift hyperbolicTangentNumeratorCoefficientOfPower5
                         + x2 * (lift hyperbolicTangentNumeratorCoefficientOfPower7 + x2 * lift hyperbolicTangentNumeratorCoefficientOfPower9))))

        let denominator =
            lift hyperbolicTangentDenominatorCoefficientOfPower0
            + x2
              * (lift hyperbolicTangentDenominatorCoefficientOfPower2
                 + x2
                   * (lift hyperbolicTangentDenominatorCoefficientOfPower4
                      + x2 * (lift hyperbolicTangentDenominatorCoefficientOfPower6 + x2 * lift hyperbolicTangentDenominatorCoefficientOfPower8)))

        numerator / denominator

    /// <summary>
    /// A result of the rational form held within one and minus one.
    /// </summary>
    /// <param name="result">The rational form's value on one number.</param>
    /// <returns>The value, or one or minus one where its magnitude is above one; a not-a-number is kept.</returns>
    /// <remarks>
    /// The rounding of the evaluation puts the value up to two units in the last place above one for arguments in the last
    /// two units of the last binade before the limit; a hyperbolic tangent above one is no hyperbolic tangent, so it is
    /// brought back. Odd, so the kernel stays odd.
    /// </remarks>
    let private bounded result =
        match result > 1.0f, result < -1.0f with
        | true, _ -> 1.0f
        | _, true -> -1.0f
        | _ -> result

    /// <summary>
    /// A result of the rational form on four lanes held within one and minus one, as the scalar form does it.
    /// </summary>
    /// <param name="results">The rational form's values.</param>
    /// <returns>The lanes, each bounded.</returns>
    let private boundedLanes results =
        let one = Vector128.Create 1.0f
        let above = Vector128.GreaterThan(results, one)
        let below = Vector128.LessThan(results, -one)
        Vector128.ConditionalSelect(above, one, Vector128.ConditionalSelect(below, -one, results))

    /// <summary>
    /// The hyperbolic tangent of one number.
    /// </summary>
    /// <param name="value">The argument.</param>
    /// <returns>The result: one or minus one from the limit in magnitude, the rational form below it, not-a-number for not-a-number.</returns>
    /// <remarks>
    /// Odd bit for bit: the form is x times an even function and rounding is symmetric. The comparison is made so that a
    /// not-a-number falls through to the arithmetic and stays a not-a-number. Error: see the row of P1.S10.
    /// </remarks>
    let number value =
        match abs value >= limit, value > 0.0f with
        | false, _ -> bounded (rational id value)
        | true, true -> 1.0f
        | true, false -> -1.0f

    /// <summary>
    /// The hyperbolic tangent of four lanes, each as the scalar form gives it.
    /// </summary>
    /// <param name="values">The four arguments.</param>
    /// <returns>The four results.</returns>
    /// <remarks>
    /// The same ordered selections as the scalar form: saturated where the magnitude is at or above the limit, with the sign
    /// of the argument, and the rational form held within one and minus one elsewhere (every lane computes it; a saturated
    /// lane's is not used).
    /// </remarks>
    let lanes values =
        let saturated = Vector128.GreaterThanOrEqual(Vector128.Abs values, Vector128.Create limit)
        let positive = Vector128.GreaterThan(values, Vector128<float32>.Zero)
        let sign = Vector128.ConditionalSelect(positive, Vector128.Create 1.0f, Vector128.Create -1.0f)
        Vector128.ConditionalSelect(saturated, sign, boundedLanes (rational inLanes values))

    /// <summary>
    /// The hyperbolic tangent as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type Body =
        | Body

        interface IMapBody with
            /// <summary>The kernel on one number.</summary>
            /// <param name="value">The argument.</param>
            /// <returns>The result.</returns>
            member _.Number value = number value
            /// <summary>The kernel on four lanes.</summary>
            /// <param name="values">The arguments.</param>
            /// <returns>The results.</returns>
            member _.Lanes values = lanes values
