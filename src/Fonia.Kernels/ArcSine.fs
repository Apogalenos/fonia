namespace Fonia.Kernels

open Fonia.Kernels.ArcSineCoefficients

module ArcSine =

    /// <summary>
    /// The arcsine of a number of magnitude at most one half, by the generated odd polynomial.
    /// </summary>
    /// <param name="y">The number, of magnitude at most one half.</param>
    /// <returns>y * (c1 + y2 * (c3 + y2 * (c5 + y2 * (c7 + y2 * (c9 + y2 * c11))))) with y2 = y * y, in double.</returns>
    /// <remarks>
    /// The coefficients are the float32 values of the generated file widened to double, so the evaluation is the real
    /// polynomial the tool proved a bound for, plus the rounding of eleven double operations (below 1e-15). Operations are
    /// separate, in the written order, none fused.
    /// </remarks>
    let private reduced y =
        let y2 = y * y
        let through9 = float arcSineCoefficientOfPower9 + y2 * float arcSineCoefficientOfPower11
        let through7 = float arcSineCoefficientOfPower7 + y2 * through9
        let through5 = float arcSineCoefficientOfPower5 + y2 * through7
        let through3 = float arcSineCoefficientOfPower3 + y2 * through5
        y * (float arcSineCoefficientOfPower1 + y2 * through3)

    /// <summary>
    /// The arcsine of a number from minus one to one, in radians, with no platform function.
    /// </summary>
    /// <param name="share">The number, from minus one to one.</param>
    /// <returns>asin(share), within 3.1e-9 of it; plus or minus pi/2 at plus or minus one; not a number outside the range.</returns>
    /// <remarks>
    /// For a magnitude m up to one half the polynomial of m. Above it, asin(m) = pi/2 - 2 asin(t) with t = sqrt((1 - m)/2),
    /// which is at most one half for m from one half to one (Abramowitz and Stegun 4.4.16 in half-angle form): the polynomial
    /// is made for [-1/2, 1/2] only, with a real bound of 1.54e-9 (arcSineRealBound), so the result is within
    /// 2 * 1.54e-9 plus about 1e-15 of rounding. 1 - m is exact for m from one half to one (Sterbenz), the square root is
    /// correctly rounded, so t is within a rounding of the true value and the polynomial's slope there is at most 1.15.
    /// The sign is that of the argument and the function is odd bit for bit, except that a zero of either sign gives plus
    /// zero. Scalar only: the geometry that calls it works one sample at a time.
    /// </remarks>
    let ofShare share =
        let magnitude = abs share

        let value =
            if magnitude <= 0.5 then
                reduced magnitude
            else
                0x3FF921FB54442D18LF - 2.0 * reduced (sqrt ((1.0 - magnitude) / 2.0))

        if share < 0.0 then -value else value
