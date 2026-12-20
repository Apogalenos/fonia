namespace Fonia.Resample

module Series =

    let private pi = 3.14159265358979323846

    /// <summary>
    /// The modified Bessel function of order zero by its ascending series, the sum over k of (x^2 / 4)^k / (k!)^2.
    /// </summary>
    /// <param name="argument">The argument, of magnitude up to 30.</param>
    /// <returns>The value, from the terms 0 to 63 added in ascending order.</returns>
    /// <remarks>
    /// The number of terms is fixed, so the sum is the same on every target. The 64th term is below 1e-45 of the sum
    /// for every argument up to 30 (the terms of the series are all positive, so nothing cancels).
    /// </remarks>
    let besselZero argument =
        let squared = argument * argument / 4.0

        [ 1..63 ]
        |> List.fold
            (fun (term, total) index ->
                let next = term * squared / float (index * index)
                next, total + next)
            (1.0, 1.0)
        |> snd

    /// <summary>
    /// The sine of an angle in the first quadrant by its Taylor series in nested form, through the term in x^25.
    /// </summary>
    /// <param name="angle">The angle in radians, from 0 to a half pi.</param>
    /// <returns>The sine.</returns>
    /// <remarks>
    /// The first term left out is below 3e-23 for an angle up to a half pi, far below the 1.1e-16 of a float64.
    /// </remarks>
    let private firstQuadrantSine angle =
        let squared = angle * angle

        [ 12..-1..1 ]
        |> List.fold (fun inner index -> 1.0 - inner * squared / float ((2 * index) * (2 * index + 1))) 1.0
        |> (*) angle

    /// <summary>
    /// The sine of a whole number of units, a unit being a half turn divided by a given whole number.
    /// </summary>
    /// <param name="unitsPerHalfTurn">The number of units in a half turn (pi radians), even and positive.</param>
    /// <param name="units">The angle in units, not negative.</param>
    /// <returns>The sine.</returns>
    /// <remarks>
    /// The reduction to the first quadrant is made on the whole number, so it is exact; only the angle of the series is
    /// rounded (once, in the product and the quotient).
    /// </remarks>
    let sineOfUnits unitsPerHalfTurn units =
        let withinTurn = units % (2L * unitsPerHalfTurn)
        let negative = withinTurn >= unitsPerHalfTurn
        let upperHalf = if negative then withinTurn - unitsPerHalfTurn else withinTurn
        let folded = min upperHalf (unitsPerHalfTurn - upperHalf)
        let value = firstQuadrantSine (pi * float folded / float unitsPerHalfTurn)
        if negative then 0.0 - value else value
