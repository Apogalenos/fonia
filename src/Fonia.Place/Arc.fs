namespace Fonia.Place

module Arc =

    /// <summary>
    /// The arctangent of a ratio from zero to one in turns, by three halvings and a Taylor series.
    /// </summary>
    /// <param name="r">The ratio from zero to one.</param>
    /// <returns>The angle in turns.</returns>
    let private atanTurns r =
        let r1 = r / (1.0 + sqrt (1.0 + r * r))
        let r2 = r1 / (1.0 + sqrt (1.0 + r1 * r1))
        let r3 = r2 / (1.0 + sqrt (1.0 + r2 * r2))
        let s = r3 * r3
        let p = 1.0 + s * (-1.0 / 3.0 + s * (1.0 / 5.0 + s * (-1.0 / 7.0 + s * (1.0 / 9.0 + s * (-1.0 / 11.0 + s * (1.0 / 13.0))))))
        (8.0 * (r3 * p)) * 0.15915494309189535

    /// <summary>
    /// The turns of a point on the first axis to the negative side.
    /// </summary>
    /// <param name="x">The first coordinate of the point.</param>
    /// <returns>Half a turn when the point is on the negative first axis, otherwise zero.</returns>
    let private axisTurns x = if x < 0.0 then 0.5 else 0.0

    /// <summary>
    /// The turns in the first quadrant from a ratio and the sign of the first coordinate.
    /// </summary>
    /// <param name="a">The first quadrant's angle in turns.</param>
    /// <param name="x">The first coordinate of the point.</param>
    /// <returns>The turns from the first axis.</returns>
    let private upperTurns a x = if x >= 0.0 then a else 0.5 - a

    /// <summary>
    /// The turns in the fourth quadrant from a ratio and the sign of the first coordinate.
    /// </summary>
    /// <param name="a">The fourth quadrant's angle in turns.</param>
    /// <param name="x">The first coordinate of the point.</param>
    /// <returns>The turns from the first axis.</returns>
    let private lowerTurns a x = if x < 0.0 then 0.5 + a else 1.0 - a

    /// <summary>
    /// The angle in the first octant from the magnitudes of the two coordinates.
    /// </summary>
    /// <param name="ay">The magnitude of the second coordinate.</param>
    /// <param name="ax">The magnitude of the first coordinate.</param>
    /// <returns>The angle in turns, up to an eighth of a turn.</returns>
    let private octantTurns ay ax =
        if ay <= ax then atanTurns (ay / ax) else 0.25 - atanTurns (ax / ay)

    /// <summary>
    /// The counter-clockwise turns of a point from the first axis.
    /// </summary>
    /// <param name="y">The second coordinate of the point.</param>
    /// <param name="x">The first coordinate of the point.</param>
    /// <returns>The angle from the first axis to the point, in turns, from zero to one; zero for the origin.</returns>
    /// <remarks>
    /// With + - * / and sqrt only, in float64, so that the same bits come out on every target (ADR-0002). The first
    /// quadrant's angle is the arctangent of a ratio from zero to one, made by three halvings of the angle,
    /// atan r = 2 atan (r / (1 + sqrt (1 + r r))), and the Taylor series of atan up to the thirteenth power of an
    /// argument of at most tan (pi / 32); the quadrant is then restored from the signs. The engine has no
    /// arctangent: the gap rule of the projection needs an angle, since a fraction of an angle has no form in dot
    /// products and square roots.
    /// </remarks>
    let turns y x =
        match y with
        | _ when y = 0.0 -> axisTurns x
        | _ ->
            let a = octantTurns (abs y) (abs x)
            if y > 0.0 then upperTurns a x else lowerTurns a x
