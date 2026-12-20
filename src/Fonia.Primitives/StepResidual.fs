namespace Fonia.Primitives

open System.Runtime.Intrinsics

module StepResidual =

    let private saturation = 0x7FFFFFFFu

    /// <summary>
    /// The reach of an increment: how many steps either side of a wrap the polynomial lasts.
    /// </summary>
    /// <param name="increment">The steps the phase advances in one sample.</param>
    /// <returns>The smaller of the increment and its complement to a period, at most 2^31 - 1.</returns>
    let reach increment = min (min increment (0u - increment)) saturation

    /// <summary>
    /// The reach of four increments, each as reach gives it.
    /// </summary>
    /// <param name="increments">The increments.</param>
    /// <returns>The four reaches.</returns>
    let reachOfLanes increments =
        Vector128.Min(Vector128.Min(increments, Vector128<uint32>.Zero - increments), Vector128.Create saturation)

    /// <summary>
    /// The residual of the step at the wrap, at one phase.
    /// </summary>
    /// <param name="steps">The steps of the phase of the sample.</param>
    /// <param name="led">The increment that led to the sample.</param>
    /// <param name="leaving">The increment that leaves the sample.</param>
    /// <returns>The residual: to be subtracted from a naive saw, whose step down at the wrap is of size 2.</returns>
    /// <remarks>
    /// With t the phase as a fraction of a period and dt the increment as the same fraction, the residual is 2x - x^2 - 1
    /// with x = t/dt in the sample after a step (t below dt), x^2 + 2x + 1 with x = (t - 1)/dt in the sample before it
    /// (t above 1 - dt), and zero elsewhere: the polynomial band-limited step of V. Valimaki and V. Huovilainen, "Antialiasing
    /// oscillators in subtractive synthesis", IEEE Signal Processing Magazine 24(2), 2007, in the form of
    /// a research note on modulation numerics (section 1.9). It is the sampling of the step smoothed by a triangular
    /// kernel of half-width dt.
    /// The step is at the wrap of the phase. In integers t/dt is steps over increment, the two powers of 2^32 cancel, and
    /// (t - 1)/dt is minus the steps to the wrap over the increment. The integers are converted to float32 by the
    /// processor's conversion of a signed 32-bit integer, rounding to nearest with ties to even, the same at every width;
    /// each is below 2^31, as the reach below is. Every operation is one float32 operation in the order written.
    /// The reach of an increment is its magnitude as a distance, a backward phase (an increment above half a period) having
    /// the reach of its complement, so a smoothing that does not depend on the direction of travel, and saturated at
    /// 2^31 - 1 so that its conversion is a signed one. The two windows, at most one reach wide on either side of the wrap,
    /// then never overlap. An increment of zero has no reach: no window, no division, a residual of zero. The window after
    /// the step uses the increment that led to the sample and the window before it uses the one that leaves the sample,
    /// which for a step lying between two samples is the same increment for both. The sample on the wrap itself is after the
    /// step.
    /// </remarks>
    let number steps led leaving =
        let ahead = reach led
        let toCome = reach leaving
        let behind = 0u - steps

        match steps < ahead, behind <> 0u && behind < toCome with
        | true, _ ->
            let x = float32 (int steps) / float32 (int ahead)
            ((2.0f * x) - (x * x)) - 1.0f
        | false, true ->
            let x = -(float32 (int behind) / float32 (int toCome))
            ((x * x) + (2.0f * x)) + 1.0f
        | false, false -> 0.0f

    /// <summary>
    /// The residual of the step at the wrap, at four phases.
    /// </summary>
    /// <param name="steps">The steps of four phases.</param>
    /// <param name="led">The increments that led to the four samples.</param>
    /// <param name="leaving">The increments that leave the four samples.</param>
    /// <returns>The four residuals, each as number gives it.</returns>
    /// <remarks>
    /// Where no lane is inside a window the four zeros are returned before any quotient is taken. Otherwise both polynomials
    /// are taken in every lane, from quotients that may be infinite or not a number where a lane is outside its window, and
    /// the same ordered selection as number makes picks the window of the step after, then the window before it, then
    /// zero; nothing but a selection ever reads a quotient of an empty window. The result is the same four bit patterns
    /// either way: the skipped quotients could only have been selected away.
    /// </remarks>
    let lanes steps led leaving =
        let ahead = reachOfLanes led
        let toCome = reachOfLanes leaving
        let behind = Vector128<uint32>.Zero - steps
        let isAfter = Vector128.LessThan(steps, ahead)
        let isBefore = Vector128.GreaterThan(behind, Vector128<uint32>.Zero) &&& Vector128.LessThan(behind, toCome)

        match Vector128.EqualsAll(isAfter ||| isBefore, Vector128<uint32>.Zero) with
        | true -> Vector128<float32>.Zero
        | false ->
            let afterStep = Vector128.ConvertToSingle(steps.AsInt32()) / Vector128.ConvertToSingle(ahead.AsInt32())
            let two = Vector128.Create 2.0f
            let one = Vector128.Create 1.0f
            let after = ((two * afterStep) - (afterStep * afterStep)) - one
            let beforeStep = -(Vector128.ConvertToSingle(behind.AsInt32()) / Vector128.ConvertToSingle(toCome.AsInt32()))
            let before = ((beforeStep * beforeStep) + (two * beforeStep)) + one
            Vector128.ConditionalSelect(isAfter.AsSingle(), after, Vector128.ConditionalSelect(isBefore.AsSingle(), before, Vector128<float32>.Zero))
