namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

module CornerResidual =

    let private perStep = BitConverter.UInt32BitsToSingle 0x31000000u

    let private sixth = 6.0f

    /// <summary>
    /// The size of the correction of a corner whose slope changes by eight in a period, at a distance from the corner.
    /// </summary>
    /// <param name="distance">The steps between the sample and the corner, below the reach.</param>
    /// <param name="reach">The reach of the increment, from 1 to 2^31 - 1.</param>
    /// <returns>The correction, always positive: 8 dt (1 - |t - tc| / dt)^3 / 6, dt being the reach over 2^32.</returns>
    let private size distance reach =
        let y = float32 (int (reach - distance)) / float32 (int reach)
        (float32 (int reach) * perStep) * (((y * y) * y) / sixth)

    /// <summary>
    /// The correction of one corner at one phase, to be added for a corner where the slope rises by eight and subtracted
    /// where it falls by eight.
    /// </summary>
    /// <param name="steps">The steps of the phase counted from the corner: the phase of the sample less the corner's.</param>
    /// <param name="led">The increment that led to the sample.</param>
    /// <param name="leaving">The increment that leaves the sample.</param>
    /// <returns>Zero outside the window, else the size of the correction.</returns>
    /// <remarks>
    /// A corner is a change of slope. The step residual is the sampling of the step smoothed by a triangular kernel of half-width
    /// dt (StepResidual); the unit ramp (t - tc) for t above tc smoothed by the same kernel differs from it by the integral of
    /// the step's correction, and that integral is (1 - |x|)^3 / 6 in the window |x| below one, with x = (t - tc) / dt, times
    /// dt, and zero outside it; a slope change of s multiplies it by s. The derivation is that of P2.S12;
    /// the form is the two-sample polynomial BLAMP, the integral of the polynomial BLEP
    /// (F. Esqueda, V. Valimaki and S. Bilbao, "Rounding corners with BLAMP", Proc. DAFx-16, 2016, cited from memory and not
    /// read again: the sheet derives the form from the step residual so that it does not rest on the citation). The window after the corner uses the increment that led to the
    /// sample and the window before it the one that leaves it, as the step residual does, and the sample on the corner is
    /// after it. The distance in steps is converted from a signed 32-bit integer below 2^31, rounding to nearest with ties to
    /// even; every operation is one float32 operation in the order written.
    /// </remarks>
    let number steps led leaving =
        let ahead = StepResidual.reach led
        let toCome = StepResidual.reach leaving
        let behind = 0u - steps

        match steps < ahead, behind <> 0u && behind < toCome with
        | true, _ -> size steps ahead
        | false, true -> size behind toCome
        | false, false -> 0.0f

    /// <summary>
    /// The correction of one corner at four phases.
    /// </summary>
    /// <param name="steps">The steps of four phases counted from the corner.</param>
    /// <param name="led">The increments that led to the four samples.</param>
    /// <param name="leaving">The increments that leave the four samples.</param>
    /// <returns>The four corrections, each as number gives it.</returns>
    /// <remarks>
    /// The cubic is taken in every lane, and the same ordered selection as number picks the window after, then the window
    /// before, then zero.
    /// </remarks>
    let lanes steps led leaving =
        let ahead = StepResidual.reachOfLanes led
        let toCome = StepResidual.reachOfLanes leaving
        let behind = Vector128<uint32>.Zero - steps
        let six = Vector128.Create sixth
        let reachAhead = Vector128.ConvertToSingle(ahead.AsInt32())
        let reachToCome = Vector128.ConvertToSingle(toCome.AsInt32())
        let after = Vector128.ConvertToSingle((ahead - steps).AsInt32()) / reachAhead
        let before = Vector128.ConvertToSingle((toCome - behind).AsInt32()) / reachToCome
        let afterSize = (reachAhead * Vector128.Create perStep) * (((after * after) * after) / six)
        let beforeSize = (reachToCome * Vector128.Create perStep) * (((before * before) * before) / six)
        let isAfter = Vector128.LessThan(steps, ahead)
        let isBefore = Vector128.GreaterThan(behind, Vector128<uint32>.Zero) &&& Vector128.LessThan(behind, toCome)

        Vector128.ConditionalSelect(isAfter.AsSingle(), afterSize, Vector128.ConditionalSelect(isBefore.AsSingle(), beforeSize, Vector128<float32>.Zero))

module TriangleWave =

    let private perStep = BitConverter.UInt32BitsToSingle 0x30800000u

    let private quarter = 0x40000000u

    let private threeQuarters = 0xC0000000u

    /// <summary>
    /// The naive triangle at one phase.
    /// </summary>
    /// <param name="steps">The steps of the phase.</param>
    /// <returns>The triangle that is zero and rising at the start of the period, with its peak of plus one a quarter of the
    /// period on and its trough of minus one three quarters on, rounded once to float32.</returns>
    /// <remarks>
    /// The distance of the phase from the trough is the magnitude of the signed integer of the phase a quarter on, and the
    /// triangle is that distance less a quarter of the period, scaled by 2^-30: an exact integer, rounded once. The magnitude
    /// of the most negative integer, which is the peak, does not fit and is taken as the largest integer, which rounds to the
    /// same float32.
    /// </remarks>
    let naive steps =
        let distance =
            match int (steps + quarter) with
            | Int32.MinValue -> Int32.MaxValue
            | signed -> abs signed

        float32 (distance - 0x40000000) * perStep

    /// <summary>
    /// The naive triangle at four phases.
    /// </summary>
    /// <param name="steps">The steps of four phases.</param>
    /// <returns>The four values, each as naive gives it.</returns>
    let naiveOfLanes steps =
        let distance = Vector128.Min(Vector128.Abs((steps + Vector128.Create quarter).AsInt32()).AsUInt32(), Vector128.Create 0x7FFFFFFFu).AsInt32()
        Vector128.ConvertToSingle(distance - Vector128.Create 0x40000000) * Vector128.Create perStep

    /// <summary>
    /// The band-limited triangle at one phase.
    /// </summary>
    /// <param name="steps">The steps of the phase of the sample.</param>
    /// <param name="led">The increment that led to the sample.</param>
    /// <param name="leaving">The increment that leaves the sample.</param>
    /// <returns>The naive triangle, less the correction at the peak, plus the correction at the trough.</returns>
    let number steps led leaving =
        (naive steps - CornerResidual.number (steps - quarter) led leaving) + CornerResidual.number (steps - threeQuarters) led leaving

    /// <summary>
    /// The band-limited triangle at four phases.
    /// </summary>
    /// <param name="steps">The steps of four phases.</param>
    /// <param name="led">The increments that led to the four samples.</param>
    /// <param name="leaving">The increments that leave the four samples.</param>
    /// <returns>The four values, each as number gives it.</returns>
    let lanes steps led leaving =
        (naiveOfLanes steps - CornerResidual.lanes (steps - Vector128.Create quarter) led leaving) + CornerResidual.lanes (steps - Vector128.Create threeQuarters) led leaving

/// <summary>
/// The triangle as a body over a phase that runs on, flanked by the increments of a pitch.
/// </summary>
[<Struct>]
type TriangleBody<'I when 'I: struct and 'I :> IIncrements> =
    {
        /// The increments of the pitch.
        Increments: 'I
    }

    interface IUnfoldFlankedBody with
        /// <summary>The triangle at the phase of some steps.</summary>
        /// <param name="steps">The steps.</param>
        /// <param name="led">The increment that led to the sample.</param>
        /// <param name="leaving">The increment that leaves the sample.</param>
        /// <returns>The value.</returns>
        member _.Number(steps, led, leaving) = TriangleWave.number steps led leaving
        /// <summary>The triangle at four phases.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <param name="led">The increments that led to the four samples.</param>
        /// <param name="leaving">The increments that leave the four samples.</param>
        /// <returns>The four values.</returns>
        member _.Lanes(steps, led, leaving) = TriangleWave.lanes steps led leaving
        /// <summary>The steps the phase advances after the sample at an index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = body.Increments.At index

/// <summary>
/// The triangle as a body whose pitch is a signal: the residual of each sample takes that sample's own increment as the one that led to it and the one that leaves it.
/// </summary>
[<Struct>]
type DrivenTriangleBody =
    {
        /// The increments of the samples of the block.
        DrivenBy: DrivenIncrements
    }

    interface IUnfoldFlankedBody with
        /// <summary>The triangle at a phase, the increment of the sample's own frequency standing for the one before and the one after.</summary>
        /// <param name="steps">The steps.</param>
        /// <param name="led">The increment that led to the sample, not used.</param>
        /// <param name="leaving">The increment of the sample's own frequency.</param>
        /// <returns>The value.</returns>
        member _.Number(steps, _, leaving) = TriangleWave.number steps leaving leaving
        /// <summary>The triangle at four phases, as Number gives each.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <param name="led">The increments that led to them, not used.</param>
        /// <param name="leaving">The increments of the samples' own frequencies.</param>
        /// <returns>The four values.</returns>
        member _.Lanes(steps, _, leaving) = TriangleWave.lanes steps leaving leaving
        /// <summary>The steps of the frequency of the sample at the index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = DrivenIncrements.at body.DrivenBy index

module Triangle =

    /// <summary>
    /// Fills a block with the band-limited triangle of a phase that runs on, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="pitch">How the pitch moves.</param>
    /// <param name="phase">The phase of the first sample: the state the previous block returned.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last: the state for the next block.</returns>
    let fillNumbers pitch phase clock target =
        match pitch with
        | Held(Phase.Phase step) -> FlankedApplication.unfoldNumbers { Increments = { Step = step } } phase target
        | Gliding(rate, frequency) ->
            FlankedApplication.unfoldNumbers { Increments = { Rate = rate; Frequency = frequency; Clock = clock / 1L<sample> } } phase target

    /// <summary>
    /// Fills a block with the band-limited triangle of a phase that runs on, four samples at a time.
    /// </summary>
    /// <param name="pitch">How the pitch moves.</param>
    /// <param name="phase">The phase of the first sample: the state the previous block returned.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last, as fillNumbers gives it.</returns>
    let fillLanes pitch phase clock target =
        match pitch with
        | Held(Phase.Phase step) -> FlankedApplication.unfoldLanes { Increments = { Step = step } } phase target
        | Gliding(rate, frequency) ->
            FlankedApplication.unfoldLanes { Increments = { Rate = rate; Frequency = frequency; Clock = clock / 1L<sample> } } phase target

    /// <summary>
    /// Fills a block with the triangle of a phase that runs on whose pitch is a signal, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample, in hertz; as many as the block.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last.</returns>
    let fillDrivenNumbers rate frequencies phase target =
        FlankedApplication.unfoldNumbers { DrivenBy = { Rate = rate; Frequencies = frequencies } } phase target

    /// <summary>
    /// Fills a block with the triangle of a phase that runs on whose pitch is a signal, four samples at a time.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample, in hertz; as many as the block.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last, as fillDrivenNumbers gives it.</returns>
    let fillDrivenLanes rate frequencies phase target =
        FlankedApplication.unfoldLanes { DrivenBy = { Rate = rate; Frequencies = frequencies } } phase target
