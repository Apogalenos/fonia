namespace Fonia.Primitives

open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// Why a duty was refused.
/// </summary>
type DutyError =
    | NotStrictlyBetweenZeroAndOne of fraction: float

/// <summary>
/// The duty of a pulse: the part of a period for which it is high, strictly between nothing and the whole period, held as
/// a whole number of steps so that the kernel compares integers.
/// </summary>
/// <remarks>
/// The representation is private and the makers validate it once, so no kernel has to handle a duty of zero or of one:
/// the steps are from 1 to 2^32 - 1.
/// </remarks>
[<Struct>]
type Duty =
    private
        {
            /// The steps of the phase at which the pulse falls.
            Threshold: uint32
        }

module Duty =

    let private stepsPerTurn = 4294967296.0

    let private magic = 6755399441055744.0

    /// <summary>
    /// The duty of a fraction of the period.
    /// </summary>
    /// <param name="fraction">The fraction, a double.</param>
    /// <returns>The duty whose steps are the fraction times 2^32 to the nearest whole number, ties to even; an error for a
    /// fraction that is not a number or whose steps would be below 1 or above 2^32 - 1.</returns>
    /// <remarks>
    /// The product with 2^32 is exact, and adding and taking away 1.5 times 2^52 rounds it to the nearest whole number with
    /// ties to even (docs/spec/phase-conversions.md, R0); the whole number is checked to lie in range before it is
    /// converted, so no conversion of the processor is used outside its range.
    /// </remarks>
    let create fraction =
        let rounded = fraction * stepsPerTurn + magic - magic

        match rounded >= 1.0 && rounded <= 4294967295.0 with
        | true -> Ok { Threshold = uint32 rounded }
        | false -> Error(NotStrictlyBetweenZeroAndOne fraction)

    /// <summary>
    /// The duty of a number of steps.
    /// </summary>
    /// <param name="threshold">The steps of the phase at which the pulse falls.</param>
    /// <returns>The duty; an error for zero steps, a duty of nothing.</returns>
    let ofThreshold threshold =
        match threshold with
        | 0u -> Error(NotStrictlyBetweenZeroAndOne 0.0)
        | _ -> Ok { Threshold = threshold }

    /// <summary>
    /// The steps of a duty, for matching in place of an accessor.
    /// </summary>
    /// <param name="duty">The duty.</param>
    /// <returns>The steps.</returns>
    let (|Duty|) duty = duty.Threshold

module PulseWave =

    /// <summary>
    /// The naive pulse at one phase.
    /// </summary>
    /// <param name="threshold">The steps at which the pulse falls.</param>
    /// <param name="steps">The steps of the phase.</param>
    /// <returns>Plus one below the threshold, minus one from it.</returns>
    let naive threshold steps =
        match steps < threshold with
        | true -> 1.0f
        | false -> -1.0f

    /// <summary>
    /// The naive pulse at four phases.
    /// </summary>
    /// <param name="thresholds">The steps at which the pulse falls, in every lane.</param>
    /// <param name="steps">The steps of four phases.</param>
    /// <returns>The four values, each as naive gives it.</returns>
    let naiveOfLanes thresholds steps =
        Vector128.ConditionalSelect(Vector128.LessThan(steps, thresholds).AsSingle(), Vector128.Create 1.0f, Vector128.Create -1.0f)

    /// <summary>
    /// The band-limited pulse at one phase.
    /// </summary>
    /// <param name="threshold">The steps at which the pulse falls.</param>
    /// <param name="steps">The steps of the phase of the sample.</param>
    /// <param name="led">The increment that led to the sample.</param>
    /// <param name="leaving">The increment that leaves the sample.</param>
    /// <returns>The naive pulse of the integer phase, plus the polynomial residual of its step up at the wrap, less the residual
    /// of its step down at the duty.</returns>
    /// <remarks>
    /// The step up at the wrap has a size of +2 and the step down at the duty a size of -2, and the residual of a unit
    /// downward step of size 2 is subtracted from a saw, so the up step adds the residual of the phase and the down step
    /// subtracts the residual of the phase less the threshold. This is the difference of two saws a duty apart,
    /// (2d - 1) - saw(t) + saw(t - d), written so that the constant and the two naive saws are combined first into the
    /// naive pulse: away from the four samples of the two steps the value is the naive pulse, plus or minus one, bit for bit,
    /// and its mean is 2d - 1, that of the reference, because the ones are exact. The mean of the saw form would carry the
    /// rounding of two ramps.
    /// </remarks>
    let number threshold steps led leaving =
        (naive threshold steps + StepResidual.number steps led leaving) - StepResidual.number (steps - threshold) led leaving

    /// <summary>
    /// The band-limited pulse at four phases.
    /// </summary>
    /// <param name="thresholds">The steps at which the pulse falls, in every lane.</param>
    /// <param name="steps">The steps of four phases.</param>
    /// <param name="led">The increments that led to the four samples.</param>
    /// <param name="leaving">The increments that leave the four samples.</param>
    /// <returns>The four values, each as number gives it.</returns>
    let lanes thresholds steps led leaving =
        (naiveOfLanes thresholds steps + StepResidual.lanes steps led leaving) - StepResidual.lanes (steps - thresholds) led leaving

/// <summary>
/// The pulse as a body over a phase that runs on, flanked by the increments of a pitch.
/// </summary>
[<Struct>]
type PulseBody<'I when 'I: struct and 'I :> IIncrements> =
    {
        /// The steps of the phase at which the pulse falls.
        Threshold: uint32
        /// The same steps in every lane of a vector.
        ThresholdOfLanes: Vector128<uint32>
        /// The increments of the pitch.
        Increments: 'I
    }

    interface IUnfoldFlankedBody with
        /// <summary>The pulse at the phase of some steps.</summary>
        /// <param name="steps">The steps.</param>
        /// <param name="led">The increment that led to the sample.</param>
        /// <param name="leaving">The increment that leaves the sample.</param>
        /// <returns>The value.</returns>
        member body.Number(steps, led, leaving) = PulseWave.number body.Threshold steps led leaving
        /// <summary>The pulse at four phases.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <param name="led">The increments that led to the four samples.</param>
        /// <param name="leaving">The increments that leave the four samples.</param>
        /// <returns>The four values.</returns>
        member body.Lanes(steps, led, leaving) = PulseWave.lanes body.ThresholdOfLanes steps led leaving
        /// <summary>The steps the phase advances after the sample at an index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = body.Increments.At index

/// <summary>
/// The pulse as a body whose pitch is a signal: the residual of each sample takes that sample's own increment as the one that led to it and the one that leaves it.
/// </summary>
[<Struct>]
type DrivenPulseBody =
    {
        /// The phase at which the pulse falls, in steps.
        Threshold: uint32
        /// The same threshold in each lane.
        ThresholdOfLanes: Vector128<uint32>
        /// The increments of the samples of the block.
        DrivenBy: DrivenIncrements
    }

    interface IUnfoldFlankedBody with
        /// <summary>The pulse at a phase, the increment of the sample's own frequency standing for the one before and the one after.</summary>
        /// <param name="steps">The steps.</param>
        /// <param name="led">The increment that led to the sample, not used.</param>
        /// <param name="leaving">The increment of the sample's own frequency.</param>
        /// <returns>The value.</returns>
        member body.Number(steps, _, leaving) = PulseWave.number body.Threshold steps leaving leaving
        /// <summary>The pulse at four phases, as Number gives each.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <param name="led">The increments that led to them, not used.</param>
        /// <param name="leaving">The increments of the samples' own frequencies.</param>
        /// <returns>The four values.</returns>
        member body.Lanes(steps, _, leaving) = PulseWave.lanes body.ThresholdOfLanes steps leaving leaving
        /// <summary>The steps of the frequency of the sample at the index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = DrivenIncrements.at body.DrivenBy index

module Pulse =

    /// <summary>
    /// Fills a block with the band-limited pulse of a phase that runs on, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="threshold">The steps of the duty of the pulse, as the pattern of Duty gives them.</param>
    /// <param name="pitch">How the pitch moves.</param>
    /// <param name="phase">The phase of the first sample: the state the previous block returned.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last: the state for the next block.</returns>
    let fillNumbers (Duty.Duty threshold) pitch phase clock target =
        match pitch with
        | Held(Phase.Phase step) -> FlankedApplication.unfoldNumbers { Threshold = threshold; ThresholdOfLanes = Vector128.Create threshold; Increments = { Step = step } } phase target
        | Gliding(rate, frequency) ->
            FlankedApplication.unfoldNumbers { Threshold = threshold; ThresholdOfLanes = Vector128.Create threshold; Increments = { Rate = rate; Frequency = frequency; Clock = clock / 1L<sample> } } phase target

    /// <summary>
    /// Fills a block with the band-limited pulse of a phase that runs on, four samples at a time.
    /// </summary>
    /// <param name="threshold">The steps of the duty of the pulse, as the pattern of Duty gives them.</param>
    /// <param name="pitch">How the pitch moves.</param>
    /// <param name="phase">The phase of the first sample: the state the previous block returned.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last, as fillNumbers gives it.</returns>
    let fillLanes (Duty.Duty threshold) pitch phase clock target =
        match pitch with
        | Held(Phase.Phase step) -> FlankedApplication.unfoldLanes { Threshold = threshold; ThresholdOfLanes = Vector128.Create threshold; Increments = { Step = step } } phase target
        | Gliding(rate, frequency) ->
            FlankedApplication.unfoldLanes { Threshold = threshold; ThresholdOfLanes = Vector128.Create threshold; Increments = { Rate = rate; Frequency = frequency; Clock = clock / 1L<sample> } } phase target

    /// <summary>
    /// Fills a block with the pulse of a phase that runs on whose pitch is a signal, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="threshold">The duty, as the phase at which the pulse falls.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample, in hertz; as many as the block.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last.</returns>
    let fillDrivenNumbers (Duty.Duty threshold) rate frequencies phase target =
        FlankedApplication.unfoldNumbers
            { Threshold = threshold
              ThresholdOfLanes = Vector128.Create threshold
              DrivenBy = { Rate = rate; Frequencies = frequencies } }
            phase
            target

    /// <summary>
    /// Fills a block with the pulse of a phase that runs on whose pitch is a signal, four samples at a time.
    /// </summary>
    /// <param name="threshold">The duty, as the phase at which the pulse falls.</param>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample, in hertz; as many as the block.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last, as fillDrivenNumbers gives it.</returns>
    let fillDrivenLanes (Duty.Duty threshold) rate frequencies phase target =
        FlankedApplication.unfoldLanes
            { Threshold = threshold
              ThresholdOfLanes = Vector128.Create threshold
              DrivenBy = { Rate = rate; Frequencies = frequencies } }
            phase
            target
