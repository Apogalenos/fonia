namespace Fonia.Primitives

open Fonia.Kernels

/// <summary>
/// The sine oscillator as a body over a phase that runs on: a held pitch, whose increment is the same for every sample.
/// </summary>
[<Struct>]
type HeldSine =
    {
        /// The steps the phase advances after every sample.
        Step: uint32
    }

    interface IUnfoldBody with
        /// <summary>The sine of the phase of some steps.</summary>
        /// <param name="steps">The steps.</param>
        /// <returns>The sine.</returns>
        member _.Number steps = PhaseSine.number PhaseSine.sine (Phase.ofSteps steps)
        /// <summary>The sine of four phases.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <returns>The sines.</returns>
        member _.Lanes steps = PhaseSine.lanes PhaseSine.sine steps
        /// <summary>The steps of a held pitch, whatever the index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment _ = body.Step

/// <summary>
/// The sine oscillator as a body over a phase that runs on: a gliding pitch, whose increment is read from the clock.
/// </summary>
[<Struct>]
type GlidingSine =
    {
        /// The sample rate.
        Rate: SampleRate
        /// The ramp of the frequency, in hertz.
        Frequency: Ramp
        /// The absolute clock of the first sample of the block.
        Clock: int64
    }

    interface IUnfoldBody with
        /// <summary>The sine of the phase of some steps.</summary>
        /// <param name="steps">The steps.</param>
        /// <returns>The sine.</returns>
        member _.Number steps = PhaseSine.number PhaseSine.sine (Phase.ofSteps steps)
        /// <summary>The sine of four phases.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <returns>The sines.</returns>
        member _.Lanes steps = PhaseSine.lanes PhaseSine.sine steps
        /// <summary>The steps of the frequency the ramp has at the clock of the sample.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index =
            let (Phase.Phase steps) = PhaseIncrement.ofFrequency body.Rate (Ramp.valueAt body.Frequency ((body.Clock + int64 index) * 1L<sample>) * 1.0<hertz>)
            steps

/// <summary>
/// The sine oscillator as a body over a phase that runs on, with a pitch that is a signal: each sample advances the phase by the increment of its own frequency.
/// </summary>
[<Struct>]
type DrivenSine =
    {
        /// The increments of the samples of the block.
        DrivenBy: DrivenIncrements
    }

    interface IUnfoldBody with
        /// <summary>The sine of the phase of some steps.</summary>
        /// <param name="steps">The steps.</param>
        /// <returns>The sine.</returns>
        member _.Number steps = PhaseSine.number PhaseSine.sine (Phase.ofSteps steps)
        /// <summary>The sine of four phases.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <returns>The four sines.</returns>
        member _.Lanes steps = PhaseSine.lanes PhaseSine.sine steps
        /// <summary>The steps of the frequency of the sample at the index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = DrivenIncrements.at body.DrivenBy index

module SineOscillator =

    /// <summary>
    /// Fills a block with the sine of a phase that runs on, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="pitch">How the pitch moves.</param>
    /// <param name="phase">The phase of the first sample: the state the previous block returned.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last: the state for the next block.</returns>
    let fillNumbers pitch phase clock target =
        match pitch with
        | Held(Phase.Phase step) -> BlockApplication.unfoldNumbers { Step = step } phase target
        | Gliding(rate, frequency) -> BlockApplication.unfoldNumbers { Rate = rate; Frequency = frequency; Clock = clock / 1L<sample> } phase target

    /// <summary>
    /// Fills a block with the sine of a phase that runs on, four samples at a time.
    /// </summary>
    /// <param name="pitch">How the pitch moves.</param>
    /// <param name="phase">The phase of the first sample: the state the previous block returned.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last, as fillNumbers gives it.</returns>
    /// <remarks>
    /// The phase of sample n is the start plus the exact integer sum of the increments before it, so the phases are those
    /// of the scalar form and the sines of four of them are taken at once with no loss of bit-identity.
    /// </remarks>
    let fillLanes pitch phase clock target =
        match pitch with
        | Held(Phase.Phase step) -> BlockApplication.unfoldLanes { Step = step } phase target
        | Gliding(rate, frequency) -> BlockApplication.unfoldLanes { Rate = rate; Frequency = frequency; Clock = clock / 1L<sample> } phase target

    /// <summary>
    /// Fills a block with the sine of a phase that runs on whose pitch is a signal, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample of the block, in hertz; as many as the block.</param>
    /// <param name="phase">The phase of the first sample: the state the previous block returned.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last: the state for the next block.</returns>
    let fillDrivenNumbers rate frequencies phase target =
        BlockApplication.unfoldNumbers { DrivenBy = { Rate = rate; Frequencies = frequencies } } phase target

    /// <summary>
    /// Fills a block with the sine of a phase that runs on whose pitch is a signal, four samples at a time.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample of the block, in hertz; as many as the block.</param>
    /// <param name="phase">The phase of the first sample: the state the previous block returned.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <returns>The phase of the sample after the last, as fillDrivenNumbers gives it.</returns>
    let fillDrivenLanes rate frequencies phase target =
        BlockApplication.unfoldLanes { DrivenBy = { Rate = rate; Frequencies = frequencies } } phase target
