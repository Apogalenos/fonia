namespace Fonia.Primitives

open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// The phase-modulated operator as a body over a phase that runs on: a held pitch.
/// </summary>
[<Struct>]
type HeldOperator =
    {
        /// The steps the phase advances after every sample.
        Step: uint32
        /// The index, in turns of phase for a modulating value of one.
        Index: float32
    }

    interface IModulatedBody with
        /// <summary>The sine of the phase moved by the modulating value times the index.</summary>
        /// <param name="steps">The steps of the carrier's phase.</param>
        /// <param name="modulation">The modulating value.</param>
        /// <returns>The sine.</returns>
        member body.Number(steps, modulation) =
            PhaseSine.number PhaseSine.sine (Phase.ofSteps (steps + PhaseOffset.ofNumber (modulation * body.Index)))

        /// <summary>The sines of four phases moved by four modulating values times the index.</summary>
        /// <param name="steps">The steps of four carrier phases.</param>
        /// <param name="modulation">The four modulating values.</param>
        /// <returns>The sines.</returns>
        member body.Lanes(steps, modulation) =
            PhaseSine.lanes PhaseSine.sine (steps + PhaseOffset.ofLanes (modulation * Vector128.Create body.Index))

        /// <summary>The steps of a held pitch, whatever the index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment _ = body.Step

/// <summary>
/// The phase-modulated operator as a body over a phase that runs on: a gliding pitch.
/// </summary>
[<Struct>]
type GlidingOperator =
    {
        /// The sample rate.
        Rate: SampleRate
        /// The ramp of the frequency, in hertz.
        Frequency: Ramp
        /// The index, in turns of phase for a modulating value of one.
        Index: float32
        /// The absolute clock of the first sample of the block.
        Clock: int64
    }

    interface IModulatedBody with
        /// <summary>The sine of the phase moved by the modulating value times the index.</summary>
        /// <param name="steps">The steps of the carrier's phase.</param>
        /// <param name="modulation">The modulating value.</param>
        /// <returns>The sine.</returns>
        member body.Number(steps, modulation) =
            PhaseSine.number PhaseSine.sine (Phase.ofSteps (steps + PhaseOffset.ofNumber (modulation * body.Index)))

        /// <summary>The sines of four phases moved by four modulating values times the index.</summary>
        /// <param name="steps">The steps of four carrier phases.</param>
        /// <param name="modulation">The four modulating values.</param>
        /// <returns>The sines.</returns>
        member body.Lanes(steps, modulation) =
            PhaseSine.lanes PhaseSine.sine (steps + PhaseOffset.ofLanes (modulation * Vector128.Create body.Index))

        /// <summary>The steps of the frequency the ramp has at the clock of the sample.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index =
            let (Phase.Phase steps) = PhaseIncrement.ofFrequency body.Rate (Ramp.valueAt body.Frequency ((body.Clock + int64 index) * 1L<sample>) * 1.0<hertz>)
            steps

/// <summary>
/// The phase-modulated operator as a body whose carrier pitch is a signal: each sample advances the carrier's phase by the increment of its own frequency.
/// </summary>
[<Struct>]
type DrivenOperator =
    {
        /// The increments of the samples of the block.
        DrivenBy: DrivenIncrements
        /// The modulation index, in turns per unit of the modulating signal.
        Index: float32
    }

    interface IModulatedBody with
        /// <summary>The sine at the carrier's phase moved by a modulating value.</summary>
        /// <param name="steps">The carrier's steps.</param>
        /// <param name="modulation">The modulating value.</param>
        /// <returns>The sine.</returns>
        member body.Number(steps, modulation) =
            PhaseSine.number PhaseSine.sine (Phase.ofSteps (steps + PhaseOffset.ofNumber (modulation * body.Index)))

        /// <summary>The sine at four carrier phases moved by four modulating values.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <param name="modulation">The four modulating values.</param>
        /// <returns>The four sines.</returns>
        member body.Lanes(steps, modulation) =
            PhaseSine.lanes PhaseSine.sine (steps + PhaseOffset.ofLanes (modulation * Vector128.Create body.Index))

        /// <summary>The steps of the frequency of the sample at the index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = DrivenIncrements.at body.DrivenBy index

module PhaseModulation =

    /// <summary>
    /// Fills a block with the sine of a carrier's phase moved by modulating values, one sample at a time: the oracle of the
    /// vector form.
    /// </summary>
    /// <param name="pitch">How the carrier's pitch moves.</param>
    /// <param name="index">The index: the modulating value, in turns of phase, that a modulating value of one gives.</param>
    /// <param name="phase">The carrier's phase at the first sample: the state the previous block returned.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="modulation">The modulating values, one for each sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The carrier's phase after the last sample written: the state for the next block.</returns>
    /// <remarks>
    /// The sample is the phase sine of the carrier's integer phase plus the offset of the modulating value times the index
    /// (docs/spec/phase-conversions.md, R3): the offset is an exact integer, so the phase that runs on is the carrier's alone
    /// and a block cut anywhere gives the same bits. As many samples are written as both spans hold.
    /// </remarks>
    let fillNumbers pitch index phase clock modulation target =
        match pitch with
        | Held(Phase.Phase step) -> BlockApplication.unfoldModulatedNumbers { Step = step; Index = index } phase modulation target
        | Gliding(rate, frequency) -> BlockApplication.unfoldModulatedNumbers { Rate = rate; Frequency = frequency; Index = index; Clock = clock / 1L<sample> } phase modulation target

    /// <summary>
    /// Fills a block with the sine of a carrier's phase moved by modulating values, four samples at a time.
    /// </summary>
    /// <param name="pitch">How the carrier's pitch moves.</param>
    /// <param name="index">The index: the modulating value, in turns of phase, that a modulating value of one gives.</param>
    /// <param name="phase">The carrier's phase at the first sample: the state the previous block returned.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="modulation">The modulating values, one for each sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The carrier's phase after the last sample written, as fillNumbers gives it.</returns>
    let fillLanes pitch index phase clock modulation target =
        match pitch with
        | Held(Phase.Phase step) -> BlockApplication.unfoldModulatedLanes { Step = step; Index = index } phase modulation target
        | Gliding(rate, frequency) -> BlockApplication.unfoldModulatedLanes { Rate = rate; Frequency = frequency; Index = index; Clock = clock / 1L<sample> } phase modulation target

    /// <summary>
    /// Fills a block with the operator whose carrier's pitch is a signal, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The carrier's frequency of each sample, in hertz; as many as the block.</param>
    /// <param name="index">The modulation index, in turns per unit of the modulating signal.</param>
    /// <param name="phase">The carrier's phase at the first sample.</param>
    /// <param name="modulation">The modulating block.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The carrier's phase of the sample after the last.</returns>
    let fillDrivenNumbers rate frequencies index phase modulation target =
        BlockApplication.unfoldModulatedNumbers { DrivenBy = { Rate = rate; Frequencies = frequencies }; Index = index } phase modulation target

    /// <summary>
    /// Fills a block with the operator whose carrier's pitch is a signal, four samples at a time.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The carrier's frequency of each sample, in hertz; as many as the block.</param>
    /// <param name="index">The modulation index, in turns per unit of the modulating signal.</param>
    /// <param name="phase">The carrier's phase at the first sample.</param>
    /// <param name="modulation">The modulating block.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The carrier's phase of the sample after the last, as fillDrivenNumbers gives it.</returns>
    let fillDrivenLanes rate frequencies index phase modulation target =
        BlockApplication.unfoldModulatedLanes { DrivenBy = { Rate = rate; Frequencies = frequencies }; Index = index } phase modulation target
