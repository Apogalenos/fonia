namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

module SawWave =

    let private perStep = BitConverter.UInt32BitsToSingle 0x30000000u

    /// <summary>
    /// The naive saw at one phase.
    /// </summary>
    /// <param name="steps">The steps of the phase.</param>
    /// <returns>2t - 1 rounded once to float32.</returns>
    /// <remarks>
    /// The naive saw is 2t - 1, rising, with its step down at the wrap (tools/oracles/sets/shapes.md). It is the signed
    /// integer of the phase with its top bit flipped, converted to float32 (one rounding, to nearest with ties to even)
    /// and scaled by 2^-31, so it is the exact value rounded once. Away from the two samples of a step the residual is
    /// exactly zero and the band-limited saw is the naive one, bit for bit.
    /// </remarks>
    let naive steps = float32 (int (steps ^^^ 0x80000000u)) * perStep

    /// <summary>
    /// The naive saw at four phases.
    /// </summary>
    /// <param name="steps">The steps of four phases.</param>
    /// <returns>The four values, each as naive gives it.</returns>
    let naiveOfLanes steps =
        Vector128.ConvertToSingle((steps ^^^ Vector128.Create 0x80000000u).AsInt32()) * Vector128.Create perStep

    /// <summary>
    /// The band-limited saw at one phase.
    /// </summary>
    /// <param name="steps">The steps of the phase of the sample.</param>
    /// <param name="led">The increment that led to the sample.</param>
    /// <param name="leaving">The increment that leaves the sample.</param>
    /// <returns>The naive saw less the residual of its step.</returns>
    let number steps led leaving = naive steps - StepResidual.number steps led leaving

    /// <summary>
    /// The band-limited saw at four phases.
    /// </summary>
    /// <param name="steps">The steps of four phases.</param>
    /// <param name="led">The increments that led to the four samples.</param>
    /// <param name="leaving">The increments that leave the four samples.</param>
    /// <returns>The four values, each as number gives it.</returns>
    let lanes steps led leaving = naiveOfLanes steps - StepResidual.lanes steps led leaving

/// <summary>
/// The saw as a body over a phase that runs on, flanked by the increments of a pitch.
/// </summary>
[<Struct>]
type SawBody<'I when 'I: struct and 'I :> IIncrements> =
    {
        /// The increments of the pitch.
        Increments: 'I
    }

    interface IUnfoldFlankedBody with
        /// <summary>The saw at the phase of some steps.</summary>
        /// <param name="steps">The steps.</param>
        /// <param name="led">The increment that led to the sample.</param>
        /// <param name="leaving">The increment that leaves the sample.</param>
        /// <returns>The value.</returns>
        member _.Number(steps, led, leaving) = SawWave.number steps led leaving
        /// <summary>The saw at four phases.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <param name="led">The increments that led to the four samples.</param>
        /// <param name="leaving">The increments that leave the four samples.</param>
        /// <returns>The four values.</returns>
        member _.Lanes(steps, led, leaving) = SawWave.lanes steps led leaving
        /// <summary>The steps the phase advances after the sample at an index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = body.Increments.At index

/// <summary>
/// The saw as a body whose pitch is a signal: the residual of each sample takes that sample's own increment as the one that led to it and the one that leaves it.
/// </summary>
[<Struct>]
type DrivenSawBody =
    {
        /// The increments of the samples of the block.
        DrivenBy: DrivenIncrements
    }

    interface IUnfoldFlankedBody with
        /// <summary>The saw at a phase, the increment of the sample's own frequency standing for the one before and the one after.</summary>
        /// <param name="steps">The steps.</param>
        /// <param name="led">The increment that led to the sample, not used.</param>
        /// <param name="leaving">The increment of the sample's own frequency.</param>
        /// <returns>The value.</returns>
        member _.Number(steps, _, leaving) = SawWave.number steps leaving leaving
        /// <summary>The saw at four phases, as Number gives each.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <param name="led">The increments that led to them, not used.</param>
        /// <param name="leaving">The increments of the samples' own frequencies.</param>
        /// <returns>The four values.</returns>
        member _.Lanes(steps, _, leaving) = SawWave.lanes steps leaving leaving
        /// <summary>The steps of the frequency of the sample at the index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = DrivenIncrements.at body.DrivenBy index

module Saw =

    /// <summary>
    /// Fills a block with the band-limited saw of a phase that runs on, one sample at a time: the oracle of the vector form.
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
    /// Fills a block with the band-limited saw of a phase that runs on, four samples at a time.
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
    /// Fills a block with the saw of a phase that runs on whose pitch is a signal, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample, in hertz; as many as the block.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last.</returns>
    let fillDrivenNumbers rate frequencies phase target =
        FlankedApplication.unfoldNumbers { DrivenBy = { Rate = rate; Frequencies = frequencies } } phase target

    /// <summary>
    /// Fills a block with the saw of a phase that runs on whose pitch is a signal, four samples at a time.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequencies">The frequency of each sample, in hertz; as many as the block.</param>
    /// <param name="phase">The phase of the first sample.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The phase of the sample after the last, as fillDrivenNumbers gives it.</returns>
    let fillDrivenLanes rate frequencies phase target =
        FlankedApplication.unfoldLanes { DrivenBy = { Rate = rate; Frequencies = frequencies } } phase target
