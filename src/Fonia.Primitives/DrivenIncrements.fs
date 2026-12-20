namespace Fonia.Primitives

open System
open Fonia.Kernels

/// <summary>
/// The increments of a pitch that is a signal: the increment of each sample's own frequency.
/// </summary>
[<Struct>]
type DrivenIncrements =
    {
        /// The sample rate.
        Rate: SampleRate
        /// The frequency of each sample of the block, in hertz.
        Frequencies: ReadOnlyMemory<float32>
    }

module DrivenIncrements =

    /// <summary>
    /// The steps the phase advances after the sample at an index, from that sample's own frequency.
    /// </summary>
    /// <param name="increments">The rate and the frequencies of the block.</param>
    /// <param name="index">The index from the start of the block; an index outside the block, such as minus one, asks for nothing the block holds and gives no motion.</param>
    /// <returns>The steps by R4 of docs/spec/phase-conversions.md.</returns>
    let at increments index =
        match index >= 0 && index < increments.Frequencies.Length with
        | true ->
            let (Phase.Phase steps) = PhaseIncrement.ofSignal increments.Rate increments.Frequencies.Span[index]
            steps
        | false -> 0u
