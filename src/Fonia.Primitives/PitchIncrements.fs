namespace Fonia.Primitives

open Fonia.Kernels

/// <summary>
/// The increments of a pitch, read by the index of a sample from the start of a block: a function shape for static
/// dispatch, implemented by an immutable struct that holds what the increment needs.
/// </summary>
type IIncrements =
    /// <summary>The steps the phase advances after the sample at an index.</summary>
    /// <param name="index">The index from the start of the block; minus one asks for the increment that led to the first sample.</param>
    /// <returns>The steps.</returns>
    abstract At: index: int -> uint32

/// <summary>
/// The increments of a held pitch, the same for every sample.
/// </summary>
[<Struct>]
type HeldIncrements =
    {
        /// The steps the phase advances after every sample.
        Step: uint32
    }

    interface IIncrements with
        /// <summary>The steps of a held pitch, whatever the index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member increments.At _ = increments.Step

/// <summary>
/// The increments of a gliding pitch, each read from the clock of its sample.
/// </summary>
[<Struct>]
type GlidingIncrements =
    {
        /// The sample rate.
        Rate: SampleRate
        /// The ramp of the frequency, in hertz.
        Frequency: Ramp
        /// The absolute clock of the first sample of the block.
        Clock: int64
    }

    interface IIncrements with
        /// <summary>The steps of the frequency the ramp has at the clock of the sample.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member increments.At index =
            let (Phase.Phase steps) = PhaseIncrement.ofFrequency increments.Rate (Ramp.valueAt increments.Frequency ((increments.Clock + int64 index) * 1L<sample>) * 1.0<hertz>)
            steps
