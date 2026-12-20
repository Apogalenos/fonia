namespace Fonia.Render

open System
open Fonia.Kernels

module Words =

    /// <summary>
    /// The phase whose steps are the bit pattern of a number in float32.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The phase.</returns>
    let ofSingle value = Phase.ofSteps (BitConverter.SingleToUInt32Bits value)

    /// <summary>
    /// The number in float32 whose bit pattern is the steps of a phase.
    /// </summary>
    /// <param name="steps">The steps of the phase.</param>
    /// <returns>The number.</returns>
    let single (Phase.Phase steps) = BitConverter.UInt32BitsToSingle steps

    /// <summary>
    /// The phase of the low 32 bits of a number in float64.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The phase.</returns>
    let lowOfDouble value = Phase.ofSteps (uint32 (BitConverter.DoubleToUInt64Bits value))

    /// <summary>
    /// The phase of the high 32 bits of a number in float64.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The phase.</returns>
    let highOfDouble value = Phase.ofSteps (uint32 (BitConverter.DoubleToUInt64Bits value >>> 32))

    /// <summary>
    /// The number in float64 whose bit pattern is two phases, the low 32 bits first.
    /// </summary>
    /// <param name="low">The low 32 bits.</param>
    /// <param name="high">The high 32 bits.</param>
    /// <returns>The number.</returns>
    let double (Phase.Phase low) (Phase.Phase high) =
        BitConverter.UInt64BitsToDouble ((uint64 high <<< 32) ||| uint64 low)

    /// <summary>
    /// The phase of a whole number.
    /// </summary>
    /// <param name="value">The whole number.</param>
    /// <returns>The phase.</returns>
    let ofWhole value = Phase.ofSteps (uint32 value)

    /// <summary>
    /// The whole number whose bit pattern is the steps of a phase.
    /// </summary>
    /// <param name="steps">The steps of the phase.</param>
    /// <returns>The whole number.</returns>
    let whole (Phase.Phase steps) = int steps

    /// <summary>
    /// The low word of a count of samples.
    /// </summary>
    /// <param name="value">The count.</param>
    /// <returns>The cell holding the low thirty-two bits.</returns>
    let lowOfCount value = Phase.ofSteps (uint32 (value + 0L))

    /// <summary>
    /// The high word of a count of samples.
    /// </summary>
    /// <param name="value">The count.</param>
    /// <returns>The cell holding the high thirty-two bits.</returns>
    let highOfCount value = Phase.ofSteps (uint32 (uint64 (value + 0L) >>> 32))

    /// <summary>
    /// A count of samples from its two words.
    /// </summary>
    /// <param name="low">The cell of the low word.</param>
    /// <param name="high">The cell of the high word.</param>
    /// <returns>The count.</returns>
    let count (Phase.Phase low) (Phase.Phase high) = int64 ((uint64 high <<< 32) ||| uint64 low)
