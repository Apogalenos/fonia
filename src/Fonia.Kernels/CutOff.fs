namespace Fonia.Kernels

open System.Runtime.Intrinsics

module CutOff =

    let limit = System.BitConverter.UInt32BitsToSingle 0x0D800000u

    /// <summary>
    /// Applies the cut-off to one number.
    /// </summary>
    /// <param name="value">The state about to be written.</param>
    /// <returns>The value, or positive zero when its magnitude is below the limit.</returns>
    /// <remarks>
    /// ADR-0009: state whose magnitude is below 2 to the power -100 is stored as zero. A value at the limit, an
    /// infinity and a not-a-number are kept.
    /// </remarks>
    let scalar value =
        if abs value < limit then 0.0f else value

    /// <summary>
    /// Applies the cut-off to every lane of a vector, with the same ordered operations as the scalar form.
    /// </summary>
    /// <param name="value">The four states about to be written.</param>
    /// <returns>The lanes, each as the scalar form gives it.</returns>
    let vector value =
        let magnitude = Vector128.Abs value
        let below = Vector128.LessThan(magnitude, Vector128.Create limit)
        Vector128.ConditionalSelect(below, Vector128<float32>.Zero, value)
