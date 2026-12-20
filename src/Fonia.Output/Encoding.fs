namespace Fonia.Output

/// <summary>
/// An encoding in which samples leave the engine.
/// </summary>
/// <remarks>
/// Every encoding is little-endian, as a WAV file is; the three targets of the engine (x86-64, ARM64, WebAssembly) are
/// all little-endian, so no byte order is a parameter. A big-endian encoding would be one more case and one more arm.
/// A 32-bit integer made from a float32 carries at most 24 significant bits: the engine's samples hold no more.
/// Specification: docs/spec/output-format.md.
/// </remarks>
type SampleEncoding =
    | FloatingPoint32
    | Integer16
    | Integer24Packed
    | Integer24In32
    | Integer32

module SampleEncoding =

    /// <summary>
    /// The bytes one sample takes in an encoding.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <returns>The number of bytes.</returns>
    let bytesPerSample encoding =
        match encoding with
        | FloatingPoint32 -> 4
        | Integer16 -> 2
        | Integer24Packed -> 3
        | Integer24In32 -> 4
        | Integer32 -> 4

    /// <summary>
    /// The bytes a block of samples needs in an encoding.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <param name="sampleCount">The number of samples.</param>
    /// <returns>The number of bytes, in a 64-bit integer so that no count of samples overflows it.</returns>
    let byteCount encoding sampleCount =
        int64 (bytesPerSample encoding) * int64 sampleCount

    /// <summary>
    /// The number of steps in full scale of an integer encoding: 2 to the power of its bits minus one.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <returns>The scale, or nothing for the floating-point encoding, which has no steps.</returns>
    let integerScale encoding =
        match encoding with
        | FloatingPoint32 -> ValueNone
        | Integer16 -> ValueSome 32768.0
        | Integer24Packed -> ValueSome 8388608.0
        | Integer24In32 -> ValueSome 8388608.0
        | Integer32 -> ValueSome 2147483648.0
