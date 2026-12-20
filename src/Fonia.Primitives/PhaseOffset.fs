namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics

module PhaseOffset =

    let private magic = 8388608.0f

    let private stepsPerTurn = 4294967296.0f

    /// <summary>
    /// The offset in steps of a value in turns.
    /// </summary>
    /// <param name="turns">The value, in turns.</param>
    /// <returns>The nearest whole number of steps to the value times 2^32, ties to even, modulo 2^32; zero when the value is not finite.</returns>
    /// <remarks>
    /// Rule R3 of docs/spec/phase-conversions.md. A whole number of turns vanishes, a fraction of a turn is a fraction of the
    /// period. The rounding is an addition and a subtraction of 2^23 (the nearest whole number of a magnitude below 2^23,
    /// with the whole number in the sum), once for the turns and once for the steps, and the one conversion to an integer is
    /// of a whole number between 0 and 2^31, which every processor converts alike. Nothing is left to the conversion of a
    /// value out of range.
    /// </remarks>
    let ofNumber turns =
        let bits = BitConverter.SingleToUInt32Bits turns
        let magnitude = BitConverter.UInt32BitsToSingle(bits &&& 0x7FFFFFFFu)

        let fraction =
            match magnitude < magic with
            | true -> magnitude - ((magnitude + magic) - magic)
            | false -> 0.0f

        let scaled = fraction * stepsPerTurn
        let scaledBits = BitConverter.SingleToUInt32Bits scaled
        let scaledMagnitude = BitConverter.UInt32BitsToSingle(scaledBits &&& 0x7FFFFFFFu)

        let whole =
            match scaledMagnitude < magic with
            | true -> (scaledMagnitude + magic) - magic
            | false -> scaledMagnitude

        let steps = uint32 whole

        match (bits ^^^ scaledBits) >>> 31 with
        | 0u -> steps
        | _ -> 0u - steps

    /// <summary>
    /// The offsets in steps of four values in turns.
    /// </summary>
    /// <param name="turns">The four values, in turns.</param>
    /// <returns>The four offsets, each as ofNumber gives it.</returns>
    let ofLanes turns =
        let bits = Vector128.AsUInt32 turns
        let magnitude = (bits &&& Vector128.Create 0x7FFFFFFFu).AsSingle()
        let rounded = (magnitude + Vector128.Create magic) - Vector128.Create magic
        let fraction = Vector128.ConditionalSelect(Vector128.LessThan(magnitude, Vector128.Create magic), magnitude - rounded, Vector128<float32>.Zero)
        let scaled = fraction * Vector128.Create stepsPerTurn
        let scaledBits = scaled.AsUInt32()
        let scaledMagnitude = (scaledBits &&& Vector128.Create 0x7FFFFFFFu).AsSingle()
        let roundedSteps = (scaledMagnitude + Vector128.Create magic) - Vector128.Create magic
        let whole = Vector128.ConditionalSelect(Vector128.LessThan(scaledMagnitude, Vector128.Create magic), roundedSteps, scaledMagnitude)
        let steps = Vector128.ConvertToUInt32 whole
        let negative = Vector128.ShiftRightArithmetic((bits ^^^ scaledBits).AsInt32(), 31).AsUInt32()
        (steps ^^^ negative) - negative
