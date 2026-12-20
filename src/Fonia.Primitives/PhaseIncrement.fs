namespace Fonia.Primitives

open System
open Fonia.Kernels

module PhaseIncrement =

    let private stepsPerTurn = 4294967296.0

    let private limit = 1125899906842624.0

    let private magic = 6755399441055744.0

    let private magicPattern = 0x4338000000000000L

    /// <summary>
    /// The increment of a frequency at a sample rate.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency in hertz (docs/spec/phase-conversions.md, R1); negative runs the phase backwards.</param>
    /// <returns>The frequency times 2 to the power 32 over the rate, to the nearest whole number with ties to even,
    /// modulo 2 to the power 32; zero for a quotient that is not a number or has a magnitude of 2 to the power 50 or
    /// more.</returns>
    /// <remarks>
    /// The quotient is computed in double as (frequency times 2^32) over the rate, so it is the double nearest the
    /// exact rational and its rounding differs from the exact rational's only when a half-integer lies between the two.
    /// Adding and taking away 1.5 times 2^52 rounds the quotient to the nearest whole number, ties to even, with the
    /// whole number in the low bits of the sum; no conversion of the processor is used. Half the rate gives 2^31 and
    /// above it the increment wraps, so a frequency sounds as the one it aliases to.
    /// </remarks>
    let ofFrequency (SampleRate.Hertz rate) frequency =
        let quotient = frequency / 1.0<hertz> * stepsPerTurn / float rate

        match abs quotient < limit with
        | true -> Phase.ofSteps (uint32 (BitConverter.DoubleToInt64Bits(quotient + magic) - magicPattern))
        | false -> Phase.zero

    /// <summary>
    /// The increment of one sample of a frequency signal at a sample rate.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The sample of the frequency signal, in hertz, as the signal holds it.</param>
    /// <returns>The increment of the frequency held within minus and plus half the rate, a not-a-number as no motion (docs/spec/phase-conversions.md, R4).</returns>
    /// <remarks>
    /// The sample is widened to a double exactly, then held to the closed range the role frequency gives, then converted as
    /// ofFrequency converts: inside the range the result is the held oscillator's increment bit for bit, and an infinity is held
    /// to the bound of its sign. A not-a-number is no motion, as R1 gives a quotient that is not a number.
    /// </remarks>
    let ofSignal rate frequency =
        let (SampleRate.Hertz hertz) = rate
        let widened = float (frequency * 1.0f)
        let half = float hertz / 2.0

        match Double.IsNaN widened with
        | true -> Phase.zero
        | false -> ofFrequency rate (min half (max -half widened) * 1.0<hertz>)
