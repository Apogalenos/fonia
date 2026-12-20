namespace Fonia.Primitives

open Fonia.Kernels

/// <summary>
/// Why an excitation is refused.
/// </summary>
type ExcitationFault =
    | RateBelowOne of rate: int
    | WidthOutsideRange of samples: float * least: int * greatest: int

module Excitation =
    let longest = 480000

    /// <summary>
    /// The number of samples a width in seconds is at a rate.
    /// </summary>
    /// <param name="least">The fewest samples allowed.</param>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="seconds">The width in seconds.</param>
    /// <returns>The count, or why the rate or the width is refused.</returns>
    /// <remarks>
    /// A width that is not a number is outside the range.
    /// </remarks>
    let private samplesOf least rate seconds =
        match rate > 0 with
        | false -> Error(RateBelowOne rate)
        | true ->
            let samples = seconds * float rate

            let whole = round samples

            match whole >= float least && whole <= float longest with
            | true -> Ok(int whole)
            | false -> Error(WidthOutsideRange(samples, least, longest))

    /// <summary>
    /// A burst of seeded noise: the first samples of the stream of a key, and silence after them.
    /// </summary>
    /// <param name="key">The key of the noise stream.</param>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="seconds">The length of the burst in seconds, at least one sample and at most 480000.</param>
    /// <returns>The clip, or why it was refused.</returns>
    let noiseBurst key rate seconds =
        samplesOf 1 rate seconds
        |> Result.map (fun count -> Clip.ofSamples rate (Array.init count (fun index -> NoiseSample.sampleAt key (uint64 index))))

    /// <summary>
    /// A smooth pulse: one raised cosine, nought at both ends and one at its middle.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="seconds">The width of the pulse in seconds, at least two samples and at most 480000.</param>
    /// <param name="peak">The height of the middle.</param>
    /// <returns>The clip, or why it was refused.</returns>
    /// <remarks>
    /// Sample n of a width of N samples is the peak times (1 - cos(2 pi n / N)) / 2, the cosine being the engine's own phase-reduced kernel at the phase n over N of a turn, so that the same width gives the same bits on every machine. A hammer of two samples is nearly an impulse of the peak's height at its second sample, which is a pick; a wide one is a soft hammer.
    /// </remarks>
    let hammer rate seconds peak =
        samplesOf 2 rate seconds
        |> Result.map (fun count ->
            let phaseOf index = Phase.ofSteps (uint32 ((int64 index <<< 32) / int64 count))

            Clip.ofSamples
                rate
                (Array.init count (fun index -> peak * (0.5f * (1.0f - PhaseSine.number PhaseSine.cosine (phaseOf index))))))
