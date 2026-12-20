namespace Fonia.Primitives

open Fonia.Kernels

/// <summary>
/// The nine responses of the cookbook's biquad, each with exactly the parameters it reads.
/// </summary>
/// <remarks>
/// The cut-off is in hertz, the gain in decibels. The shelves are in the slope form at S = 1 and have no quality
/// (PITFALLS T-001); the filters without a gain have none.
/// </remarks>
type BiquadKind =
    | Lowpass of cutOff: float * quality: float
    | Highpass of cutOff: float * quality: float
    | BandpassSkirt of cutOff: float * quality: float
    | BandpassPeak of cutOff: float * quality: float
    | Notch of cutOff: float * quality: float
    | Allpass of cutOff: float * quality: float
    | Peaking of cutOff: float * quality: float * gainDb: float
    | Lowshelf of cutOff: float * gainDb: float
    | Highshelf of cutOff: float * gainDb: float

/// <summary>
/// The five coefficients of a biquad, normalised so that the coefficient of the output two samples back is the last.
/// </summary>
type BiquadCoefficients =
    {
        /// The weight of the present input.
        B0: float
        /// The weight of the input one sample back.
        B1: float
        /// The weight of the input two samples back.
        B2: float
        /// The weight of the output one sample back, as it stands on the left of the difference equation.
        A1: float
        /// The weight of the output two samples back, as it stands on the left of the difference equation.
        A2: float
    }

/// <summary>
/// Why a request for coefficients is refused.
/// </summary>
type BiquadFault =
    | CutOffOutsideRange of cutOff: float * highest: float
    | QualityOutsideRange of quality: float * least: float * greatest: float
    | GainOutsideRange of gainDb: float * limit: float

module BiquadCoefficients =

    let leastQuality = 0.001

    let greatestQuality = 1000.0

    let gainLimit = 120.0

    let highestCutOffFraction = 0.45

    let private log2Ten = 3.321928094887362

    /// <summary>
    /// The cookbook's alpha for the seven kinds that read the quality.
    /// </summary>
    /// <param name="sine">The sine of the cookbook's angular cut-off.</param>
    /// <param name="quality">The quality.</param>
    /// <returns>The sine over twice the quality.</returns>
    let private alphaOf sine quality = sine / (2.0 * quality)

    /// <summary>
    /// The linear amplitude of a gain in decibels, from the power-of-two kernel.
    /// </summary>
    /// <param name="gainDb">The gain in decibels.</param>
    /// <returns>The kernel's value at the exponent narrowed once to float32, widened once to float64.</returns>
    let private amplitudeOf gainDb =
        float (PowerOfTwo.number (float32 ((gainDb / 40.0) * log2Ten)))

    /// <summary>
    /// The shelf term of the slope form at S = 1.
    /// </summary>
    /// <param name="sine">The sine of the cookbook's angular cut-off.</param>
    /// <param name="amplitude">The amplitude of the gain.</param>
    /// <returns>Twice the square root of the amplitude times the sine over the square root of two.</returns>
    let private shelfRootOf sine amplitude = (2.0 * sqrt amplitude) * (sine / sqrt 2.0)

    /// <summary>
    /// The six numbers of a kind before normalisation.
    /// </summary>
    type private Unnormalised =
        {
            /// The weight of the present input before normalisation.
            RawB0: float
            /// The weight of the input one sample back before normalisation.
            RawB1: float
            /// The weight of the input two samples back before normalisation.
            RawB2: float
            /// The weight of the present output before normalisation.
            RawA0: float
            /// The weight of the output one sample back before normalisation.
            RawA1: float
            /// The weight of the output two samples back before normalisation.
            RawA2: float
        }

    /// <summary>
    /// The six numbers of a kind before normalisation, computing the quality, gain and shelf values only where the kind carries them.
    /// </summary>
    /// <param name="kind">The response.</param>
    /// <param name="sine">The sine of the cookbook's angular cut-off.</param>
    /// <param name="cosine">The cosine of the cookbook's angular cut-off.</param>
    /// <returns>The six numbers before division by the coefficient of the present output.</returns>
    let private unnormalised kind sine cosine =
        match kind with
        | Lowpass(_, quality) ->
            let alpha = alphaOf sine quality
            { RawB0 = (1.0 - cosine) / 2.0
              RawB1 = 1.0 - cosine
              RawB2 = (1.0 - cosine) / 2.0
              RawA0 = 1.0 + alpha
              RawA1 = -2.0 * cosine
              RawA2 = 1.0 - alpha }
        | Highpass(_, quality) ->
            let alpha = alphaOf sine quality
            { RawB0 = (1.0 + cosine) / 2.0
              RawB1 = -(1.0 + cosine)
              RawB2 = (1.0 + cosine) / 2.0
              RawA0 = 1.0 + alpha
              RawA1 = -2.0 * cosine
              RawA2 = 1.0 - alpha }
        | BandpassSkirt(_, quality) ->
            let alpha = alphaOf sine quality
            { RawB0 = sine / 2.0
              RawB1 = 0.0
              RawB2 = -(sine / 2.0)
              RawA0 = 1.0 + alpha
              RawA1 = -2.0 * cosine
              RawA2 = 1.0 - alpha }
        | BandpassPeak(_, quality) ->
            let alpha = alphaOf sine quality
            { RawB0 = alpha
              RawB1 = 0.0
              RawB2 = -alpha
              RawA0 = 1.0 + alpha
              RawA1 = -2.0 * cosine
              RawA2 = 1.0 - alpha }
        | Notch(_, quality) ->
            let alpha = alphaOf sine quality
            { RawB0 = 1.0
              RawB1 = -2.0 * cosine
              RawB2 = 1.0
              RawA0 = 1.0 + alpha
              RawA1 = -2.0 * cosine
              RawA2 = 1.0 - alpha }
        | Allpass(_, quality) ->
            let alpha = alphaOf sine quality
            { RawB0 = 1.0 - alpha
              RawB1 = -2.0 * cosine
              RawB2 = 1.0 + alpha
              RawA0 = 1.0 + alpha
              RawA1 = -2.0 * cosine
              RawA2 = 1.0 - alpha }
        | Peaking(_, quality, gainDb) ->
            let alpha = alphaOf sine quality
            let amplitude = amplitudeOf gainDb
            { RawB0 = 1.0 + alpha * amplitude
              RawB1 = -2.0 * cosine
              RawB2 = 1.0 - alpha * amplitude
              RawA0 = 1.0 + alpha / amplitude
              RawA1 = -2.0 * cosine
              RawA2 = 1.0 - alpha / amplitude }
        | Lowshelf(_, gainDb) ->
            let amplitude = amplitudeOf gainDb
            let plus = amplitude + 1.0
            let minus = amplitude - 1.0
            let root = shelfRootOf sine amplitude
            { RawB0 = amplitude * (plus - minus * cosine + root)
              RawB1 = (2.0 * amplitude) * (minus - plus * cosine)
              RawB2 = amplitude * (plus - minus * cosine - root)
              RawA0 = plus + minus * cosine + root
              RawA1 = -2.0 * (minus + plus * cosine)
              RawA2 = plus + minus * cosine - root }
        | Highshelf(_, gainDb) ->
            let amplitude = amplitudeOf gainDb
            let plus = amplitude + 1.0
            let minus = amplitude - 1.0
            let root = shelfRootOf sine amplitude
            { RawB0 = amplitude * (plus + minus * cosine + root)
              RawB1 = (-2.0 * amplitude) * (minus + plus * cosine)
              RawB2 = amplitude * (plus + minus * cosine - root)
              RawA0 = plus - minus * cosine + root
              RawA1 = 2.0 * (minus - plus * cosine)
              RawA2 = plus - minus * cosine - root }

    /// <summary>
    /// The cut-off a kind carries.
    /// </summary>
    /// <param name="kind">The response.</param>
    /// <returns>The cut-off in hertz.</returns>
    let private cutOffOf kind =
        match kind with
        | Lowpass(cutOff, _)
        | Highpass(cutOff, _)
        | BandpassSkirt(cutOff, _)
        | BandpassPeak(cutOff, _)
        | Notch(cutOff, _)
        | Allpass(cutOff, _)
        | Peaking(cutOff, _, _)
        | Lowshelf(cutOff, _)
        | Highshelf(cutOff, _) -> cutOff

    /// <summary>
    /// The quality a kind carries, if it has one.
    /// </summary>
    /// <param name="kind">The response.</param>
    /// <returns>The quality, or nothing for a shelf.</returns>
    let private qualityOf kind =
        match kind with
        | Lowpass(_, quality)
        | Highpass(_, quality)
        | BandpassSkirt(_, quality)
        | BandpassPeak(_, quality)
        | Notch(_, quality)
        | Allpass(_, quality)
        | Peaking(_, quality, _) -> Some quality
        | Lowshelf _
        | Highshelf _ -> None

    /// <summary>
    /// The gain a kind carries, if it has one.
    /// </summary>
    /// <param name="kind">The response.</param>
    /// <returns>The gain in decibels, or nothing for a kind without one.</returns>
    let private gainOf kind =
        match kind with
        | Peaking(_, _, gainDb)
        | Lowshelf(_, gainDb)
        | Highshelf(_, gainDb) -> Some gainDb
        | Lowpass _
        | Highpass _
        | BandpassSkirt _
        | BandpassPeak _
        | Notch _
        | Allpass _ -> None

    /// <summary>
    /// The coefficients of one kind at the sample rate.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="kind">The response with its parameters.</param>
    /// <returns>The coefficients, or every refusal.</returns>
    /// <remarks>
    /// The source is R. Bristow-Johnson's "Audio EQ Cookbook" (W3C Working Group Note); the two shelves are in the slope
    /// form at S = 1 and carry no quality (PITFALLS T-001), the six kinds without a gain carry none.
    /// A cut-off is accepted from zero to 0.45 of the sample rate inclusive, a quality from 0.001 to 1000 inclusive,
    /// and a gain from -120 to 120 dB inclusive. Every refusal is collected in the order cut-off, quality, gain, and a
    /// value that fails a positive comparison, including a not-a-number, is refused. The arithmetic is in float64 and its
    /// order is part of the contract:
    /// 1. q is the cut-off divided by the rate in float64, narrowed once to float32.
    /// 2. g is the tangent kernel at q, widened once to float64.
    /// 3. g2 is g squared, d is one plus g2, sine is two g over d and cosine is one minus g2 over d.
    /// 4. A gain's amplitude is the power-of-two kernel at float32 ((gainDb / 40) log2 10), widened once to float64, with plus amplitude plus one and minus amplitude minus one.
    /// 5. The seven kinds with a quality take alpha as sine over twice the quality; the shelves take root as twice sqrt amplitude times (sine over sqrt 2).
    /// 6. Each kind's six numbers follow the cookbook's formulas in the order its branch writes them, with alpha, amplitude and the shelf values computed only where used.
    /// 7. Each number is divided by a0 to give B0, B1, B2, A1 and A2.
    /// </remarks>
    let make rate kind =
        let (SampleRate.Hertz hertz) = rate
        let cutOff = cutOffOf kind
        let highest = highestCutOffFraction * float hertz
        let faults =
            [
                if not (cutOff >= 0.0 && cutOff <= highest) then
                    CutOffOutsideRange(cutOff, highest)
                match qualityOf kind with
                | Some quality when not (quality >= leastQuality && quality <= greatestQuality) ->
                    QualityOutsideRange(quality, leastQuality, greatestQuality)
                | Some _
                | None -> ()
                match gainOf kind with
                | Some gainDb when not (gainDb >= -gainLimit && gainDb <= gainLimit) -> GainOutsideRange(gainDb, gainLimit)
                | Some _
                | None -> ()
            ]
        match faults with
        | [] ->
            let q = float32 (cutOff / float hertz)
            let g = float (Tangent.number q)
            let g2 = g * g
            let d = 1.0 + g2
            let sine = (2.0 * g) / d
            let cosine = (1.0 - g2) / d
            let raw = unnormalised kind sine cosine
            Ok
                { B0 = raw.RawB0 / raw.RawA0
                  B1 = raw.RawB1 / raw.RawA0
                  B2 = raw.RawB2 / raw.RawA0
                  A1 = raw.RawA1 / raw.RawA0
                  A2 = raw.RawA2 / raw.RawA0 }
        | refusals -> Error refusals
