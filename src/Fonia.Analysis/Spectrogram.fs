namespace Fonia.Analysis

open System.Numerics

/// <summary>
/// Why a number of samples is not a hop.
/// </summary>
type HopError = HopNotPositive of hop: int

/// <summary>
/// The number of samples from the start of one frame to the start of the next.
/// </summary>
type Hop =
    private
        {
            /// The step in samples, positive.
            HopSamples: int
        }

module Hop =

    /// <summary>
    /// The only maker of a hop.
    /// </summary>
    /// <param name="samples">The step in samples.</param>
    /// <returns>The hop, or the number when it is not positive.</returns>
    let create samples =
        match samples with
        | samples when samples > 0 -> Ok { HopSamples = samples }
        | samples -> Error(HopNotPositive samples)

    /// <summary>
    /// The step in samples.
    /// </summary>
    /// <param name="hop">The hop.</param>
    /// <returns>A positive number.</returns>
    let value hop = hop.HopSamples

    /// <summary>
    /// The hop of half a frame, at least one sample.
    /// </summary>
    /// <param name="size">The frame size.</param>
    /// <returns>Half the frame size, or one sample for a frame of one point.</returns>
    let halfOf size = { HopSamples = max 1 (PointCount.value size / 2) }

    /// <summary>
    /// The hop of a quarter of a frame, at least one sample.
    /// </summary>
    /// <param name="size">The frame size.</param>
    /// <returns>A quarter of the frame size, or one sample for frames of one or two points.</returns>
    let quarterOf size = { HopSamples = max 1 (PointCount.value size / 4) }

module Spectrogram =

    /// <summary>
    /// The magnitudes of the short-time spectrum: each complete frame of the signal, weighted by the periodic Hann
    /// window, transformed, and cut to its bins 0 to size / 2.
    /// </summary>
    /// <param name="size">The frame size.</param>
    /// <param name="hop">The distance between the starts of frames.</param>
    /// <param name="signal">The samples.</param>
    /// <returns>One array of size / 2 + 1 magnitudes per frame; no frames when the signal is shorter than one.</returns>
    /// <remarks>
    /// Frames start at 0, hop, 2 hop, and so on, as long as they lie wholly inside the signal: nothing is padded.
    /// </remarks>
    let magnitudes size hop signal =
        let points = PointCount.value size
        let step = Hop.value hop
        let length = Array.length signal
        let frameCount = if length < points then 0 else 1 + (length - points) / step
        let window = Window.hann size

        Array.init frameCount (fun frame ->
            let start = frame * step

            let spectrum =
                Block.init size (fun index -> Complex(signal[start + index] * window[index], 0.0))
                |> Fourier.forward
                |> Block.points

            Array.init (points / 2 + 1) (fun bin -> Complex.Abs spectrum[bin]))
