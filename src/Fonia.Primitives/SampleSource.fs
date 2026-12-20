namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// An immutable block of single-precision samples and the rate they were recorded at.
/// </summary>
/// <remarks>
/// The representation is private: the samples are kept as their bit patterns, so that two clips are equal and compare by
/// content exactly, a not-a-number with its payload and a minus zero included, and the maker copies what it is given, so
/// nothing a caller holds can change a clip. The rate is carried as it was given; `compile` refuses a clip whose
/// rate is not the render's.
/// </remarks>
type Clip =
    private
        {
            /// The rate the samples were recorded at, in hertz.
            RateHertz: int
            /// The bit pattern of each sample, in order.
            Patterns: uint32[]
        }

module Clip =

    /// <summary>
    /// The clip of some samples at a rate.
    /// </summary>
    /// <param name="rateHertz">The rate in hertz, carried as it is.</param>
    /// <param name="samples">The samples, copied.</param>
    /// <returns>The clip; with no samples it is the empty clip, which is legal and silent.</returns>
    let ofSamples rateHertz samples =
        { RateHertz = rateHertz
          Patterns = Array.map BitConverter.SingleToUInt32Bits samples }

    /// <summary>
    /// The rate a clip was made at.
    /// </summary>
    /// <param name="clip">The clip.</param>
    /// <returns>The rate in hertz.</returns>
    let rate clip = clip.RateHertz

    /// <summary>
    /// The number of samples of a clip.
    /// </summary>
    /// <param name="clip">The clip.</param>
    /// <returns>The count, zero or more.</returns>
    let length clip = Array.length clip.Patterns

    /// <summary>
    /// The bit pattern of one sample.
    /// </summary>
    /// <param name="index">The index of the sample, below the length.</param>
    /// <param name="clip">The clip.</param>
    /// <returns>The sample's single-precision bit pattern, exactly as it was recorded.</returns>
    let patternAt index clip = clip.Patterns[index]

    /// <summary>
    /// The sample at a clock: the clip from its first sample, and silence after its end.
    /// </summary>
    /// <param name="position">The clock.</param>
    /// <param name="clip">The clip.</param>
    /// <returns>The sample, or positive zero for a clock outside the clip.</returns>
    let sampleAt position clip =
        match position >= 0L && position < int64 (Array.length clip.Patterns) with
        | true -> BitConverter.UInt32BitsToSingle clip.Patterns[int position]
        | false -> 0.0f

module SampleSource =

    /// <summary>
    /// A body that gives a clip from a clock over a block generated from the index of each sample.
    /// </summary>
    [<Struct>]
    type private PlaybackBody =
        {
            /// The clip played.
            Clip: Clip
            /// The clock of the first sample of the block.
            Clock: int64
        }

        interface IIndexBody with
            /// <summary>
            /// The sample at the clock of the index, or positive zero after the end of the clip.
            /// </summary>
            /// <param name="index">The index from the start of the block.</param>
            /// <returns>The value.</returns>
            member body.Number index = Clip.sampleAt (body.Clock + int64 index) body.Clip

            /// <summary>
            /// The same value at four consecutive indices.
            /// </summary>
            /// <param name="first">The index of the first lane; the others follow.</param>
            /// <returns>The four values.</returns>
            member body.Lanes first =
                Vector128.Create(
                    Clip.sampleAt (body.Clock + int64 first) body.Clip,
                    Clip.sampleAt (body.Clock + int64 first + 1L) body.Clip,
                    Clip.sampleAt (body.Clock + int64 first + 2L) body.Clip,
                    Clip.sampleAt (body.Clock + int64 first + 3L) body.Clip
                )

    /// <summary>
    /// Fills a block with a clip from a clock, one value at a time.
    /// </summary>
    /// <param name="clip">The clip.</param>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    let fillNumbers clip clock target =
        BlockApplication.fillNumbers
            { Clip = clip
              Clock = clock / 1L<sample> }
            target

    /// <summary>
    /// Fills a block with a clip from a clock, four values at a time.
    /// </summary>
    /// <param name="clip">The clip.</param>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <remarks>
    /// Each lane is the sample at its own clock, so a block cut anywhere gives the same bits as the whole; the samples are
    /// copied as they are and the silence after the end is positive zero.
    /// </remarks>
    let fillLanes clip clock target =
        BlockApplication.fillLanes
            { Clip = clip
              Clock = clock / 1L<sample> }
            target
