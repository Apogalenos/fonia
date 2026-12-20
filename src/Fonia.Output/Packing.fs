namespace Fonia.Output

open System
open System.Buffers.Binary
open Fonia.Primitives

/// <summary>
/// Why a block was not packed.
/// </summary>
type PackRefusal =
    | TargetTooShort of needed: int64 * given: int
    | DitherNotApplicable of encoding: SampleEncoding
    | SourceNotWholeFrames of length: int
    | ChannelsNotPositive of channels: int

module Packing =

    /// <summary>
    /// The integer code of a sample in an integer encoding.
    /// </summary>
    /// <param name="scale">The steps in full scale of the encoding.</param>
    /// <param name="offset">The dither, in steps, added before the clip; zero for none.</param>
    /// <param name="sample">The sample, full scale being plus and minus one.</param>
    /// <returns>The code, from minus the scale to the scale less one; zero for a sample that is not a number.</returns>
    let quantise scale offset sample =
        match sample with
        | notANumber when Single.IsNaN notANumber -> 0L
        | number ->
            let offered = float number * scale + offset
            let clipped = min (max offered (-scale)) (scale - 1.0)
            int64 (Math.Round(clipped, MidpointRounding.ToEven))

    /// <summary>
    /// Writes each frame of the source into the target at its index until the block is done.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <param name="dither">The dither.</param>
    /// <param name="position">The position in the stream of the block's first frame.</param>
    /// <param name="stride">The bytes from the start of one sample to the start of the next.</param>
    /// <param name="frames">The number of frames to write.</param>
    /// <param name="step">The samples from one frame's sample to the next in the source.</param>
    /// <param name="sourceFrom">The index in the source of the first frame's sample.</param>
    /// <param name="targetFrom">The index in the target of the first frame's sample.</param>
    /// <param name="source">The samples, the frame's sample at the index times the step after the first.</param>
    /// <param name="target">The bytes written.</param>
    /// <param name="index">The index of the frame to write.</param>
    [<TailCall>]
    let rec private writeSamples encoding dither position stride frames step sourceFrom targetFrom (source: ReadOnlySpan<float32>) (target: Span<byte>) index =
        match index with
        | index when index >= frames -> ()
        | index ->
            let offset = Dither.offsetAt dither (position + uint64 index * 1UL<sample>)
            let sample = source[sourceFrom + index * step]

            match encoding with
            | FloatingPoint32 ->
                BinaryPrimitives.WriteUInt32LittleEndian(target.Slice(targetFrom + index * stride), BitConverter.SingleToUInt32Bits sample)
            | Integer16 ->
                let code = quantise 32768.0 offset sample
                BinaryPrimitives.WriteInt16LittleEndian(target.Slice(targetFrom + index * stride), int16 code)
            | Integer24Packed ->
                let code = quantise 8388608.0 offset sample
                BinaryPrimitives.WriteUInt16LittleEndian(target.Slice(targetFrom + index * stride), uint16 (code &&& 0xFFFFL))
                target.Slice(targetFrom + index * stride + 2, 1).Fill(byte ((code >>> 16) &&& 0xFFL))
            | Integer24In32 ->
                let code = quantise 8388608.0 offset sample
                BinaryPrimitives.WriteUInt32LittleEndian(target.Slice(targetFrom + index * stride), uint32 ((code <<< 8) &&& 0xFFFFFFFFL))
            | Integer32 ->
                let code = quantise 2147483648.0 offset sample
                BinaryPrimitives.WriteInt32LittleEndian(target.Slice(targetFrom + index * stride), int32 code)

            writeSamples encoding dither position stride frames step sourceFrom targetFrom source target (index + 1)

    /// <summary>
    /// Writes a block of samples as the bytes of an encoding, with a dither added before the quantising, each sample a stride after the last.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <param name="dither">The dither.</param>
    /// <param name="position">The position in the stream of the block's first sample.</param>
    /// <param name="stride">The bytes from the start of one sample to the start of the next, at least the width of the encoding.</param>
    /// <param name="source">The samples.</param>
    /// <param name="target">The bytes written from index zero; any bytes between the samples or beyond the block's are left alone.</param>
    /// <returns>The refusal when the target is too short for the last sample or a dither is asked for the floating-point encoding, and then nothing is written; otherwise unit.</returns>
    /// <remarks>
    /// A stride that is the width of the encoding packs the samples one after another; a stride of two widths, with the target sliced by one width for the second channel, interleaves two channels of a frame. Specification: docs/spec/output-format.md, rule C4.
    /// </remarks>
    let packStrided encoding dither position stride (source: ReadOnlySpan<float32>) (target: Span<byte>) =
        match (encoding, dither) with
        | FloatingPoint32, Triangular _ -> Error(DitherNotApplicable encoding)
        | (FloatingPoint32 | Integer16 | Integer24Packed | Integer24In32 | Integer32), (NoDither | Triangular _) ->
            let width = SampleEncoding.bytesPerSample encoding

            let needed =
                match source.Length with
                | 0 -> 0L
                | length -> int64 (length - 1) * int64 stride + int64 width

            match int64 target.Length with
            | held when held < needed -> Error(TargetTooShort(needed, target.Length))
            | _ ->
                writeSamples encoding dither position stride source.Length 1 0 0 source target 0
                Ok()

    /// <summary>
    /// Writes a block of frames as one channel of the bytes of an encoding, reading the source with a step, each sample a stride after the last and with a dither added before the quantising.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <param name="dither">The dither.</param>
    /// <param name="position">The position in the stream of the block's first frame.</param>
    /// <param name="stride">The bytes from the start of one sample to the start of the next, at least the width of the encoding.</param>
    /// <param name="frames">The number of frames to write.</param>
    /// <param name="step">The samples from one frame's sample to the next in the source: the channels of the stream.</param>
    /// <param name="sourceFrom">The index in the source of the first frame's sample: the channel.</param>
    /// <param name="targetFrom">The index in the target of the first frame's sample: the channel's offset inside a frame.</param>
    /// <param name="source">The samples, interleaved by frame.</param>
    /// <param name="target">The bytes written; any bytes between the samples or beyond the block's are left alone.</param>
    /// <remarks>
    /// The caller has checked the target and the dither: this is the writing kernel of the channel counts. Specification: docs/spec/output-format.md, rules C4 and C5.
    /// </remarks>
    let packChannel encoding dither position stride frames step sourceFrom targetFrom source target =
        writeSamples encoding dither position stride frames step sourceFrom targetFrom source target 0

    /// <summary>
    /// Writes a block of samples as the bytes of an encoding, with a dither added before the quantising.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <param name="dither">The dither.</param>
    /// <param name="position">The position in the stream of the block's first sample.</param>
    /// <param name="source">The samples.</param>
    /// <param name="target">The bytes written from index zero; any bytes beyond the block's are left alone.</param>
    /// <returns>The refusal when the target is too short or a dither is asked for the floating-point encoding, and then nothing is written; otherwise unit.</returns>
    let packDithered encoding dither position source target =
        packStrided encoding dither position (SampleEncoding.bytesPerSample encoding) source target

    /// <summary>
    /// Writes a block of samples as the bytes of an encoding.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <param name="source">The samples.</param>
    /// <param name="target">The bytes written from index zero; any bytes beyond the block's are left alone.</param>
    /// <returns>Nothing written and the refusal when the target is too short; otherwise unit.</returns>
    let pack encoding source target =
        packDithered encoding NoDither 0UL<sample> source target
