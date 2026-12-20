namespace Fonia.Output

open System

module Frames =

    /// <summary>
    /// The dither of one channel of a grant.
    /// </summary>
    /// <param name="grant">The grant.</param>
    /// <param name="channel">The index of the channel, from zero.</param>
    /// <returns>None, or the triangular dither of the channel's key.</returns>
    let ditherOf grant channel =
        match grant.GrantedDither with
        | Undithered -> NoDither
        | TriangularFrom seed -> Triangular(Dither.channelKey seed channel)

    /// <summary>
    /// The bytes a number of frames take in the granted format.
    /// </summary>
    /// <param name="grant">The grant.</param>
    /// <param name="frames">The number of frames.</param>
    /// <returns>The number of bytes, in a 64-bit integer.</returns>
    let byteCount grant frames =
        int64 frames * int64 grant.GrantedChannels * int64 (SampleEncoding.bytesPerSample grant.GrantedEncoding)

    /// <summary>
    /// Writes each channel of the frames of a block, from the channel given on.
    /// </summary>
    /// <param name="grant">The grant.</param>
    /// <param name="position">The position in the stream of the block's first frame.</param>
    /// <param name="frames">The number of frames.</param>
    /// <param name="source">The samples, interleaved by frame.</param>
    /// <param name="target">The bytes written.</param>
    /// <param name="channel">The index of the channel to write next.</param>
    [<TailCall>]
    let rec private packChannels grant position frames source target channel =
        match channel >= grant.GrantedChannels with
        | true -> ()
        | false ->
            let width = SampleEncoding.bytesPerSample grant.GrantedEncoding

            Packing.packChannel
                grant.GrantedEncoding
                (ditherOf grant channel)
                position
                (grant.GrantedChannels * width)
                frames
                grant.GrantedChannels
                channel
                (channel * width)
                source
                target

            packChannels grant position frames source target (channel + 1)

    /// <summary>
    /// Writes a block of frames, interleaved by channel, in the granted format.
    /// </summary>
    /// <param name="grant">The grant: channels, encoding and dither.</param>
    /// <param name="position">The position in the stream of the block's first frame.</param>
    /// <param name="source">The samples of the frames, interleaved: the granted channels of each frame in turn.</param>
    /// <param name="target">The bytes written from index zero.</param>
    /// <returns>The refusal when the grant has no channel, the target is too short, the source is not a whole number of frames or a dither is granted for the floating-point encoding, and then nothing is written; otherwise unit.</returns>
    /// <remarks>
    /// Each channel is dithered by the key of its own index at the position of the frame (rules C3, C4 and K1 of docs/spec/output-format.md), so every cut of a stream into blocks gives the bytes of the whole.
    /// </remarks>
    let pack grant position (source: ReadOnlySpan<float32>) (target: Span<byte>) =
        match grant.GrantedChannels with
        | channels when channels < 1 -> Error(ChannelsNotPositive channels)
        | channels ->
            let frames = source.Length / channels
            let needed = byteCount grant frames

            match grant.GrantedEncoding, grant.GrantedDither with
            | FloatingPoint32, TriangularFrom _ -> Error(DitherNotApplicable FloatingPoint32)
            | (FloatingPoint32 | Integer16 | Integer24Packed | Integer24In32 | Integer32), (Undithered | TriangularFrom _) when source.Length % channels <> 0 ->
                Error(SourceNotWholeFrames source.Length)
            | (FloatingPoint32 | Integer16 | Integer24Packed | Integer24In32 | Integer32), (Undithered | TriangularFrom _) when int64 target.Length < needed ->
                Error(TargetTooShort(needed, target.Length))
            | (FloatingPoint32 | Integer16 | Integer24Packed | Integer24In32 | Integer32), (Undithered | TriangularFrom _) ->
                Ok(packChannels grant position frames source target 0)
