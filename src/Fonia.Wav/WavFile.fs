namespace Fonia.Wav

open System
open Fonia.Output
open Fonia.Primitives

/// <summary>
/// Why a stream cannot be written as the bytes of a file the reader accepts.
/// </summary>
type WavFileError =
    | NotPacked of PackRefusal
    | NotFramed of WavWriteError

module WavFile =

    /// <summary>
    /// What a WAV file offers.
    /// </summary>
    /// <param name="naturalRate">The rate granted when none is asked for: the rate the stream was rendered at.</param>
    /// <returns>The description of a file: any rate the byte-rate field holds, as many channels as the block align holds of 32-bit samples (16383), all five encodings.</returns>
    let destination naturalRate =
        {
            RatesOffered = RatesUpTo 536870911
            NaturalRate = naturalRate
            ChannelsOffered = 16383
            NaturalChannels = 1
            EncodingsOffered = [ FloatingPoint32; Integer16; Integer24Packed; Integer24In32; Integer32 ]
            NaturalEncoding = FloatingPoint32
        }

    /// <summary>
    /// The bytes of a WAV file holding a stream given in blocks, in the granted format.
    /// </summary>
    /// <param name="grant">The grant: rate, channels, encoding and dither.</param>
    /// <param name="places">What each granted channel is.</param>
    /// <param name="blocks">The samples of the stream interleaved by frame, the granted channels of each frame in turn, in blocks that make one stream.</param>
    /// <returns>The bytes of the whole file, or why it cannot be written.</returns>
    let ofBlocksPlaced grant places (blocks: ReadOnlyMemory<float32> list) =
        match grant.GrantedChannels with
        | channelCount when channelCount < 1 -> Error(NotPacked(ChannelsNotPositive channelCount))
        | channelCount ->
            let encoding = grant.GrantedEncoding
            let rate = grant.GrantedRate
            let frames = blocks |> List.sumBy (fun block -> int64 (block.Length / channelCount))
            let width = SampleEncoding.bytesPerSample encoding
            let frameBytes = channelCount * width

            match
                WavWriter.frame places encoding channelCount rate frames (fun data ->
                    match blocks with
                    | [] -> Frames.pack grant 0UL<sample> ReadOnlySpan<float32>.Empty data.Span
                    | _ ->
                        blocks
                        |> List.fold
                            (fun packed block ->
                                packed
                                |> Result.bind (fun position ->
                                    let offset = int ((position / 1UL<sample>) * uint64 frameBytes)
                                    Frames.pack grant position block.Span (data.Span.Slice(offset))
                                    |> Result.map (fun () -> position + uint64 (block.Length / channelCount) * 1UL<sample>)))
                            (Ok 0UL<sample>)
                        |> Result.map ignore)
            with
            | Ok(bytes, Ok()) -> Ok bytes
            | Ok(_, Error refusal) -> Error(NotPacked refusal)
            | Error error -> Error(NotFramed error)

    /// <summary>
    /// The bytes of a WAV file holding a stream given in blocks, in the granted format, its channels having no stated places.
    /// </summary>
    /// <param name="grant">The grant: rate, channels, encoding and dither.</param>
    /// <param name="blocks">The samples of the stream interleaved by frame, in blocks that make one stream.</param>
    /// <returns>The bytes of the whole file, or why it cannot be written.</returns>
    let ofBlocks grant blocks = ofBlocksPlaced grant NoStatedPlaces blocks

    /// <summary>
    /// The bytes of a WAV file holding a stream in the granted format, its channels having stated places.
    /// </summary>
    /// <param name="grant">The grant: rate, channels, encoding and dither.</param>
    /// <param name="places">What each granted channel is.</param>
    /// <param name="samples">The samples of the stream interleaved by frame, the granted channels of each frame in turn.</param>
    /// <returns>The bytes of the whole file, or why it cannot be written.</returns>
    let ofSamplesPlaced grant places samples = ofBlocksPlaced grant places [ samples ]

    /// <summary>
    /// The bytes of a WAV file holding a stream in the granted format.
    /// </summary>
    /// <param name="grant">The grant: rate, channels, encoding and dither.</param>
    /// <param name="samples">The samples of the stream interleaved by frame, the granted channels of each frame in turn.</param>
    /// <returns>The bytes of the whole file, or why it cannot be written.</returns>
    let ofSamples grant samples = ofSamplesPlaced grant NoStatedPlaces samples
