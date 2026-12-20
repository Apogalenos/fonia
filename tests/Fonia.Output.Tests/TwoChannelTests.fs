module Fonia.Output.Tests.ChannelCountTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

/// <summary>
/// A grant of the given channel count, encoding and dither, at 48 000 Hz, with no reasons.
/// </summary>
/// <param name="channels">The number of channels.</param>
/// <param name="encoding">The encoding.</param>
/// <param name="dithering">The dither.</param>
/// <returns>The grant.</returns>
let private grantOf channels encoding dithering =
    {
        GrantedRate = 48000
        GrantedChannels = channels
        GrantedEncoding = encoding
        GrantedDither = dithering
        RateDifference = None
        ChannelDifference = None
        EncodingDifference = None
        DitherDifference = None
    }

let private channelCounts = [ 1; 2; 3; 6; 8 ]

let private encodingsAndDithers =
    [
        for encoding in encodings do
            yield encoding, Undithered
        for encoding in [ Integer16; Integer24Packed; Integer24In32; Integer32 ] do
            yield encoding, TriangularFrom 0x1234UL
    ]

/// <summary>
/// The bytes the frames are packed into at a frame position, from a target filled with a marker byte, or a failed test when it is refused.
/// </summary>
/// <param name="grant">The grant.</param>
/// <param name="position">The position in frames of the block's first frame.</param>
/// <param name="samples">The interleaved samples, the granted channels per frame.</param>
/// <returns>Exactly the bytes the block needs.</returns>
let private packedFrames grant position samples =
    let frames = Array.length samples / grant.GrantedChannels
    let needed = int (Frames.byteCount grant frames)
    let target = Array.create (needed + 3) 0xAAuy

    match Frames.pack grant (position * 1UL<sample>) (ReadOnlySpan<float32>(samples)) (Span<byte>(target)) with
    | Ok() ->
        same (Array.create 3 0xAAuy) target[needed..]
        target[.. needed - 1]
    | Error refusal -> failwithf "refused with %A" refusal

/// <summary>
/// The bytes the one-channel packs of the separated channels give when interleaved by hand, each with its own channel key.
/// </summary>
/// <param name="grant">The grant.</param>
/// <param name="position">The position in frames of the block's first frame.</param>
/// <param name="samples">The interleaved samples, the granted channels per frame.</param>
/// <returns>The expected interleaved bytes.</returns>
let private expectedInterleaving grant position samples =
    let encoding = grant.GrantedEncoding
    let width = SampleEncoding.bytesPerSample encoding
    let channels = grant.GrantedChannels
    let frames = Array.length samples / channels

    let channelBytes channel =
        let own = Array.init frames (fun frame -> samples[channels * frame + channel])
        let target = Array.zeroCreate (int (SampleEncoding.byteCount encoding frames))

        match Packing.packDithered encoding (Frames.ditherOf grant channel) (position * 1UL<sample>) (ReadOnlySpan<float32>(own)) (Span<byte>(target)) with
        | Ok() -> target
        | Error refusal -> failwithf "refused with %A" refusal

    let perChannel = [| for channel in 0 .. channels - 1 -> channelBytes channel |]

    Array.init (frames * channels * width) (fun index ->
        let frame = index / (channels * width)
        let within = index % (channels * width)
        perChannel[within / width][frame * width + within % width])

/// <summary>
/// Three channels of two frames in sixteen bits are the six codes by hand, each frame's channels in turn.
/// </summary>
[<Fact>]
let ``three channels of two frames are the codes worked by hand`` () =
    let samples = [| 0.5f; -0.5f; 0.25f; 0.0f; 1.0f; -1.0f |]

    same
        [| 0x00uy; 0x40uy; 0x00uy; 0xC0uy; 0x00uy; 0x20uy; 0x00uy; 0x00uy; 0xFFuy; 0x7Fuy; 0x00uy; 0x80uy |]
        (packedFrames (grantOf 3 Integer16 Undithered) 0UL samples)

/// <summary>
/// Six channels of one frame in floating point are the six words of the samples, channel zero first.
/// </summary>
[<Fact>]
let ``six channels of one frame are the six words by hand`` () =
    let samples = [| 1.0f; -1.0f; 0.5f; -0.5f; 0.25f; 2.0f |]

    same
        [|
            0x00uy; 0x00uy; 0x80uy; 0x3Fuy
            0x00uy; 0x00uy; 0x80uy; 0xBFuy
            0x00uy; 0x00uy; 0x00uy; 0x3Fuy
            0x00uy; 0x00uy; 0x00uy; 0xBFuy
            0x00uy; 0x00uy; 0x80uy; 0x3Euy
            0x00uy; 0x00uy; 0x00uy; 0x40uy
        |]
        (packedFrames (grantOf 6 FloatingPoint32 Undithered) 0UL samples)

/// <summary>
/// Two channels in packed 24 bits and one channel in sixteen bits are the codes by hand.
/// </summary>
[<Fact>]
let ``one and two channels are the codes worked by hand`` () =
    same
        [| 0x00uy; 0x00uy; 0x40uy; 0x00uy; 0x00uy; 0xC0uy |]
        (packedFrames (grantOf 2 Integer24Packed Undithered) 0UL [| 0.5f; -0.5f |])

    same [| 0x00uy; 0x40uy; 0x00uy; 0xC0uy |] (packedFrames (grantOf 1 Integer16 Undithered) 0UL [| 0.5f; -0.5f |])

/// <summary>
/// Packing interleaved channels equals, byte for byte, the interleave of the one-channel packs of the separated channels, for every encoding and dither, at one to eight channels and the listed block lengths.
/// </summary>
[<Fact>]
let ``n channels equal one-channel packs interleaved by hand`` () =
    let signal = hashSignal ()

    for channels in channelCounts do
        for encoding, dithering in encodingsAndDithers do
            let grant = grantOf channels encoding dithering

            for frames in [ 0; 1; 2; 3; 5; 64; 67 ] do
                let samples = Array.sub signal 0 (channels * frames)
                same (expectedInterleaving grant 17UL samples) (packedFrames grant 17UL samples)

/// <summary>
/// The key of a channel is the key of its index: the same samples in channels three and one give different dither bytes.
/// </summary>
[<Fact>]
let ``each channel is dithered by the key of its own index`` () =
    let grant = grantOf 6 Integer16 (TriangularFrom 0x77UL)
    let samples = Array.create (6 * 16) 0.001f
    let bytes = packedFrames grant 0UL samples
    let channelOf channel = [| for frame in 0..15 -> bytes[(frame * 6 + channel) * 2], bytes[(frame * 6 + channel) * 2 + 1] |]

    for first in 0..5 do
        for second in first + 1 .. 5 do
            Assert.NotEqual<(byte * byte)[]>(channelOf first, channelOf second)

/// <summary>
/// Any cut of a stream into blocks, with each block given the position of its first frame, gives the bytes of the whole.
/// </summary>
[<Fact>]
let ``any cut of an n-channel stream gives the bytes of the whole`` () =
    let frames = 70

    for channels in [ 1; 2; 3; 6 ] do
        let signal = Array.sub (hashSignal ()) 0 (channels * frames)

        for encoding, dithering in encodingsAndDithers do
            let grant = grantOf channels encoding dithering

            for start in [ 0UL; 1000UL; UInt64.MaxValue - 100UL ] do
                let whole = packedFrames grant start signal

                for split in 0..frames do
                    let first = Array.sub signal 0 (channels * split)
                    let second = Array.sub signal (channels * split) (channels * (frames - split))

                    let together =
                        Array.append (packedFrames grant start first) (packedFrames grant (start + uint64 split) second)

                    same whole together

                let pieces =
                    [ 1; 2; 3; 7; 40; 1; 16 ]
                    |> List.scan (fun at length -> at + length) 0
                    |> List.pairwise
                    |> List.map (fun (from, until) ->
                        packedFrames grant (start + uint64 from) (Array.sub signal (channels * from) (channels * (until - from))))

                same whole (Array.concat pieces)

/// <summary>
/// A block of frames takes the width times the channels times the frames, at one, two, three and six channels.
/// </summary>
[<Fact>]
let ``a block takes the width times the channels times the frames`` () =
    same 0L (Frames.byteCount (grantOf 3 Integer16 Undithered) 0)
    same 10L (Frames.byteCount (grantOf 1 Integer16 Undithered) 5)
    same 20L (Frames.byteCount (grantOf 2 Integer16 Undithered) 5)
    same 30L (Frames.byteCount (grantOf 3 Integer16 Undithered) 5)
    same 90L (Frames.byteCount (grantOf 6 Integer24Packed Undithered) 5)
    same 192L (Frames.byteCount (grantOf 6 Integer32 Undithered) 8)
    same 6000000000L (Frames.byteCount (grantOf 4 Integer24In32 Undithered) 375000000)

/// <summary>
/// A source whose length is not a whole number of frames is refused with its length before any byte is written.
/// </summary>
[<Fact>]
let ``a source that is not whole frames is refused with nothing written`` () =
    for channels, length in [ 2, 1; 2, 3; 2, 5; 3, 1; 3, 2; 3, 4; 6, 5; 6, 7; 6, 13 ] do
        let target = Array.create 128 0xAAuy
        let samples = Array.create length 0.5f

        match Frames.pack (grantOf channels Integer16 Undithered) 0UL<sample> (ReadOnlySpan<float32>(samples)) (Span<byte>(target)) with
        | Error(SourceNotWholeFrames refused) -> same length refused
        | other -> failwithf "expected a refusal of a source of %d samples at %d channels but got %A" length channels other

        same (Array.create 128 0xAAuy) target

/// <summary>
/// A target too short for the frames is refused with the needed and given bytes before any write, at every channel count.
/// </summary>
[<Fact>]
let ``a target too short is refused before any write`` () =
    for channels in channelCounts do
        for encoding, dithering in encodingsAndDithers do
            let grant = grantOf channels encoding dithering
            let frames = 3
            let needed = int (Frames.byteCount grant frames)
            let target = Array.create (needed + 4) 0xAAuy
            let samples = Array.init (channels * frames) (fun index -> scaled (index * 977 % 4001 - 2000) -14)

            match Frames.pack grant 0UL<sample> (ReadOnlySpan<float32>(samples)) (Span<byte>(target, 0, needed - 1)) with
            | Error(TargetTooShort(wanted, given)) ->
                same (int64 needed) wanted
                same (needed - 1) given
            | other -> failwithf "expected a refusal of a short target but got %A" other

            same (Array.create (needed + 4) 0xAAuy) target

/// <summary>
/// A destination of eight channels grants every count asked from one to eight, as that count, with no reason, and the count asked is the count granted.
/// </summary>
[<Fact>]
let ``every count a destination offers is granted as that count`` () =
    let destination =
        {
            RatesOffered = RatesUpTo 192000
            NaturalRate = 48000
            ChannelsOffered = 8
            NaturalChannels = 2
            EncodingsOffered = encodings
            NaturalEncoding = FloatingPoint32
        }

    for count in 1..8 do
        let grant = Request.grant { Request.automatic 1UL with AskedChannels = ChannelsOf count } destination
        same count grant.GrantedChannels
        same None grant.ChannelDifference

    same 2 (Request.grant (Request.automatic 1UL) destination).GrantedChannels

/// <summary>
/// A count below one or above what the destination offers is granted as the natural count with the reason named, and no count is refused as a mapping that is not built.
/// </summary>
[<Fact>]
let ``a count not positive or not offered is granted the natural count with its reason`` () =
    let destination =
        {
            RatesOffered = OnlyRate 96000
            NaturalRate = 96000
            ChannelsOffered = 6
            NaturalChannels = 2
            EncodingsOffered = [ Integer24Packed; Integer32 ]
            NaturalEncoding = Integer24Packed
        }

    for asked, reason in [ 0, ChannelCountNotPositive 0; -3, ChannelCountNotPositive -3; 7, ChannelCountNotOffered 7; 100, ChannelCountNotOffered 100 ] do
        let grant = Request.grant { Request.automatic 1UL with AskedChannels = ChannelsOf asked } destination
        same 2 grant.GrantedChannels
        same (Some reason) grant.ChannelDifference

    same 6 (Request.grant { Request.automatic 1UL with AskedChannels = ChannelsOf 6 } destination).GrantedChannels
