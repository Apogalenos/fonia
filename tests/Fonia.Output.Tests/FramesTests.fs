module Fonia.Output.Tests.FramesTests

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
let grantOf channels encoding dithering =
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

/// <summary>
/// The interleaved source of the samples in two equal channels: each sample twice in a row.
/// </summary>
/// <param name="samples">The samples of the one channel.</param>
/// <returns>The interleaved samples, each twice.</returns>
let copiedToTwo samples =
    samples |> Array.collect (fun sample -> [| sample; sample |])

/// <summary>
/// The bytes a block of frames is packed into at a position, from a target filled with a marker byte, or a failed test when it is refused.
/// </summary>
/// <param name="grant">The grant.</param>
/// <param name="position">The position of the block's first frame.</param>
/// <param name="samples">The interleaved samples, the granted channels of each frame in turn.</param>
/// <returns>Exactly the bytes the block needs.</returns>
let packedFrames grant position samples =
    let frames = Array.length samples / grant.GrantedChannels
    let needed = int (Frames.byteCount grant frames)
    let target = Array.create (needed + 3) 0xAAuy

    match Frames.pack grant (position * 1UL<sample>) (ReadOnlySpan<float32>(samples)) (Span<byte>(target)) with
    | Ok() ->
        same (Array.create 3 0xAAuy) target[needed..]
        target[.. needed - 1]
    | Error refusal -> failwithf "refused with %A" refusal

/// <summary>
/// The bytes of a stereo frame count are twice a mono's, by encoding: the width times the channels times the frames.
/// </summary>
[<Fact>]
let ``a block of frames takes the width times the channels times the frames`` () =
    same 0L (Frames.byteCount (grantOf 1 Integer16 Undithered) 0)
    same 10L (Frames.byteCount (grantOf 1 Integer16 Undithered) 5)
    same 30L (Frames.byteCount (grantOf 2 Integer24Packed Undithered) 5)
    same 32L (Frames.byteCount (grantOf 2 Integer32 Undithered) 4)
    same 3000000000L (Frames.byteCount (grantOf 2 Integer24In32 Undithered) 375000000)

/// <summary>
/// The key of a channel is the specification's seed and the constant of the letters DITHER and two zero bytes plus the channel.
/// </summary>
[<Fact>]
let ``the dither key of a channel is the seed and the constant plus the channel`` () =
    same (NoiseKey.ofSeed 0x1234UL 0x4449544845520000UL) (Dither.channelKey 0x1234UL 0)
    same (NoiseKey.ofSeed 0x1234UL 0x4449544845520001UL) (Dither.channelKey 0x1234UL 1)
    same (NoiseKey.ofSeed UInt64.MaxValue 0x4449544845520000UL) (Dither.channelKey UInt64.MaxValue 0)

/// <summary>
/// The dither of a channel of a grant is none, or triangular from the channel's key.
/// </summary>
[<Fact>]
let ``the dither of a channel is none or the triangular dither of its key`` () =
    same NoDither (Frames.ditherOf (grantOf 2 Integer16 Undithered) 1)
    same (Triangular(NoiseKey.ofSeed 9UL 0x4449544845520000UL)) (Frames.ditherOf (grantOf 2 Integer16 (TriangularFrom 9UL)) 0)
    same (Triangular(NoiseKey.ofSeed 9UL 0x4449544845520001UL)) (Frames.ditherOf (grantOf 2 Integer16 (TriangularFrom 9UL)) 1)

/// <summary>
/// One channel is the samples packed one after another, bytes written by hand.
/// </summary>
[<Fact>]
let ``one channel is packed one sample after another`` () =
    same [| 0x00uy; 0x40uy; 0x00uy; 0xC0uy |] (packedFrames (grantOf 1 Integer16 Undithered) 0UL [| 0.5f; -0.5f |])
    same [| 0x00uy; 0x00uy; 0x80uy; 0x3Fuy |] (packedFrames (grantOf 1 FloatingPoint32 Undithered) 0UL [| 1.0f |])
    same [||] (packedFrames (grantOf 1 Integer16 Undithered) 0UL [||])
    same [||] (packedFrames (grantOf 2 Integer32 Undithered) 0UL [||])

/// <summary>
/// A two-channel source with each sample in both channels writes the sample twice in each frame, for every encoding, bytes written by hand.
/// </summary>
[<Fact>]
let ``one channel copied to two writes the sample twice in each frame`` () =
    same
        [| 0x00uy; 0x40uy; 0x00uy; 0x40uy; 0x00uy; 0xC0uy; 0x00uy; 0xC0uy |]
        (packedFrames (grantOf 2 Integer16 Undithered) 0UL (copiedToTwo [| 0.5f; -0.5f |]))

    same
        [| 0x00uy; 0x00uy; 0x40uy; 0x00uy; 0x00uy; 0x40uy; 0x00uy; 0x00uy; 0xC0uy; 0x00uy; 0x00uy; 0xC0uy |]
        (packedFrames (grantOf 2 Integer24Packed Undithered) 0UL (copiedToTwo [| 0.5f; -0.5f |]))

    same
        [| 0x00uy; 0x00uy; 0x00uy; 0x40uy; 0x00uy; 0x00uy; 0x00uy; 0x40uy |]
        (packedFrames (grantOf 2 Integer24In32 Undithered) 0UL (copiedToTwo [| 0.5f |]))

    same
        [| 0x00uy; 0x00uy; 0x00uy; 0x40uy; 0x00uy; 0x00uy; 0x00uy; 0x40uy |]
        (packedFrames (grantOf 2 Integer32 Undithered) 0UL (copiedToTwo [| 0.5f |]))

    same
        [| 0x00uy; 0x00uy; 0x80uy; 0x3Fuy; 0x00uy; 0x00uy; 0x80uy; 0x3Fuy |]
        (packedFrames (grantOf 2 FloatingPoint32 Undithered) 0UL (copiedToTwo [| 1.0f |]))

/// <summary>
/// Each channel of a dithered block has the code that the quantising rule gives with the offset of that channel's key at the frame's position, computed from the tested offset function.
/// </summary>
[<Fact>]
let ``each channel is dithered by its own key at the frame's position`` () =
    let samples = Array.init 40 (fun index -> scaled (index * 977 % 4001 - 2000) -14)
    let first = 123456789UL
    let bytes = packedFrames (grantOf 2 Integer16 (TriangularFrom 0x1234UL)) first (copiedToTwo samples)

    let expected =
        samples
        |> Array.mapi (fun index sample ->
            [ 0; 1 ]
            |> List.collect (fun channel ->
                let offset = Dither.offsetAt (Triangular(NoiseKey.ofSeed 0x1234UL (0x4449544845520000UL + uint64 channel))) ((first + uint64 index) * 1UL<sample>)
                let code = int16 (Packing.quantise 32768.0 offset sample)
                [ byte (code &&& 0xFFs); byte ((code >>> 8) &&& 0xFFs) ]))
        |> List.concat
        |> Array.ofList

    same expected bytes

/// <summary>
/// A constant that falls between two codes is given different codes in the two channels at some frame, since two keys give two offsets.
/// </summary>
[<Fact>]
let ``the two channels of a dithered frame differ at some frame`` () =
    let samples = Array.create 256 (scaled 3 -17)
    let bytes = packedFrames (grantOf 2 Integer16 (TriangularFrom 5UL)) 0UL (copiedToTwo samples)

    let differing =
        Array.init 256 (fun frame -> bytes[frame * 4 .. frame * 4 + 1] <> bytes[frame * 4 + 2 .. frame * 4 + 3])
        |> Array.filter id
        |> Array.length

    Assert.True(differing > 20 && differing < 236, $"{differing} of 256 frames differ between the channels")

/// <summary>
/// Cutting a stream into blocks at every point, or into the pieces of a stated list of lengths, gives the bytes of the whole when each block is given the position of its first frame.
/// </summary>
[<Fact>]
let ``any cut into blocks gives the bytes of the whole for one and two channels`` () =
    let signal = Array.sub (hashSignal ()) 0 130
    let frames = Array.length signal

    for channels in [ 1; 2 ] do
        let source = if channels = 2 then copiedToTwo signal else signal

        for encoding in [ Integer16; Integer24Packed; Integer24In32; Integer32 ] do
            let grant = grantOf channels encoding (TriangularFrom 0x1234UL)

            for start in [ 0UL; 1000UL; UInt64.MaxValue - 100UL ] do
                let whole = packedFrames grant start source

                for split in 0..frames do
                    let together =
                        Array.append
                            (packedFrames grant start source[.. channels * split - 1])
                            (packedFrames grant (start + uint64 split) source[channels * split ..])

                    same whole together

                let lengths = [ 1; 2; 3; 7; 64; 1; 52 ]

                let pieces =
                    lengths
                    |> List.scan (fun at length -> at + length) 0
                    |> List.pairwise
                    |> List.map (fun (from, until) -> packedFrames grant (start + uint64 from) source[channels * from .. channels * until - 1])

                same whole (Array.concat pieces)

/// <summary>
/// A target one byte short of the frames is refused with the numbers and nothing is written, for one and two channels.
/// </summary>
[<Fact>]
let ``a target too short for the frames is refused before any write`` () =
    let mono = [| 0.5f; 0.25f; -0.5f |]

    for channels, needed in [ 1, 6; 2, 12 ] do
        let target = Array.create needed 0xAAuy
        let samples = if channels = 2 then copiedToTwo mono else mono

        match Frames.pack (grantOf channels Integer16 Undithered) 0UL<sample> (ReadOnlySpan<float32>(samples)) (Span<byte>(target, 0, needed - 1)) with
        | Error(TargetTooShort(wanted, given)) ->
            same (int64 needed) wanted
            same (needed - 1) given
        | other -> failwithf "expected a refusal for a short target but got %A" other

        same (Array.create needed 0xAAuy) target

/// <summary>
/// A triangular dither granted on float32 is refused with its type, before the size is looked at, and nothing is written.
/// </summary>
[<Fact>]
let ``a dither granted on float32 is refused and nothing is written`` () =
    let target = Array.create 8 0xAAuy
    let samples = copiedToTwo [| 1.0f |]

    match Frames.pack (grantOf 2 FloatingPoint32 (TriangularFrom 1UL)) 0UL<sample> (ReadOnlySpan<float32>(samples)) (Span<byte>(target, 0, 2)) with
    | Error(DitherNotApplicable FloatingPoint32) -> ()
    | other -> failwithf "expected the refusal of a dither on float32 but got %A" other

    same (Array.create 8 0xAAuy) target

/// <summary>
/// Bytes of the target beyond the frames are left as they were.
/// </summary>
[<Fact>]
let ``bytes beyond the frames are left alone`` () =
    let target = Array.create 14 0x55uy
    let samples = copiedToTwo [| 0.5f; -0.5f |]

    match Frames.pack (grantOf 2 Integer24Packed Undithered) 0UL<sample> (ReadOnlySpan<float32>(samples)) (Span<byte>(target)) with
    | Ok() ->
        same [| 0x00uy; 0x00uy; 0x40uy; 0x00uy; 0x00uy; 0x40uy; 0x00uy; 0x00uy; 0xC0uy; 0x00uy; 0x00uy; 0xC0uy; 0x55uy; 0x55uy |] target
    | Error refusal -> failwithf "refused with %A" refusal

/// <summary>
/// A grant of no channel packs nothing: it is refused with the channel count, whatever the source and the target, and no byte is written.
/// </summary>
[<Fact>]
let ``a grant of no channel is refused with the count and writes nothing`` () =
    for channels in [ 0; -1 ] do
        for length in [ 0; 4 ] do
            let target = Array.create 16 0xA5uy

            match Frames.pack (grantOf channels FloatingPoint32 Undithered) 0UL<sample> (ReadOnlySpan<float32>(Array.zeroCreate length)) (Span<byte>(target)) with
            | Error(ChannelsNotPositive refused) -> same channels refused
            | other -> Assert.Fail $"expected the channel count refused but got %A{other}"

            Assert.True(Array.forall (fun byte -> byte = 0xA5uy) target, "a byte was written")
