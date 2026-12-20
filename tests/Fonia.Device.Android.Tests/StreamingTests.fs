module Fonia.Device.Android.Tests.StreamingTests

open System
open Xunit
open Fonia.Device
open Fonia.Output
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// The bytes of the first frames of the test stream as float32, little-endian, built by hand from the samples.
/// </summary>
/// <param name="channels">The channels of a frame.</param>
/// <param name="frames">The frames.</param>
/// <returns>The bytes.</returns>
let floatBytes channels frames =
    [| for frame in 0 .. frames - 1 do
           for channel in 0 .. channels - 1 do
               yield! BitConverter.GetBytes(sampleAt 1024.0f frame channel) |]

/// <summary>
/// The bytes of the first frames of the test stream as 16-bit integers, each sample being a whole code divided by 32768.
/// </summary>
/// <param name="channels">The channels of a frame.</param>
/// <param name="frames">The frames.</param>
/// <returns>The bytes.</returns>
let integerBytes channels frames =
    [| for frame in 0 .. frames - 1 do
           for channel in 0 .. channels - 1 do
               yield! BitConverter.GetBytes(int16 ((frame * 7 + channel * 3) % 2001 - 1000)) |]

/// <summary>
/// Runs a stream until the fake has heard the bytes wanted, then stops it.
/// </summary>
/// <param name="stream">The opened stream.</param>
/// <param name="fake">The fake.</param>
/// <param name="source">The source.</param>
/// <param name="wanted">The number of bytes to wait for.</param>
let playUntil stream fake source wanted =
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> (fake.Heard()).Length >= wanted))
    same (Ok()) (stream.Device.Stop())

/// <summary>
/// The bytes handed to the system are the source's frames, float32 and interleaved, in order, whatever the burst the system reports.
/// </summary>
[<Fact>]
let ``the bytes the system takes are the source's frames in order for each burst`` () =
    [ 1; 7; 64; 1057; 1058; 1059 ]
    |> List.iter (fun burst ->
        let facts = { emulator with FramesPerBurst = burst }
        let fake = takingAll facts 3000
        let stream = opened fake automatic
        let source, _ = ramp 1024.0f 2 Int32.MaxValue
        let wanted = 2000 * 8
        playUntil stream fake source wanted
        let heard = fake.Heard()
        let whole = heard.Length / 8
        same (floatBytes 2 whole) heard)

/// <summary>
/// A source that gives fewer frames than asked is padded with silence: the stream is the frames given, then zeros, block after block.
/// </summary>
[<Fact>]
let ``a short source is padded with silence in every block`` () =
    let facts = { emulator with FramesPerBurst = 10 }
    let fake = takingAll facts 1000
    let stream = opened fake automatic
    let source, _ = ramp 1024.0f 2 4
    playUntil stream fake source (10 * 8 * 5)
    let heard = fake.Heard()
    let blocks = heard.Length / 80

    let given = floatBytes 2 (blocks * 4)

    let expected =
        [| for block in 0 .. blocks - 1 do
               yield! Array.sub given (block * 32) 32
               yield! Array.zeroCreate<byte> (6 * 8) |]

    same expected (Array.sub heard 0 (blocks * 80))
    Assert.True((stream.Counts()).ShortBlocks >= blocks)

/// <summary>
/// A system that takes the frames a few at a time loses none and repeats none: the offset of a partial write is right.
/// </summary>
[<Fact>]
let ``partial writes lose and repeat nothing`` () =
    let facts = { emulator with FramesPerBurst = 20 }
    let fake = make facts [] (fun index frames -> min frames (1 + index % 3)) 2000
    let stream = opened fake automatic
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    playUntil stream fake source (400 * 8)
    let heard = fake.Heard()
    same (floatBytes 2 (heard.Length / 8)) heard

/// <summary>
/// A write that takes nothing is a timeout, not an error: the thread asks again, the count says so, and no frame is lost.
/// </summary>
[<Fact>]
let ``a write that takes nothing is asked again and counted`` () =
    let facts = { emulator with FramesPerBurst = 16 }
    let fake = make facts [] (fun index frames -> if index % 4 = 3 then 0 else frames) 2000
    let stream = opened fake automatic
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    playUntil stream fake source (300 * 8)
    let heard = fake.Heard()
    same (floatBytes 2 (heard.Length / 8)) heard
    Assert.True((stream.Counts()).Timeouts > 0)

/// <summary>
/// A 16-bit stream gets the source's samples as little-endian codes, not dithered when no dither is asked, in the stream's own channels.
/// </summary>
[<Fact>]
let ``a sixteen-bit stream is handed the codes of the samples`` () =
    let facts = { emulator with StreamEncoding = Some Integer16; StreamChannels = 1; FramesPerBurst = 32 }
    let fake = takingAll facts 3000
    let request = { automatic with AskedEncoding = EncodingOf Integer16; AskedDither = DitherNone }
    let stream = opened fake request
    same Integer16 stream.Device.Granted.GrantedEncoding
    let source, _ = ramp 32768.0f 1 Int32.MaxValue
    playUntil stream fake source (1000 * 2)
    let heard = fake.Heard()
    same (integerBytes 1 (heard.Length / 2)) heard

/// <summary>
/// A source that answers more frames than were asked, or fewer than none, cannot make the thread write out of its block.
/// </summary>
[<Fact>]
let ``a source's wrong count is clamped to the block`` () =
    let facts = { emulator with FramesPerBurst = 8 }
    let fake = takingAll facts 500
    let stream = opened fake automatic

    let greedy =
        { new IFrameSource with
            /// <summary>Answers too many.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>A number larger than any block.</returns>
            member _.Fill _ = 100000 }

    playUntil stream fake greedy (8 * 8 * 3)

    let negative =
        { new IFrameSource with
            /// <summary>Answers fewer than none.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>A negative number.</returns>
            member _.Fill _ = -5 }

    same (Ok()) (stream.Device.Start negative)
    Assert.True(eventually (fun () -> (fake.Heard()).Length >= 8 * 8 * 6))
    same (Ok()) (stream.Device.Stop())

/// <summary>
/// A dithered stream in blocks of the system's choosing is the bytes of the whole stream packed at once by the library's own function: the dither depends on the position of the frame, not on the block.
/// </summary>
[<Fact>]
let ``a dithered stream in blocks equals the whole stream packed at once`` () =
    [ 1; 37; 100 ]
    |> List.iter (fun burst ->
        let facts = { emulator with StreamEncoding = Some Integer16; FramesPerBurst = burst }
        let fake = takingAll facts 3000
        let stream = opened fake { automatic with AskedEncoding = EncodingOf Integer16 }
        let granted = stream.Device.Granted
        Assert.True(granted.GrantedDither <> Undithered)
        let source, _ = ramp 32768.0f 2 Int32.MaxValue
        playUntil stream fake source (800 * 4)
        let heard = fake.Heard()
        let frames = heard.Length / 4
        let samples = [| for frame in 0 .. frames - 1 do for channel in 0 .. 1 -> sampleAt 32768.0f frame channel |]
        let whole = Array.zeroCreate<byte> heard.Length
        same (Ok()) (Frames.pack granted 0UL<Fonia.Primitives.sample> (ReadOnlySpan<float32>(samples)) (Span<byte>(whole)))
        same whole heard)

/// <summary>
/// A stream stopped and started again continues the stream: the dither of the first block of the second run is that of the position after the last block the first run asked for, not that of the start. The fake takes exactly twelve blocks in each run and then parks until it is allowed more, so what is heard does not depend on how fast the writing thread or the test runs; the wait is only for the writer to have handed over what the fake allows.
/// </summary>
[<Fact>]
let ``a stream started again continues the dither of the stream`` () =
    let burst = 16
    let facts = { emulator with StreamEncoding = Some Integer16; FramesPerBurst = burst }
    let handedOver = 12 * burst
    let fake = makeWith facts [] (fun _ frames -> frames) (2 * handedOver) handedOver
    let stream = opened fake { automatic with AskedEncoding = EncodingOf Integer16; AskedDither = DitherTriangular }
    let granted = stream.Device.Granted

    let silent =
        { new IFrameSource with
            /// <summary>Gives silence for every frame asked.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames asked.</returns>
            member _.Fill target =
                target.Clear()
                target.Length / 2 }

    let runOnce wanted =
        same (Ok()) (stream.Device.Start silent)
        Assert.True(eventually (fun () -> (fake.Heard()).Length = wanted * 4))
        same (Ok()) (stream.Device.Stop())
        fake.Allow handedOver

    runOnce handedOver
    let firstRun = (fake.Heard()).Length
    runOnce (2 * handedOver)
    let heard = fake.Heard()
    same (2 * handedOver * 4) heard.Length
    let blocks = heard.Length / (burst * 4)
    let wholeFrames = (blocks + 2) * burst
    let whole = Array.zeroCreate<byte> (wholeFrames * 4)
    same (Ok()) (Frames.pack granted 0UL<Fonia.Primitives.sample> (ReadOnlySpan<float32>(Array.zeroCreate<float32> (wholeFrames * 2))) (Span<byte>(whole)))

    let indexOf block =
        [ 0 .. blocks + 1 ] |> List.tryFind (fun index -> Array.sub whole (index * burst * 4) (burst * 4) = Array.sub heard (block * burst * 4) (burst * 4))

    let indices = [ 0 .. blocks - 1 ] |> List.map indexOf
    Assert.True(indices |> List.forall Option.isSome)
    let found = indices |> List.choose id
    Assert.True(found |> List.pairwise |> List.forall (fun (before, after) -> after > before))
    let firstBlocks = firstRun / (burst * 4)
    Assert.True(found[firstBlocks] - found[firstBlocks - 1] <= 2)
    same 12 firstBlocks
