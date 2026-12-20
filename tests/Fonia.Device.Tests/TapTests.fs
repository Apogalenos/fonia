[<Xunit.Collection("allocation")>]
module Fonia.Device.Tests.TapTests

open System
open System.Threading
open Xunit
open Fonia.Primitives
open Fonia.Output
open Fonia.Device
open Fonia.Tests.Allocation
open Fonia.Device.Tests.DeviceSupport

/// <summary>
/// A tap made for a capacity, or a failed test when it is refused.
/// </summary>
/// <param name="capacity">The capacity in bytes.</param>
/// <returns>The tap and its readers.</returns>
let private tapOf capacity =
    match Tap.make capacity with
    | Ok tapped -> tapped
    | Error fault -> failwithf "refused with %A" fault

/// <summary>
/// Notes an array of bytes on a tap.
/// </summary>
/// <param name="tapped">The tap.</param>
/// <param name="bytes">The bytes.</param>
let private noted tapped bytes =
    tapped.Tap.Observe(ReadOnlySpan<byte>(bytes, 0, Array.length bytes))

/// <summary>
/// A negative capacity is a typed refusal that carries it, and a capacity of nothing is a tap that keeps nothing and counts everything.
/// </summary>
[<Fact>]
let ``a negative capacity is refused and a capacity of nothing keeps nothing and counts all`` () =
    match Tap.make -1 with
    | Error(CapacityNegative capacity) -> same -1 capacity
    | Ok _ -> Assert.Fail "a negative capacity was accepted"

    let tapped = tapOf 0
    noted tapped [| 1uy; 2uy; 3uy |]
    same [||] (tapped.Captured())
    same 3L (tapped.Lost())

/// <summary>
/// Blocks noted in turn, empty ones among them, are kept in order as one run of bytes, and nothing is lost.
/// </summary>
[<Fact>]
let ``the bytes noted are kept in order whatever the blocks`` () =
    let tapped = tapOf 16
    noted tapped [| 1uy; 2uy; 3uy |]
    noted tapped [||]
    noted tapped [| 4uy |]
    noted tapped [| 5uy; 6uy |]
    same [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy |] (tapped.Captured())
    same 0L (tapped.Lost())

/// <summary>
/// A tap that is exactly full keeps everything, and one byte more is lost and counted.
/// </summary>
[<Fact>]
let ``a tap that is exactly full loses nothing and the byte after it is counted`` () =
    let tapped = tapOf 4
    noted tapped [| 1uy; 2uy; 3uy; 4uy |]
    same [| 1uy; 2uy; 3uy; 4uy |] (tapped.Captured())
    same 0L (tapped.Lost())
    noted tapped [| 5uy |]
    same [| 1uy; 2uy; 3uy; 4uy |] (tapped.Captured())
    same 1L (tapped.Lost())

/// <summary>
/// A block that straddles the capacity keeps its first part and counts the rest, and later blocks are counted whole.
/// </summary>
[<Fact>]
let ``a block that straddles the capacity keeps its start and counts its rest`` () =
    let tapped = tapOf 5
    noted tapped [| 1uy; 2uy; 3uy; 4uy |]
    noted tapped [| 5uy; 6uy; 7uy; 8uy |]
    noted tapped [| 9uy; 10uy |]
    same [| 1uy; 2uy; 3uy; 4uy; 5uy |] (tapped.Captured())
    same 5L (tapped.Lost())

/// <summary>
/// What is read back is a copy: changing it changes nothing the tap holds.
/// </summary>
[<Fact>]
let ``what the tap hands back is a copy`` () =
    let tapped = tapOf 4
    noted tapped [| 1uy; 2uy |]
    let first = tapped.Captured()
    first[0] <- 99uy
    same [| 1uy; 2uy |] (tapped.Captured())

/// <summary>
/// The silent tap takes any bytes and keeps no record: it is the default of a backend nobody watches.
/// </summary>
[<Fact>]
let ``the silent tap takes bytes and notes nothing`` () =
    Tap.silent.Observe(ReadOnlySpan<byte>([| 1uy; 2uy |]))
    Tap.silent.Observe(ReadOnlySpan<byte>([||]))

/// <summary>
/// Bytes noted from the device's own thread are all there when that thread has been joined.
/// </summary>
[<Fact>]
let ``bytes noted from another thread are read back after it has ended`` () =
    let tapped = tapOf 1000
    let worker = Thread(fun () -> for index in 0..99 do noted tapped [| byte index; byte (index + 1) |])
    worker.Start()
    worker.Join()
    same (Array.collect (fun index -> [| byte index; byte (index + 1) |]) [| 0..99 |]) (tapped.Captured())

let private stereo16 = Request.grant (requestOf Integer16 2 DitherNone) destination

/// <summary>
/// Equal bytes are identical, and so are two empty captures.
/// </summary>
[<Fact>]
let ``equal captures are identical`` () =
    same Identical (Capture.compare stereo16 [| 1uy; 2uy; 3uy; 4uy |] [| 1uy; 2uy; 3uy; 4uy |])
    same Identical (Capture.compare stereo16 [||] [||])

/// <summary>
/// The first byte that differs is reported with the frame it is in, worked by hand: byte 5 of four-byte frames is in frame 1.
/// </summary>
[<Fact>]
let ``the first difference is reported with its byte, its frame and the two values`` () =
    let expected = [| 0uy; 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy |]
    let captured = [| 0uy; 1uy; 2uy; 3uy; 4uy; 9uy; 6uy; 8uy |]
    same (FirstDifference(5, 1, 5uy, 9uy)) (Capture.compare stereo16 expected captured)
    same (FirstDifference(0, 0, 1uy, 2uy)) (Capture.compare stereo16 [| 1uy |] [| 2uy; 0uy |])
    same (FirstDifference(3, 0, 3uy, 4uy)) (Capture.compare stereo16 [| 0uy; 1uy; 2uy; 3uy |] [| 0uy; 1uy; 2uy; 4uy |])

/// <summary>
/// When the bytes both hold agree, the lengths are what differs; when they do not, the first difference is what is reported, not the lengths.
/// </summary>
[<Fact>]
let ``a shorter or longer capture is a difference of length unless a byte differs first`` () =
    same (LengthDiffers(8, 6)) (Capture.compare stereo16 [| 0uy; 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy |] [| 0uy; 1uy; 2uy; 3uy; 4uy; 5uy |])
    same (LengthDiffers(2, 4)) (Capture.compare stereo16 [| 0uy; 1uy |] [| 0uy; 1uy; 2uy; 3uy |])
    same (LengthDiffers(0, 1)) (Capture.compare stereo16 [||] [| 0uy |])
    same (FirstDifference(1, 0, 1uy, 7uy)) (Capture.compare stereo16 [| 0uy; 1uy; 2uy |] [| 0uy; 7uy |])

/// <summary>
/// The render becomes the bytes of the format function in one block from position zero, worked by hand for 16 bits: 0.5 is 0x4000 and -1 is 0x8000, little-endian.
/// </summary>
[<Fact>]
let ``the render becomes the bytes of the format function worked by hand`` () =
    match Capture.rendered (Request.grant (requestOf Integer16 1 DitherNone) destination) [| 0.0f; 0.5f; -1.0f |] with
    | Ok bytes -> same [| 0x00uy; 0x00uy; 0x00uy; 0x40uy; 0x00uy; 0x80uy |] bytes
    | Error refusal -> failwithf "refused with %A" refusal

/// <summary>
/// A refusal of the format function comes back as the value it is: samples that are not whole frames.
/// </summary>
[<Fact>]
let ``a render that is not whole frames is a refusal not an exception`` () =
    match Capture.rendered stereo16 [| 0.0f; 0.5f; -1.0f |] with
    | Error(SourceNotWholeFrames length) -> same 3 length
    | other -> Assert.Fail $"expected a refusal but got %A{other}"

/// <summary>
/// The loop every backend has in some form, as a model: the source fills a block, the rest is silence, the format function writes the system's buffer, and the tap notes it.
/// </summary>
/// <param name="grant">The grant.</param>
/// <param name="tapped">The tap.</param>
/// <param name="blocks">The frames of each block the system asks for.</param>
/// <param name="samples">The render, interleaved, the granted channels of each frame.</param>
let private modelLoop grant tapped blocks samples =
    let channels = grant.GrantedChannels
    let listening = listeningToFrames channels samples
    let longest = List.fold max 0 blocks
    let scratch = Array.zeroCreate<float32> (longest * channels)
    let system = Array.zeroCreate<byte> (int (Frames.byteCount grant longest))

    blocks
    |> List.fold
        (fun position frames ->
            let lent = Span<float32>(scratch, 0, frames * channels)
            let given = max 0 (min frames (listening.Source.Fill lent))
            lent.Slice(given * channels).Clear()
            let size = int (Frames.byteCount grant frames)
            Frames.pack grant position (ReadOnlySpan<float32>(scratch, 0, frames * channels)) (Span<byte>(system, 0, size)) |> ignore
            tapped.Tap.Observe(ReadOnlySpan<byte>(system, 0, size))
            position + uint64 frames * 1UL<sample>)
        0UL<sample>
    |> ignore

/// <summary>
/// What a model backend's tap holds is what the simulated device heard and what the render becomes, byte for byte, for every encoding, one channel and two, with and without dither, and block cuts that include blocks of nothing and of one frame.
/// </summary>
[<Fact>]
let ``what a model backend taps is what the simulated device heard and what the render becomes`` () =
    let cuts = [ [ 0; 1; 7; 511; 512; 513; 1536 ]; [ 1; 1; 1; 1; 1 ]; [ 64 ]; [ 255; 0; 257 ] ]

    for encoding in encodings do
        for channels in [ 1; 2 ] do
            for dither in [ DitherNone; DitherTriangular ] do
                for blocks in cuts do
                    let frames = List.sum blocks
                    let samples = samplesOf (frames * channels)
                    let simulation = opened (scriptOf blocks) (requestOf encoding channels dither)
                    runOnce simulation.Device (listeningToFrames channels samples).Source
                    let grant = simulation.Device.Granted
                    let tapped = tapOf (int (Frames.byteCount grant frames))
                    modelLoop grant tapped blocks samples
                    same (simulation.Heard()).HeardBytes (tapped.Captured())
                    same 0L (tapped.Lost())

                    match Capture.rendered grant samples with
                    | Ok expected -> same Identical (Capture.compare grant expected (tapped.Captured()))
                    | Error refusal -> failwithf "refused with %A" refusal

/// <summary>
/// A backend that hands the system one wrong byte is found by the comparison, at the byte and the frame, which is what the play-and-capture oracle reports.
/// </summary>
[<Fact>]
let ``a capture with one wrong byte is reported at that byte and its frame`` () =
    let samples = samplesOf 64
    let grant = Request.grant (requestOf Integer16 2 DitherNone) destination
    let tapped = tapOf 1000
    modelLoop grant tapped [ 20; 12 ] samples

    match Capture.rendered grant samples with
    | Ok expected ->
        let damaged = tapped.Captured()
        damaged[37] <- damaged[37] + 1uy
        same (FirstDifference(37, 9, expected[37], damaged[37])) (Capture.compare grant expected damaged)
    | Error refusal -> failwithf "refused with %A" refusal

/// <summary>
/// Noting bytes allocates nothing on the calling thread, inside the capacity and past it: the callback does it.
/// </summary>
[<Fact>]
let ``noting bytes allocates nothing inside the capacity or past it`` () =
    let block = Array.zeroCreate<byte> 64
    let last = ref (tapOf 100000)

    let pass tapped =
        for _ in 1..1000 do
            tapped.Tap.Observe(ReadOnlySpan<byte>(block))

    let prepare () =
        let tapped = tapOf 100000
        last.Value <- tapped
        pass tapped
        fun () -> pass tapped

    same 0L (leastBytesOf prepare)
    same 28000L (last.Value.Lost())
