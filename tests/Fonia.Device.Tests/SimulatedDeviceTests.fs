module Fonia.Device.Tests.SimulatedDeviceTests

open System
open System.Threading
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport

/// <summary>
/// The device offers what the script says, and is granted what the pure grant of that offer gives for the request.
/// </summary>
[<Fact>]
let ``a simulated device offers its script's destination and the grant of the request`` () =
    let request = requestOf Integer24Packed 2 DitherNone
    let simulation = opened (scriptOf [ 1 ]) request
    same destination simulation.Device.Offered
    same (Request.grant request destination) simulation.Device.Granted
    same Stopped (simulation.Device.State())

/// <summary>
/// A device that refuses the format it was granted is a typed refusal that carries the grant, not an exception.
/// </summary>
[<Fact>]
let ``a device that refuses the format is a typed refusal carrying the grant`` () =
    let request = requestOf Integer16 1 DitherAutomatic

    match SimulatedDevice.create { scriptOf [ 1 ] with Acceptance = RefusesFormat } request with
    | Error(FormatRefused refused) -> same (Request.grant request destination) refused
    | other -> Assert.Fail $"expected a refusal of the format but got %A{other.IsOk}"

/// <summary>
/// Six samples worked by hand: 16 bits, little-endian, one channel, in blocks of one, two and three frames.
/// </summary>
[<Fact>]
let ``the record of a mono 16-bit device is the bytes worked by hand whatever the blocks`` () =
    let samples = [| 0.0f; 0.5f; -0.5f; 1.0f; -1.0f; 0.25f |]
    let expected = [| 0x00uy; 0x00uy; 0x00uy; 0x40uy; 0x00uy; 0xC0uy; 0xFFuy; 0x7Fuy; 0x00uy; 0x80uy; 0x00uy; 0x20uy |]

    for blocks in [ [ 1; 2; 3 ]; [ 6 ]; [ 3; 3 ]; [ 1; 1; 1; 1; 1; 1 ]; [ 0; 6; 0 ] ] do
        let simulation = opened (scriptOf blocks) (requestOf Integer16 1 DitherNone)
        runOnce simulation.Device (listeningTo samples).Source
        same expected (simulation.Heard()).HeardBytes

/// <summary>
/// One channel copied to two is two equal words in each frame.
/// </summary>
[<Fact>]
let ``the record of a stereo 16-bit device holds each frame twice`` () =
    let samples = [| 0.5f; 0.5f; -1.0f; -1.0f |]
    let expected = [| 0x00uy; 0x40uy; 0x00uy; 0x40uy; 0x00uy; 0x80uy; 0x00uy; 0x80uy |]
    let simulation = opened (scriptOf [ 1; 1 ]) (requestOf Integer16 2 DitherNone)
    runOnce simulation.Device (listeningToFrames 2 samples).Source
    same expected (simulation.Heard()).HeardBytes

/// <summary>
/// The block sizes the tests choose: one frame, odd sizes, one more and one less than a power of two, sizes beyond any buffer, and blocks of nothing.
/// </summary>
/// <param name="total">The frames of the stream.</param>
/// <returns>The lists of block sizes, each adding up to the total.</returns>
let cuts total =
    [
        [ total ]
        List.replicate total 1
        List.replicate (total / 7) 7 @ [ total % 7 ]
        [ 0; total / 2; 0; total - total / 2; 0 ]
        [ 1; total - 1 ]
        [ total - 1; 1 ]
        [ 127; 128; 129; total - 384 ]
        [ 255; 257; total - 512 ]
    ]

/// <summary>
/// The format function's one-block result is the record whatever the blocks, for every encoding, one channel and two, with and without dither: the dither's position is the stream's.
/// </summary>
[<Fact>]
let ``the record equals the format function on the whole stream whatever the block sizes`` () =
    for encoding in encodings do
        for channels in [ 1; 2 ] do
            for dither in [ DitherNone; DitherTriangular; DitherAutomatic ] do
                let samples = samplesOf (channels * 1000)
                let request = requestOf encoding channels dither

                let granted = Request.grant request destination
                let expected = packedOnce granted samples

                for blocks in cuts 1000 do
                    let simulation = opened (scriptOf blocks) request
                    runOnce simulation.Device (listeningToFrames channels samples).Source
                    let heard = simulation.Heard()
                    same expected heard.HeardBytes
                    same blocks heard.BlocksAsked
                    same blocks heard.FramesProvided

/// <summary>
/// The source is lent a span of exactly the size of the block, and the zero block is a span of nothing.
/// </summary>
[<Fact>]
let ``the source is lent a span of exactly the block's size, empty blocks included`` () =
    let blocks = [ 1; 0; 5; 4096; 0; 3 ]
    let listening = listeningTo (samplesOf 100)
    let simulation = opened (scriptOf blocks) (requestOf Integer16 1 DitherNone)
    runOnce simulation.Device listening.Source
    same blocks (listening.Lengths())

/// <summary>
/// A block beyond what the source has is padded with silence, and the record says how many frames the source gave.
/// </summary>
[<Fact>]
let ``a source that runs short is padded with silence and the shortfall is in the record`` () =
    let samples = samplesOf 10
    let blocks = [ 4; 4; 4; 4; 100000 ]
    let request = requestOf Integer16 1 DitherTriangular
    let granted = Request.grant request destination
    let simulation = opened (scriptOf blocks) request
    runOnce simulation.Device (listeningTo samples).Source
    let heard = simulation.Heard()
    same [ 4; 4; 2; 0; 0 ] heard.FramesProvided
    same blocks heard.BlocksAsked
    same (packedOnce granted (Array.append samples (Array.zeroCreate (100016 - 10)))) heard.HeardBytes

/// <summary>
/// Starting a started device is a typed fault and changes nothing, on the caller's thread and on a thread of the device's own.
/// </summary>
[<Fact>]
let ``starting twice is the typed fault already started`` () =
    for driving in [ OnCallersThread; OnOwnThread ] do
        let simulation = opened { scriptOf [ 3; 3 ] with Driving = driving } (requestOf Integer16 1 DitherNone)
        let samples = samplesOf 6
        same (Ok()) (simulation.Device.Start (listeningTo samples).Source)
        same Started (simulation.Device.State())
        same (Error AlreadyStarted) (simulation.Device.Start (listeningTo samples).Source)
        same (Ok()) (simulation.Device.Stop())
        same Stopped (simulation.Device.State())
        same (packedOnce (simulation.Device.Granted) samples) (simulation.Heard()).HeardBytes

/// <summary>
/// Stopping a device that is not started, or that has been stopped, is a typed fault.
/// </summary>
[<Fact>]
let ``stopping without a start is the typed fault not started`` () =
    let simulation = opened (scriptOf [ 3 ]) (requestOf Integer16 1 DitherNone)
    same (Error NotStarted) (simulation.Device.Stop())
    same Stopped (simulation.Device.State())
    runOnce simulation.Device (listeningTo (samplesOf 3)).Source
    same (Error NotStarted) (simulation.Device.Stop())

/// <summary>
/// The blocks are asked on the caller's thread or on one thread of the device's own, as the script says.
/// </summary>
[<Fact>]
let ``the blocks are asked on the thread the script names`` () =
    let here = Thread.CurrentThread.ManagedThreadId

    for driving, blocks in [ OnCallersThread, [ 2; 2; 2 ]; OnOwnThread, [ 2; 2; 2; 2; 2 ] ] do
        let listening = listeningTo (samplesOf 10)
        let simulation = opened { scriptOf blocks with Driving = driving } (requestOf Integer16 1 DitherNone)
        runOnce simulation.Device listening.Source
        let threads = listening.Threads() |> List.distinct

        match driving with
        | OnCallersThread -> same [ here ] threads
        | OnOwnThread ->
            same 1 (List.length threads)
            Assert.NotEqual(here, threads[0])

/// <summary>
/// A device told to go away after some blocks hands exactly those blocks, is then gone, and answers every call with the typed fault.
/// </summary>
[<Fact>]
let ``a device that goes away mid run keeps what it was handed and is gone`` () =
    let samples = samplesOf 40

    for driving in [ OnCallersThread; OnOwnThread ] do
        for after in [ 0; 1; 2; 3 ] do
            let request = requestOf Integer16 1 DitherTriangular
            let script = { scriptOf [ 10; 10; 10; 10 ] with Driving = driving; Presence = GoneAfter after }
            let simulation = opened script request
            same (Ok()) (simulation.Device.Start (listeningTo samples).Source)
            same (Error DeviceGone) (simulation.Device.Stop())
            same Gone (simulation.Device.State())
            same (Error DeviceGone) (simulation.Device.Stop())
            same (Error DeviceGone) (simulation.Device.Start (listeningTo samples).Source)
            let heard = simulation.Heard()
            same (List.replicate after 10) heard.BlocksAsked
            let granted = simulation.Device.Granted
            same (Array.sub (packedOnce granted samples) 0 (after * 10 * 2)) heard.HeardBytes

/// <summary>
/// A device that never goes away and a script that ends before it would are the same thing.
/// </summary>
[<Fact>]
let ``a device told to go away after more blocks than the script has stays`` () =
    let simulation = opened { scriptOf [ 5; 5 ] with Presence = GoneAfter 3 } (requestOf Integer16 1 DitherNone)
    runOnce simulation.Device (listeningTo (samplesOf 10)).Source
    same Stopped (simulation.Device.State())

/// <summary>
/// A device gone before it starts refuses the start, and was never asked anything.
/// </summary>
[<Fact>]
let ``a device gone before the start refuses the start`` () =
    let simulation = opened { scriptOf [ 5 ] with Presence = GoneBeforeStart } (requestOf Integer16 1 DitherNone)
    same Gone (simulation.Device.State())
    same (Error DeviceGone) (simulation.Device.Start (listeningTo (samplesOf 5)).Source)
    same [] (simulation.Heard()).BlocksAsked

/// <summary>
/// A device started again after a stop goes on from where the stream was: the dither's position is the stream's, not the run's.
/// </summary>
[<Fact>]
let ``a restarted device continues the stream and its dither`` () =
    let samples = samplesOf 16
    let simulation = opened (scriptOf [ 4; 4 ]) (requestOf Integer16 1 DitherTriangular)
    let listening = listeningTo samples
    runOnce simulation.Device listening.Source
    runOnce simulation.Device listening.Source
    let heard = simulation.Heard()
    same [ 4; 4; 4; 4 ] heard.BlocksAsked
    same (packedOnce simulation.Device.Granted samples) heard.HeardBytes

/// <summary>
/// Of two starts made at the same moment on two threads, exactly one wins and the other is told the device is already started, however often it is tried.
/// </summary>
[<Fact>]
let ``of two simultaneous starts exactly one wins`` () =
    for _ in 1..300 do
        let simulation = opened { scriptOf [ 4 ] with Driving = OnOwnThread } (requestOf Integer16 1 DitherNone)
        let gate = new Barrier(2)

        let attempt () =
            gate.SignalAndWait()
            simulation.Device.Start (listeningTo (samplesOf 4)).Source

        let other = Tasks.Task.Run attempt
        let mine = attempt ()
        let results = [ mine; other.Result ]
        same 1 (List.length (List.filter (fun result -> result = Ok()) results))
        same 1 (List.length (List.filter (fun result -> result = Error AlreadyStarted) results))
        same (Ok()) (simulation.Device.Stop())

/// <summary>
/// A destination whose natural channel count is zero grants no channel: the device is refused at its making with the grant, and there is no run whose format function divides by zero.
/// </summary>
[<Fact>]
let ``a destination with no natural channel is a typed refusal carrying the grant`` () =
    let nothing = { destination with NaturalChannels = 0 }

    match SimulatedDevice.create { scriptOf [ 1; 2 ] with Offer = nothing } (Request.automatic 7UL) with
    | Error(FormatRefused refused) -> same 0 refused.GrantedChannels
    | Error other -> Assert.Fail $"expected the format refused but got %A{other}"
    | Ok _ -> Assert.Fail "a device with no channel was made"

/// <summary>
/// At every point of a device's life, before the start, while it runs, after the stop and once it has gone, state, stop, start and the record are values and none of them throws.
/// </summary>
[<Fact>]
let ``state, stop, start and the record are values at every point of a device's life`` () =
    let samples = Array.create 16 0.25f

    for presence in [ Stays; GoneAfter 1; GoneAfter 2 ] do
        for driving in [ OnCallersThread; OnOwnThread ] do
            let simulation = opened { scriptOf [ 4; 4 ] with Presence = presence; Driving = driving } (requestOf Integer16 1 DitherNone)
            let device = simulation.Device
            same Stopped (device.State())
            same (Error NotStarted) (device.Stop())
            same 0 (simulation.Heard()).HeardBytes.Length
            let started = device.Start (listeningTo samples).Source
            Assert.True(started.IsOk, $"the start was refused: %A{started}")
            device.State() |> ignore
            Assert.True((device.Start (listeningTo samples).Source).IsError, "a second start was accepted")
            device.Stop() |> ignore
            device.State() |> ignore
            device.Stop() |> ignore
            (simulation.Heard()).HeardBytes |> ignore

/// <summary>
/// A script that asks for a block of fewer than no frames is a typed refusal naming the first such block, whatever the other blocks and the presence: no run is made that throws.
/// </summary>
[<Fact>]
let ``a script with a negative block is a typed refusal naming it`` () =
    for blocks in [ [ -1 ]; [ 4; -3; -5 ]; [ 0; 0; -2; 4 ] ] do
        for presence in [ Stays; GoneBeforeStart; GoneAfter 1 ] do
            match SimulatedDevice.create { scriptOf blocks with Presence = presence } (requestOf Integer16 1 DitherNone) with
            | Error(BlockLengthNegative frames) -> same (List.find (fun asked -> asked < 0) blocks) frames
            | other -> Assert.Fail $"expected the negative block refused but got %A{other.IsOk}"

    Assert.True((SimulatedDevice.create (scriptOf [ 0; 4; 0 ]) (requestOf Integer16 1 DitherNone)).IsOk, "blocks of no frames are refused")
