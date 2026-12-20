module Fonia.Device.Linux.Tests.PulsePlayingTests

open System
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakePulse

/// <summary>
/// Opens a device on a fake, or fails the test.
/// </summary>
/// <param name="script">What the fake answers.</param>
/// <param name="buffering">How much to buffer.</param>
/// <returns>The fake and the device.</returns>
let opened script buffering =
    let fake = make script

    match Pulse.openDevice fake.Calls buffering automatic with
    | Ok device -> fake, device
    | Error fault ->
        Assert.Fail $"%A{fault}"
        failwith "unreachable"

/// <summary>
/// Pulls from the stream the fake has open, as the library does, a block of the stated frames of two channels.
/// </summary>
/// <param name="fake">The fake.</param>
/// <param name="frames">The frames asked for.</param>
/// <returns>What the pull answered and the span's content.</returns>
let served fake frames =
    let buffer = Array.create (frames * 2) 9.0f
    let answered = fake.Serve.Fill(Span<float32>(buffer))
    answered, buffer

/// <summary>
/// Starting makes a stream of the grant's rate and channels with the buffer asked for and the device is started.
/// </summary>
[<Fact>]
let ``starting makes a stream of the grant's rate and channels with the buffer asked for and the device is started`` () =
    let fake, device = opened working (TargetMilliseconds 40)
    let source, _ = sequenceSource 100

    same (Ok()) (device.Port.Start source)
    same Started (device.Port.State())
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2" ] (fake.Log())

    same
        [ { StreamRate = 48000
            StreamChannels = 2
            StreamBuffer = { TargetBytes = Some 15360; MinRequestBytes = Some 3840 } } ]
        (fake.Asked())

    same (Some grantedBuffer) (device.Buffer())

/// <summary>
/// Starting a mono device asks for a mono stream.
/// </summary>
[<Fact>]
let ``starting a mono device asks for a mono stream`` () =
    let fake, device = opened { working with SinkAnswer = Ok { sink with SinkChannels = 1 } } ServerDefault
    let source, _ = sequenceSource 100

    same (Ok()) (device.Port.Start source)
    same [ "connect"; "server"; "sink:fonia"; "open:48000/1" ] (fake.Log())

/// <summary>
/// Starting twice is already started and makes no second stream.
/// </summary>
[<Fact>]
let ``starting twice is already started and makes no second stream`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100

    same (Ok()) (device.Port.Start source)
    same (Error AlreadyStarted) (device.Port.Start source)
    same 1 (fake.Asked() |> List.length)

/// <summary>
/// Stopping without a start is not started and calls nothing.
/// </summary>
[<Fact>]
let ``stopping without a start is not started and calls nothing`` () =
    let fake, device = opened working ServerDefault

    same (Error NotStarted) (device.Port.Stop())
    same [ "connect"; "server"; "sink:fonia" ] (fake.Log())

/// <summary>
/// Stopping releases the stream and the device is stopped, and it can be started again with a new stream.
/// </summary>
[<Fact>]
let ``stopping releases the stream and the device is stopped, and it can be started again with a new stream`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100

    same (Ok()) (device.Port.Start source)
    same (Ok()) (device.Port.Stop())
    same Stopped (device.Port.State())
    same None (device.Buffer())
    same (Error NotStarted) (device.Port.Stop())
    same (Ok()) (device.Port.Start source)
    same Started (device.Port.State())
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2"; "close"; "open:48000/2" ] (fake.Log())

/// <summary>
/// A stream the server gave another rate than the sink's is a refused format, is released and leaves the device stopped.
/// </summary>
[<Fact>]
let ``a stream the server gave another rate than the sink's is a refused format, is released and leaves the device stopped`` () =
    let fake, device = opened { working with SpecGiven = Some(44100, 2) } ServerDefault
    let source, _ = sequenceSource 100

    same (Error(FormatRefused device.Port.Granted)) (device.Port.Start source)
    same Stopped (device.Port.State())
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2"; "close" ] (fake.Log())

/// <summary>
/// A stream the server gave another channel count is a refused format.
/// </summary>
[<Fact>]
let ``a stream the server gave another channel count is a refused format`` () =
    let _, device = opened { working with SpecGiven = Some(48000, 1) } ServerDefault
    let source, _ = sequenceSource 100

    same (Error(FormatRefused device.Port.Granted)) (device.Port.Start source)

/// <summary>
/// A stream refused as invalid is a refused format and the device stays stopped.
/// </summary>
[<Fact>]
let ``a stream refused as invalid is a refused format and the device stays stopped`` () =
    let _, device = opened { working with StreamAnswer = Error(failing OpenStream Invalid) } ServerDefault
    let source, _ = sequenceSource 100

    same (Error(FormatRefused device.Port.Granted)) (device.Port.Start source)
    same Stopped (device.Port.State())

/// <summary>
/// A stream that fails any other way is a device gone, the failure is an event and the device is gone.
/// </summary>
/// <param name="kind">The value the case gives.</param>
[<Theory>]
[<InlineData("refused")>]
[<InlineData("access")>]
[<InlineData("absent")>]
let ``a stream that fails any other way is a device gone, the failure is an event and the device is gone`` kind =
    let failure, answer, state =
        match kind with
        | "refused" -> failing OpenStream ConnectionRefused, Error DeviceGone, Gone
        | "access" ->
            failing OpenStream Access, Error(SystemRefused { Call = "pa_stream_connect_playback"; Code = 1 }), Stopped
        | _ ->
            { FailedCall = OpenStream; Outcome = LibraryAbsent "libpulse.so.0" },
            Error(SystemAbsent "libpulse.so.0"),
            Stopped

    let _, device = opened { working with StreamAnswer = Error failure } ServerDefault
    let source, _ = sequenceSource 100

    same answer (device.Port.Start source)
    same state (device.Port.State())
    same [ StartRefused failure ] (device.Events())

/// <summary>
/// An event that ends the connection while playing makes the device gone, is kept, and start and stop answer device gone.
/// </summary>
[<Fact>]
let ``an event that ends the connection while playing makes the device gone, is kept, and start and stop answer device gone`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    fake.Raise(ContextFailed ConnectionTerminated)

    same Gone (device.Port.State())
    same [ ContextFailed ConnectionTerminated ] (device.Events())
    same (Error DeviceGone) (device.Port.Start source)
    same (Error DeviceGone) (device.Port.Stop())
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2"; "close" ] (fake.Log())

/// <summary>
/// A stream killed by the server while stopped makes the device gone and a start is device gone.
/// </summary>
[<Fact>]
let ``a stream killed by the server while stopped makes the device gone and a start is device gone`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100

    fake.Raise StreamKilled

    same Gone (device.Port.State())
    same (Error DeviceGone) (device.Port.Start source)
    same [ "connect"; "server"; "sink:fonia" ] (fake.Log())

/// <summary>
/// A stream that moves, suspends, resumes or underflows is an event and the device plays on.
/// </summary>
[<Fact>]
let ``a stream that moves, suspends, resumes or underflows is an event and the device plays on`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    [ StreamMoved "other"; StreamSuspended; StreamResumed; StreamUnderflow ] |> List.iter fake.Raise

    same Started (device.Port.State())
    same [ StreamMoved "other"; StreamSuspended; StreamResumed; StreamUnderflow ] (device.Events())

/// <summary>
/// A stop the library refuses is an event and the device is not left started.
/// </summary>
[<Fact>]
let ``a stop the library refuses is an event and the device is not left started`` () =
    let failure = failing CloseStream BadState
    let _, device = opened { working with ClosingAnswer = Error failure } ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    same (Error(SystemRefused { Call = "pa_stream_disconnect"; Code = 15 })) (device.Port.Stop())
    same Gone (device.Port.State())
    same [ StopRefused failure ] (device.Events())

/// <summary>
/// The server sees the source's samples bit for bit, whatever the sizes of the blocks, and silence after what the source had.
/// </summary>
[<Fact>]
let ``the server sees the source's samples bit for bit, whatever the sizes of the blocks, and silence after what the source had`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 3000
    device.Port.Start source |> ignore
    let sizes = [ 1; 7; 479; 480; 481; 1440; 0; 3 ]

    let heard =
        sizes
        |> List.map (fun frames ->
            let answered, buffer = served fake frames
            same true (answered >= 0 && answered <= frames)
            buffer)
        |> Array.concat

    let expected =
        Array.init (List.sum sizes * 2) (fun index -> if index < 3000 then float32 (index + 1) else 0.0f)

    same (expected |> Array.map bitsOf) (heard |> Array.map bitsOf)

/// <summary>
/// A source that runs short is an underrun counted once per short block and silence follows it.
/// </summary>
[<Fact>]
let ``a source that runs short is an underrun counted once per short block and silence follows it`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 250
    device.Port.Start source |> ignore

    served fake 50 |> ignore
    same 0L (device.Underruns())
    served fake 50 |> ignore
    same 0L (device.Underruns())
    let answered, buffer = served fake 100
    same 25 answered
    same (Array.zeroCreate 150) (Array.sub buffer 50 150)
    same 1L (device.Underruns())
    served fake 10 |> ignore
    same 2L (device.Underruns())

/// <summary>
/// Closing stops what plays, disconnects once, and a second close is nothing to do.
/// </summary>
[<Fact>]
let ``closing stops what plays, disconnects once, and a second close is nothing to do`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    same (Ok()) (device.Close())
    same (Ok()) (device.Close())
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2"; "close"; "disconnect" ] (fake.Log())
    same Gone (device.Port.State())

/// <summary>
/// Closing a device that was never started disconnects and only that.
/// </summary>
[<Fact>]
let ``closing a device that was never started disconnects and only that`` () =
    let fake, device = opened working ServerDefault

    same (Ok()) (device.Close())
    same [ "connect"; "server"; "sink:fonia"; "disconnect" ] (fake.Log())

/// <summary>
/// A failure to disconnect is reported by close.
/// </summary>
[<Fact>]
let ``a failure to disconnect is reported by close`` () =
    let failure = failing Disconnect BadState
    let _, device = opened { working with DisconnectingAnswer = Error failure } ServerDefault

    same (Error failure) (device.Close())
