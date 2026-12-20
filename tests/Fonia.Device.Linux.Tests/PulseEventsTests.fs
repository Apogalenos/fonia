module Fonia.Device.Linux.Tests.PulseEventsTests

open Xunit
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakePulse
open Fonia.Device.Linux.Tests.PulsePlayingTests

/// <summary>
/// A refusal that is not the loss of the server is the system's refusal with the call and the number, and the device stays stopped.
/// </summary>
[<Fact>]
let ``a stream the server refuses is the system's refusal with the call and the number and the device stays stopped`` () =
    let failure = failing OpenStream Access
    let _, device = opened { working with StreamAnswer = Error failure } ServerDefault
    let source, _ = sequenceSource 100

    same (Error(SystemRefused { Call = "pa_stream_connect_playback"; Code = 1 })) (device.Port.Start source)
    same Stopped (device.Port.State())
    same (Error NotStarted) (device.Port.Stop())
    same [ StartRefused failure ] (device.Events())
    same [] (device.Port.TakeEvents())

/// <summary>
/// A library that disappears between the opening and the start is the library's absence, and the device stays stopped.
/// </summary>
[<Fact>]
let ``a library that is absent at the start is the absence of that library and the device stays stopped`` () =
    let failure = { FailedCall = OpenStream; Outcome = LibraryAbsent "libpulse.so.0" }
    let _, device = opened { working with StreamAnswer = Error failure } ServerDefault
    let source, _ = sequenceSource 100

    same (Error(SystemAbsent "libpulse.so.0")) (device.Port.Start source)
    same Stopped (device.Port.State())

/// <summary>
/// A server that is gone when the stream is made is a device gone, once, as the port's removal.
/// </summary>
[<Fact>]
let ``a server that is gone when the stream is made is a device gone and one removal`` () =
    let failure = failing OpenStream ConnectionTerminated
    let _, device = opened { working with StreamAnswer = Error failure } ServerDefault
    let source, _ = sequenceSource 100

    same (Error DeviceGone) (device.Port.Start source)
    same Gone (device.Port.State())
    same [ DeviceRemoved ] (device.Port.TakeEvents())
    same [] (device.Port.TakeEvents())

/// <summary>
/// Every event that ends the connection or the stream while playing is one removal of the device.
/// </summary>
/// <param name="kind">The value the case gives.</param>
[<Theory>]
[<InlineData("killed")>]
[<InlineData("failed")>]
[<InlineData("terminated")>]
[<InlineData("context failed")>]
[<InlineData("context terminated")>]
let ``every event that ends the connection or the stream while playing is one removal of the device`` kind =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    let event =
        match kind with
        | "killed" -> StreamKilled
        | "failed" -> StreamFailed Io
        | "terminated" -> StreamTerminated
        | "context failed" -> ContextFailed ConnectionTerminated
        | _ -> ContextTerminated

    fake.Raise event

    same Gone (device.Port.State())
    same [ DeviceRemoved ] (device.Port.TakeEvents())
    same [] (device.Port.TakeEvents())

/// <summary>
/// A stream killed and then terminated is removed once, and a later event of the same kind adds nothing.
/// </summary>
[<Fact>]
let ``a stream killed and then terminated is removed once`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    fake.Raise StreamKilled
    fake.Raise StreamTerminated
    fake.Raise(ContextFailed ConnectionTerminated)

    same [ DeviceRemoved ] (device.Port.TakeEvents())
    same [ StreamKilled; StreamTerminated; ContextFailed ConnectionTerminated ] (device.Events())

/// <summary>
/// A server suspending the stream is an interruption: the device is interrupted, a start is refused as already started, and the end is the end of the interruption.
/// </summary>
[<Fact>]
let ``a suspended stream is an interrupted device until the server resumes it`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    fake.Raise StreamSuspended
    same DeviceState.Interrupted (device.Port.State())
    same (Error AlreadyStarted) (device.Port.Start source)
    same (Some grantedBuffer) (device.Buffer())
    same [ InterruptionBegan ] (device.Port.TakeEvents())

    fake.Raise StreamResumed
    same Started (device.Port.State())
    same [ InterruptionEnded ] (device.Port.TakeEvents())
    same [] (device.Port.TakeEvents())

/// <summary>
/// A suspension or a resumption that does not find a playing stream or a suspended one is no interruption.
/// </summary>
[<Fact>]
let ``a suspension of a device that does not play and a resumption of one that is not suspended are no interruption`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100

    fake.Raise StreamSuspended
    fake.Raise StreamResumed
    same Stopped (device.Port.State())
    same [] (device.Port.TakeEvents())

    device.Port.Start source |> ignore
    fake.Raise StreamResumed
    same Started (device.Port.State())
    fake.Raise StreamSuspended
    fake.Raise StreamSuspended
    same [ InterruptionBegan ] (device.Port.TakeEvents())

/// <summary>
/// A suspended device is stopped by a stop, which releases its stream and leaves the device stopped.
/// </summary>
[<Fact>]
let ``a suspended device is stopped by a stop and left stopped`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore
    fake.Raise StreamSuspended

    same (Ok()) (device.Port.Stop())
    same Stopped (device.Port.State())
    same [ "connect"; "server"; "sink:fonia"; "open:48000/2"; "close" ] (fake.Log())

/// <summary>
/// A suspended device whose stream is then killed is gone, with the interruption and the removal in order.
/// </summary>
[<Fact>]
let ``a suspended device whose stream is killed is gone with the interruption and the removal in order`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    fake.Raise StreamSuspended
    fake.Raise StreamKilled

    same Gone (device.Port.State())
    same [ InterruptionBegan; DeviceRemoved ] (device.Port.TakeEvents())

/// <summary>
/// A stream the server moved is a change of the default output, and the device plays on.
/// </summary>
[<Fact>]
let ``a stream the server moved is a change of the default output and the device plays on`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    fake.Raise(StreamMoved "other")

    same Started (device.Port.State())
    same [ DefaultOutputChanged ] (device.Port.TakeEvents())

/// <summary>
/// An underflow is the backend's own finding and the port hears nothing of it.
/// </summary>
[<Fact>]
let ``an underflow is not an event of the port`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    fake.Raise StreamUnderflow

    same [] (device.Port.TakeEvents())
    same [ StreamUnderflow ] (device.Events())

/// <summary>
/// The events come oldest first, each once, whatever thread raised them.
/// </summary>
[<Fact>]
let ``the events come oldest first and each once`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    [ StreamMoved "other"; StreamSuspended; StreamResumed; StreamKilled ] |> List.iter fake.Raise

    same [ DefaultOutputChanged; InterruptionBegan; InterruptionEnded; DeviceRemoved ] (device.Port.TakeEvents())
    same [] (device.Port.TakeEvents())

/// <summary>
/// A stop the library refuses is the system's refusal with the call and the number, and the device is gone.
/// </summary>
[<Fact>]
let ``a stop the library refuses is the system's refusal with the call and the number and the device is gone`` () =
    let failure = failing CloseStream BadState
    let _, device = opened { working with ClosingAnswer = Error failure } ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    same (Error(SystemRefused { Call = "pa_stream_disconnect"; Code = 15 })) (device.Port.Stop())
    same Gone (device.Port.State())
    same [ DeviceRemoved ] (device.Port.TakeEvents())

/// <summary>
/// A stop that finds the connection lost is a device gone.
/// </summary>
[<Fact>]
let ``a stop that finds the connection lost is a device gone`` () =
    let failure = failing CloseStream ConnectionTerminated
    let _, device = opened { working with ClosingAnswer = Error failure } ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    same (Error DeviceGone) (device.Port.Stop())
    same Gone (device.Port.State())

/// <summary>
/// A sink the server describes with no rate or no channels is a refusal of the call that read it, with the status for no data.
/// </summary>
[<Fact>]
let ``a sink with no rate or no channels is a refusal of the call that read it`` () =
    let refused = SystemRefused { Call = "pa_context_get_sink_info_by_name"; Code = 16 }

    same refused (Pulse.faultOf (SinkFormatUnusable { sink with SinkRate = 0 }))
    same refused (Pulse.faultOf (SinkFormatUnusable { sink with SinkChannels = 0 }))

/// <summary>
/// A library that is absent and a server that does not answer are both absences, and a refusal keeps its call and number.
/// </summary>
[<Fact>]
let ``at the opening a library and a server that are absent are absences and a refusal keeps its call and number`` () =
    let absent = { FailedCall = Connect; Outcome = LibraryAbsent "libpulse.so.0" }

    same (SystemAbsent "libpulse.so.0") (Pulse.faultOf (CouldNotOpen absent))
    same (SystemAbsent "PulseAudio or PipeWire server") (Pulse.faultOf (CouldNotOpen(failing Connect ConnectionRefused)))
    same (SystemAbsent "PulseAudio or PipeWire server") (Pulse.faultOf (CouldNotOpen { FailedCall = Connect; Outcome = NoAnswer }))
    same (SystemRefused { Call = "pa_context_get_server_info"; Code = 1 }) (Pulse.faultOf (CouldNotOpen(failing ReadServer Access)))

/// <summary>
/// A device that does not play has no latency to report.
/// </summary>
[<Fact>]
let ``a device that does not play has no latency to report`` () =
    let fake, device = opened { working with LatencyAnswer = Ok(Microseconds 20000L) } ServerDefault
    let source, _ = sequenceSource 100

    same LatencyNotReported (device.Port.Latency())
    device.Port.Start source |> ignore
    device.Port.Stop() |> ignore
    same LatencyNotReported (device.Port.Latency())
    same false (fake.Log() |> List.contains "latency")

/// <summary>
/// A playing device whose server has not yet sent timing is not yet known.
/// </summary>
[<Fact>]
let ``a playing device whose server has not yet sent timing has a latency not yet known`` () =
    let _, device = opened { working with LatencyAnswer = Ok NoTimingYet } ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    same LatencyNotYetKnown (device.Port.Latency())

/// <summary>
/// A playing device reports the latency the server computes, as one figure of the stream in seconds.
/// </summary>
[<Fact>]
let ``a playing device reports the latency the server computes as one figure of the stream`` () =
    let _, device = opened { working with LatencyAnswer = Ok(Microseconds 20000L) } ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    match device.Port.Latency() with
    | LatencyReported latency -> same [ { Covers = Stream; Amount = InSeconds 0.02 } ] (Latency.figures latency)
    | other -> Assert.Fail $"%A{other}"

/// <summary>
/// An answer that is not a positive figure, a failed call, or a stream the device no longer holds is not a latency.
/// </summary>
[<Fact>]
let ``a figure that is not positive and a failed call are not a latency`` () =
    let source, _ = sequenceSource 100

    for answer in [ Ok(Microseconds 0L); Ok(Microseconds -5L); Ok StreamReleased; Error(failing ReadLatency BadState) ] do
        let _, device = opened { working with LatencyAnswer = answer } ServerDefault
        device.Port.Start source |> ignore
        same LatencyNotReported (device.Port.Latency())

/// <summary>
/// A device that is gone reports no latency and does not ask the server.
/// </summary>
[<Fact>]
let ``a device that is gone reports no latency and does not ask the server`` () =
    let fake, device = opened { working with LatencyAnswer = Ok(Microseconds 20000L) } ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore
    fake.Raise StreamKilled

    same LatencyNotReported (device.Port.Latency())
    same false (fake.Log() |> List.contains "latency")
