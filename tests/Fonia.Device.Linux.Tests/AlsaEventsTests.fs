module Fonia.Device.Linux.Tests.AlsaEventsTests

open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakeAlsa
open Fonia.Device.Linux.Tests.AlsaTests

/// <summary>
/// A device the library refuses at the opening, for a reason that is not its absence, is the system's refusal with the call and the number, and the device stays stopped.
/// </summary>
[<Fact>]
let ``a device the library refuses to open is the system's refusal with the call and the number and stays stopped`` () =
    let failure = alsaFailing OpenPcm DeviceBusy
    let _, device = alsaOpened { alsaWorking with OpenAnswer = Error failure }
    let source, _ = sequenceSource 100

    same (Error(SystemRefused { Call = "snd_pcm_open"; Code = -16 })) (device.AlsaPort.Start source)
    same Stopped (device.AlsaPort.State())
    same [ PcmStartRefused failure ] (device.AlsaEvents())
    same [] (device.AlsaPort.TakeEvents())

/// <summary>
/// A refusal while the parameters are set names that call.
/// </summary>
[<Fact>]
let ``a refusal while the parameters are set names the call that sets them`` () =
    let _, device = alsaOpened { alsaWorking with OpenAnswer = Error(alsaFailing SetParameters PcmBadState) }
    let source, _ = sequenceSource 100

    same (Error(SystemRefused { Call = "snd_pcm_hw_params"; Code = -77 })) (device.AlsaPort.Start source)
    same Stopped (device.AlsaPort.State())

/// <summary>
/// A device that is not there when the stream is opened is a device gone and one removal.
/// </summary>
/// <param name="code">The status the library answers.</param>
[<Theory>]
[<InlineData(-19)>]
[<InlineData(-2)>]
let ``a device that is not there when the stream is opened is a device gone and one removal`` code =
    let _, device = alsaOpened { alsaWorking with OpenAnswer = Error(alsaFailing OpenPcm (AlsaStatus.ofCode code |> Option.get)) }
    let source, _ = sequenceSource 100

    same (Error DeviceGone) (device.AlsaPort.Start source)
    same Gone (device.AlsaPort.State())
    same [ DeviceRemoved ] (device.AlsaPort.TakeEvents())
    same [] (device.AlsaPort.TakeEvents())

/// <summary>
/// A device removed while playing is one removal, with the failure kept as the backend's own event.
/// </summary>
[<Fact>]
let ``a device removed while playing is one removal`` () =
    let _, device = alsaOpened { alsaWorking with Steps = [ TakeAll; Fail -19 ] }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> device.AlsaPort.State() = Gone)

    same [ DeviceRemoved ] (device.AlsaPort.TakeEvents())
    same [] (device.AlsaPort.TakeEvents())
    same [ PcmLost NoSuchDevice ] (device.AlsaEvents())

/// <summary>
/// A write that fails for any other reason the loop cannot recover is also the end of the device.
/// </summary>
[<Fact>]
let ``a write that fails for a reason the loop cannot recover is a removal`` () =
    let _, device = alsaOpened { alsaWorking with Steps = [ Fail -5 ] }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> device.AlsaPort.State() = Gone)

    same [ DeviceRemoved ] (device.AlsaPort.TakeEvents())

/// <summary>
/// An underrun the loop recovers is no event of the port.
/// </summary>
[<Fact>]
let ``an underrun the loop recovers is no event of the port`` () =
    let _, device = alsaOpened { alsaWorking with Steps = [ TakeAll; Fail -32 ] }
    let source, calls = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> calls () > 10)

    same Started (device.AlsaPort.State())
    same [] (device.AlsaPort.TakeEvents())
    same [ PcmRecovered BrokenPipe ] (device.AlsaEvents())

/// <summary>
/// A suspended device is interrupted until the library has resumed it, and the end of the interruption comes after its beginning.
/// </summary>
[<Fact>]
let ``a suspended device is interrupted until the library has resumed it`` () =
    use resumed = new ManualResetEventSlim(false)
    let _, device = alsaOpened { alsaWorking with Steps = [ Fail -86 ]; RecoverWaits = Some resumed }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> device.AlsaPort.State() = DeviceState.Interrupted)

    same DeviceState.Interrupted (device.AlsaPort.State())
    same (Error AlreadyStarted) (device.AlsaPort.Start source)
    same [ InterruptionBegan ] (device.AlsaPort.TakeEvents())
    resumed.Set()
    until (fun () -> device.AlsaPort.State() = Started)

    same Started (device.AlsaPort.State())
    same [ InterruptionEnded ] (device.AlsaPort.TakeEvents())
    same [] (device.AlsaPort.TakeEvents())

/// <summary>
/// A device that cannot be resumed is an interruption and then a removal.
/// </summary>
[<Fact>]
let ``a device that cannot be resumed is an interruption and then a removal`` () =
    let _, device = alsaOpened { alsaWorking with Steps = [ Fail -86 ]; RecoverAnswer = -5 }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> device.AlsaPort.State() = Gone)

    same [ InterruptionBegan; DeviceRemoved ] (device.AlsaPort.TakeEvents())

/// <summary>
/// A stop the library refuses is the system's refusal with the call and the number, and the device is gone.
/// </summary>
[<Fact>]
let ``a close the library refuses at the stop is the system's refusal with the call and the number and the device is gone`` () =
    let failure = alsaFailing ClosePcm PcmBadState
    let _, device = alsaOpened { alsaWorking with CloseAnswer = Error failure }
    let source, _ = sequenceSource 100
    device.AlsaPort.Start source |> ignore

    same (Error(SystemRefused { Call = "snd_pcm_close"; Code = -77 })) (device.AlsaPort.Stop())
    same Gone (device.AlsaPort.State())
    same [ DeviceRemoved ] (device.AlsaPort.TakeEvents())

/// <summary>
/// A stop that finds the device no longer there is a device gone.
/// </summary>
[<Fact>]
let ``a stop that finds the device no longer there is a device gone`` () =
    let _, device = alsaOpened { alsaWorking with DropAnswer = Error(alsaFailing DropPcm NoSuchDevice) }
    let source, _ = sequenceSource 100
    device.AlsaPort.Start source |> ignore

    same (Error DeviceGone) (device.AlsaPort.Stop())
    same Gone (device.AlsaPort.State())

/// <summary>
/// At the opening a library or a PCM that is absent is an absence, naming it, and a refusal keeps its call and number.
/// </summary>
[<Fact>]
let ``at the opening a library or a pcm that is absent is an absence and a refusal keeps its call and number`` () =
    let library = { FailedAlsaCall = ProbeDevice; AlsaOutcome = AlsaLibraryAbsent "libasound.so.2" }

    same (SystemAbsent "libasound.so.2") (Alsa.faultOf "default" (AlsaCouldNotOpen library))
    same (SystemAbsent "ALSA PCM default") (Alsa.faultOf "default" (AlsaCouldNotOpen(alsaFailing ProbeDevice NoSuchFile)))
    same (SystemRefused { Call = "snd_pcm_open"; Code = -16 }) (Alsa.faultOf "default" (AlsaCouldNotOpen(alsaFailing ProbeDevice DeviceBusy)))

/// <summary>
/// A device that does not play has no latency to report.
/// </summary>
[<Fact>]
let ``an alsa device that does not play has no latency to report`` () =
    let _, device = alsaOpened { alsaWorking with DelayAnswer = 960 }
    let source, calls = sequenceSource 100000

    same LatencyNotReported (device.AlsaPort.Latency())
    device.AlsaPort.Start source |> ignore
    until (fun () -> calls () > 5)
    device.AlsaPort.Stop() |> ignore
    same LatencyNotReported (device.AlsaPort.Latency())

/// <summary>
/// A playing device whose loop has not yet written a period has a latency not yet known, and after it the delay the library reads is the latency in frames.
/// </summary>
[<Fact>]
let ``a playing alsa device is not yet known before its first period and reports the delay after it`` () =
    use written = new ManualResetEventSlim(false)
    let _, device = alsaOpened { alsaWorking with DelayAnswer = 960; WriteWaits = Some written }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore

    same LatencyNotYetKnown (device.AlsaPort.Latency())
    written.Set()
    until (fun () -> device.AlsaPort.Latency() <> LatencyNotYetKnown)

    match device.AlsaPort.Latency() with
    | LatencyReported latency -> same [ { Covers = Stream; Amount = InFrames 960 } ] (Latency.figures latency)
    | other -> Assert.Fail $"%A{other}"

/// <summary>
/// A delay that is zero or an error is not a latency.
/// </summary>
/// <param name="answer">What the library answers.</param>
[<Theory>]
[<InlineData(0)>]
[<InlineData(-32)>]
let ``a delay that is zero or an error is not a latency`` answer =
    let _, device = alsaOpened { alsaWorking with DelayAnswer = answer }
    let source, _ = sequenceSource 100000
    device.AlsaPort.Start source |> ignore
    until (fun () -> device.AlsaPort.Latency() <> LatencyNotYetKnown)

    same LatencyNotReported (device.AlsaPort.Latency())
