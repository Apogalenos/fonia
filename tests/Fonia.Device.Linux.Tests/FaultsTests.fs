module Fonia.Device.Linux.Tests.FaultsTests

open Xunit
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// Every PulseAudio call names the library function it makes.
/// </summary>
[<Fact>]
let ``every PulseAudio call names the library function it makes`` () =
    let expected =
        [ "pa_context_connect"; "pa_context_get_server_info"; "pa_context_get_sink_info_by_name"
          "pa_stream_connect_playback"; "pa_stream_disconnect"; "pa_context_disconnect"; "pa_stream_get_latency" ]

    same expected ([ Connect; ReadServer; ReadSink; OpenStream; CloseStream; Disconnect; ReadLatency ] |> List.map Faults.pulseCall)

/// <summary>
/// Every ALSA call names the library function it makes.
/// </summary>
[<Fact>]
let ``every ALSA call names the library function it makes`` () =
    let expected =
        [ "snd_pcm_open"; "snd_pcm_open"; "snd_pcm_hw_params"; "snd_pcm_drop"; "snd_pcm_close" ]

    same expected ([ ProbeDevice; OpenPcm; SetParameters; DropPcm; ClosePcm ] |> List.map Faults.alsaCall)

/// <summary>
/// The name given to an absent server names both servers the PulseAudio interface serves.
/// </summary>
[<Fact>]
let ``the name given to an absent server names both servers the PulseAudio interface serves`` () =
    same "PulseAudio or PipeWire server" Faults.serverName

/// <summary>
/// A failure while opening PulseAudio that means the library or server is absent gives the absent name.
/// </summary>
[<Fact>]
let ``a failure while opening PulseAudio that means the library or server is absent gives the absent name`` () =
    same (SystemAbsent "libpulse.so.0") (Faults.atPulseOpening { FailedCall = Connect; Outcome = LibraryAbsent "libpulse.so.0" })
    same (SystemAbsent "PulseAudio or PipeWire server") (Faults.atPulseOpening { FailedCall = Connect; Outcome = Returned ConnectionRefused })
    same (SystemAbsent "PulseAudio or PipeWire server") (Faults.atPulseOpening { FailedCall = Connect; Outcome = Returned Killed })
    same (SystemAbsent "PulseAudio or PipeWire server") (Faults.atPulseOpening { FailedCall = ReadServer; Outcome = Returned Protocol })
    same (SystemAbsent "PulseAudio or PipeWire server") (Faults.atPulseOpening { FailedCall = Connect; Outcome = NoAnswer })

/// <summary>
/// A failure while opening PulseAudio that is a refusal names the call and the code.
/// </summary>
[<Fact>]
let ``a failure while opening PulseAudio that is a refusal names the call and the code`` () =
    same
        (SystemRefused { SystemStatus.Call = "pa_context_connect"; Code = 1 })
        (Faults.atPulseOpening { FailedCall = Connect; Outcome = Returned Access })
    same
        (SystemRefused { SystemStatus.Call = "pa_stream_connect_playback"; Code = 26 })
        (Faults.atPulseOpening { FailedCall = OpenStream; Outcome = Returned Busy })
    same
        (SystemRefused { SystemStatus.Call = "pa_context_get_sink_info_by_name"; Code = 99 })
        (Faults.atPulseOpening { FailedCall = ReadSink; Outcome = Returned (Unrecognised 99) })
    same
        (SystemRefused { SystemStatus.Call = "pa_stream_connect_playback"; Code = 3 })
        (Faults.atPulseOpening { FailedCall = OpenStream; Outcome = Returned Invalid })
    same
        (SystemRefused { SystemStatus.Call = "pa_stream_connect_playback"; Code = 8 })
        (Faults.atPulseOpening { FailedCall = OpenStream; Outcome = NoAnswer })
    same
        (SystemRefused { SystemStatus.Call = "pa_stream_get_latency"; Code = -1 })
        (Faults.atPulseOpening { FailedCall = ReadLatency; Outcome = Unreadable "x" })

/// <summary>
/// A failure on an open PulseAudio device that means the server is absent loses the device.
/// </summary>
[<Fact>]
let ``a failure on an open PulseAudio device that means the server is absent loses the device`` () =
    same LosesDevice (Faults.onPulseCall { FailedCall = ReadLatency; Outcome = Returned ConnectionRefused })
    same LosesDevice (Faults.onPulseCall { FailedCall = ReadLatency; Outcome = Returned Killed })
    same LosesDevice (Faults.onPulseCall { FailedCall = ReadLatency; Outcome = Returned Protocol })

/// <summary>
/// A failure on an open PulseAudio device that is a refusal refuses the call.
/// </summary>
[<Fact>]
let ``a failure on an open PulseAudio device that is a refusal refuses the call`` () =
    same (RefusesCall(SystemAbsent "libpulse.so.0")) (Faults.onPulseCall { FailedCall = ReadLatency; Outcome = LibraryAbsent "libpulse.so.0" })
    same
        (RefusesCall(SystemRefused { SystemStatus.Call = "pa_stream_get_latency"; Code = 1 }))
        (Faults.onPulseCall { FailedCall = ReadLatency; Outcome = Returned Access })
    same
        (RefusesCall(SystemRefused { SystemStatus.Call = "pa_stream_disconnect"; Code = 26 }))
        (Faults.onPulseCall { FailedCall = CloseStream; Outcome = Returned Busy })
    same
        (RefusesCall(SystemRefused { SystemStatus.Call = "pa_context_get_sink_info_by_name"; Code = 99 }))
        (Faults.onPulseCall { FailedCall = ReadSink; Outcome = Returned (Unrecognised 99) })
    same
        (RefusesCall(SystemRefused { SystemStatus.Call = "pa_stream_connect_playback"; Code = 3 }))
        (Faults.onPulseCall { FailedCall = OpenStream; Outcome = Returned Invalid })
    same
        (RefusesCall(SystemRefused { SystemStatus.Call = "pa_stream_connect_playback"; Code = 8 }))
        (Faults.onPulseCall { FailedCall = OpenStream; Outcome = NoAnswer })
    same
        (RefusesCall(SystemRefused { SystemStatus.Call = "pa_stream_get_latency"; Code = -1 }))
        (Faults.onPulseCall { FailedCall = ReadLatency; Outcome = Unreadable "x" })

/// <summary>
/// A failure while opening an ALSA PCM that means the library or device is absent gives the absent name.
/// </summary>
[<Fact>]
let ``a failure while opening an ALSA PCM that means the library or device is absent gives the absent name`` () =
    same
        (SystemAbsent "libasound.so.2")
        (Faults.atAlsaOpening "default" { FailedAlsaCall = OpenPcm; AlsaOutcome = AlsaLibraryAbsent "libasound.so.2" })
    same
        (SystemAbsent "ALSA PCM default")
        (Faults.atAlsaOpening "default" { FailedAlsaCall = OpenPcm; AlsaOutcome = AlsaReturned NoSuchFile })
    same
        (SystemAbsent "ALSA PCM default")
        (Faults.atAlsaOpening "default" { FailedAlsaCall = ProbeDevice; AlsaOutcome = AlsaReturned NoSuchDevice })

/// <summary>
/// A failure while opening an ALSA PCM that is a refusal names the call and the code.
/// </summary>
[<Fact>]
let ``a failure while opening an ALSA PCM that is a refusal names the call and the code`` () =
    same
        (SystemRefused { SystemStatus.Call = "snd_pcm_open"; Code = -16 })
        (Faults.atAlsaOpening "default" { FailedAlsaCall = OpenPcm; AlsaOutcome = AlsaReturned DeviceBusy })
    same
        (SystemRefused { SystemStatus.Call = "snd_pcm_hw_params"; Code = -22 })
        (Faults.atAlsaOpening "default" { FailedAlsaCall = SetParameters; AlsaOutcome = AlsaReturned InvalidArgument })
    same
        (SystemRefused { SystemStatus.Call = "snd_pcm_open"; Code = -999 })
        (Faults.atAlsaOpening "default" { FailedAlsaCall = ProbeDevice; AlsaOutcome = AlsaReturned (UnrecognisedError -999) })

/// <summary>
/// A failure on an open ALSA PCM that means the device is absent loses the device.
/// </summary>
[<Fact>]
let ``a failure on an open ALSA PCM that means the device is absent loses the device`` () =
    same LosesDevice (Faults.onAlsaCall { FailedAlsaCall = DropPcm; AlsaOutcome = AlsaReturned NoSuchDevice })
    same LosesDevice (Faults.onAlsaCall { FailedAlsaCall = DropPcm; AlsaOutcome = AlsaReturned NoSuchFile })

/// <summary>
/// A failure on an open ALSA PCM that is a refusal refuses the call.
/// </summary>
[<Fact>]
let ``a failure on an open ALSA PCM that is a refusal refuses the call`` () =
    same
        (RefusesCall(SystemRefused { SystemStatus.Call = "snd_pcm_drop"; Code = -16 }))
        (Faults.onAlsaCall { FailedAlsaCall = DropPcm; AlsaOutcome = AlsaReturned DeviceBusy })
    same
        (RefusesCall(SystemRefused { SystemStatus.Call = "snd_pcm_close"; Code = -77 }))
        (Faults.onAlsaCall { FailedAlsaCall = ClosePcm; AlsaOutcome = AlsaReturned PcmBadState })
    same
        (RefusesCall(SystemAbsent "libasound.so.2"))
        (Faults.onAlsaCall { FailedAlsaCall = ClosePcm; AlsaOutcome = AlsaLibraryAbsent "libasound.so.2" })

/// <summary>
/// A verdict that loses the device gives the device gone fault and a refusal gives its fault as it is.
/// </summary>
[<Fact>]
let ``a verdict that loses the device gives the device gone fault and a refusal gives its fault as it is`` () =
    same DeviceGone (Faults.faultOf LosesDevice)
    same
        (SystemRefused { SystemStatus.Call = "snd_pcm_open"; Code = -16 })
        (Faults.faultOf (RefusesCall(SystemRefused { SystemStatus.Call = "snd_pcm_open"; Code = -16 })))
    same (SystemAbsent "PulseAudio or PipeWire server") (Faults.faultOf (RefusesCall(SystemAbsent "PulseAudio or PipeWire server")))
