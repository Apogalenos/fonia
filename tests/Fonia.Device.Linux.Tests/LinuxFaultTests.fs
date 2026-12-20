module Fonia.Device.Linux.Tests.LinuxFaultTests

open Xunit
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakePulse
open Fonia.Device.Linux.Tests.FakeAlsa

/// <summary>
/// The fault of a selector that found nothing, for a pair of faults.
/// </summary>
/// <param name="pulse">What the PulseAudio client interface said.</param>
/// <param name="alsa">What ALSA said.</param>
/// <returns>The fault of the port.</returns>
let private faultOfPair pulse alsa =
    Linux.faultOf "default" { PulseFault = CouldNotOpen pulse; AlsaFault = AlsaCouldNotOpen alsa }

/// <summary>
/// When neither interface is there the fault is an absence that names both of what was looked for.
/// </summary>
[<Fact>]
let ``when neither interface is there the fault is an absence that names what was looked for`` () =
    let library = { FailedCall = Connect; Outcome = LibraryAbsent "libpulse.so.0" }
    let alsaLibrary = { FailedAlsaCall = ProbeDevice; AlsaOutcome = AlsaLibraryAbsent "libasound.so.2" }

    same (SystemAbsent "libpulse.so.0; libasound.so.2") (faultOfPair library alsaLibrary)
    same (SystemAbsent "PulseAudio or PipeWire server; ALSA PCM default") (faultOfPair (failing Connect ConnectionRefused) (alsaFailing ProbeDevice NoSuchFile))
    same (SystemAbsent "libpulse.so.0; ALSA PCM default") (faultOfPair library (alsaFailing ProbeDevice NoSuchDevice))

/// <summary>
/// When one interface is there and refuses, its refusal is the fault, the PulseAudio client interface before ALSA.
/// </summary>
[<Fact>]
let ``when an interface is there and refuses its refusal is the fault`` () =
    let library = { FailedCall = Connect; Outcome = LibraryAbsent "libpulse.so.0" }

    same
        (SystemRefused { Call = "snd_pcm_open"; Code = -16 })
        (faultOfPair library (alsaFailing ProbeDevice DeviceBusy))

    same
        (SystemRefused { Call = "pa_context_connect"; Code = 1 })
        (faultOfPair (failing Connect Access) (alsaFailing ProbeDevice NoSuchFile))

    same
        (SystemRefused { Call = "pa_context_connect"; Code = 1 })
        (faultOfPair (failing Connect Access) (alsaFailing ProbeDevice DeviceBusy))

/// <summary>
/// The selector's own answer, over fakes with no server and no PCM, is the fault of the port that says both are absent.
/// </summary>
[<Fact>]
let ``the selector over fakes with no server and no pcm answers with the absence of both`` () =
    let pulse = make { working with Connecting = Error(failing Connect ConnectionRefused) }
    let alsa = makeAlsa { alsaWorking with ProbeAnswer = Error(alsaFailing ProbeDevice NoSuchFile) }

    match Linux.openDevice pulse.Calls alsa.AlsaCalls "default" 48000 ServerDefault automatic with
    | Error nothing -> same (SystemAbsent "PulseAudio or PipeWire server; ALSA PCM default") (Linux.faultOf "default" nothing)
    | Ok _ -> Assert.Fail "opened"
