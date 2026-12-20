module Fonia.Device.Linux.Tests.LinuxSelectorTests

open Xunit
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakePulse
open Fonia.Device.Linux.Tests.FakeAlsa

/// <summary>
/// A server that answers is the interface chosen and ALSA is not touched.
/// </summary>
[<Fact>]
let ``a server that answers is the interface chosen and ALSA is not touched`` () =
    let pulse = make working
    let alsa = makeAlsa alsaWorking

    match Linux.openDevice pulse.Calls alsa.AlsaCalls "default" 48000 ServerDefault automatic with
    | Ok(OnPulse device) ->
        same 48000 (Linux.port (OnPulse device)).Granted.GrantedRate
        same [] (alsa.Log())
    | other -> Assert.Fail $"%A{other}"

/// <summary>
/// A server that does not answer is ALSA's turn, with the name given.
/// </summary>
[<Fact>]
let ``a server that does not answer is ALSA's turn, with the name given`` () =
    let failure = { FailedCall = Connect; Outcome = LibraryAbsent "libpulse.so.0" }
    let pulse = make { working with Connecting = Error failure }
    let alsa = makeAlsa alsaWorking

    match Linux.openDevice pulse.Calls alsa.AlsaCalls "plughw:0" 48000 ServerDefault automatic with
    | Ok(OnAlsa _) -> same [ "probe:plughw:0" ] (alsa.Log())
    | other -> Assert.Fail $"%A{other}"

/// <summary>
/// When neither answers the answer carries what each said.
/// </summary>
[<Fact>]
let ``when neither answers the answer carries what each said`` () =
    let pulseFailure = failing Connect ConnectionRefused
    let alsaFailure = alsaFailing ProbeDevice NoSuchFile
    let pulse = make { working with Connecting = Error pulseFailure }
    let alsa = makeAlsa { alsaWorking with ProbeAnswer = Error alsaFailure }

    match Linux.openDevice pulse.Calls alsa.AlsaCalls "default" 48000 ServerDefault automatic with
    | Error nothing ->
        same (CouldNotOpen pulseFailure) nothing.PulseFault
        same (AlsaCouldNotOpen alsaFailure) nothing.AlsaFault
    | Ok _ -> Assert.Fail "opened"

/// <summary>
/// Close releases the interface that was chosen.
/// </summary>
[<Fact>]
let ``close releases the interface that was chosen`` () =
    let pulse = make working
    let alsa = makeAlsa alsaWorking

    match Linux.openDevice pulse.Calls alsa.AlsaCalls "default" 48000 ServerDefault automatic with
    | Ok backend ->
        same (Ok()) (Linux.close backend)
        same [ "connect"; "server"; "sink:fonia"; "disconnect" ] (pulse.Log())
    | Error _ -> Assert.Fail "not opened"

/// <summary>
/// A failed close is reported as text.
/// </summary>
[<Fact>]
let ``a failed close is reported as text`` () =
    let pulse = make { working with DisconnectingAnswer = Error(failing Disconnect BadState) }
    let alsa = makeAlsa alsaWorking

    match Linux.openDevice pulse.Calls alsa.AlsaCalls "default" 48000 ServerDefault automatic with
    | Ok backend -> same true (match Linux.close backend with | Error text -> text.Contains "BadState" | Ok() -> false)
    | Error _ -> Assert.Fail "not opened"
