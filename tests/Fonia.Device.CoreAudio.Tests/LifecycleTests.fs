module Fonia.Device.CoreAudio.Tests.LifecycleTests

open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// The port's lifecycle, as the simulated device keeps it: not started until started, one start at a time, a stop only after a start.
/// </summary>
[<Fact>]
let ``starting and stopping follow the port's rules and can be repeated`` () =
    let fake = make [] builtIn
    let device = (opened fake automatic).Port
    let source, _ = counting 10 2
    same (Error NotStarted) (device.Stop())
    same (Ok()) (device.Start source)
    same Started (device.State())
    same (Error AlreadyStarted) (device.Start source)
    same (Ok()) (device.Stop())
    same Stopped (device.State())
    same (Error NotStarted) (device.Stop())
    same (Ok()) (device.Start source)
    same (Ok()) (device.Stop())
    same (openingLog @ [ "Start"; "Stop"; "Start"; "Stop" ]) (fake.Log())

/// <summary>
/// A refusal to start is a typed fault, is in the events, and leaves the device able to start again.
/// </summary>
[<Fact>]
let ``a start the system refuses is a typed fault, an event, and the device can start again`` () =
    let refusal code = SystemRefused { Call = "AudioOutputUnitStart"; Code = code }

    let cases =
        [
            Returned FormatNotSupported, FormatRefused(Fonia.Output.Request.grant automatic (Offer.destination builtIn))
            Returned UnsupportedDeviceFormat, FormatRefused(Fonia.Output.Request.grant automatic (Offer.destination builtIn))
            Returned BadObject, DeviceGone
            Returned BadDevice, DeviceGone
            Returned BadStream, DeviceGone
            Returned HardwareNotRunning, DeviceGone
            Returned HardwareNotReady, DeviceGone
            Returned InvalidPropertyValue, refusal -10851
            Returned Unauthorized, refusal -10847
            Returned CannotDoInCurrentContext, refusal -10863
            Returned(Unrecognised 5), refusal 5
            FrameworkAbsent, SystemAbsent "AudioToolbox"
        ]

    for outcome, fault in cases do
        let fake = make [ "Start", outcome ] builtIn
        let device = opened fake automatic
        let source, _ = counting 10 2
        same (Error fault) (device.Port.Start source)
        same Stopped (device.Port.State())
        same [ StartRefused { FailedCall = StartUnit; Outcome = outcome } ] (device.TakeEvents())
        same [] (device.TakeEvents())
        same [] (device.Port.TakeEvents())

/// <summary>
/// Closing stops what runs, takes the listeners away, uninitialises and disposes, once; closing again does nothing.
/// </summary>
[<Fact>]
let ``closing a running device releases everything once and closing again does nothing`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let source, _ = counting 10 2
    same (Ok()) (device.Port.Start source)
    same [] (device.Close())
    same Gone (device.Port.State())

    same
        (openingLog
         @ [ "Start"; "Stop"; "Unlisten default"; "Unlisten alive 113"; "Unlisten rate 113"; "Uninitialise"; "Dispose" ])
        (fake.Log())

    same [] (device.Close())
    same (openingLog.Length + 7) (List.length (fake.Log()))
    same (Error DeviceGone) (device.Port.Start source)
    same (Error DeviceGone) (device.Port.Stop())

/// <summary>
/// Closing an idle device does not stop it, and a failure in releasing is reported as a value.
/// </summary>
[<Fact>]
let ``closing an idle device does not stop it and the failures of releasing are returned`` () =
    let fake = make [ "Uninitialise", Returned BadDevice; "Unlisten rate 113", FrameworkAbsent ] builtIn
    let device = opened fake automatic

    same
        [ { FailedCall = RemoveListener; Outcome = FrameworkAbsent }; { FailedCall = UninitialiseUnit; Outcome = Returned BadDevice } ]
        (device.Close())

    same false (List.contains "Stop" (fake.Log()))
    same true (List.contains "Dispose" (fake.Log()))

/// <summary>
/// A stop the system refuses is a fault and an event.
/// </summary>
[<Fact>]
let ``a stop the system refuses is a typed fault and an event`` () =
    let fake = make [ "Stop", Returned BadDevice ] builtIn
    let device = opened fake automatic
    let source, _ = counting 10 2
    same (Ok()) (device.Port.Start source)
    same (Error DeviceGone) (device.Port.Stop())
    same [ StopRefused { FailedCall = StopUnit; Outcome = Returned BadDevice } ] (device.TakeEvents())

/// <summary>
/// A stop the system refuses for a reason that is not a lost device is the system's refusal with the call and the number, and the device is not gone.
/// </summary>
[<Fact>]
let ``a stop the system refuses for another reason is a refusal with its number`` () =
    let fake = make [ "Stop", Returned InvalidParameter ] builtIn
    let device = opened fake automatic
    let source, _ = counting 10 2
    same (Ok()) (device.Port.Start source)
    same (Error(SystemRefused { Call = "AudioOutputUnitStop"; Code = -10878 })) (device.Port.Stop())
    same Stopped (device.Port.State())
    same [ StopRefused { FailedCall = StopUnit; Outcome = Returned InvalidParameter } ] (device.TakeEvents())
