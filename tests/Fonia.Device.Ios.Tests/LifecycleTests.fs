module Fonia.Device.Ios.Tests.LifecycleTests

open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.Ios
open Fonia.Device.Ios.Tests.FakeSystem

/// <summary>
/// The port's lifecycle, as the simulated device keeps it: not started until started, one start at a time, a stop only after a start; each start activates the session again.
/// </summary>
[<Fact>]
let ``starting and stopping follow the port's rules and can be repeated`` () =
    let fake = make [] simulator hardware44100
    let device = (opened fake automatic).Device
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
    same (openingLog @ [ "Activate Ambient"; "Start"; "Stop"; "Activate Ambient"; "Start"; "Stop" ]) (fake.Log())

/// <summary>
/// A refusal to start by the unit is a typed fault, is in the events, and leaves the device able to start again.
/// </summary>
[<Fact>]
let ``a start the unit refuses is a typed fault, an event, and the device can start again`` () =
    let granted = Fonia.Output.Request.grant automatic (Offer.destination (Session.reading simulator hardware44100))

    let cases =
        [ FormatNotSupported, FormatRefused granted
          BadDevice, DeviceGone
          InvalidPropertyValue, SystemRefused { Call = "AudioOutputUnitStart"; Code = -10851 }
          Unrecognised 5, SystemRefused { Call = "AudioOutputUnitStart"; Code = 5 } ]

    for status, fault in cases do
        let fake = make [ "Start", 1, UnitRefused status ] simulator hardware44100
        let device = opened fake automatic
        let source, _ = counting 10 2
        same (Error fault) (device.Device.Start source)
        same Stopped (device.Device.State())
        same [ StartWasRefused { Call = StartUnit; Cause = UnitRefused status } ] (device.TakeEvents())
        same [] (device.TakeEvents())
        fake.Repair()
        same (Ok()) (device.Device.Start source)

/// <summary>
/// A start the session refuses, as when a call is in progress, is the same: a fault, an event, a device that stays stopped, and a later start that works.
/// </summary>
[<Fact>]
let ``a start the session refuses leaves the device stopped and able to start again`` () =
    let fake = make [ "Activate Ambient", 2, SessionRefused 561015905 ] simulator hardware44100
    let device = opened fake automatic
    let source, _ = counting 10 2
    same (Error(SystemRefused { Call = "AVAudioSession.setActive"; Code = 561015905 })) (device.Device.Start source)
    same Stopped (device.Device.State())
    same [ StartWasRefused { Call = ActivateSession; Cause = SessionRefused 561015905 } ] (device.TakeEvents())
    same false (List.contains "Start" (fake.Log()))
    same (Ok()) (device.Device.Start source)
    same Started (device.Device.State())

/// <summary>
/// A stop the system refuses is a fault and an event.
/// </summary>
[<Fact>]
let ``a stop the unit refuses is a typed fault and an event`` () =
    let fake = make [ "Stop", 1, UnitRefused BadDevice ] simulator hardware44100
    let device = opened fake automatic
    let source, _ = counting 10 2
    same (Ok()) (device.Device.Start source)
    same (Error DeviceGone) (device.Device.Stop())
    same [ StopWasRefused { Call = StopUnit; Cause = UnitRefused BadDevice } ] (device.TakeEvents())

/// <summary>
/// Closing stops what runs, takes the observation away, uninitialises, disposes and deactivates, once; closing again does nothing.
/// </summary>
[<Fact>]
let ``closing a running device releases everything once and closing again does nothing`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, _ = counting 10 2
    same (Ok()) (device.Device.Start source)
    same [] (device.Close())
    same Gone (device.Device.State())
    same (openingLog @ [ "Activate Ambient"; "Start"; "Stop" ] @ releasingLog) (fake.Log())
    same [] (device.Close())
    same (openingLog.Length + 3 + releasingLog.Length) (List.length (fake.Log()))
    same (Error DeviceGone) (device.Device.Start source)
    same (Error DeviceGone) (device.Device.Stop())

/// <summary>
/// Closing an idle device does not stop it, and a failure in releasing is reported as a value, in the order of the releasing.
/// </summary>
[<Fact>]
let ``closing an idle device does not stop it and the failures of releasing are returned`` () =
    let fake = make [ "Uninitialise", 2, UnitRefused BadDevice; "Deactivate", 1, SessionRefused 1 ] simulator hardware44100
    let device = opened fake automatic

    same
        [ { Call = UninitialiseUnit; Cause = UnitRefused BadDevice }
          { Call = DeactivateSession; Cause = SessionRefused 1 } ]
        (device.Close())

    same false (List.contains "Stop" (fake.Log()))
    same true (List.contains "Dispose" (fake.Log()))

/// <summary>
/// The delegate the system holds must not be collected while the device lives: the backend keeps it, and lets it go at the close.
/// </summary>
[<Fact>]
let ``the render callback stays alive until the device is closed`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    fake.ForgetCallback()
    System.GC.Collect()
    System.GC.WaitForPendingFinalizers()
    System.GC.Collect()
    same true (fake.CallbackAlive())
    device.Close() |> ignore
    System.GC.Collect()
    System.GC.WaitForPendingFinalizers()
    System.GC.Collect()
    same false (fake.CallbackAlive())
