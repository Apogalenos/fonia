module Fonia.Device.Ios.Tests.InterruptionTests

open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.Ios
open Fonia.Device.Ios.Tests.FakeSystem

/// <summary>
/// An interruption by a call takes a running device out of its run: the state is Interrupted, the unit is stopped, the source is not called, a start is refused as already started, and the port and the account each tell it once.
/// </summary>
[<Fact>]
let ``an interruption suspends a running device without making it gone`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, calls = counting 100000 2
    same (Ok()) (device.Device.Start source)
    ask fake 2 16 |> ignore
    same 1 (calls ())
    fake.Announce SessionInterruptionBegan
    same Interrupted (device.Device.State())
    same [ InterruptionBegan ] (device.Device.TakeEvents())
    same [] (device.Device.TakeEvents())
    same [ SessionWasInterrupted ] (device.TakeEvents())
    same (openingLog @ [ "Activate Ambient"; "Start"; "Stop" ]) (fake.Log())
    let _, samples, silent = ask fake 2 16
    same (Array.zeroCreate 32) samples
    same true silent
    same 1 (calls ())
    same (Error AlreadyStarted) (device.Device.Start source)
    same (Ok()) (device.Device.Stop())
    same Stopped (device.Device.State())
    same (Error NotStarted) (device.Device.Stop())
    same (openingLog @ [ "Activate Ambient"; "Start"; "Stop" ]) (fake.Log())

/// <summary>
/// An interruption of a device that does not run is told and stops nothing, and the device stays stopped.
/// </summary>
[<Fact>]
let ``an interruption of a stopped device is told and stops nothing`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    fake.Announce SessionInterruptionBegan
    same Stopped (device.Device.State())
    same [ InterruptionBegan ] (device.Device.TakeEvents())
    same [ SessionWasInterrupted ] (device.TakeEvents())
    same openingLog (fake.Log())

/// <summary>
/// The end of an interruption that the system says to resume runs the device again with the source it had, the session activated again before the unit starts.
/// </summary>
[<Fact>]
let ``the end of an interruption resumes the device with the same source`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, calls = counting 100000 2
    same (Ok()) (device.Device.Start source)
    let _, first, _ = ask fake 2 4
    same (Array.init 8 (fun index -> float32 (index + 1))) first
    fake.Announce SessionInterruptionBegan
    same Interrupted (device.Device.State())
    fake.Announce(SessionInterruptionEnded true)
    same Started (device.Device.State())
    same [ "Activate Ambient"; "Start"; "Stop"; "Activate Ambient"; "Start" ] (fake.Log() |> List.skip openingLog.Length)
    let _, second, silent = ask fake 2 4
    same (Array.init 8 (fun index -> float32 (index + 9))) second
    same false silent
    same 2 (calls ())
    same [ InterruptionBegan; InterruptionEnded ] (device.Device.TakeEvents())
    same [ SessionWasInterrupted; InterruptionHasEnded true ] (device.TakeEvents())
    same (Error AlreadyStarted) (device.Device.Start source)
    same (Ok()) (device.Device.Stop())

/// <summary>
/// An end of interruption that the system does not say to resume leaves the device interrupted: it plays nothing, a start is refused as already started, and the host stops it and starts it again when it chooses.
/// </summary>
[<Fact>]
let ``an end of interruption without the word to resume leaves the device interrupted until the host acts`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, calls = counting 100000 2
    same (Ok()) (device.Device.Start source)
    fake.Announce SessionInterruptionBegan
    fake.Announce(SessionInterruptionEnded false)
    same Interrupted (device.Device.State())
    same [ InterruptionBegan; InterruptionEnded ] (device.Device.TakeEvents())
    same [ SessionWasInterrupted; InterruptionHasEnded false ] (device.TakeEvents())
    same (openingLog @ [ "Activate Ambient"; "Start"; "Stop" ]) (fake.Log())
    same (Error AlreadyStarted) (device.Device.Start source)
    same (Ok()) (device.Device.Stop())
    same (Ok()) (device.Device.Start source)
    same Started (device.Device.State())
    ask fake 2 4 |> ignore
    same 1 (calls ())

/// <summary>
/// A host that stopped the device during the interruption is not overruled by the end of it.
/// </summary>
[<Fact>]
let ``a device the host stopped during an interruption stays stopped at the end`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, calls = counting 100000 2
    same (Ok()) (device.Device.Start source)
    fake.Announce SessionInterruptionBegan
    same (Ok()) (device.Device.Stop())
    fake.Announce(SessionInterruptionEnded true)
    same Stopped (device.Device.State())
    same (openingLog @ [ "Activate Ambient"; "Start"; "Stop" ]) (fake.Log())
    same 0 (calls ())
    same [ InterruptionBegan; InterruptionEnded ] (device.Device.TakeEvents())

/// <summary>
/// A start the system refuses when the interruption ends leaves the device stopped and is told in the account, before the end.
/// </summary>
[<Fact>]
let ``a resume the system refuses leaves the device stopped and is told`` () =
    let failure = { Call = StartUnit; Cause = UnitRefused BadDevice }
    let fake = make [ "Start", 2, UnitRefused BadDevice ] simulator hardware44100
    let device = opened fake automatic
    let source, _ = counting 100000 2
    same (Ok()) (device.Device.Start source)
    fake.Announce SessionInterruptionBegan
    fake.Announce(SessionInterruptionEnded true)
    same Stopped (device.Device.State())
    same [ SessionWasInterrupted; StartWasRefused failure; InterruptionHasEnded true ] (device.TakeEvents())
    same [ InterruptionBegan; InterruptionEnded ] (device.Device.TakeEvents())
    same (Ok()) (device.Device.Start source)
    same Started (device.Device.State())

/// <summary>
/// The scripted sequence: began, a route change that keeps the format, ended, began again and never ended; the events of the port and of the account and the states, by hand.
/// </summary>
[<Fact>]
let ``a scripted sequence of notifications gives the events and the states stated by hand`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, _ = counting 100000 2
    same (Ok()) (device.Device.Start source)
    same Started (device.Device.State())
    fake.Announce SessionInterruptionBegan
    same Interrupted (device.Device.State())
    fake.Announce(SessionRouteChanged NewDeviceAvailable)
    same Interrupted (device.Device.State())
    fake.Announce(SessionInterruptionEnded true)
    same Started (device.Device.State())
    fake.Announce SessionInterruptionBegan
    same Interrupted (device.Device.State())
    same [ InterruptionBegan; RouteChanged; InterruptionEnded; InterruptionBegan ] (device.Device.TakeEvents())

    same
        [ SessionWasInterrupted
          RouteChangedKeepingFormat NewDeviceAvailable
          InterruptionHasEnded true
          SessionWasInterrupted ]
        (device.TakeEvents())

    same [] (device.Device.TakeEvents())
    same [] (device.TakeEvents())
    same [] (device.Close())
    same Gone (device.Device.State())
    same 2 (fake.Log() |> List.filter ((=) "Stop") |> List.length)

/// <summary>
/// An interruption that begins twice in a row stops the unit once, and each is told.
/// </summary>
[<Fact>]
let ``two interruptions in a row stop the unit once`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, _ = counting 100000 2
    same (Ok()) (device.Device.Start source)
    fake.Announce SessionInterruptionBegan
    fake.Announce SessionInterruptionBegan
    same [ SessionWasInterrupted; SessionWasInterrupted ] (device.TakeEvents())
    same [ InterruptionBegan; InterruptionBegan ] (device.Device.TakeEvents())
    same 1 (fake.Log() |> List.filter ((=) "Stop") |> List.length)

/// <summary>
/// A device that went gone during the interruption is not run again by the end of it.
/// </summary>
[<Fact>]
let ``a device that went gone while interrupted is not resumed`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, _ = counting 100000 2
    same (Ok()) (device.Device.Start source)
    fake.Announce SessionInterruptionBegan
    fake.Report { Hertz = 96000.0; ChannelCount = 2 }
    fake.Announce(SessionRouteChanged NewDeviceAvailable)
    same Gone (device.Device.State())
    fake.Announce(SessionInterruptionEnded true)
    same Gone (device.Device.State())
    same 1 (fake.Log() |> List.filter ((=) "Start") |> List.length)
    same (Error DeviceGone) (device.Device.Start source)
