module Fonia.Device.CoreAudio.Tests.DeviceChangeTests

open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// A notification when nothing changed is no event and no change of state.
/// </summary>
[<Fact>]
let ``a notification with nothing changed leaves the device as it was`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    same 0 (fake.Listener().Invoke(113u, 0u, 0n, 0n))
    same Stopped (device.Port.State())
    same [] (device.TakeEvents())

/// <summary>
/// Each change of the system is a typed event, once, makes the device gone, silences the callback and refuses a start.
/// </summary>
[<Fact>]
let ``a change of the default device, of the rate or of life is an event and the device is gone`` () =
    let changes =
        [
            { builtIn with DeviceId = 200u }, DefaultOutputChanged 200u, Fonia.Device.DeviceEvent.DefaultOutputChanged
            { builtIn with NominalRate = 48000.0 }, RateChanged 48000.0, Fonia.Device.DeviceEvent.FormatChanged(Offer.destination { builtIn with NominalRate = 48000.0 })
            { builtIn with Alive = false }, DeviceNotAlive, Fonia.Device.DeviceEvent.DeviceRemoved
        ]

    for now, event, portEvent in changes do
        let fake = make [] builtIn
        let device = opened fake automatic
        fake.Report now
        same 0 (fake.Listener().Invoke(113u, 0u, 0n, 0n))
        same Gone (device.Port.State())
        same [ event ] (device.TakeEvents())
        same [] (device.TakeEvents())
        same [ portEvent ] (device.Port.TakeEvents())
        same [] (device.Port.TakeEvents())
        let source, calls = counting 100 2
        same (Error DeviceGone) (device.Port.Start source)
        same 0 (calls ())

/// <summary>
/// A device that goes away while it plays: the callback gives silence from then on and never asks the source, a stop says it is gone, and closing releases everything.
/// </summary>
[<Fact>]
let ``a device that goes away while playing is silence, a typed stop and a clean close`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let source, calls = counting 1000 2
    same (Ok()) (device.Port.Start source)
    ask fake 2 8 |> ignore
    same 1 (calls ())
    fake.Report { builtIn with Alive = false }
    fake.Listener().Invoke(113u, 0u, 0n, 0n) |> ignore
    same Gone (device.Port.State())
    let _, samples, flagged = ask fake 2 8
    same (List.replicate 16 0.0f) (List.ofArray samples)
    same true flagged
    same 1 (calls ())
    same (Error DeviceGone) (device.Port.Stop())
    same (Error DeviceGone) (device.Port.Stop())
    same 1 (List.length (List.filter ((=) "Stop") (fake.Log())))
    same [] (device.Close())

/// <summary>
/// A system that cannot be read when a notification comes makes the device gone with the failure as the event.
/// </summary>
[<Fact>]
let ``a notification that cannot be read is an event that carries the failure`` () =
    for outcome in [ Returned BadObject; FrameworkAbsent ] do
        let fake = make [] builtIn
        let device = opened fake automatic
        fake.Unreadable outcome
        same 0 (fake.Listener().Invoke(113u, 0u, 0n, 0n))
        same Gone (device.Port.State())
        same [ DeviceUnreadable { FailedCall = ReadDefaultOutput; Outcome = outcome } ] (device.TakeEvents())

/// <summary>
/// The port's events come oldest first and each once, and the format that follows a change of rate is the destination the device reports now.
/// </summary>
[<Fact>]
let ``the port's events come oldest first, each once, with the destination of the new rate`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    fake.Report { builtIn with NominalRate = 96000.0; OutputChannels = 6 }
    fake.Listener().Invoke(113u, 0u, 0n, 0n) |> ignore
    fake.Report { builtIn with DeviceId = 200u }
    fake.Listener().Invoke(113u, 0u, 0n, 0n) |> ignore

    let moved =
        { RatesOffered = OnlyRate 96000
          NaturalRate = 96000
          ChannelsOffered = 6
          NaturalChannels = 2
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }

    same [ Fonia.Device.DeviceEvent.FormatChanged moved; Fonia.Device.DeviceEvent.DefaultOutputChanged ] (device.Port.TakeEvents())
    same [] (device.Port.TakeEvents())
    same Gone (device.Port.State())

/// <summary>
/// A device whose source threw stays faulted when the system then changes: what ended it first is what it reports, and the changes are still events.
/// </summary>
[<Fact>]
let ``a faulted device stays faulted when the device changes afterwards`` () =
    let fake = make [] builtIn
    let device = opened fake automatic

    let throwing =
        { new IFrameSource with
            /// <summary>Throws.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Nothing: it throws.</returns>
            member _.Fill target = invalidOp "the source of the test throws" }

    same (Ok()) (device.Port.Start throwing)
    ask fake 2 4 |> ignore
    fake.Report { builtIn with Alive = false }
    fake.Listener().Invoke(113u, 0u, 0n, 0n) |> ignore
    same (Faulted("InvalidOperationException", "the source of the test throws")) (device.Port.State())

    same
        [ Fonia.Device.DeviceEvent.CallbackFaulted("InvalidOperationException", "the source of the test throws")
          Fonia.Device.DeviceEvent.DeviceRemoved ]
        (device.Port.TakeEvents())
