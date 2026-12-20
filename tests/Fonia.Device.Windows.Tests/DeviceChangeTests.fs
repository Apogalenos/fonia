module Fonia.Device.Windows.Tests.DeviceChangeTests

open Xunit
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// A poll that finds the same endpoint with the same format says nothing and changes nothing.
/// </summary>
[<Fact>]
let ``a poll that finds the same endpoint says nothing`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    device.Poll()
    same [] (device.TakeEvents())
    same Stopped (device.Device.State())
    fake.Free()

/// <summary>
/// A poll that finds another default endpoint, another mix format or no endpoint posts the event that says which, once, and the device is gone, whether it was running or not.
/// </summary>
[<Fact>]
let ``a poll that finds a change posts the event once and the device is gone`` () =
    let failure = { FailedCall = ReadEndpoint; Outcome = Returned ElementNotFound }

    let cases =
        [ Ok { builtIn with EndpointId = "{0.0.0.00000000}.{other}" }, DefaultEndpointChanged "{0.0.0.00000000}.{other}"
          Ok { builtIn with Mix = { stereoMix with Rate = 44100 } }, MixFormatChanged { stereoMix with Rate = 44100 }
          Ok { builtIn with Mix = { stereoMix with Channels = 6; ChannelMask = 0x3Fu } }, MixFormatChanged { stereoMix with Channels = 6; ChannelMask = 0x3Fu }
          Error failure, EndpointUnreadable failure ]

    for reading, event in cases do
        for running in [ false; true ] do
            let fake = make [] 480 builtIn
            let device = opened fake automatic
            let source, calls, _ = counting 100000000 2

            match running with
            | true -> same (Ok()) (device.Device.Start source)
            | false -> ()

            fake.Report reading
            device.Poll()
            same [ event ] (device.TakeEvents())
            same Gone (device.Device.State())
            device.Poll()
            same [] (device.TakeEvents())
            Assert.True(eventually (fun () -> List.contains "Leave" (fake.Log()) || not running))
            let atLoss = calls ()
            fake.Tick()
            System.Threading.Thread.Sleep 20
            same atLoss (calls ())
            same (Error DeviceGone) (device.Device.Start source)

            match running with
            | true -> same (Error DeviceGone) (device.Device.Stop())
            | false -> ()

            same [] (device.Close())
            fake.Free()

/// <summary>
/// A poll after the device was closed or lost does not read the system.
/// </summary>
[<Fact>]
let ``a poll of a closed or lost device reads nothing`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    device.Close() |> ignore
    let before = fake.Log() |> List.length
    device.Poll()
    same before (List.length (fake.Log()))
    fake.Free()
