module Fonia.Device.Ios.Tests.RouteChangeTests

open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.Ios
open Fonia.Device.Ios.Tests.FakeSystem

/// <summary>
/// A change of route that leaves the granted format as it is: told, and the device goes on with the same source.
/// </summary>
[<Fact>]
let ``a route change that keeps the format is told and the device goes on`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, calls = counting 100000 2
    same (Ok()) (device.Device.Start source)
    fake.Report { Hertz = 44100.0; ChannelCount = 6 }
    fake.Announce(SessionRouteChanged OldDeviceUnavailable)
    same Started (device.Device.State())
    same [ RouteChangedKeepingFormat OldDeviceUnavailable ] (device.TakeEvents())
    same [ RouteChanged ] (device.Device.TakeEvents())
    same [] (device.Device.TakeEvents())
    ask fake 2 4 |> ignore
    same 1 (calls ())

/// <summary>
/// A change of route to hardware with another rate makes the device gone, told with what the hardware reports now, for the host to open another.
/// </summary>
[<Fact>]
let ``a route change to another rate is told and makes the device gone`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, calls = counting 100000 2
    same (Ok()) (device.Device.Start source)
    let now = { Hertz = 48000.0; ChannelCount = 2 }
    fake.Report now
    fake.Announce(SessionRouteChanged NewDeviceAvailable)
    same Gone (device.Device.State())
    same [ RouteChangedLeavingFormat(NewDeviceAvailable, now) ] (device.TakeEvents())

    let offeredNow =
        {
            RatesOffered = OnlyRate 48000
            NaturalRate = 48000
            ChannelsOffered = 2
            NaturalChannels = 2
            EncodingsOffered = [ FloatingPoint32 ]
            NaturalEncoding = FloatingPoint32
        }

    same [ FormatChanged offeredNow ] (device.Device.TakeEvents())
    let _, samples, silent = ask fake 2 8
    same (Array.zeroCreate 16) samples
    same true silent
    same 0 (calls ())
    same (Error DeviceGone) (device.Device.Start source)
    same (Error DeviceGone) (device.Device.Stop())
    same [] (device.Close())
    same releasingLog (fake.Log() |> List.skip (List.length (fake.Log()) - 4))

/// <summary>
/// A change of route to fewer channels than were granted is a change of format too.
/// </summary>
[<Fact>]
let ``a route change to fewer channels than granted makes the device gone`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let now = { Hertz = 44100.0; ChannelCount = 1 }
    fake.Report now
    fake.Announce(SessionRouteChanged RouteConfigurationChange)
    same Gone (device.Device.State())
    same [ RouteChangedLeavingFormat(RouteConfigurationChange, now) ] (device.TakeEvents())

    let offeredNow =
        {
            RatesOffered = OnlyRate 44100
            NaturalRate = 44100
            ChannelsOffered = 1
            NaturalChannels = 1
            EncodingsOffered = [ FloatingPoint32 ]
            NaturalEncoding = FloatingPoint32
        }

    same [ FormatChanged offeredNow ] (device.Device.TakeEvents())

/// <summary>
/// A route that cannot be read is told with the failure and makes the device gone.
/// </summary>
[<Fact>]
let ``a route change whose hardware cannot be read is told and makes the device gone`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    fake.Unreadable(UnitRefused BadDevice)
    fake.Announce(SessionRouteChanged Override)
    same Gone (device.Device.State())
    same [ RouteUnreadable(Override, { Call = ReadHardware; Cause = UnitRefused BadDevice }) ] (device.TakeEvents())
    same [ DeviceRemoved ] (device.Device.TakeEvents())

/// <summary>
/// The system losing its media services undoes every session and unit: told, and the device is gone, whether it runs or not; the reset is told the same.
/// </summary>
[<Fact>]
let ``a loss or a reset of the media services makes the device gone`` () =
    for notification, event in [ MediaServicesLost, MediaServicesWereLost; MediaServicesReset, MediaServicesWereReset ] do
        let fake = make [] simulator hardware44100
        let device = opened fake automatic
        let source, _ = counting 100000 2
        same (Ok()) (device.Device.Start source)
        fake.Announce notification
        same Gone (device.Device.State())
        same [ event ] (device.TakeEvents())
        same [ DeviceRemoved ] (device.Device.TakeEvents())
        same (Error DeviceGone) (device.Device.Start source)

/// <summary>
/// A device that is interrupted and whose route then changes to another rate is gone too, and the source is never called again.
/// </summary>
[<Fact>]
let ``a route change to another rate while interrupted makes the device gone`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let source, _ = counting 100000 2
    same (Ok()) (device.Device.Start source)
    fake.Announce SessionInterruptionBegan
    fake.Report { Hertz = 96000.0; ChannelCount = 2 }
    fake.Announce(SessionRouteChanged NewDeviceAvailable)
    same Gone (device.Device.State())
    same (Error DeviceGone) (device.Device.Start source)
