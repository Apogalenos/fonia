module Fonia.Device.Ios.Tests.SessionTests

open Xunit
open FsCheck.Xunit
open Fonia.Output
open Fonia.Device.CoreAudio
open Fonia.Device.Ios
open Fonia.Device.Ios.Tests.FakeSystem

/// <summary>
/// The reasons of a route change, each from the number of the header.
/// </summary>
[<Fact>]
let ``each reason the header names is its case and any other number is kept`` () =
    same UnknownReason (Session.reasonOfCode 0)
    same NewDeviceAvailable (Session.reasonOfCode 1)
    same OldDeviceUnavailable (Session.reasonOfCode 2)
    same CategoryChange (Session.reasonOfCode 3)
    same Override (Session.reasonOfCode 4)
    same WakeFromSleep (Session.reasonOfCode 6)
    same NoSuitableRouteForCategory (Session.reasonOfCode 7)
    same RouteConfigurationChange (Session.reasonOfCode 8)
    same (OtherReason 5) (Session.reasonOfCode 5)
    same (OtherReason 9) (Session.reasonOfCode 9)
    same (OtherReason -1) (Session.reasonOfCode -1)

/// <summary>
/// The reading the offer is made from takes the hardware's rate and channels, and counts the session's seconds in frames of that rate.
/// </summary>
[<Fact>]
let ``the reading is the hardware's rate and channels with the session's seconds counted in frames of that rate`` () =
    let reading = Session.reading simulator hardware44100
    same 44100.0 reading.NominalRate
    same 2 reading.OutputChannels
    same 441 reading.BufferFrames
    same 4 reading.LatencyFrames
    same 0 reading.SafetyOffsetFrames
    same true reading.Alive

/// <summary>
/// A hardware side suits a grant when it has the granted rate and at least the granted channels.
/// </summary>
[<Fact>]
let ``the hardware suits a grant when the rate is the same and the channels are enough`` () =
    let granted = Request.grant automatic (Offer.destination (Session.reading simulator hardware44100))
    same true (Session.suits granted hardware44100)
    same true (Session.suits granted { Hertz = 44100.4; ChannelCount = 8 })
    same false (Session.suits granted { Hertz = 48000.0; ChannelCount = 2 })
    same false (Session.suits granted { Hertz = 44100.0; ChannelCount = 1 })

/// <summary>
/// A domain invariant: for any rate and any channels the hardware reports, the device is granted that rate, rounded, and the natural channels.
/// </summary>
/// <param name="seed">A number from which the rate is made, between 8 000 and 384 000 Hz.</param>
/// <param name="count">A number from which the channels are made, between one and sixteen.</param>
[<Property>]
let ``the grant of an automatic request is the hardware's rate and at most two channels`` seed count =
    let rate = 8000 + abs (seed % 376001)
    let channels = 1 + abs (count % 16)
    let fake = make [] simulator { Hertz = float rate; ChannelCount = channels }
    let device = opened fake automatic
    let granted = device.Device.Granted
    granted.GrantedRate = rate && granted.GrantedChannels = min 2 channels && device.Hardware.Hertz = float rate
