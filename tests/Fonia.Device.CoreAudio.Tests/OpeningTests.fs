module Fonia.Device.CoreAudio.Tests.OpeningTests

open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// An opening makes exactly the calls, in the order, that the design states, and grants the pure grant of the offer.
/// </summary>
[<Fact>]
let ``opening makes the stated calls in order and grants what the offer grants`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    same openingLog (fake.Log())
    same (Offer.destination builtIn) device.Port.Offered
    same (Request.grant automatic (Offer.destination builtIn)) device.Port.Granted
    same 44100 device.Port.Granted.GrantedRate
    same 2 device.Port.Granted.GrantedChannels
    same FloatingPoint32 device.Port.Granted.GrantedEncoding
    same Stopped (device.Port.State())
    same builtIn device.Reading

/// <summary>
/// A request for another rate, another encoding or more channels is answered with the grant and the reason for each difference; the queue is handed what is granted.
/// </summary>
[<Fact>]
let ``a request the device cannot serve is granted what it can, with the reasons`` () =
    let fake = make [] builtIn
    let request =
        { automatic with
            AskedRate = RateOf 48000
            AskedEncoding = EncodingOf Integer16
            AskedChannels = ChannelsOf 6 }
    let device = opened fake request
    same (Some(RateNotOffered 48000)) device.Port.Granted.RateDifference
    same (Some(EncodingNotOffered Integer16)) device.Port.Granted.EncodingDifference
    same (Some(ChannelCountNotOffered 6)) device.Port.Granted.ChannelDifference
    same "New 44100 2" (fake.Log()[1])

/// <summary>
/// One channel asked of a stereo device is granted, and the queue is handed one channel.
/// </summary>
[<Fact>]
let ``one channel is granted when it is asked`` () =
    let fake = make [] builtIn
    let device = opened fake { automatic with AskedChannels = ChannelsOf 1 }
    same 1 device.Port.Granted.GrantedChannels
    same "New 44100 1" (fake.Log()[1])

/// <summary>
/// What each call that fails in opening leaves behind: everything done before it is undone, last first, and the queue is disposed.
/// </summary>
[<Fact>]
let ``a call that fails in opening is a typed error and what was done is undone last first`` () =
    let cases =
        [
            "Read", ReadDefaultOutput, [ "Read!" ]
            "New 44100 2", NewQueue, [ "Read"; "New 44100 2!" ]
            "Listen default", AddListener, [ "Read"; "New 44100 2"; "Listen default!"; "Dispose" ]
            "Listen alive 113", AddListener, [ "Read"; "New 44100 2"; "Listen default"; "Listen alive 113!"; "Unlisten default"; "Dispose" ]
            "Listen rate 113", AddListener, [ "Read"; "New 44100 2"; "Listen default"; "Listen alive 113"; "Listen rate 113!"; "Unlisten alive 113"; "Unlisten default"; "Dispose" ]
        ]

    for name, call, expected in cases do
        for outcome in [ Returned BadDevice; Returned(Unrecognised 99); FrameworkAbsent ] do
            let fake = make [ name, outcome ] builtIn

            match openBare fake automatic with
            | Error(SystemFailed failure) -> same { FailedCall = call; Outcome = outcome } failure
            | other -> Assert.Fail $"expected a system failure at {name} but got %A{other.IsOk}"

            same expected (fake.Log())

/// <summary>
/// A client format the system refuses is the refusal of the format, with the grant.
/// </summary>
[<Fact>]
let ``a client format the queue refuses is a refusal of the format carrying the grant`` () =
    for refusal in [ FormatNotSupported; UnsupportedDeviceFormat; UnsupportedDataFormat ] do
        let fake = make [ "New 44100 2", Returned refusal ] builtIn

        match openBare fake automatic with
        | Error(ClientFormatRefused granted) -> same (Request.grant automatic (Offer.destination builtIn)) granted
        | other -> Assert.Fail $"expected a refusal of the format but got %A{other.IsOk}"

/// <summary>
/// A device with no output channel is a typed refusal and nothing is made.
/// </summary>
[<Fact>]
let ``a device with no output channel is refused before a queue is made`` () =
    let fake = make [] { builtIn with OutputChannels = 0 }

    match openBare fake automatic with
    | Error DeviceWithoutOutput -> same [ "Read" ] (fake.Log())
    | other -> Assert.Fail $"expected a device without output but got %A{other.IsOk}"
