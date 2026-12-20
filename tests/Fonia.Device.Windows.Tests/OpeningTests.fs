module Fonia.Device.Windows.Tests.OpeningTests

open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

let grantOfBuiltIn = Request.grant automatic (Offer.destination builtIn)

/// <summary>
/// An opening makes exactly the calls, in the order, that the design states, and grants the pure grant of the offer.
/// </summary>
[<Fact>]
let ``opening makes the stated calls in order and grants what the offer grants`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    same openingLog (fake.Log())
    same (Offer.destination builtIn) device.Device.Offered
    same grantOfBuiltIn device.Device.Granted
    same 48000 device.Device.Granted.GrantedRate
    same 2 device.Device.Granted.GrantedChannels
    same FloatingPoint32 device.Device.Granted.GrantedEncoding
    same Stopped (device.Device.State())
    same builtIn device.Reading
    same { BufferFrames = 480; PeriodFrames = 480; LatencyHns = 123456L } device.Stream
    fake.Free()

/// <summary>
/// A request for another rate or another encoding is answered with the grant and the reason for each difference.
/// </summary>
[<Fact>]
let ``a request the device cannot serve is granted what it can, with the reasons`` () =
    let fake = make [] 480 builtIn
    let request = { automatic with AskedRate = RateOf 44100; AskedEncoding = EncodingOf Integer16 }
    let device = opened fake request
    same (Some(RateNotOffered 44100)) device.Device.Granted.RateDifference
    same (Some(EncodingNotOffered Integer16)) device.Device.Granted.EncodingDifference
    same 48000 device.Device.Granted.GrantedRate
    same FloatingPoint32 device.Device.Granted.GrantedEncoding
    fake.Free()

/// <summary>
/// A request for fewer channels than the mix has is granted as asked and opens, one for more is granted the mix's with the reason.
/// </summary>
[<Fact>]
let ``fewer channels than the mix has are granted and more are granted the mix's`` () =
    let fake = make [] 480 builtIn
    let fewer = opened fake { automatic with AskedChannels = ChannelsOf 1 }
    same 1 fewer.Device.Granted.GrantedChannels
    same None fewer.Device.Granted.ChannelDifference
    let more = opened fake { automatic with AskedChannels = ChannelsOf 6 }
    same (Some(ChannelCountNotOffered 6)) more.Device.Granted.ChannelDifference
    same 2 more.Device.Granted.GrantedChannels
    fake.Free()

/// <summary>
/// What each call that fails in opening leaves behind: everything made before it is released, last first.
/// </summary>
[<Fact>]
let ``a call that fails in opening is a typed error and what was made is released last first`` () =
    let upTo name = openingLog |> List.takeWhile ((<>) name)

    let cases =
        [ "Read", ReadEndpoint, [ "Read!" ]
          "Activate", ActivateClient, upTo "Activate" @ [ "Activate!" ]
          "Supports", CheckFormat, upTo "Supports" @ [ "Supports!"; "ReleaseClient" ]
          "Initialise", InitialiseClient, upTo "Initialise" @ [ "Initialise!"; "ReleaseClient" ]
          "MakeEvent", MakeEvent, upTo "MakeEvent" @ [ "MakeEvent!"; "ReleaseClient" ]
          "BindEvent", BindEvent, upTo "BindEvent" @ [ "BindEvent!"; "CloseEvent"; "ReleaseClient" ]
          "BufferFrames", ReadBufferSize, upTo "BufferFrames" @ [ "BufferFrames!"; "CloseEvent"; "ReleaseClient" ]
          "StreamLatency", ReadStreamLatency, upTo "StreamLatency" @ [ "StreamLatency!"; "CloseEvent"; "ReleaseClient" ]
          "OpenStream", OpenRenderClient, upTo "OpenStream" @ [ "OpenStream!"; "CloseEvent"; "ReleaseClient" ] ]

    for name, call, expected in cases do
        for outcome in [ Returned DeviceInvalidated; Returned(Unrecognised 99); LibraryAbsent; Win32Error 5 ] do
            let fake = make [ name, outcome ] 480 builtIn

            match WindowsDevice.openTimed fast fake.Calls automatic with
            | Error(SystemFailed failure) -> same { FailedCall = call; Outcome = outcome } failure
            | other -> Assert.Fail $"expected a system failure at {name} but got %A{other.IsOk}"

            same expected (fake.Log())
            fake.Free()

/// <summary>
/// A format check or an initialisation that says the format is not taken, or offers a closest match in its place, is a refusal of the format carrying the grant.
/// </summary>
[<Fact>]
let ``a format the client does not take is a refusal of the format carrying the grant`` () =
    for name in [ "Supports"; "Initialise" ] do
        for refusal in [ UnsupportedFormat; SFalse ] do
            let fake = make [ name, Returned refusal ] 480 builtIn

            match WindowsDevice.openTimed fast fake.Calls automatic with
            | Error(ClientFormatRefused granted) -> same grantOfBuiltIn granted
            | other -> Assert.Fail $"expected a refusal of the format but got %A{other.IsOk}"

            same true (List.contains "ReleaseClient" (fake.Log()))
            fake.Free()

/// <summary>
/// A buffer of no frames is a typed refusal and everything made is released, the render client first.
/// </summary>
[<Fact>]
let ``a buffer of no frames is refused and released`` () =
    for frames in [ 0; -1 ] do
        let fake = make [] frames builtIn

        match WindowsDevice.openTimed fast fake.Calls automatic with
        | Error(BufferUnusable seen) -> same frames seen
        | other -> Assert.Fail $"expected an unusable buffer but got %A{other.IsOk}"

        same (openingLog @ [ "ReleaseStream"; "CloseEvent"; "ReleaseClient" ]) (fake.Log())

/// <summary>
/// A mix format that is refused is refused after the read and before anything is made.
/// </summary>
[<Fact>]
let ``a mix format that cannot be played is refused before a client is made`` () =
    let cases =
        [ { stereoMix with Channels = 0 }, NoChannels
          { stereoMix with Rate = 0 }, NoRate
          { stereoMix with Samples = IntegerPcm; ContainerBits = 16; ValidBits = 16 }, SamplesNotFloat32(IntegerPcm, 16, 16)
          { stereoMix with ChannelMask = 7u }, MaskDisagrees(7u, 2) ]

    for mix, reason in cases do
        let fake = make [] 480 { builtIn with Mix = mix }

        match WindowsDevice.openTimed fast fake.Calls automatic with
        | Error(MixFormatRefused seen) -> same reason seen
        | other -> Assert.Fail $"expected a refusal of the mix format but got %A{other.IsOk}"

        same [ "Read" ] (fake.Log())
        fake.Free()

/// <summary>
/// A six-channel mix format is served as it is: six channels granted, and the loop lends six channels to the source.
/// </summary>
[<Fact>]
let ``a six-channel endpoint is played in six channels`` () =
    let surround = { builtIn with Mix = { stereoMix with Channels = 6; ChannelMask = 0x3Fu } }
    let fake = make [] 480 surround
    let device = opened fake automatic
    same 6 device.Device.Granted.GrantedChannels
    let source, _, _ = counting 100000 6
    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(fake.AwaitGiven 1)
    same (numbers 6 0 480) ((List.head (fake.Given())).Samples)
    device.Device.Stop() |> ignore
    fake.Free()
