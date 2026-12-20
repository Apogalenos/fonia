module Fonia.Device.Ios.Tests.OpeningTests

open Xunit
open Fonia.Output
open Fonia.Device.CoreAudio
open Fonia.Device.Ios
open Fonia.Device.Ios.Tests.FakeSystem

/// <summary>
/// The order of an opening: the session, the unit read on its hardware side and left uninitialised, then the unit set and observed.
/// </summary>
[<Fact>]
let ``an opening activates the session, reads the unit's hardware side, then sets the unit`` () =
    let fake = make [] simulator hardware44100
    opened fake automatic |> ignore
    same openingLog (fake.Log())

/// <summary>
/// The finding of the probe: the session's claim is not the rate.
/// </summary>
[<Fact>]
let ``the rate granted is the unit's hardware rate and not the session's claim`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    same 44100 device.Device.Granted.GrantedRate
    same (OnlyRate 44100) device.Device.Offered.RatesOffered
    same 48000.0 device.Session.ClaimedRate
    same 44100.0 device.Hardware.Hertz
    same true (List.contains "SetFormat 44100 2" (fake.Log()))

/// <summary>
/// A request for the session's claimed rate is a request for another rate and is told so by the grant, not converted by the system.
/// </summary>
[<Fact>]
let ``a request for the session's rate is granted the hardware's with the reason`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake { automatic with AskedRate = RateOf 48000 }
    same 44100 device.Device.Granted.GrantedRate
    same true device.Device.Granted.RateDifference.IsSome

/// <summary>
/// The channels follow the hardware, two at most when none is asked for.
/// </summary>
[<Fact>]
let ``the channels granted are the hardware's up to the natural two`` () =
    for hardware, expected in [ 1, 1; 2, 2; 6, 2 ] do
        let fake = make [] simulator { Hertz = 44100.0; ChannelCount = hardware }
        let device = opened fake automatic
        same expected device.Device.Granted.GrantedChannels
        same hardware device.Device.Offered.ChannelsOffered
        same [ FloatingPoint32 ] device.Device.Offered.EncodingsOffered

/// <summary>
/// A hardware side with no channel is no device.
/// </summary>
[<Fact>]
let ``a hardware side without channels is refused and nothing is left acquired`` () =
    let fake = make [] simulator { Hertz = 44100.0; ChannelCount = 0 }

    same (Error DeviceWithoutOutput) (IosDevice.openWith fake.Calls Ambient automatic |> Result.map ignore)

    same
        [ "Activate Ambient"; "ReadSession"; "New"; "Initialise"; "ReadHardware"; "Uninitialise"; "Dispose"; "Deactivate" ]
        (fake.Log())

/// <summary>
/// Each call of an opening that can fail, failing in turn: the fault names the call and what it came to, and everything done is undone, last first.
/// </summary>
[<Fact>]
let ``a failure at any call of the opening is a typed fault and undoes what was done`` () =
    let refusal = SessionRefused 561015905

    let cases =
        [ ("Activate Ambient", 1, ActivateSession, refusal), [ "Activate Ambient!" ]
          ("ReadSession", 1, ReadSession, refusal), [ "Activate Ambient"; "ReadSession!"; "Deactivate" ]
          ("New", 1, NewUnit, UnitRefused Unimplemented), [ "Activate Ambient"; "ReadSession"; "New!"; "Deactivate" ]
          ("Initialise", 1, InitialiseUnit, UnitRefused FailedInitialisation),
          [ "Activate Ambient"; "ReadSession"; "New"; "Initialise!"; "Dispose"; "Deactivate" ]
          ("ReadHardware", 1, ReadHardware, UnitRefused BadDevice),
          [ "Activate Ambient"; "ReadSession"; "New"; "Initialise"; "ReadHardware!"; "Uninitialise"; "Dispose"; "Deactivate" ]
          ("Uninitialise", 1, UninitialiseUnit, UnitRefused BadDevice),
          [ "Activate Ambient"; "ReadSession"; "New"; "Initialise"; "ReadHardware"; "Uninitialise!"; "Dispose"; "Deactivate" ]
          ("SetFormat 44100 2", 1, SetClientFormat, UnitRefused BadDevice),
          [ "Activate Ambient"; "ReadSession"; "New"; "Initialise"; "ReadHardware"; "Uninitialise"; "SetFormat 44100 2!"; "Dispose"; "Deactivate" ]
          ("SetCallback", 1, SetRenderCallback, UnitRefused BadDevice),
          [ "Activate Ambient"; "ReadSession"; "New"; "Initialise"; "ReadHardware"; "Uninitialise"; "SetFormat 44100 2"; "SetCallback!"; "Dispose"; "Deactivate" ]
          ("Initialise", 2, InitialiseUnit, UnitRefused FailedInitialisation),
          [ "Activate Ambient"; "ReadSession"; "New"; "Initialise"; "ReadHardware"; "Uninitialise"; "SetFormat 44100 2"; "SetCallback"; "Initialise!"; "Dispose"; "Deactivate" ]
          ("Observe", 1, ObserveSession, LibraryAbsent),
          [ "Activate Ambient"; "ReadSession"; "New"; "Initialise"; "ReadHardware"; "Uninitialise"; "SetFormat 44100 2"; "SetCallback"; "Initialise"; "Observe!"; "Uninitialise"; "Dispose"; "Deactivate" ] ]

    for (name, occurrence, call, cause), expected in cases do
        let fake = make [ name, occurrence, cause ] simulator hardware44100
        let result = IosDevice.openWith fake.Calls Ambient automatic |> Result.map ignore
        same (Error(SystemFailed { Call = call; Cause = cause })) result
        same expected (fake.Log())

/// <summary>
/// A unit that refuses the format is told apart: the host may ask again for another.
/// </summary>
[<Fact>]
let ``a unit that refuses the client format gives the format refused with the grant`` () =
    let fake = make [ "SetFormat 44100 2", 1, UnitRefused FormatNotSupported ] simulator hardware44100
    let granted = Request.grant automatic (Offer.destination (Session.reading simulator hardware44100))
    same (Error(ClientFormatRefused granted)) (IosDevice.openWith fake.Calls Ambient automatic |> Result.map ignore)
    same "Deactivate" (List.last (fake.Log()))

/// <summary>
/// The category is the caller's: the session is put in the one asked for.
/// </summary>
[<Fact>]
let ``the session is put in the category asked for`` () =
    for category, name in [ Ambient, "Activate Ambient"; SoloAmbient, "Activate SoloAmbient"; Playback, "Activate Playback" ] do
        let fake = make [] simulator hardware44100

        match IosDevice.openWith fake.Calls category automatic with
        | Ok device -> same name (List.head (fake.Log())); device.Close() |> ignore
        | Error fault -> Assert.Fail $"refused: %A{fault}"
