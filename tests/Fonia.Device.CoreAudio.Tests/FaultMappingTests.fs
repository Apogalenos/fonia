module Fonia.Device.CoreAudio.Tests.FaultMappingTests

open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

let private calls =
    [
        ReadDefaultOutput, "AudioObjectGetPropertyData", "CoreAudio"
        NewUnit, "AudioComponentInstanceNew", "AudioToolbox"
        SetClientFormat, "AudioUnitSetProperty(StreamFormat)", "AudioToolbox"
        SetRenderCallback, "AudioUnitSetProperty(SetRenderCallback)", "AudioToolbox"
        InitialiseUnit, "AudioUnitInitialize", "AudioToolbox"
        StartUnit, "AudioOutputUnitStart", "AudioToolbox"
        StopUnit, "AudioOutputUnitStop", "AudioToolbox"
        UninitialiseUnit, "AudioUnitUninitialize", "AudioToolbox"
        DisposeUnit, "AudioComponentInstanceDispose", "AudioToolbox"
        AddListener, "AudioObjectAddPropertyListener", "CoreAudio"
        RemoveListener, "AudioObjectRemovePropertyListener", "CoreAudio"
    ]

let private granted = Request.grant automatic (Offer.destination builtIn)

/// <summary>
/// The name of each call is the function of the headers it goes through, and its framework.
/// </summary>
[<Fact>]
let ``each call names the function of the system and the framework it goes through`` () =
    for call, name, framework in calls do
        same name (Call.name call)
        same framework (Call.framework call)

/// <summary>
/// Every status of the headers comes to the fault the port has for it, from every call: a lost device is gone, a format is refused with the grant, and every other is the system's refusal with the name of the call and the number of the status.
/// </summary>
[<Fact>]
let ``every status of the headers comes to its fault from every call`` () =
    let lost = [ BadObject; BadDevice; BadStream; HardwareNotRunning; HardwareNotReady ]
    let format = [ FormatNotSupported; UnsupportedDeviceFormat ]

    for call, name, _ in calls do
        for code, status in StatusTests.fromHeaders do
            let expected =
                match List.contains status lost, List.contains status format with
                | true, _ -> DeviceGone
                | false, true -> FormatRefused granted
                | false, false -> SystemRefused { Call = name; Code = code }

            same expected (CoreAudioDevice.faultOf granted { FailedCall = call; Outcome = Returned status })

/// <summary>
/// A status the headers do not name is the system's refusal with its number, and an absent framework is the system absent by the framework's name.
/// </summary>
[<Fact>]
let ``an unnamed status keeps its number and an absent framework is absent by name`` () =
    same
        (SystemRefused { Call = "AudioOutputUnitStart"; Code = 77 })
        (CoreAudioDevice.faultOf granted { FailedCall = StartUnit; Outcome = Returned(Unrecognised 77) })

    same (SystemAbsent "CoreAudio") (CoreAudioDevice.faultOf granted { FailedCall = ReadDefaultOutput; Outcome = FrameworkAbsent })
    same (SystemAbsent "AudioToolbox") (CoreAudioDevice.faultOf granted { FailedCall = NewUnit; Outcome = FrameworkAbsent })

/// <summary>
/// A device that could not be opened comes to a fault of the port too.
/// </summary>
[<Fact>]
let ``a device that could not be opened comes to the fault of the port`` () =
    let failure = { FailedCall = InitialiseUnit; Outcome = Returned FailedInitialisation }
    same (FormatRefused granted) (CoreAudioDevice.faultOfOpening (ClientFormatRefused granted))
    same (SystemRefused { Call = "AudioUnitInitialize"; Code = -10875 }) (CoreAudioDevice.faultOfOpening (SystemFailed failure))
    same DeviceGone (CoreAudioDevice.faultOfOpening (SystemFailed { FailedCall = ReadDefaultOutput; Outcome = Returned BadObject }))
    same DeviceGone (CoreAudioDevice.faultOfOpening DeviceWithoutOutput)

/// <summary>
/// A failing call during the opening, on a fake, is the fault the table says.
/// </summary>
[<Fact>]
let ``a call that fails while opening is refused with its call and number`` () =
    let fake = make [ "Initialise", Returned FailedInitialisation ] builtIn

    match CoreAudioDevice.openWith fake.Calls automatic with
    | Error fault -> same (SystemRefused { Call = "AudioUnitInitialize"; Code = -10875 }) (CoreAudioDevice.faultOfOpening fault)
    | Ok _ -> Assert.Fail "the device opened"
