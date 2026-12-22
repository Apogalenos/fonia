module Fonia.Device.Android.Tests.DescriptionTests

open System
open Xunit
open Fonia.Device
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// What a fake of the library's presence check answers.
/// </summary>
type private Answers =
    {
        /// Whether the library is present, or why it is not.
        Presence: Result<unit, Failure>
    }

let private answers = { Presence = Ok() }

/// <summary>
/// What a fake that answers these is described as.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The answer of the description.</returns>
let private described told =
    AndroidDescription.describeWith { Presence = fun () -> told.Presence } ()

/// <summary>
/// Native AAudio states nothing of the device without opening a stream, so a present library gives a description that states nothing.
/// </summary>
[<Fact>]
let ``a present library gives a description with every property not stated`` () =
    match described answers with
    | Error fault -> Assert.Fail $"expected a description but got %A{fault}"
    | Ok description ->
        same (OutputDescription.unstated ()) description
        same None description.DeviceName
        same ChipNotStated description.Chip
        same ConnectionNotStated description.Connection
        same SampleFormatNotStated description.HardwareSamples
        same None description.Frequency
        same None description.HardwareChannels
        same None description.Program
        same None description.HardwareBuffer
        same None description.Delay
        same None (OutputDescription.bitRate description)

/// <summary>
/// An absent library is the typed absence of the library, an absent export the typed absence of the export, and another refusal its call and status.
/// </summary>
[<Fact>]
let ``an absent library is a typed fault`` () =
    same
        (Error(DescriptionRefused(SystemAbsent "aaudio")))
        (described { Presence = Error { FailedCall = OpenStream; Outcome = LibraryAbsent "aaudio" } })

    same
        (Error(DescriptionRefused(SystemAbsent "AAudio_createStreamBuilder")))
        (described { Presence = Error { FailedCall = OpenStream; Outcome = ExportAbsent "AAudio_createStreamBuilder" } })

    same
        (Error(DescriptionRefused(SystemRefused { Call = "AAudioStreamBuilder_openStream"; Code = Status.code Unavailable })))
        (described { Presence = Error { FailedCall = OpenStream; Outcome = Returned Unavailable } })

/// <summary>
/// The real reads report the absent library as a typed fault on a system without AAudio and never throw.
/// </summary>
[<Fact>]
let ``the real reads report an absent library as a value`` () =
    let outcome = AndroidDescription.describeWith Interop.description ()

    match OperatingSystem.IsAndroid(), outcome with
    | true, Ok description -> same (OutputDescription.unstated ()) description
    | true, Error(DescriptionRefused(SystemAbsent "aaudio")) -> ()
    | true, Error(DescriptionRefused(SystemAbsent _)) -> ()
    | true, Error(DescriptionRefused(SystemRefused _)) -> ()
    | true, Error(DescriptionRefused DeviceGone) -> ()
    | false, Error(DescriptionRefused(SystemAbsent "aaudio")) -> ()
    | _ -> Assert.Fail $"expected a typed result but got %A{outcome}"
