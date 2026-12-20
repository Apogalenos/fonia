module Fonia.Device.Android.Tests.SelectionTests

open Xunit
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// An opener over a fake, and the count of its calls.
/// </summary>
/// <param name="failing">The calls of the fake that fail.</param>
/// <returns>The opener and the function that reads the count of its calls.</returns>
let opener failing =
    let fake = make emulator failing (fun _ frames -> frames) 100
    let calls = ref 0

    (fun request ->
        calls.Value <- calls.Value + 1
        AaudioDevice.openWith fake.Calls request),
    (fun () -> calls.Value)

/// <summary>
/// When AAudio opens the stream the fallback is not asked.
/// </summary>
[<Fact>]
let ``AAudio is used when it opens and the fallback is left alone`` () =
    let aaudio, aaudioCalls = opener []
    let track, trackCalls = opener []

    match Selection.openWith aaudio track automatic with
    | Ok chosen -> same AaudioRoute chosen.Route
    | Error unplayable -> Assert.Fail $"%A{unplayable}"

    same (1, 0) (aaudioCalls (), trackCalls ())

/// <summary>
/// Every fault of AAudio, an absent library, an export that is not there, a refusal of the system, sends the request to the fallback.
/// </summary>
[<Fact>]
let ``any fault of AAudio sends the request to the fallback`` () =
    [ LibraryAbsent "aaudio"; ExportAbsent "AAudioStream_write"; Returned NoService; Returned InvalidFormat ]
    |> List.iter (fun outcome ->
        let aaudio, aaudioCalls = opener [ "open", outcome ]
        let track, trackCalls = opener []

        match Selection.openWith aaudio track automatic with
        | Ok chosen -> same TrackRoute chosen.Route
        | Error unplayable -> Assert.Fail $"%A{unplayable}"

        same (1, 1) (aaudioCalls (), trackCalls ()))

/// <summary>
/// A stream AAudio opened but the library cannot carry is closed by the opener and the fallback is asked.
/// </summary>
[<Fact>]
let ``a format the library cannot carry is a fault that sends the request to the fallback`` () =
    let strange = make { emulator with StreamEncoding = None } [] (fun _ frames -> frames) 100
    let track, trackCalls = opener []

    match Selection.openWith (AaudioDevice.openWith strange.Calls) track automatic with
    | Ok chosen -> same TrackRoute chosen.Route
    | Error unplayable -> Assert.Fail $"%A{unplayable}"

    same 1 (trackCalls ())

/// <summary>
/// When both routes fail the answer carries the fault of each, in its own field.
/// </summary>
[<Fact>]
let ``when both routes fail each fault is kept`` () =
    let aaudio, _ = opener [ "open", LibraryAbsent "aaudio" ]
    let track, _ = opener [ "open", Returned Unavailable ]

    match Selection.openWith aaudio track automatic with
    | Ok _ -> Assert.Fail "opened"
    | Error unplayable ->
        same (SystemFailed { FailedCall = OpenStream; Outcome = LibraryAbsent "aaudio" }) unplayable.AaudioFault
        same (SystemFailed { FailedCall = OpenStream; Outcome = Returned Unavailable }) unplayable.TrackFault
