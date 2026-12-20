module Fonia.Device.Android.Tests.InteropTests

open System
open Xunit
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// Where the library is not there, which is every machine but an Android one, opening through the real calls is the typed failure that names the library, not an exception, and opening a device through them is the fault of the system.
/// </summary>
[<Fact>]
let ``the real calls report an absent library as a value`` () =
    match OperatingSystem.IsAndroid() with
    | true -> ()
    | false ->
        let expected = { FailedCall = OpenStream; Outcome = LibraryAbsent "aaudio" }
        same (Error expected) (Interop.real.Open(Offer.ask automatic))
        same (Error(SystemFailed expected)) (AaudioDevice.openWith Interop.real automatic |> Result.map ignore)
