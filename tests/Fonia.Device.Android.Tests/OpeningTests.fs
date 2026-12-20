module Fonia.Device.Android.Tests.OpeningTests

open Xunit
open Fonia.Device
open Fonia.Output
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// An opened stream is granted what it reports and offers exactly that, and nothing is started by opening.
/// </summary>
[<Fact>]
let ``opening reads the stream, grants what it reports and starts nothing`` () =
    let fake = takingAll emulator 1000
    let stream = opened fake automatic

    same [ "open"; "read" ] (fake.Log())
    same emulator stream.Reading
    same 48000 stream.Device.Granted.GrantedRate
    same 2 stream.Device.Granted.GrantedChannels
    same FloatingPoint32 stream.Device.Granted.GrantedEncoding
    same (OnlyRate 48000) stream.Device.Offered.RatesOffered
    same Stopped (stream.Device.State())
    same [] (stream.TakeEvents())

/// <summary>
/// A library that is absent, an export that is absent and a refusal of the system are each a typed fault of opening, and nothing is closed because nothing was opened.
/// </summary>
[<Fact>]
let ``a failed call to open is a typed fault carrying what the system said`` () =
    [ LibraryAbsent "aaudio"; ExportAbsent "AAudioStreamBuilder_openStream"; Returned NoService; Returned(Unlisted -1) ]
    |> List.iter (fun outcome ->
        let fake = make emulator [ "open", outcome ] (fun _ frames -> frames) 1000

        match AaudioDevice.openWith fake.Calls automatic with
        | Error(SystemFailed failure) ->
            same { FailedCall = OpenStream; Outcome = outcome } failure
            same [ "open!" ] (fake.Log())
        | other -> Assert.Fail $"expected the system's failure but got %A{other}")

/// <summary>
/// A stream whose format the library has no encoding for is closed again and refused, naming what the system reported.
/// </summary>
[<Fact>]
let ``a stream of a format the library cannot pack is closed and refused`` () =
    let strange = { emulator with StreamEncoding = None }
    let fake = takingAll strange 1000

    match AaudioDevice.openWith fake.Calls automatic with
    | Error(EncodingNotUsable facts) -> same strange facts
    | other -> Assert.Fail $"expected the encoding refused but got %A{other}"

    same [ "open"; "read"; "close" ] (fake.Log())

/// <summary>
/// A stream with no channel cannot take a frame: it is closed again and the grant is named in the refusal.
/// </summary>
[<Fact>]
let ``a stream without channels is closed and refused with the grant`` () =
    let silent = { emulator with StreamChannels = 0 }
    let fake = takingAll silent 1000

    match AaudioDevice.openWith fake.Calls automatic with
    | Error(ClientFormatRefused granted) -> same 0 granted.GrantedChannels
    | other -> Assert.Fail $"expected the format refused but got %A{other}"

    same [ "open"; "read"; "close" ] (fake.Log())

/// <summary>
/// The fault of a failed call of the port: a refused format is the format refused with the grant, a lost stream is the device gone, an absent library is absent, and every other refusal keeps the call and its code.
/// </summary>
[<Fact>]
let ``the port's fault of a failed call names the format only when the system refused it`` () =
    let granted = Offer.grant automatic emulator FloatingPoint32
    let failure outcome = { FailedCall = StartStream; Outcome = outcome }

    same (FormatRefused granted) (AaudioDevice.faultOf granted (failure (Returned InvalidFormat)))
    same (FormatRefused granted) (AaudioDevice.faultOf granted (failure (Returned InvalidRate)))
    same DeviceGone (AaudioDevice.faultOf granted (failure (Returned Disconnected)))
    same (SystemAbsent "aaudio") (AaudioDevice.faultOf granted (failure (LibraryAbsent "aaudio")))
    same (SystemAbsent "x") (AaudioDevice.faultOf granted (failure (ExportAbsent "x")))
