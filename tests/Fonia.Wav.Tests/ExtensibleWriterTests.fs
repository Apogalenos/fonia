module Fonia.Wav.Tests.ExtensibleWriterTests

open System
open Xunit
open Fonia.Wav
open Fonia.Wav.Tests.ExtensibleSupport

/// <summary>
/// The file built by hand for a channel count and a format, with a given mask.
/// </summary>
/// <param name="mask">The channel mask.</param>
/// <param name="channels">The channel count.</param>
/// <param name="format">The format of the samples.</param>
/// <param name="frames">The frame count.</param>
/// <returns>The bytes the specification asks for.</returns>
let private byHand mask channels format frames =
    match format with
    | Float32 -> extensibleFile channels 48000 32 32 3 mask (dataOf codesFloat channels frames)
    | Pcm16 -> extensibleFile channels 48000 16 16 1 mask (dataOf codes16 channels frames)
    | Pcm24 -> extensibleFile channels 48000 24 24 1 mask (dataOf codes24 channels frames)

/// <summary>
/// The sub-format identifiers are the sixteen bytes derived by hand from the layout rule, and not copied from a file.
/// </summary>
[<Fact>]
let ``the sub-format identifiers of integer and float samples are the derived sixteen bytes`` () =
    same [| 0x01uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x10uy; 0x00uy; 0x80uy; 0x00uy; 0x00uy; 0xAAuy; 0x00uy; 0x38uy; 0x9Buy; 0x71uy |] (subFormatOf 1L)
    same [| 0x03uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x10uy; 0x00uy; 0x80uy; 0x00uy; 0x00uy; 0xAAuy; 0x00uy; 0x38uy; 0x9Buy; 0x71uy |] (subFormatOf 3L)

/// <summary>
/// A header of six channels of 16-bit samples is written out byte by byte, as a whole file.
/// </summary>
[<Fact>]
let ``a six-channel 16-bit file with no stated places is the bytes written out by hand`` () =
    let expected =
        Array.concat
            [ "RIFF"B; [| 0x3Cuy; 0x00uy; 0x00uy; 0x00uy |]; "WAVE"B
              "fmt "B; [| 0x28uy; 0x00uy; 0x00uy; 0x00uy |]
              [| 0xFEuy; 0xFFuy; 0x06uy; 0x00uy; 0x80uy; 0xBBuy; 0x00uy; 0x00uy; 0x00uy; 0xCAuy; 0x08uy; 0x00uy |]
              [| 0x0Cuy; 0x00uy; 0x10uy; 0x00uy; 0x16uy; 0x00uy; 0x10uy; 0x00uy |]
              [| 0x00uy; 0x00uy; 0x00uy; 0x00uy |]
              [| 0x01uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x10uy; 0x00uy; 0x80uy; 0x00uy; 0x00uy; 0xAAuy; 0x00uy; 0x38uy; 0x9Buy; 0x71uy |]
              "data"B; [| 0x00uy; 0x00uy; 0x00uy; 0x00uy |] ]

    let recording = recordingOfValues 6 0

    same expected (writtenPlaced NoStatedPlaces recording Pcm16)

/// <summary>
/// The four counts and three formats with no stated places have a mask of zero and the header fields by hand.
/// </summary>
[<Fact>]
let ``files of three, four, six and eight channels with no stated places are the hand-built files with a mask of zero`` () =
    for channels in [ 3; 4; 6; 8 ] do
        for format in [ Float32; Pcm16; Pcm24 ] do
            for frames in [ 0; 1; 3; 5 ] do
                same (byHand 0 channels format frames) (writtenPlaced NoStatedPlaces (recordingOfValues channels frames) format)

/// <summary>
/// Stated places give the mask of the places in the order of the bits.
/// </summary>
[<Fact>]
let ``stated places are written as the mask of their bits`` () =
    let cases =
        [ 3, [ FrontLeft; FrontRight; FrontCentre ], 0x7
          4, [ FrontLeft; FrontRight; BackLeft; BackRight ], 0x33
          6, [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight ], 0x3F
          8, [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight; SideLeft; SideRight ], 0x63F ]

    for channels, places, mask in cases do
        for format in [ Float32; Pcm16; Pcm24 ] do
            same (byHand mask channels format 3) (writtenPlaced (StatedPlaces places) (recordingOfValues channels 3) format)

/// <summary>
/// Stated places of one or two channels cannot be carried by the plain form, so they are written in the extensible form.
/// </summary>
[<Fact>]
let ``stated places of two channels are written in the extensible form`` () =
    same (byHand 0x3 2 Pcm16 3) (writtenPlaced (StatedPlaces [ FrontLeft; FrontRight ]) (recordingOfValues 2 3) Pcm16)
    same (byHand 0x4 1 Float32 3) (writtenPlaced (StatedPlaces [ FrontCentre ]) (recordingOfValues 1 3) Float32)

/// <summary>
/// One and two channels with no stated places keep the plain form of sixteen bytes, byte for byte as before.
/// </summary>
[<Fact>]
let ``one and two channels with no stated places keep the plain header`` () =
    let expected =
        Array.concat
            [ "RIFF"B; [| 0x30uy; 0x00uy; 0x00uy; 0x00uy |]; "WAVE"B
              "fmt "B; [| 0x10uy; 0x00uy; 0x00uy; 0x00uy |]
              [| 0x01uy; 0x00uy; 0x02uy; 0x00uy; 0x80uy; 0xBBuy; 0x00uy; 0x00uy; 0x00uy; 0xEEuy; 0x02uy; 0x00uy |]
              [| 0x04uy; 0x00uy; 0x10uy; 0x00uy |]
              "data"B; [| 0x0Cuy; 0x00uy; 0x00uy; 0x00uy |]
              dataOf codes16 2 3 ]

    same expected (writtenPlaced NoStatedPlaces (recordingOfValues 2 3) Pcm16)

/// <summary>
/// A count of stated places that differs from the channels is refused.
/// </summary>
[<Fact>]
let ``a count of places that differs from the channels is refused`` () =
    same (Error(PlacesCountDiffers(2, 3))) (WavWriter.writePlaced (StatedPlaces [ FrontLeft; FrontRight ]) (recordingOfValues 3 1) Pcm16 |> Result.map (fun memory -> memory.ToArray()))

/// <summary>
/// An order against the bits is refused, never reordered.
/// </summary>
[<Fact>]
let ``places in an order against the bits are refused with the order required`` () =
    let places = StatedPlaces [ FrontLeft; FrontCentre; FrontRight ]

    same
        (Error(PlacesRefused(OrderNotExpressible [ FrontLeft; FrontRight; FrontCentre ])))
        (WavWriter.writePlaced places (recordingOfValues 3 1) Pcm16 |> Result.map (fun memory -> memory.ToArray()))

/// <summary>
/// A position given twice is refused.
/// </summary>
[<Fact>]
let ``a place given twice is refused`` () =
    same
        (Error(PlacesRefused(PositionRepeated FrontLeft)))
        (WavWriter.writePlaced (StatedPlaces [ FrontLeft; FrontLeft; FrontRight ]) (recordingOfValues 3 1) Pcm16 |> Result.map (fun memory -> memory.ToArray()))

/// <summary>
/// The block align is a 16-bit field, so the largest channel count is 65535 divided by the bytes of a sample, rounded down.
/// </summary>
[<Fact>]
let ``the largest channel count is what the 16-bit block align holds`` () =
    for format, largest in [ Float32, 16383; Pcm24, 21845; Pcm16, 32767 ] do
        let width =
            match format with
            | Float32 -> 4
            | Pcm24 -> 3
            | Pcm16 -> 2

        match WavWriter.writePlaced NoStatedPlaces (recordingOfValues largest 1) format with
        | Ok memory -> same (68 + largest * width + (largest * width) % 2) memory.Length
        | Error error -> failwithf "refused %A" error

        same (Error(ChannelCountUnsupported(largest + 1))) (WavWriter.writePlaced NoStatedPlaces (recordingOfValues (largest + 1) 1) format |> Result.map (fun memory -> memory.ToArray()))
