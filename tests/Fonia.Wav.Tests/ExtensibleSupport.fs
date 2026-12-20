module Fonia.Wav.Tests.ExtensibleSupport

open System
open Xunit
open Fonia.Wav

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The bytes of a whole number, least significant first, as the RIFF format stores every number.
/// </summary>
/// <param name="count">The number of bytes.</param>
/// <param name="value">The number.</param>
/// <returns>The bytes.</returns>
let little count value =
    Array.init count (fun index -> byte ((value >>> (8 * index)) &&& 0xFFL))

/// <summary>
/// The sixteen bytes of the sub-format identifier of a format tag, derived by hand from the layout rule of the Microsoft pages: the identifier is the GUID whose first field is the tag as a 32-bit number, then 0x0000, 0x0010 and the eight bytes 80 00 00 AA 00 38 9B 71; the first three fields are stored little-endian and the last eight bytes as written.
/// </summary>
/// <param name="tag">The format tag, 1 for integer samples and 3 for floating point.</param>
/// <returns>The sixteen bytes of the identifier.</returns>
let subFormatOf tag =
    Array.concat
        [ little 4 tag
          little 2 0x0000L
          little 2 0x0010L
          [| 0x80uy; 0x00uy; 0x00uy; 0xAAuy; 0x00uy; 0x38uy; 0x9Buy; 0x71uy |] ]

/// <summary>
/// The forty bytes of an extensible format chunk's body built by hand: the 18 bytes of the base structure (tag 0xFFFE, channels, rate, byte rate, block align, container bits, cbSize 22), then valid bits, the channel mask and the sixteen bytes of the sub-format.
/// </summary>
/// <param name="channels">The channel count.</param>
/// <param name="rate">The frames per second.</param>
/// <param name="container">The bits of a sample's container.</param>
/// <param name="valid">The bits of precision of a sample.</param>
/// <param name="tag">The format tag of the sub-format, 1 or 3.</param>
/// <param name="mask">The channel mask.</param>
/// <returns>The body.</returns>
let extensibleBody channels rate container valid tag mask =
    let blockAlign = channels * container / 8

    Array.concat
        [ little 2 0xFFFEL
          little 2 (int64 channels)
          little 4 (int64 rate)
          little 4 (int64 rate * int64 blockAlign)
          little 2 (int64 blockAlign)
          little 2 (int64 container)
          little 2 22L
          little 2 (int64 valid)
          little 4 (int64 mask)
          subFormatOf tag ]

/// <summary>
/// The whole bytes of a WAV file built by hand around a format chunk body: 12 bytes of RIFF header, the format chunk declaring the body's length, the data chunk header of 8 bytes, the data and a pad byte when the data length is odd.
/// </summary>
/// <param name="body">The body of the format chunk.</param>
/// <param name="data">The bytes of the frames.</param>
/// <returns>The file.</returns>
let fileAround body data =
    let pad = Array.length data % 2
    let bodyPad = Array.length body % 2

    Array.concat
        [ "RIFF"B
          little 4 (int64 (4 + 8 + Array.length body + bodyPad + 8 + Array.length data + pad))
          "WAVE"B
          "fmt "B
          little 4 (int64 (Array.length body))
          body
          Array.zeroCreate bodyPad
          "data"B
          little 4 (int64 (Array.length data))
          data
          Array.zeroCreate pad ]

/// <summary>
/// The whole bytes of an extensible WAV file built by hand.
/// </summary>
/// <param name="channels">The channel count.</param>
/// <param name="rate">The frames per second.</param>
/// <param name="container">The bits of a sample's container.</param>
/// <param name="valid">The bits of precision of a sample.</param>
/// <param name="tag">The format tag of the sub-format, 1 or 3.</param>
/// <param name="mask">The channel mask.</param>
/// <param name="data">The bytes of the frames.</param>
/// <returns>The file.</returns>
let extensibleFile channels rate container valid tag mask data =
    fileAround (extensibleBody channels rate container valid tag mask) data

let sampleValues = [| 0.5f; -0.5f; 0.25f; -0.25f; 0.125f; -0.125f; 0.0f; 0.75f |]

let codes16 =
    [| [| 0x00uy; 0x40uy |]; [| 0x00uy; 0xC0uy |]; [| 0x00uy; 0x20uy |]; [| 0x00uy; 0xE0uy |]
       [| 0x00uy; 0x10uy |]; [| 0x00uy; 0xF0uy |]; [| 0x00uy; 0x00uy |]; [| 0x00uy; 0x60uy |] |]

let codes24 =
    [| [| 0x00uy; 0x00uy; 0x40uy |]; [| 0x00uy; 0x00uy; 0xC0uy |]; [| 0x00uy; 0x00uy; 0x20uy |]; [| 0x00uy; 0x00uy; 0xE0uy |]
       [| 0x00uy; 0x00uy; 0x10uy |]; [| 0x00uy; 0x00uy; 0xF0uy |]; [| 0x00uy; 0x00uy; 0x00uy |]; [| 0x00uy; 0x00uy; 0x60uy |] |]

let codesFloat =
    [| [| 0x00uy; 0x00uy; 0x00uy; 0x3Fuy |]; [| 0x00uy; 0x00uy; 0x00uy; 0xBFuy |]; [| 0x00uy; 0x00uy; 0x80uy; 0x3Euy |]
       [| 0x00uy; 0x00uy; 0x80uy; 0xBEuy |]; [| 0x00uy; 0x00uy; 0x00uy; 0x3Euy |]; [| 0x00uy; 0x00uy; 0x00uy; 0xBEuy |]
       [| 0x00uy; 0x00uy; 0x00uy; 0x00uy |]; [| 0x00uy; 0x00uy; 0x40uy; 0x3Fuy |] |]

/// <summary>
/// The interleaved data bytes of some frames of the eight sample values.
/// </summary>
/// <param name="codes">The bytes of each of the eight values.</param>
/// <param name="channels">The channel count.</param>
/// <param name="frames">The frame count.</param>
/// <returns>The data bytes.</returns>
let dataOf codes channels frames =
    Array.init (channels * frames) (fun position -> Array.item (position % 8) codes) |> Array.concat

/// <summary>
/// The recording of some frames of the eight sample values.
/// </summary>
/// <param name="rate">The frames per second.</param>
/// <param name="channels">The channel count.</param>
/// <param name="frames">The frame count.</param>
/// <returns>The recording, or a failed test.</returns>
let recordingOfValuesAt rate channels frames =
    let samples =
        Array.init channels (fun channel ->
            Array.init frames (fun frame -> sampleValues[(frame * channels + channel) % 8]))

    match Recording.create rate samples with
    | Ok recording -> recording
    | Error error -> failwithf "the recording was refused with %A" error

/// <summary>
/// The recording of some frames of the eight sample values at 48000 frames per second.
/// </summary>
/// <param name="channels">The channel count.</param>
/// <param name="frames">The frame count.</param>
/// <returns>The recording.</returns>
let recordingOfValues channels frames = recordingOfValuesAt 48000 channels frames

/// <summary>
/// The bytes the writer makes for placed channels, or a failed test when it refuses.
/// </summary>
/// <param name="places">What each channel is.</param>
/// <param name="recording">The recording.</param>
/// <param name="format">The format of the samples.</param>
/// <returns>The bytes of the file.</returns>
let writtenPlaced places recording format =
    match WavWriter.writePlaced places recording format with
    | Ok memory -> memory.ToArray()
    | Error error -> failwithf "the writer refused with %A" error

/// <summary>
/// What the reader makes of bytes, or a failed test when it refuses.
/// </summary>
/// <param name="bytes">The file.</param>
/// <returns>The contents.</returns>
let readContents bytes =
    match WavReader.readDescribed (ReadOnlyMemory bytes) with
    | Ok contents -> contents
    | Error error -> failwithf "the reader refused with %A" error
