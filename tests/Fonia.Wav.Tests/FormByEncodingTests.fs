module Fonia.Wav.Tests.FormByEncodingTests

open Xunit
open Fonia.Wav
open Fonia.Wav.Tests.ExtensibleSupport

/// <summary>
/// The bytes of a plain WAV file built by hand: a format chunk of sixteen bytes (tag, channels, rate, byte rate, block align, bits) and the data.
/// </summary>
/// <param name="tag">The format tag.</param>
/// <param name="channels">The channel count.</param>
/// <param name="bits">The bits of a sample's container.</param>
/// <param name="data">The bytes of the frames.</param>
/// <returns>The file.</returns>
let private plainByHand tag channels bits data =
    let blockAlign = channels * bits / 8

    fileAround
        (Array.concat
            [ little 2 tag
              little 2 (int64 channels)
              little 4 48000L
              little 4 (48000L * int64 blockAlign)
              little 2 (int64 blockAlign)
              little 2 (int64 bits) ])
        data

/// <summary>
/// Sixteen-bit integers of one and two channels are still written in the plain form, byte for byte as before: the plain form describes them (Microsoft, driver documentation on extensible wave format descriptors).
/// </summary>
[<Fact>]
let ``sixteen-bit integers of one and two channels keep the plain form`` () =
    for channels in [ 1; 2 ] do
        for frames in [ 0; 1; 3; 5 ] do
            same
                (plainByHand 1L channels 16 (dataOf codes16 channels frames))
                (writtenPlaced NoStatedPlaces (recordingOfValues channels frames) Pcm16)

/// <summary>
/// Floating-point samples of one and two channels keep the plain form with its own tag: the page on the plain structure says it describes mono and stereo with 32-bit floating-point sample values.
/// </summary>
[<Fact>]
let ``float32 of one and two channels keeps the plain form with tag three`` () =
    for channels in [ 1; 2 ] do
        for frames in [ 0; 1; 3; 5 ] do
            same
                (plainByHand 3L channels 32 (dataOf codesFloat channels frames))
                (writtenPlaced NoStatedPlaces (recordingOfValues channels frames) Float32)

/// <summary>
/// Packed 24-bit integers are written in the extensible form at one and two channels as at every other count: container 24, valid bits 24, mask zero, sub-format of integers.
/// </summary>
[<Fact>]
let ``packed 24-bit integers of one and two channels are written in the extensible form`` () =
    for channels in [ 1; 2 ] do
        for frames in [ 0; 1; 3; 5 ] do
            same
                (extensibleFile channels 48000 24 24 1 0 (dataOf codes24 channels frames))
                (writtenPlaced NoStatedPlaces (recordingOfValues channels frames) Pcm24)

/// <summary>
/// The extensible file of one channel is the header of 68 bytes before the samples, not 44.
/// </summary>
[<Fact>]
let ``a packed 24-bit mono file has a header of sixty-eight bytes`` () =
    let file = writtenPlaced NoStatedPlaces (recordingOfValues 1 4) Pcm24
    same (68 + 12) (Array.length file)
    same [| 0xFEuy; 0xFFuy |] (Array.sub file 20 2)
    same [| 40uy; 0uy; 0uy; 0uy |] (Array.sub file 16 4)

/// <summary>
/// A file in the old plain form above sixteen bits is still read: files written by others exist, and this writer made them before.
/// </summary>
[<Fact>]
let ``a plain file of packed 24-bit integers is still read`` () =
    for channels in [ 1; 2 ] do
        let contents = readContents (plainByHand 1L channels 24 (dataOf codes24 channels 5))
        same NoStatedPlaces contents.ContentsPlaces
        same Integer24Pcm contents.ContentsEncoding
        same 24 contents.ContentsValidBits
        same channels (Recording.channelCount contents.ContentsRecording)
        same 5 (Recording.frameCount contents.ContentsRecording)

        same
            (Recording.channels (readContents (extensibleFile channels 48000 24 24 1 0 (dataOf codes24 channels 5))).ContentsRecording)
            (Recording.channels contents.ContentsRecording)

        same (Recording.channels (recordingOfValues channels 5)) (Recording.channels contents.ContentsRecording)

/// <summary>
/// A file in the old plain form of 32-bit integers is still read, with its container's bits as valid bits.
/// </summary>
[<Fact>]
let ``a plain file of thirty-two-bit integers is still read`` () =
    let words =
        Array.init 8 (fun index -> if index % 2 = 0 then [| 0x00uy; 0x00uy; 0x00uy; 0x40uy |] else [| 0x00uy; 0x00uy; 0x00uy; 0xC0uy |])

    for channels in [ 1; 2 ] do
        let contents = readContents (plainByHand 1L channels 32 (dataOf words channels 2))
        same NoStatedPlaces contents.ContentsPlaces
        same Integer32Pcm contents.ContentsEncoding
        same 32 contents.ContentsValidBits
        same 2 (Recording.frameCount contents.ContentsRecording)
