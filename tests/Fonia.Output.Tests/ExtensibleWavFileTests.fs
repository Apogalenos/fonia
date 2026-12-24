module Fonia.Output.Tests.ExtensibleWavFileTests

open System
open Xunit
open Fonia.Output
open Fonia.Wav
open Fonia.Output.Tests.PackingSupport
open Fonia.Output.Tests.FramesTests

/// <summary>
/// The bytes of a whole number, least significant first.
/// </summary>
/// <param name="count">The number of bytes.</param>
/// <param name="value">The number.</param>
/// <returns>The bytes.</returns>
let private little count value =
    Array.init count (fun index -> byte ((value >>> (8 * index)) &&& 0xFF))

/// <summary>
/// The sixteen bytes of the sub-format identifier of a tag, derived by hand: the tag as a 32-bit number, 0x0000 and 0x0010 little-endian, then 80 00 00 AA 00 38 9B 71 as written.
/// </summary>
/// <param name="tag">The format tag.</param>
/// <returns>The sixteen bytes.</returns>
let private subFormat tag =
    Array.concat [ little 4 tag; little 2 0; little 2 0x10; [| 0x80uy; 0uy; 0uy; 0xAAuy; 0uy; 0x38uy; 0x9Buy; 0x71uy |] ]

/// <summary>
/// The extensible file of the specification built by hand around frames.
/// </summary>
/// <param name="container">The bits of the container.</param>
/// <param name="valid">The bits of precision.</param>
/// <param name="tag">The format tag of the sub-format.</param>
/// <param name="channels">The channel count.</param>
/// <param name="mask">The channel mask.</param>
/// <param name="data">The bytes of the frames.</param>
/// <returns>The whole file.</returns>
let private extensible container valid tag channels mask data =
    let blockAlign = channels * container / 8
    let pad = Array.length data % 2

    Array.concat
        [ "RIFF"B
          little 4 (60 + Array.length data + pad)
          "WAVE"B
          "fmt "B
          little 4 40
          little 2 0xFFFE
          little 2 channels
          little 4 48000
          little 4 (48000 * blockAlign)
          little 2 blockAlign
          little 2 container
          little 2 22
          little 2 valid
          little 4 mask
          subFormat tag
          "data"B
          little 4 (Array.length data)
          data
          Array.zeroCreate pad ]

/// <summary>
/// The bytes of the sample 0.5 and the sample minus 0.5 in an encoding, stated by hand: the value times 2^15, 2^23 or 2^31 for integers (24 bits in 32 are the 24-bit code times 256), and the binary32 bits for float.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <returns>The bytes of 0.5 and of minus 0.5.</returns>
let private halves encoding =
    match encoding with
    | Integer16 -> [| 0x00uy; 0x40uy |], [| 0x00uy; 0xC0uy |]
    | Integer24Packed -> [| 0x00uy; 0x00uy; 0x40uy |], [| 0x00uy; 0x00uy; 0xC0uy |]
    | Integer24In32
    | Integer32 -> [| 0x00uy; 0x00uy; 0x00uy; 0x40uy |], [| 0x00uy; 0x00uy; 0x00uy; 0xC0uy |]
    | FloatingPoint32 -> [| 0x00uy; 0x00uy; 0x00uy; 0x3Fuy |], [| 0x00uy; 0x00uy; 0x00uy; 0xBFuy |]

/// <summary>
/// The container, valid bits and tag of an encoding, stated by hand: 24 bits in 32 have 24 valid bits, and every other encoding fills its container.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <returns>The container bits, the valid bits and the tag.</returns>
let private shape encoding =
    match encoding with
    | Integer16 -> 16, 16, 1
    | Integer24Packed -> 24, 24, 1
    | Integer24In32 -> 32, 24, 1
    | Integer32 -> 32, 32, 1
    | FloatingPoint32 -> 32, 32, 3

/// <summary>
/// Every encoding at three and six channels, with no places and with the places of 3 and 6 channels, is the hand-built extensible file around frames of alternating halves.
/// </summary>
[<Fact>]
let ``every encoding at three and six channels is the extensible file built by hand`` () =
    for channels, places, mask in
        [ 3, NoStatedPlaces, 0
          6, NoStatedPlaces, 0
          3, StatedPlaces [ FrontLeft; FrontRight; FrontCentre ], 0x7
          6, StatedPlaces [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight ], 0x3F ] do
        for encoding in encodings do
            let plus, minus = halves encoding
            let container, valid, tag = shape encoding
            let source = Array.init (channels * 3) (fun position -> if position % 2 = 0 then 0.5f else -0.5f)
            let data = Array.init (channels * 3) (fun position -> if position % 2 = 0 then plus else minus) |> Array.concat
            let grant = { grantOf channels encoding Undithered with GrantedRate = 48000 }

            match WavFile.ofSamplesPlaced grant places (ReadOnlyMemory source) with
            | Ok bytes -> same (extensible container valid tag channels mask data) (bytes.ToArray())
            | Error error -> failwithf "refused with %A" error

/// <summary>
/// The interleaved source of channels that are rotations of the stored signal: channel c at frame i is the signal at (i + 3c) modulo its length.
/// </summary>
/// <param name="channels">The channel count.</param>
/// <returns>The interleaved samples.</returns>
let private rotatedSource channels =
    let signal = hashSignal ()
    let length = Array.length signal

    Array.init (length * channels) (fun position ->
        let frame = position / channels
        let channel = position % channels
        signal[(frame + 3 * channel) % length])

/// <summary>
/// The grant of a request at 44100 Hz with the specification's seed and the automatic dither.
/// </summary>
/// <param name="channels">The channels asked.</param>
/// <param name="encoding">The encoding asked.</param>
/// <returns>The grant.</returns>
let private storedGrant channels encoding =
    Request.grant
        {
            AskedRate = RateOf 44100
            AskedChannels = ChannelsOf channels
            AskedEncoding = EncodingOf encoding
            AskedDither = DitherAutomatic
            AskedAhead = AheadAutomatic
            SpecificationSeed = 0x1234UL
        }
        (WavFile.destination 44100)

/// <summary>
/// The two extensible files of the stored signal have the hashes of the independent evaluation, which builds the header with its own struct packing and the data from its own quantising and noise.
/// </summary>
[<Fact>]
let ``the extensible files of the stored signal have the hash of the independent evaluation`` () =
    let float6 =
        WavFile.ofSamplesPlaced
            (storedGrant 6 FloatingPoint32)
            (StatedPlaces [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight ])
            (ReadOnlyMemory(rotatedSource 6))

    let int3 = WavFile.ofSamplesPlaced (storedGrant 3 Integer16) NoStatedPlaces (ReadOnlyMemory(rotatedSource 3))

    for name, written in [ "float32-6ch-extensible", float6; "int16-triangular-3ch-extensible", int3 ] do
        match written with
        | Ok bytes -> same (storedHash ("output-wav-" + name)) (hashOf (bytes.ToArray()))
        | Error error -> failwithf "refused with %A" error

/// <summary>
/// A file of the stored signal in six channels, its non-finite samples (which a recording cannot hold) replaced by zero, is read back by the reader: float32 bit for bit, with the places of the mask.
/// </summary>
[<Fact>]
let ``the six-channel float file is read back with its places`` () =
    let source = rotatedSource 6 |> Array.map (fun sample -> if Single.IsFinite sample then sample else 0.0f)
    let places = [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight ]

    match WavFile.ofSamplesPlaced (storedGrant 6 FloatingPoint32) (StatedPlaces places) (ReadOnlyMemory source) with
    | Error error -> failwithf "refused with %A" error
    | Ok bytes ->
        match WavReader.readDescribed bytes with
        | Error error -> failwithf "unreadable: %A" error
        | Ok contents ->
            same (StatedPlaces places) contents.ContentsPlaces
            same 6 (Recording.channelCount contents.ContentsRecording)

            Recording.channels contents.ContentsRecording
            |> Array.iteri (fun channel samples ->
                samples
                |> Array.iteri (fun frame sample ->
                    same (BitConverter.SingleToInt32Bits source[frame * 6 + channel]) (BitConverter.SingleToInt32Bits sample)))

/// <summary>
/// The plain file of the specification built by hand around frames: a format chunk of sixteen bytes.
/// </summary>
/// <param name="container">The bits of the container.</param>
/// <param name="tag">The format tag.</param>
/// <param name="channels">The channel count.</param>
/// <param name="data">The bytes of the frames.</param>
/// <returns>The whole file.</returns>
let private plainByHand container tag channels data =
    let blockAlign = channels * container / 8
    let pad = Array.length data % 2

    Array.concat
        [ "RIFF"B
          little 4 (36 + Array.length data + pad)
          "WAVE"B
          "fmt "B
          little 4 16
          little 2 tag
          little 2 channels
          little 4 48000
          little 4 (48000 * blockAlign)
          little 2 blockAlign
          little 2 container
          "data"B
          little 4 (Array.length data)
          data
          Array.zeroCreate pad ]

/// <summary>
/// At one and two channels with no places a file is in the form its specification requires: 16-bit integers and floating point stay plain (the plain structure describes them), and 24 bits packed, 24 in 32 and 32-bit integers are extensible with the valid bits of their precision and a mask of zero (the plain structure is not sufficient above 16 bits).
/// </summary>
[<Fact>]
let ``at one and two channels each encoding is written in the form its specification requires`` () =
    for channels in [ 1; 2 ] do
        for frames in [ 0; 1; 3 ] do
            for encoding in encodings do
                let plus, minus = halves encoding
                let container, valid, tag = shape encoding
                let source = Array.init (channels * frames) (fun position -> if position % 2 = 0 then 0.5f else -0.5f)
                let data = Array.init (channels * frames) (fun position -> if position % 2 = 0 then plus else minus) |> Array.concat
                let grant = { grantOf channels encoding Undithered with GrantedRate = 48000 }

                let expected =
                    match encoding with
                    | Integer16
                    | FloatingPoint32 -> plainByHand container tag channels data
                    | Integer24Packed
                    | Integer24In32
                    | Integer32 -> extensible container valid tag channels 0 data

                match WavFile.ofSamples grant (ReadOnlyMemory source) with
                | Ok bytes -> same expected (bytes.ToArray())
                | Error error -> failwithf "refused with %A" error
