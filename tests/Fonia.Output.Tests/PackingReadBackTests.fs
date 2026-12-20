module Fonia.Output.Tests.PackingReadBackTests

open System
open Xunit
open Fonia.Output
open Fonia.Wav
open Fonia.Output.Tests.PackingSupport

/// <summary>
/// The bytes of a mono WAV file at 48 000 Hz around the data given, built by hand: the sixteen-byte format chunk and the data chunk.
/// </summary>
/// <param name="tag">The format tag: 1 for integers, 3 for floating point.</param>
/// <param name="bits">The bits of a sample.</param>
/// <param name="data">The bytes of the samples.</param>
/// <returns>The whole file.</returns>
let private fileOf tag bits data =
    let little width value = Array.init width (fun index -> byte ((value >>> (8 * index)) &&& 0xFF))
    let dataLength = Array.length data
    let blockAlign = bits / 8

    Array.concat
        [ "RIFF"B
          little 4 (36 + dataLength + dataLength % 2)
          "WAVE"B
          "fmt "B
          little 4 16
          little 2 tag
          little 2 1
          little 4 48000
          little 4 (48000 * blockAlign)
          little 2 blockAlign
          little 2 bits
          "data"B
          little 4 dataLength
          data
          Array.zeroCreate (dataLength % 2) ]

/// <summary>
/// The format the reader knows for an encoding: its tag and bits, or nothing for 24 bits in 32, which the reader reads as a 32-bit integer.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <returns>The format tag and the bits of a sample in the file.</returns>
let private fileFormatOf encoding =
    match encoding with
    | FloatingPoint32 -> 3, 32
    | Integer16 -> 1, 16
    | Integer24Packed -> 1, 24
    | Integer24In32 -> 1, 32
    | Integer32 -> 1, 32

/// <summary>
/// The samples of the block, in a file, read back.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <param name="samples">The samples, all finite.</param>
/// <returns>The samples the reader gives, or a failed test when it refuses.</returns>
let private readBack encoding samples =
    let tag, bits = fileFormatOf encoding
    let file = fileOf tag bits (packed encoding samples)

    match WavReader.read (ReadOnlyMemory file) with
    | Ok recording -> (Recording.channels recording)[0]
    | Error error -> failwithf "the reader refused the file with %A" error

let private cases =
    [ Integer16,
      [ 0.0f, 0.0f
        1.0f, scaled 32767 -15
        -1.0f, -1.0f
        scaled 1 -15, scaled 1 -15
        scaled -1 -15, scaled -1 -15
        scaled 1 -16, 0.0f
        scaled 3 -16, scaled 2 -15
        scaled 5 -16, scaled 2 -15
        0.5f, 0.5f
        1.5f, scaled 32767 -15 ]
      Integer24Packed,
      [ 0.0f, 0.0f
        1.0f, scaled 8388607 -23
        -1.0f, -1.0f
        scaled 1 -23, scaled 1 -23
        scaled -1 -23, scaled -1 -23
        scaled 1 -24, 0.0f
        scaled 3 -24, scaled 2 -23
        0.25f, 0.25f
        -1.5f, -1.0f ]
      Integer24In32,
      [ 0.0f, 0.0f
        1.0f, scaled 8388607 -23
        -1.0f, -1.0f
        scaled 1 -23, scaled 1 -23
        scaled -1 -23, scaled -1 -23
        scaled 3 -24, scaled 2 -23
        0.5f, 0.5f ]
      Integer32,
      [ 0.0f, 0.0f
        1.0f, 1.0f
        -1.0f, -1.0f
        scaled 1 -31, scaled 1 -31
        scaled -1 -31, scaled -1 -31
        scaled 1 -32, 0.0f
        scaled 3 -32, scaled 1 -30
        ofBits 0x3F7FFFFFu, ofBits 0x3F7FFFFFu ]
      FloatingPoint32,
      [ 0.0f, 0.0f
        1.0f, 1.0f
        -1.5f, -1.5f
        scaled 1 -24, scaled 1 -24
        ofBits 1u, ofBits 1u ] ]

/// <summary>
/// What the reader reads back of the packed hand-built samples is what the specification's rules give, for every encoding the reader reads.
/// </summary>
[<Fact>]
let ``the reader reads back the samples the rules give`` () =
    for encoding, pairs in cases do
        let given = pairs |> List.map fst |> List.toArray
        let wanted = pairs |> List.map snd |> List.map BitConverter.SingleToUInt32Bits
        let found = readBack encoding given |> Array.map BitConverter.SingleToUInt32Bits |> Array.toList
        same wanted found

/// <summary>
/// Every finite sample of the stored signal within full scale comes back within half a step, the step being that of the encoding.
/// </summary>
[<Fact>]
let ``samples within full scale are read back within half a step`` () =
    let inside = hashSignal () |> Array.filter (fun sample -> Single.IsFinite sample && abs sample <= 0.9999f)

    for encoding in [ Integer16; Integer24Packed; Integer24In32; Integer32 ] do
        let step =
            match SampleEncoding.integerScale encoding with
            | ValueSome scale -> 1.0 / scale
            | ValueNone -> failwith "an integer encoding has a scale"

        let back = readBack encoding inside

        let worst =
            Array.zip inside back |> Array.map (fun (sample, read) -> abs (float sample - float read)) |> Array.max

        if worst > step / 2.0 then
            Assert.Fail $"{encoding}: the worst difference {worst} exceeds half a step {step / 2.0}"

/// <summary>
/// For every finite sample of the stored signal the data of the file the WAV writer makes in 16 and 24 bits (after a header of 44 and 68 bytes) is the bytes of the packing: the two agree, which P6.S06 relies on.
/// </summary>
[<Fact>]
let ``the WAV writer and the packing agree on every finite sample`` () =
    let finite = hashSignal () |> Array.filter Single.IsFinite

    let recording =
        match Recording.create 48000 [| finite |] with
        | Ok made -> made
        | Error error -> failwithf "the recording was refused with %A" error

    for format, encoding, headerBytes in [ Pcm16, Integer16, 44; Pcm24, Integer24Packed, 68 ] do
        match WavWriter.write recording format with
        | Ok file ->
            let data = file.ToArray()[headerBytes..]
            let expected = packed encoding finite
            same (hashOf expected) (hashOf data[.. expected.Length - 1])
        | Error error -> failwithf "the writer refused with %A" error
