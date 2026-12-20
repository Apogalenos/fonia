module Fonia.Wav.Tests.WavWriterTests

open System
open Xunit
open Fonia.Wav
open Fonia.Wav.Tests.WavBuilder

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The recording a test states, or a failed test when it is not one.
/// </summary>
/// <param name="rate">The sample rate.</param>
/// <param name="channels">The samples of each channel.</param>
/// <returns>The recording.</returns>
let private recordingOf rate channels =
    match Recording.create rate channels with
    | Ok recording -> recording
    | Error error -> failwithf "the recording was refused with %A" error

/// <summary>
/// The bytes the writer makes, or a failed test when it refuses.
/// </summary>
/// <param name="format">The format of the samples.</param>
/// <param name="recording">The recording to write.</param>
/// <returns>The bytes of the file.</returns>
let private written format recording =
    match WavWriter.write recording format with
    | Ok memory -> memory.ToArray()
    | Error error -> failwithf "the writer refused with %A" error

/// <summary>
/// Fails the test when the written bytes are not the file built by hand, naming the first header field that differs.
/// </summary>
/// <param name="segments">The file built by hand with the test builder.</param>
/// <param name="octets">The bytes the writer made.</param>
let private expectFile segments octets =
    let expected = bytesOf segments
    same (Array.length expected) (Array.length octets)

    fieldsOf segments
    |> List.iter (fun (label, offset, width) ->
        let wanted = Array.sub expected offset width
        let found = Array.sub octets offset width

        if wanted <> found then
            Assert.Fail $"the field {label} at offset {offset}: expected %A{wanted} but got %A{found}")

    same expected octets

/// <summary>
/// Thirty-two-bit float samples of two channels come out as the hand-built bytes, every header field one by one.
/// </summary>
[<Fact>]
let ``a stereo recording written as float32 is the file built by hand`` () =
    let recording = recordingOf 48000 [| [| 0.5f; -0.25f; 1.0f |]; [| -1.0f; 0.0f; 0.125f |] |]

    expectFile
        (plainFile 3 2 48000 32 (float32s [ 0.5f; -1.0f; -0.25f; 0.0f; 1.0f; 0.125f ]))
        (written Float32 recording)

/// <summary>
/// A float32 file holds the bits of every sample unchanged: a subnormal, the largest number and a negative zero.
/// </summary>
[<Fact>]
let ``float32 keeps the bits of a subnormal, the largest number and a negative zero`` () =
    let samples = [ BitConverter.Int32BitsToSingle 1; Single.MaxValue; -0.0f; Single.MinValue ]
    let recording = recordingOf 44100 [| Array.ofList samples |]
    expectFile (plainFile 3 1 44100 32 (float32s samples)) (written Float32 recording)

/// <summary>
/// Sixteen-bit samples are the sample times 32768, clipped to minus 32768 and 32767, and rounded to the nearest whole
/// number with a tie going to the even one, as the integers stated by hand.
/// </summary>
[<Fact>]
let ``pcm16 clips and rounds ties to even as stated by hand`` () =
    let inputs =
        [
            0.0f
            0.5f
            -0.5f
            1.0f
            -1.0f
            2.0f
            -2.0f
            3.0e38f
            -3.0e38f
            0.5f / 32768.0f
            1.5f / 32768.0f
            2.5f / 32768.0f
            -0.5f / 32768.0f
            -1.5f / 32768.0f
            -2.5f / 32768.0f
            BitConverter.Int32BitsToSingle 0x3EFFFFFF / 32768.0f
            BitConverter.Int32BitsToSingle 0x3F000001 / 32768.0f
            0.99997f
            1.0f - 1.0f / 32768.0f
        ]

    let integers =
        [ 0; 16384; -16384; 32767; -32768; 32767; -32768; 32767; -32768; 0; 2; 2; 0; -2; -2; 0; 1; 32767; 32767 ]

    expectFile (plainFile 1 1 44100 16 (pcm16 integers)) (written Pcm16 (recordingOf 44100 [| Array.ofList inputs |]))

/// <summary>
/// Twenty-four-bit samples of two channels are the sample times 8388608, clipped and rounded the same way, three bytes
/// each.
/// </summary>
[<Fact>]
let ``pcm24 clips and rounds ties to even as stated by hand`` () =
    let left = [ 0.0f; 1.0f; -1.0f; 0.5f / 8388608.0f; 1.5f / 8388608.0f; -2.5f / 8388608.0f; 1.0f / 8388608.0f ]
    let right = [ 0.25f; -0.25f; 1.5f; -1.5f; Single.MaxValue; Single.MinValue; -1.0f / 8388608.0f ]

    let integers =
        [
            0; 2097152
            8388607; -2097152
            -8388608; 8388607
            0; -8388608
            2; 8388607
            -2; -8388608
            1; -1
        ]

    expectFile
        (extensibleIntegerFile 2 96000 24 24 (pcm24 integers))
        (written Pcm24 (recordingOf 96000 [| Array.ofList left; Array.ofList right |]))

/// <summary>
/// An odd data length is followed by a pad byte that the data chunk's size and the RIFF size count correctly: one
/// twenty-four-bit mono frame is three bytes.
/// </summary>
[<Fact>]
let ``an odd data length gets a pad byte that the data size leaves out`` () =
    let octets = written Pcm24 (recordingOf 44100 [| [| 0.5f |] |])
    expectFile (extensibleIntegerFile 1 44100 24 24 (pcm24 [ 4194304 ])) octets
    same 72 (Array.length octets)
    same [| 0uy |] (Array.sub octets 71 1)
    same [| 3uy; 0uy; 0uy; 0uy |] (Array.sub octets 64 4)
    same [| 64uy; 0uy; 0uy; 0uy |] (Array.sub octets 4 4)

/// <summary>
/// Three mono twenty-four-bit frames are nine bytes, odd again.
/// </summary>
[<Fact>]
let ``three mono pcm24 frames are nine bytes and a pad`` () =
    let octets = written Pcm24 (recordingOf 8000 [| [| 0.5f; -0.5f; 0.0f |] |])
    expectFile (extensibleIntegerFile 1 8000 24 24 (pcm24 [ 4194304; -4194304; 0 ])) octets
    same 78 (Array.length octets)

/// <summary>
/// A recording of no frames is the header alone in every format: forty-four bytes in the plain form and sixty-eight in the extensible form of packed 24-bit samples.
/// </summary>
[<Fact>]
let ``a recording without frames is the header alone in every format`` () =
    let none channels = recordingOf 22050 (Array.create channels Array.empty)

    expectFile (plainFile 3 1 22050 32 (float32s [])) (written Float32 (none 1))
    expectFile (plainFile 1 2 22050 16 (pcm16 [])) (written Pcm16 (none 2))
    expectFile (extensibleIntegerFile 1 22050 24 24 (pcm24 [])) (written Pcm24 (none 1))
    same 44 (Array.length (written Float32 (none 2)))
    same 68 (Array.length (written Pcm24 (none 2)))

/// <summary>
/// One frame of two channels in each format has the stated length and block align.
/// </summary>
[<Fact>]
let ``one stereo frame has the stated size and block align in each format`` () =
    let recording = recordingOf 44100 [| [| 0.25f |]; [| -0.25f |] |]
    let lengthOf format = Array.length (written format recording)
    same 52 (lengthOf Float32)
    same 48 (lengthOf Pcm16)
    same 74 (lengthOf Pcm24)
    same [| 8uy; 0uy |] (Array.sub (written Float32 recording) 32 2)
    same [| 4uy; 0uy |] (Array.sub (written Pcm16 recording) 32 2)
    same [| 6uy; 0uy |] (Array.sub (written Pcm24 recording) 32 2)

/// <summary>
/// The byte rate field is the rate times the block align.
/// </summary>
[<Fact>]
let ``the byte rate is the rate times the block align`` () =
    let octets = written Pcm24 (recordingOf 44100 [| [| 0.0f |]; [| 0.0f |] |])
    same (u32 (44100L * 6L)) (Array.sub octets 28 4)

/// <summary>
/// A recording of more channels than the 16-bit block align holds is refused with its channel count: three channels are written in the extensible form, 16384 channels of 32-bit samples are one byte too many.
/// </summary>
[<Fact>]
let ``more channels than the block align holds are refused with the channel count`` () =
    let recording = recordingOf 44100 (Array.create 16384 [| 0.0f |])

    same (Error(ChannelCountUnsupported 16384)) (WavWriter.write recording Float32 |> Result.map (fun memory -> memory.ToArray()))

/// <summary>
/// A rate whose byte rate does not fit the 32-bit field is refused with the byte rate.
/// </summary>
[<Fact>]
let ``a byte rate beyond 32 bits is refused with the byte rate`` () =
    let recording = recordingOf 1_100_000_000 (Array.create 2 Array.empty)

    same (Error(ByteRateTooLarge 8_800_000_000L)) (WavWriter.write recording Float32 |> Result.map (fun memory -> memory.ToArray()))
