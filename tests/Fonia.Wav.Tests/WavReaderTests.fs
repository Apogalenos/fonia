module Fonia.Wav.Tests.WavReaderTests

open System
open FsCheck.Xunit
open Microsoft.FSharp.Reflection
open Xunit
open Fonia.Wav
open Fonia.Wav.Tests.WavBuilder

/// <summary>
/// Reads the bytes of a file through the reader.
/// </summary>
/// <param name="octets">The bytes of the whole file.</param>
/// <returns>What the reader makes of them.</returns>
let private readBytes octets =
    WavReader.read (ReadOnlyMemory(Array.copy octets))

/// <summary>
/// The 32 bits of every sample, so that samples are compared as bits.
/// </summary>
/// <param name="channels">The samples of each channel.</param>
/// <returns>The bits of each sample.</returns>
let private bitsOf channels =
    channels |> Array.map (Array.map BitConverter.SingleToInt32Bits)

/// <summary>
/// What a test compares of a reading: the sample rate and the bits of every sample.
/// </summary>
/// <param name="outcome">What the reader returned.</param>
/// <returns>The projection, or the error.</returns>
let private projection outcome =
    outcome
    |> Result.map (fun recording -> Recording.sampleRate recording, bitsOf (Recording.channels recording))

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Fails the test when the bytes are not read as the given rate and channels.
/// </summary>
/// <param name="rate">The sample rate stated by hand.</param>
/// <param name="channels">The samples of each channel stated by hand.</param>
/// <param name="octets">The bytes of the file.</param>
let private expectRecording rate channels octets =
    same (Ok(rate, bitsOf channels)) (projection (readBytes octets))

/// <summary>
/// Fails the test when the bytes are not refused with the given error.
/// </summary>
/// <param name="error">The error stated by hand.</param>
/// <param name="octets">The bytes of the file.</param>
let private expectError error octets =
    same (Error error) (projection (readBytes octets))

/// <summary>
/// The recording a file reads as, or a failed test.
/// </summary>
/// <param name="octets">The bytes of a file that must be accepted.</param>
/// <returns>The recording.</returns>
let private acceptedRecording octets =
    match readBytes octets with
    | Ok recording -> recording
    | Error error -> failwithf "the file was refused with %A" error

let private littleRiff = 0x46464952u
let private dataId = 0x61746164u
let private mono16 = [ -32768; -16384; -1; 0; 1; 16384; 32767 ]
let private mono24 = [ -8388608; -4194304; -1; 0; 1; 4194304; 8388607 ]
let private mono32 = [ -2147483648L; -1073741824L; -1L; 0L; 1L; 1073741824L; 2147483647L ]
let private smallPcm = [ 1; 2; 3; 4 ]

let private smallChannels =
    [| [| 3.0517578125e-05f; 9.1552734375e-05f |]; [| 6.103515625e-05f; 0.0001220703125f |] |]

/// <summary>
/// Sixteen-bit samples at their extremes read as the integer divided by 2 to the power 15.
/// </summary>
[<Fact>]
let ``sixteen-bit samples at their extremes read as the integer divided by 32768`` () =
    let expected =
        [|
            [|
                -1.0f
                -0.5f
                -0.000030517578125f
                0.0f
                0.000030517578125f
                0.5f
                0.999969482421875f
            |]
        |]

    expectRecording 44100 expected (bytesOf (plainFile 1 1 44100 16 (pcm16 mono16)))

/// <summary>
/// Twenty-four-bit samples at their extremes read as the integer divided by 2 to the power 23.
/// </summary>
[<Fact>]
let ``twenty-four-bit samples at their extremes read as the integer divided by 8388608`` () =
    let expected =
        [|
            [|
                -1.0f
                -0.5f
                -1.1920928955078125e-07f
                0.0f
                1.1920928955078125e-07f
                0.5f
                0.9999998807907104f
            |]
        |]

    expectRecording 96000 expected (bytesOf (plainFile 1 1 96000 24 (pcm24 mono24)))

/// <summary>
/// Thirty-two-bit samples at their extremes read as the integer divided by 2 to the power 31, rounded once to a float32.
/// </summary>
[<Fact>]
let ``thirty-two-bit samples at their extremes read as the integer divided by 2147483648`` () =
    let expected =
        [| [| -1.0f; -0.5f; -4.656612873077393e-10f; 0.0f; 4.656612873077393e-10f; 0.5f; 1.0f |] |]

    expectRecording 48000 expected (bytesOf (plainFile 1 1 48000 32 (pcm32 mono32)))

/// <summary>
/// A thirty-two-bit sample too wide for a float32 is rounded to the nearest float32 before the division.
/// </summary>
[<Fact>]
let ``a thirty-two-bit sample too wide for a float32 is rounded to the nearest`` () =
    expectRecording
        48000
        [| [| 0.14222222566604614f; -0.14222222566604614f |] |]
        (bytesOf (plainFile 1 1 48000 32 (pcm32 [ 0x12345678L; -0x12345678L ])))

/// <summary>
/// Floating-point samples are passed through bit for bit, out-of-range values, signed zero and subnormals included.
/// </summary>
[<Fact>]
let ``floating-point samples are passed through bit for bit`` () =
    let samples = [ -1.0f; -0.5f; 0.0f; -0.0f; 0.25f; 1.0f; 2.5f; 1.0e-45f; 3.4028235e38f; -3.4028235e38f ]

    expectRecording 44100 [| List.toArray samples |] (bytesOf (plainFile 3 1 44100 32 (float32s samples)))

/// <summary>
/// Stereo sixteen-bit samples are deinterleaved, left first.
/// </summary>
[<Fact>]
let ``stereo sixteen-bit samples are deinterleaved with the left channel first`` () =
    let expected =
        [|
            [| -1.0f; 0.5f; 0.0f |]
            [| 0.999969482421875f; -0.5f; 0.000030517578125f |]
        |]

    expectRecording 44100 expected (bytesOf (plainFile 1 2 44100 16 (pcm16 [ -32768; 32767; 16384; -16384; 0; 1 ])))

/// <summary>
/// Stereo twenty-four-bit samples are deinterleaved, left first.
/// </summary>
[<Fact>]
let ``stereo twenty-four-bit samples are deinterleaved with the left channel first`` () =
    let expected =
        [|
            [| -1.0f; 0.5f; 0.0f |]
            [| 0.9999998807907104f; -0.5f; 1.1920928955078125e-07f |]
        |]

    expectRecording 48000 expected (bytesOf (plainFile 1 2 48000 24 (pcm24 [ -8388608; 8388607; 4194304; -4194304; 0; 1 ])))

/// <summary>
/// Stereo thirty-two-bit samples are deinterleaved, left first.
/// </summary>
[<Fact>]
let ``stereo thirty-two-bit samples are deinterleaved with the left channel first`` () =
    let expected =
        [|
            [| -1.0f; 0.5f; 0.0f |]
            [| 1.0f; -0.5f; 4.656612873077393e-10f |]
        |]

    expectRecording
        44100
        expected
        (bytesOf (plainFile 1 2 44100 32 (pcm32 [ -2147483648L; 2147483647L; 1073741824L; -1073741824L; 0L; 1L ])))

/// <summary>
/// Stereo floating-point samples are deinterleaved, left first.
/// </summary>
[<Fact>]
let ``stereo floating-point samples are deinterleaved with the left channel first`` () =
    let expected =
        [|
            [| -1.0f; 0.5f; 0.0f |]
            [| 0.75f; -0.25f; 2.5f |]
        |]

    expectRecording 44100 expected (bytesOf (plainFile 3 2 44100 32 (float32s [ -1.0f; 0.75f; 0.5f; -0.25f; 0.0f; 2.5f ])))

/// <summary>
/// The sample rate is the one the format chunk states.
/// </summary>
/// <param name="rate">The rate written in the file.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(8000)>]
[<InlineData(22050)>]
[<InlineData(44100)>]
[<InlineData(48000)>]
[<InlineData(96000)>]
[<InlineData(192000)>]
[<InlineData(2147483647)>]
let ``the sample rate is the one the format chunk states`` rate =
    expectRecording rate [| [| 0.0f |] |] (bytesOf (plainFile 1 1 rate 16 (pcm16 [ 0 ])))

/// <summary>
/// A file with no frames is a recording with empty channels, in every format and for one and two channels.
/// </summary>
[<Fact>]
let ``a file with no frames is a recording with empty channels`` () =
    expectRecording 44100 [| [||] |] (bytesOf (plainFile 1 1 44100 16 (pcm16 [])))
    expectRecording 44100 [| [||]; [||] |] (bytesOf (plainFile 1 2 44100 16 (pcm16 [])))
    expectRecording 48000 [| [||] |] (bytesOf (plainFile 1 1 48000 24 (pcm24 [])))
    expectRecording 48000 [| [||]; [||] |] (bytesOf (plainFile 1 2 48000 24 (pcm24 [])))
    expectRecording 48000 [| [||] |] (bytesOf (plainFile 1 1 48000 32 (pcm32 [])))
    expectRecording 48000 [| [||]; [||] |] (bytesOf (plainFile 1 2 48000 32 (pcm32 [])))
    expectRecording 44100 [| [||] |] (bytesOf (plainFile 3 1 44100 32 (float32s [])))
    expectRecording 44100 [| [||]; [||] |] (bytesOf (plainFile 3 2 44100 32 (float32s [])))

/// <summary>
/// One frame is a recording of one frame.
/// </summary>
[<Fact>]
let ``one frame is a recording of one frame`` () =
    expectRecording 44100 [| [| 0.5f |]; [| -0.5f |] |] (bytesOf (plainFile 1 2 44100 16 (pcm16 [ 16384; -16384 ])))

let private layouts =
    let format = chunk "fmt " (honestFormat 1 2 44100 16)
    let data = chunk "data" [ pcm16 smallPcm ]
    let list = chunk "LIST" [ payload "list body" (ascii "INFO") ]
    let odd = chunk "odd " [ payload "odd body" (ascii "abc") ]

    [
        "unknown chunk before the format chunk", riff [ list; format; data ]
        "unknown chunk between the format and data chunks", riff [ format; list; data ]
        "unknown chunk after the data chunk", riff [ format; data; list ]
        "odd chunk with its pad byte before the format chunk", riff [ odd; format; data ]
        "odd chunk with its pad byte between the chunks", riff [ format; odd; data ]
        "odd chunk with its pad byte after the data chunk", riff [ format; data; odd ]
        "odd chunk without its pad byte at the end", riff [ format; data; chunkDeclaring "odd " 3L [ payload "odd body" (ascii "abc") ] |> List.take 3 ]
        "zero-sized chunk with a zero name before the data chunk", riff [ format; chunk "\000\000\000\000" []; data ]
        "format chunk with a two-byte extension", riff [ chunk "fmt " (honestFormat 1 2 44100 16 @ [ payload "cbSize" (u16 0) ]); data ]
        "format chunk of forty bytes", riff [ chunk "fmt " (honestFormat 1 2 44100 16 @ [ payload "extension" (Array.zeroCreate 24) ]); data ]
        "data chunk before the format chunk", riff [ data; format ]
        "second format chunk ignored", riff [ format; chunk "fmt " (honestFormat 3 1 8000 32); data ]
        "second data chunk ignored", riff [ format; data; chunk "data" [ pcm16 [ 9; 9 ] ] ]
        "odd-sized junk chunk between several unknown chunks", riff [ list; odd; format; odd; list; data; odd ]
        "garbage that is not a chunk after the data chunk", riff [ format; data; [ payload "garbage" (Array.create 40 0xFFuy) ] ]
    ]

/// <summary>
/// Each layout of chunks, with unknown chunks and pad bytes, gives the same recording.
/// </summary>
[<Fact>]
let ``every layout of chunks gives the same recording`` () =
    layouts
    |> List.iter (fun (name, segments) ->
        match projection (readBytes (bytesOf segments)) with
        | Ok found -> same (44100, bitsOf smallChannels) found
        | Error error -> Assert.Fail $"{name} was refused with %A{error}")

/// <summary>
/// Bytes after the end the RIFF chunk declares are not read.
/// </summary>
[<Fact>]
let ``bytes after the end the RIFF chunk declares are ignored`` () =
    let whole = bytesOf (plainFile 1 2 44100 16 (pcm16 smallPcm))

    [ 1; 3; 7; 8; 40 ]
    |> List.iter (fun extra ->
        expectRecording 44100 smallChannels (Array.append whole (Array.create extra 0xAAuy)))

/// <summary>
/// An input shorter than the twelve bytes of the RIFF header is refused with its length.
/// </summary>
[<Fact>]
let ``an input shorter than the RIFF header is refused with its length`` () =
    let whole = bytesOf (plainFile 1 1 44100 16 (pcm16 [ 1 ]))
    expectError (HeaderTruncated 0) [||]
    expectError (HeaderTruncated 4) (Array.take 4 whole)
    expectError (HeaderTruncated 11) (Array.take 11 whole)

/// <summary>
/// A file that does not begin with RIFF is refused with the four bytes found.
/// </summary>
[<Fact>]
let ``a file that does not begin with RIFF is refused with the bytes found`` () =
    let whole = bytesOf (plainFile 1 1 44100 16 (pcm16 [ 1 ]))
    expectError (NotRiff 0x58464952u) (Array.append (ascii "RIFX") (Array.skip 4 whole))
    expectError (NotRiff 0x34364652u) (Array.append (ascii "RF64") (Array.skip 4 whole))
    expectError (NotRiff 0u) (Array.append (Array.zeroCreate 4) (Array.skip 4 whole))

/// <summary>
/// A RIFF file whose form type is not WAVE is refused with the four bytes found.
/// </summary>
[<Fact>]
let ``a RIFF file whose form type is not WAVE is refused with the bytes found`` () =
    let whole = bytesOf (plainFile 1 1 44100 16 (pcm16 [ 1 ]))
    expectError (NotWave 0x58564157u) (Array.concat [ Array.take 8 whole; ascii "WAVX"; Array.skip 12 whole ])
    expectError (NotWave 0x20495641u) (Array.concat [ Array.take 8 whole; ascii "AVI "; Array.skip 12 whole ])

/// <summary>
/// A RIFF size that cannot fit in the input, or cannot hold the form type, is refused with the size and the room there is.
/// </summary>
[<Fact>]
let ``a RIFF size that does not fit the input is refused with the size and the room`` () =
    let segments = plainFile 1 1 44100 16 (pcm16 [ 1 ])
    let size = Array.length (bytesOf segments)
    let chunks = [ chunk "fmt " (honestFormat 1 1 44100 16); chunk "data" [ pcm16 [ 1 ] ] ]
    expectError (RiffSizeInvalid(1000u, size - 8)) (bytesOf (riffDeclaring 1000L chunks))
    expectError (RiffSizeInvalid(4294967295u, size - 8)) (bytesOf (riffDeclaring 4294967295L chunks))
    expectError (RiffSizeInvalid(3u, size - 8)) (bytesOf (riffDeclaring 3L chunks))
    expectError (RiffSizeInvalid(0u, size - 8)) (bytesOf (riffDeclaring 0L chunks))

/// <summary>
/// A chunk that runs past the end of the RIFF chunk is refused with its name, its declared size and the room there is.
/// </summary>
[<Fact>]
let ``a chunk that runs past the end of the RIFF chunk is refused with its size and the room`` () =
    let format = chunk "fmt " (honestFormat 1 1 44100 16)
    let body = [ pcm16 [ 1; 2 ] ]
    expectError (ChunkBeyondRiff(dataId, 1000u, 4)) (bytesOf (riff [ format; chunkDeclaring "data" 1000L body ]))
    expectError (ChunkBeyondRiff(dataId, 5u, 4)) (bytesOf (riff [ format; chunkDeclaring "data" 5L body ]))

    let whole = riff [ format; chunk "data" body ]
    let cut = int64 (length whole - 8 - 1)
    expectError (ChunkBeyondRiff(dataId, 4u, 3)) (bytesOf (riffDeclaring cut [ format; chunk "data" body ]))

/// <summary>
/// A file without a format chunk, or without a data chunk, is refused naming the one it lacks.
/// </summary>
[<Fact>]
let ``a file without a format chunk or a data chunk is refused naming what is missing`` () =
    let format = chunk "fmt " (honestFormat 1 1 44100 16)
    let data = chunk "data" [ pcm16 [ 1 ] ]
    expectError FormatChunkMissing (bytesOf (riff [ data ]))
    expectError DataChunkMissing (bytesOf (riff [ format ]))
    expectError FormatChunkMissing (bytesOf (riff []))
    expectError FormatChunkMissing (bytesOf (riff [ chunk "LIST" [ payload "list" (ascii "INFO") ] ]))

/// <summary>
/// A format chunk of fewer than sixteen bytes is refused with its size.
/// </summary>
[<Fact>]
let ``a format chunk of fewer than sixteen bytes is refused with its size`` () =
    let data = chunk "data" [ pcm16 [ 1 ] ]

    [ 0; 1; 14; 15 ]
    |> List.iter (fun size ->
        expectError (FormatChunkTooShort size) (bytesOf (riff [ chunk "fmt " [ payload "short" (Array.zeroCreate size) ]; data ])))

/// <summary>
/// An encoding the reader does not support is refused with the format tag and the bits per sample.
/// </summary>
/// <param name="tag">The format tag written in the file.</param>
/// <param name="bits">The bits per sample written in the file.</param>
[<Theory>]
[<InlineData(1, 8)>]
[<InlineData(1, 12)>]
[<InlineData(1, 64)>]
[<InlineData(3, 16)>]
[<InlineData(3, 24)>]
[<InlineData(3, 64)>]
[<InlineData(2, 4)>]
[<InlineData(0, 16)>]
[<InlineData(0xFFFF, 16)>]
let ``an unsupported encoding is refused with the tag and the bits`` tag bits =
    expectError (UnsupportedEncoding(uint16 tag, uint16 bits)) (bytesOf (plainFile tag 1 44100 bits (pcm16 [ 1; 2 ])))

/// <summary>
/// A format chunk of sixteen bytes that names the extensible tag, which the reader once refused as an unsupported encoding, is refused as an extensible chunk too short, with its size.
/// </summary>
/// <param name="bits">The bits per sample written in the file.</param>
[<Theory>]
[<InlineData(24)>]
[<InlineData(32)>]
let ``a plain-sized chunk with the extensible tag is refused as too short`` bits =
    expectError (ExtensibleChunkTooShort 16) (bytesOf (plainFile 0xFFFE 1 44100 bits (pcm16 [ 1; 2 ])))

/// <summary>
/// A channel count other than one or two is refused with the count.
/// </summary>
/// <param name="channels">The channel count written in the file.</param>
[<Theory>]
[<InlineData(0)>]
[<InlineData(3)>]
[<InlineData(6)>]
[<InlineData(65535)>]
let ``a channel count other than one or two is refused with the count`` channels =
    expectError (UnsupportedChannelCount(uint16 channels)) (bytesOf (plainFile 1 channels 44100 16 (pcm16 [ 1; 2 ])))

/// <summary>
/// A sample rate of zero is refused.
/// </summary>
[<Fact>]
let ``a sample rate of zero is refused`` () =
    expectError SampleRateZero (bytesOf (plainFile 1 1 0 16 (pcm16 [ 1 ])))

/// <summary>
/// A sample rate too large for an integer is refused with the rate.
/// </summary>
[<Fact>]
let ``a sample rate too large for an integer is refused with the rate`` () =
    let withRate rate =
        riff [ chunk "fmt " (formatBody 1 1 rate 16 2 0L); chunk "data" [ pcm16 [ 1 ] ] ]

    expectError (SampleRateTooLarge 2147483648u) (bytesOf (withRate 2147483648L))
    expectError (SampleRateTooLarge 4294967295u) (bytesOf (withRate 4294967295L))

/// <summary>
/// A block align that is not the channels times the bytes per sample is refused with both numbers.
/// </summary>
[<Fact>]
let ``a block align that disagrees with the channels and bits is refused with both numbers`` () =
    let data = chunk "data" [ pcm16 [ 1; 2; 3; 4 ] ]
    let withAlign align = riff [ chunk "fmt " (formatBody 1 2 44100L 16 align 176400L); data ]
    expectError (BlockAlignDiffers(3us, 4)) (bytesOf (withAlign 3))
    expectError (BlockAlignDiffers(0us, 4)) (bytesOf (withAlign 0))
    expectError (BlockAlignDiffers(65535us, 4)) (bytesOf (withAlign 65535))
    expectError (BlockAlignDiffers(2us, 3)) (bytesOf (riff [ chunk "fmt " (formatBody 1 1 44100L 24 2 132300L); chunk "data" [ pcm24 [ 1 ] ] ]))

/// <summary>
/// The byte rate is not used, so a wrong one changes nothing.
/// </summary>
[<Fact>]
let ``a wrong byte rate changes nothing`` () =
    let withRate rate =
        riff [ chunk "fmt " (formatBody 1 2 44100L 16 4 rate); chunk "data" [ pcm16 smallPcm ] ]

    [ 0L; 1L; 176400L; 4294967295L ]
    |> List.iter (fun rate -> expectRecording 44100 smallChannels (bytesOf (withRate rate)))

/// <summary>
/// A data chunk that does not hold a whole number of frames is refused with its length and the bytes of a frame.
/// </summary>
[<Fact>]
let ``a data chunk that holds a partial frame is refused with its length and the frame size`` () =
    expectError (DataNotWholeFrames(6, 4)) (bytesOf (plainFile 1 2 44100 16 (pcm16 [ 1; 2; 3 ])))
    expectError (DataNotWholeFrames(2, 4)) (bytesOf (plainFile 1 2 44100 16 (pcm16 [ 1 ])))
    expectError (DataNotWholeFrames(4, 3)) (bytesOf (plainFile 1 1 44100 24 (payload "partial" [| 1uy; 0uy; 0uy; 2uy |])))
    expectError (DataNotWholeFrames(12, 8)) (bytesOf (plainFile 3 2 44100 32 (float32s [ 1.0f; 2.0f; 3.0f ])))

/// <summary>
/// A floating-point sample that is not finite is refused with its channel and frame.
/// </summary>
[<Fact>]
let ``a floating-point sample that is not finite is refused with its channel and frame`` () =
    let refused tag samples = bytesOf (plainFile tag 1 44100 32 (float32s samples))
    expectError (NotARecording(SampleNotFinite(0, 1))) (refused 3 [ 0.0f; Single.NaN; 0.0f ])
    expectError (NotARecording(SampleNotFinite(0, 0))) (refused 3 [ Single.PositiveInfinity ])
    expectError (NotARecording(SampleNotFinite(0, 2))) (refused 3 [ 0.0f; 0.0f; Single.NegativeInfinity ])

    expectError
        (NotARecording(SampleNotFinite(1, 1)))
        (bytesOf (plainFile 3 2 44100 32 (float32s [ 0.0f; 0.0f; 0.0f; Single.NaN ])))

let private damageFixtures =
    let odd = chunk "odd " [ payload "odd body" (ascii "abc") ]
    let list = chunk "LIST" [ payload "list body" (ascii "INFO") ]

    [
        "pcm16 stereo",
        riff
            [
                list
                chunk "fmt " (honestFormat 1 2 44100 16)
                odd
                chunk "data" [ pcm16 [ 1; -2; 300; -400; 5000; -6000 ] ]
                list
            ]
        "pcm24 mono",
        riff
            [
                chunk "fmt " (honestFormat 1 1 48000 24 @ [ payload "extension" (Array.zeroCreate 24) ])
                chunk "data" [ pcm24 [ 1; -2; 300000; -4000000 ] ]
            ]
        "float32 stereo",
        riff
            [
                chunk "fmt " (honestFormat 3 2 96000 32)
                chunk "fact" [ field "frames" (u32 2L) ]
                chunk "data" [ float32s [ 0.5f; -0.5f; 0.25f; 2.5f ] ]
                odd
            ]
        "pcm32 stereo",
        riff [ chunk "fmt " (honestFormat 1 2 22050 32); chunk "data" [ pcm32 [ 1L; -2L; 2147483647L; -2147483648L ] ] ]
    ]

/// <summary>
/// The number a field's bytes hold, least significant byte first.
/// </summary>
/// <param name="octets">The bytes of the field.</param>
/// <returns>The number.</returns>
let private fieldValue octets =
    octets |> Array.rev |> Array.fold (fun total octet -> total * 256L + int64 octet) 0L

/// <summary>
/// The bytes with one field set to a number.
/// </summary>
/// <param name="offset">The offset of the field.</param>
/// <param name="width">The width of the field in bytes.</param>
/// <param name="value">The number to write, least significant byte first.</param>
/// <param name="octets">The bytes of the file.</param>
/// <returns>A copy of the bytes with the field replaced.</returns>
let private withField offset width value octets =
    octets
    |> Array.mapi (fun index octet ->
        if index >= offset && index < offset + width then
            byte ((value >>> (8 * (index - offset))) &&& 0xFFL)
        else
            octet)

/// <summary>
/// The numbers a damage sweep writes into a field: the extremes, the neighbours of the true value and its high bits flipped.
/// </summary>
/// <param name="width">The width of the field in bytes.</param>
/// <param name="original">The true value.</param>
/// <returns>The distinct replacements, all different from the true value.</returns>
let private replacements width original =
    let limit = (1L <<< (8 * width)) - 1L

    [ 0L; 1L; 2L; limit; limit >>> 1; original - 1L; original + 1L; original + 2L; original ^^^ 0x80L; original ^^^ (limit >>> 1) ]
    |> List.map (fun value -> value &&& limit)
    |> List.filter (fun value -> value <> original)
    |> List.distinct

/// <summary>
/// Whether a reading after damage to one field is one the contract allows: a typed error, or the original recording
/// read exactly, except that damage to the sample rate may change the rate, damage to the data size may cut the
/// recording short and damage to the format tag may change how the samples are read.
/// </summary>
/// <param name="label">The name of the damaged field.</param>
/// <param name="original">The recording the undamaged file gives.</param>
/// <param name="outcome">What the reader returned for the damaged file.</param>
/// <returns>True when the reading is allowed.</returns>
let private allowed label original outcome =
    let isPrefix shorter longer =
        Array.length shorter <= Array.length longer
        && Array.forall2 (=) shorter (Array.take (Array.length shorter) longer)

    match outcome, label with
    | Error _, _ -> true
    | Ok recording, "sample rate" ->
        bitsOf (Recording.channels recording) = bitsOf (Recording.channels original)
    | Ok recording, "data size" ->
        Recording.sampleRate recording = Recording.sampleRate original
        && Recording.channelCount recording = Recording.channelCount original
        && Array.forall2 isPrefix (bitsOf (Recording.channels recording)) (bitsOf (Recording.channels original))
    | Ok recording, "format tag" ->
        Recording.sampleRate recording = Recording.sampleRate original
        && Recording.channelCount recording = Recording.channelCount original
        && Recording.frameCount recording = Recording.frameCount original
    | Ok recording, _ -> Recording.sameBits recording original

/// <summary>
/// Every damaged copy of a fixture, with the field changed, the value written and what the reader returned.
/// </summary>
/// <param name="segments">The segments of the undamaged file.</param>
/// <returns>The label, the offset, the value and the reading of each damaged copy.</returns>
let private damagedReadings segments =
    let octets = bytesOf segments

    fieldsOf segments
    |> List.collect (fun (label, offset, width) ->
        replacements width (fieldValue (Array.sub octets offset width))
        |> List.map (fun value -> label, offset, value, readBytes (withField offset width value octets)))

/// <summary>
/// Changing one header, length or offset field at a time to the extremes and to the neighbours of its value gives a
/// typed error or the recording read exactly as the original, with the two stated exceptions.
/// </summary>
[<Fact>]
let ``damage to one field at a time gives a typed error or the original recording`` () =
    damageFixtures
    |> List.iter (fun (name, segments) ->
        let original = acceptedRecording (bytesOf segments)

        damagedReadings segments
        |> List.iter (fun (label, offset, value, outcome) ->
            if not (allowed label original outcome) then
                Assert.Fail $"{name}, field {label} at {offset} set to {value} gave %A{projection outcome}"))

/// <summary>
/// The damage sweeps reach both outcomes and at least eight kinds of error, so they test something.
/// </summary>
[<Fact>]
let ``the damage sweeps reach both recordings and many kinds of error`` () =
    let readings = damageFixtures |> List.collect (snd >> damagedReadings)
    let accepted = readings |> List.filter (fun (_, _, _, outcome) -> Result.isOk outcome)

    let kinds =
        readings
        |> List.choose (fun (_, _, _, outcome) ->
            match outcome with
            | Error error -> Some (fst (FSharpValue.GetUnionFields(error, typeof<WavError>))).Name
            | Ok _ -> None)
        |> List.distinct

    Assert.NotEmpty accepted
    Assert.True(kinds.Length >= 8, $"only {kinds.Length} kinds of error were reached")

/// <summary>
/// Every strict prefix of a file is refused, never read as a shorter recording.
/// </summary>
[<Fact>]
let ``every strict prefix of a file is refused`` () =
    damageFixtures
    |> List.iter (fun (name, segments) ->
        let octets = bytesOf segments

        [ 0 .. Array.length octets - 1 ]
        |> List.iter (fun count ->
            match readBytes (Array.take count octets) with
            | Ok _ -> Assert.Fail $"{name} cut to {count} bytes was accepted"
            | Error _ -> ()))

/// <summary>
/// Changing any one byte of a file, in the headers or in the samples, to three different values never throws.
/// </summary>
[<Fact>]
let ``changing any one byte of a file never throws`` () =
    damageFixtures
    |> List.iter (fun (_, segments) ->
        let octets = bytesOf segments

        [ 0 .. Array.length octets - 1 ]
        |> List.iter (fun index ->
            [ octets[index] ^^^ 0xFFuy; 0uy; 0x80uy; 0xFFuy ]
            |> List.iter (fun replacement ->
                readBytes (Array.mapi (fun at octet -> if at = index then replacement else octet) octets) |> ignore)))

/// <summary>
/// Any sequence of bytes gives a value and never throws.
/// </summary>
/// <param name="bytes">The bytes of the input.</param>
[<Property>]
let ``any sequence of bytes gives a value and never throws`` bytes =
    match readBytes bytes with
    | Ok recording -> Recording.channelCount recording >= 1
    | Error _ -> true

/// <summary>
/// A valid file with random bytes replaced gives a value and never throws, and a recording it gives is well formed.
/// </summary>
/// <param name="edits">Pairs of a position, taken modulo the length, and the byte to write there.</param>
[<Property>]
let ``a valid file with random bytes replaced gives a well formed recording or an error`` edits =
    let octets = bytesOf (snd damageFixtures[0])

    let damaged =
        edits
        |> List.fold (fun current (position, octet) -> Array.mapi (fun at old -> if at = abs position % Array.length current then octet else old) current) octets

    match readBytes damaged with
    | Ok recording ->
        let lengths = Recording.channels recording |> Array.map Array.length |> Array.distinct
        Recording.sampleRate recording > 0 && Array.length lengths = 1 && Recording.channelCount recording <= 2
    | Error _ -> true

/// <summary>
/// Random sixteen-bit stereo samples are read as each integer divided by 32768, in the left and right channels.
/// </summary>
/// <param name="values">The sample values, wrapped to sixteen bits.</param>
[<Property>]
let ``random sixteen-bit stereo samples read as the integer divided by 32768`` values =
    let wrapped = values |> List.map (fun value -> int (int16 value))
    let frames = List.length wrapped / 2
    let interleaved = List.take (2 * frames) wrapped
    let channel start = interleaved |> List.indexed |> List.filter (fun (index, _) -> index % 2 = start) |> List.map (fun (_, value) -> float32 (float value / 32768.0))
    let expected = [| channel 0 |> List.toArray; channel 1 |> List.toArray |]

    match interleaved with
    | [] -> true
    | _ -> projection (readBytes (bytesOf (plainFile 1 2 44100 16 (pcm16 interleaved)))) = Ok(44100, bitsOf expected)

/// <summary>
/// Random twenty-four-bit mono samples are read as each integer divided by 8388608.
/// </summary>
/// <param name="values">The sample values, wrapped to twenty-four bits.</param>
[<Property>]
let ``random twenty-four-bit mono samples read as the integer divided by 8388608`` values =
    let wrapped = values |> List.map (fun value -> (value <<< 8) >>> 8)
    let expected = wrapped |> List.map (fun value -> float32 (float value / 8388608.0)) |> List.toArray

    projection (readBytes (bytesOf (plainFile 1 1 48000 24 (pcm24 wrapped)))) = Ok(48000, bitsOf [| expected |])

/// <summary>
/// Random thirty-two-bit mono samples are read as each integer divided by 2147483648, rounded once.
/// </summary>
/// <param name="values">The sample values.</param>
[<Property>]
let ``random thirty-two-bit mono samples read as the integer divided by 2147483648`` values =
    let wide = values |> List.map int64
    let expected = wide |> List.map (fun value -> float32 (float value / 2147483648.0)) |> List.toArray

    projection (readBytes (bytesOf (plainFile 1 1 48000 32 (pcm32 wide)))) = Ok(48000, bitsOf [| expected |])

/// <summary>
/// Random finite floating-point stereo samples are passed through unchanged.
/// </summary>
/// <param name="values">The sample values; those not finite are dropped.</param>
[<Property>]
let ``random finite floating-point samples are passed through unchanged`` values =
    let finite = values |> List.filter Single.IsFinite
    let frames = List.length finite / 2
    let interleaved = List.take (2 * frames) finite
    let channel start = interleaved |> List.indexed |> List.filter (fun (index, _) -> index % 2 = start) |> List.map snd |> List.toArray

    match interleaved with
    | [] -> true
    | _ -> projection (readBytes (bytesOf (plainFile 3 2 44100 32 (float32s interleaved)))) = Ok(44100, bitsOf [| channel 0; channel 1 |])

/// <summary>
/// The RIFF magic constant used above is the little-endian reading of the letters, so the tests state it once.
/// </summary>
[<Fact>]
let ``the identifiers are the little-endian readings of their letters`` () =
    same littleRiff (uint32 (fieldValue (ascii "RIFF")))
    same dataId (uint32 (fieldValue (ascii "data")))
