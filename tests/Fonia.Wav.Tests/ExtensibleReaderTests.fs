module Fonia.Wav.Tests.ExtensibleReaderTests

open System
open Xunit
open Fonia.Wav
open Fonia.Wav.Tests.ExtensibleSupport

/// <summary>
/// The error the reader gives for bytes, or a failed test when it accepts them.
/// </summary>
/// <param name="bytes">The file.</param>
/// <returns>The error.</returns>
let private refusal bytes =
    match WavReader.readDescribed (ReadOnlyMemory bytes) with
    | Error error -> error
    | Ok _ -> failwith "the reader accepted bytes it must refuse"

/// <summary>
/// A six-channel 16-bit body with a stated field changed, around two frames of data.
/// </summary>
/// <param name="change">The function that changes the body.</param>
/// <returns>The file.</returns>
let private sixWith change =
    fileAround (change (extensibleBody 6 48000 16 16 1 0x3F)) (dataOf codes16 6 2)

/// <summary>
/// A body with some bytes set from an offset.
/// </summary>
/// <param name="offset">The offset of the first byte to set.</param>
/// <param name="values">The new bytes.</param>
/// <param name="body">The body.</param>
/// <returns>The changed copy.</returns>
let private setBytes offset values body =
    let copy = Array.copy body
    values |> Array.iteri (fun index value -> copy[offset + index] <- value)
    copy

/// <summary>
/// The hand-built files of every count and format read back as the samples, the places, the encoding and the valid bits.
/// </summary>
[<Fact>]
let ``hand-built extensible files are read as their samples, places, encoding and valid bits`` () =
    let formats =
        [ 16, 16, 1, codes16, Integer16Pcm
          24, 24, 1, codes24, Integer24Pcm
          32, 32, 3, codesFloat, Float32Ieee ]

    for channels in [ 3; 4; 6; 8 ] do
        for container, valid, tag, codes, encoding in formats do
            for mask, places in [ 0, NoStatedPlaces; 0x7, StatedPlaces [ FrontLeft; FrontRight; FrontCentre ] ] do
                let bits = match places with | NoStatedPlaces -> 0 | StatedPlaces _ -> 3
                let fits = bits = 0 || bits = channels

                if fits then
                    let contents = readContents (extensibleFile channels 44100 container valid tag mask (dataOf codes channels 5))
                    same places contents.ContentsPlaces
                    same encoding contents.ContentsEncoding
                    same valid contents.ContentsValidBits
                    same 44100 (Recording.sampleRate contents.ContentsRecording)

                    if not (Recording.sameBits (recordingOfValuesAt 44100 channels 5) contents.ContentsRecording) then
                        Assert.Fail $"samples differ for {channels} channels of {container} bits"

/// <summary>
/// Twenty-four valid bits in a 32-bit container is read as 32-bit words, the value being the word over 2^31.
/// </summary>
[<Fact>]
let ``24 valid bits in a 32-bit container are the top 24 bits of the word`` () =
    let words = codes24 |> Array.map (fun code -> Array.append [| 0x00uy |] code)
    let contents = readContents (extensibleFile 3 48000 32 24 1 0 (dataOf words 3 4))
    same Integer32Pcm contents.ContentsEncoding
    same 24 contents.ContentsValidBits

    if not (Recording.sameBits (recordingOfValues 3 4) contents.ContentsRecording) then
        Assert.Fail "samples differ"

/// <summary>
/// A channel mask with the standard 5.1 bits names the positions in the order of the bits.
/// </summary>
[<Fact>]
let ``the mask of 5.1 names the six positions in order`` () =
    let contents = readContents (extensibleFile 6 48000 16 16 1 0x3F (dataOf codes16 6 1))
    same (StatedPlaces [ FrontLeft; FrontRight; FrontCentre; LowFrequency; BackLeft; BackRight ]) contents.ContentsPlaces

/// <summary>
/// What the writer writes, the reader reads back bit for bit for float32 and to the exact integers otherwise.
/// </summary>
[<Fact>]
let ``what the writer writes the reader reads back`` () =
    let values = [| 1e-40f; -0.0f; 3.4e38f; 0.1f; -1.0f; 0.3333333f; 0.0000001f; 1.0f; -0.99999994f |]

    for channels in [ 3; 4; 6; 8 ] do
        let samples = Array.init channels (fun channel -> Array.init 9 (fun frame -> values[(frame + channel * 2) % 9]))

        match Recording.create 48000 samples with
        | Error error -> failwithf "%A" error
        | Ok recording ->
            let back = readContents (writtenPlaced NoStatedPlaces recording Float32)

            if not (Recording.sameBits recording back.ContentsRecording) then
                Assert.Fail $"float32 differs for {channels} channels"

            for format, scale in [ Pcm16, 32768.0; Pcm24, 8388608.0 ] do
                let integers = readContents (writtenPlaced NoStatedPlaces recording format)

                Recording.channels integers.ContentsRecording
                |> Array.iteri (fun channel read ->
                    read
                    |> Array.iteri (fun frame sample ->
                        let source = float (Array.item frame (Array.item channel samples))
                        let code = Math.Clamp(Math.Round(source * scale, MidpointRounding.ToEven), -scale, scale - 1.0)
                        same (float32 (code / scale)) sample))

/// <summary>
/// The reader that returns a recording alone reads an extensible file as well.
/// </summary>
[<Fact>]
let ``the plain reader entry reads an extensible file`` () =
    match WavReader.read (ReadOnlyMemory(extensibleFile 6 48000 16 16 1 0x3F (dataOf codes16 6 2))) with
    | Ok recording -> same 6 (Recording.channelCount recording)
    | Error error -> failwithf "%A" error

/// <summary>
/// A plain file has no stated places and its container's bits are its valid bits.
/// </summary>
[<Fact>]
let ``a plain file has no stated places`` () =
    let contents = readContents (writtenPlaced NoStatedPlaces (recordingOfValues 2 3) Pcm24)
    same NoStatedPlaces contents.ContentsPlaces
    same Integer24Pcm contents.ContentsEncoding
    same 24 contents.ContentsValidBits

/// <summary>
/// A fact chunk after the format chunk is skipped like any chunk: a file reads the same with or without it.
/// </summary>
[<Fact>]
let ``a fact chunk is accepted and not needed`` () =
    let body = extensibleBody 6 48000 32 32 3 0
    let data = dataOf codesFloat 6 2
    let without = fileAround body data

    let withFact =
        Array.concat
            [ without[0..19 + body.Length]
              "fact"B
              little 4 4L
              little 4 2L
              without[20 + body.Length ..] ]

    let patched = Array.copy withFact
    Array.blit (little 4 (int64 (withFact.Length - 8))) 0 patched 4 4
    if not (Recording.sameBits (readContents without).ContentsRecording (readContents patched).ContentsRecording) then
        Assert.Fail "the fact chunk changed the read"

/// <summary>
/// A format chunk longer than forty bytes with a larger cbSize that fits is accepted.
/// </summary>
[<Fact>]
let ``a larger extension that fits the chunk is accepted`` () =
    let body = Array.append (setBytes 16 (little 2 24L) (extensibleBody 6 48000 16 16 1 0x3F)) [| 0uy; 0uy |]
    same 6 (Recording.channelCount (readContents (fileAround body (dataOf codes16 6 2))).ContentsRecording)

/// <summary>
/// A format chunk of an extensible tag shorter than forty bytes is refused with its size.
/// </summary>
[<Fact>]
let ``an extensible chunk shorter than forty bytes is refused`` () =
    for size in [ 16; 18; 30; 39 ] do
        same (ExtensibleChunkTooShort size) (refusal (sixWith (fun body -> body[0 .. size - 1])))

/// <summary>
/// A cbSize below 22, or one that runs past the chunk, is refused with the declared size and what the chunk holds.
/// </summary>
[<Fact>]
let ``an extension size that disagrees with the chunk is refused`` () =
    for declared in [ 0us; 21us; 23us; 0xFFFFus ] do
        same (ExtensionSizeInvalid(declared, 22)) (refusal (sixWith (setBytes 16 (little 2 (int64 declared)))))

/// <summary>
/// A sub-format that is not integer or float samples, or whose fixed bytes differ, is refused with the identifier.
/// </summary>
[<Fact>]
let ``an unknown sub-format is refused with its identifier`` () =
    for offset, value in [ 24, 2uy; 24, 0uy; 26, 1uy; 28, 1uy; 30, 0x11uy; 32, 0x81uy; 39, 0x70uy ] do
        let damaged = setBytes offset [| value |] (extensibleBody 6 48000 16 16 1 0x3F)
        same (UnsupportedSubFormat(Guid(ReadOnlySpan(damaged, 24, 16)))) (refusal (fileAround damaged (dataOf codes16 6 2)))

/// <summary>
/// Valid bits of zero or above the container are refused.
/// </summary>
[<Fact>]
let ``valid bits of zero or above the container are refused`` () =
    same ValidBitsZero (refusal (sixWith (setBytes 18 (little 2 0L))))
    same (ValidBitsAboveContainer(17us, 16us)) (refusal (sixWith (setBytes 18 (little 2 17L))))
    same (ValidBitsAboveContainer(0xFFFFus, 16us)) (refusal (sixWith (setBytes 18 (little 2 0xFFFFL))))

/// <summary>
/// A mask with more or fewer bits than the channels is refused with both counts, and a bit the sources do not record with its number.
/// </summary>
[<Fact>]
let ``a mask that disagrees with the channels is refused`` () =
    same (ChannelMaskCountDiffers(2, 6)) (refusal (sixWith (setBytes 20 (little 4 0x3L))))
    same (ChannelMaskCountDiffers(7, 6)) (refusal (sixWith (setBytes 20 (little 4 0x7FL))))
    same (ChannelMaskRefused(BitNotRecorded 31)) (refusal (sixWith (setBytes 20 (little 4 0x8000003FL))))
    same (ChannelMaskRefused(BitNotRecorded 18)) (refusal (sixWith (setBytes 20 (little 4 0x4003FL))))

/// <summary>
/// A channel count of zero is refused.
/// </summary>
[<Fact>]
let ``a channel count of zero is refused`` () =
    same (UnsupportedChannelCount 0us) (refusal (sixWith (setBytes 2 (little 2 0L))))

/// <summary>
/// A block align computed for two channels in a file of six is refused with what it should be.
/// </summary>
[<Fact>]
let ``a block align that disagrees is refused`` () =
    same (BlockAlignDiffers(4us, 12)) (refusal (sixWith (setBytes 12 (little 2 4L))))

/// <summary>
/// A byte rate that is not the rate times the block align is refused with both.
/// </summary>
[<Fact>]
let ``a byte rate that disagrees is refused`` () =
    same (ByteRateDiffers(192000u, 576000L)) (refusal (sixWith (setBytes 8 (little 4 192000L))))

/// <summary>
/// A container that is not 16, 24 or 32 bits is refused as an unsupported encoding of the sub-format's tag.
/// </summary>
[<Fact>]
let ``a container of eight bits is refused`` () =
    same (UnsupportedEncoding(1us, 8us)) (refusal (sixWith (fun body -> body |> setBytes 14 (little 2 8L) |> setBytes 18 (little 2 8L))))

/// <summary>
/// A float sub-format with a 16-bit container is refused as an unsupported encoding.
/// </summary>
[<Fact>]
let ``a float sub-format in 16 bits is refused`` () =
    same (UnsupportedEncoding(3us, 16us)) (refusal (sixWith (setBytes 24 [| 3uy |])))

/// <summary>
/// A sample rate of zero is refused.
/// </summary>
[<Fact>]
let ``a rate of zero is refused`` () =
    same SampleRateZero (refusal (sixWith (setBytes 4 (little 4 0L))))

/// <summary>
/// A data chunk that is not a whole number of frames is refused.
/// </summary>
[<Fact>]
let ``data that is not whole frames is refused`` () =
    same (DataNotWholeFrames(13, 12)) (refusal (fileAround (extensibleBody 6 48000 16 16 1 0x3F) (Array.append (dataOf codes16 6 1) [| 0uy |])))
