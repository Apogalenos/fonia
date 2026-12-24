module Fonia.Output.Tests.WavFileTests

open System
open Xunit
open Fonia.Output
open Fonia.Wav
open Fonia.Output.Tests.PackingSupport
open Fonia.Output.Tests.FramesTests

/// <summary>
/// The bytes of a WAV file of the stored form, built by hand from the rules of the specification: a plain sixteen-byte format chunk, one data chunk, and a pad byte for an odd length: the form of 16-bit integers and floating point.
/// </summary>
/// <param name="tag">The format tag: 1 for integers, 3 for floating point.</param>
/// <param name="channels">The number of channels.</param>
/// <param name="rate">The frames per second.</param>
/// <param name="width">The bytes of one sample.</param>
/// <param name="data">The bytes of the frames.</param>
/// <returns>The whole file.</returns>
let private plain tag channels rate width data =
    let little count value = Array.init count (fun index -> byte ((value >>> (8 * index)) &&& 0xFF))
    let length = Array.length data
    let blockAlign = channels * width

    Array.concat
        [ "RIFF"B
          little 4 (36 + length + length % 2)
          "WAVE"B
          "fmt "B
          little 4 16
          little 2 tag
          little 2 channels
          little 4 rate
          little 4 (rate * blockAlign)
          little 2 blockAlign
          little 2 (8 * width)
          "data"B
          little 4 length
          data
          Array.zeroCreate (length % 2) ]

/// <summary>
/// The grant of a channel count, encoding and dither at a rate, with no reasons.
/// </summary>
/// <param name="rate">The rate.</param>
/// <param name="channels">The number of channels.</param>
/// <param name="encoding">The encoding.</param>
/// <param name="dithering">The dither.</param>
/// <returns>The grant.</returns>
let private grantAt rate channels encoding dithering =
    { grantOf channels encoding dithering with GrantedRate = rate }

/// <summary>
/// The bytes of a file for a grant and samples, or a failed test when it is refused.
/// </summary>
/// <param name="grant">The grant.</param>
/// <param name="samples">The samples.</param>
/// <returns>The bytes.</returns>
let private fileOf grant samples =
    match WavFile.ofSamples grant (ReadOnlyMemory samples) with
    | Ok bytes -> bytes.ToArray()
    | Error error -> failwithf "refused with %A" error

/// <summary>
/// The bytes of a file the hex text names.
/// </summary>
/// <param name="text">Two digits per byte, spaces allowed.</param>
/// <returns>The bytes.</returns>
let private hex text = text |> String.filter (fun letter -> letter <> ' ') |> bytesOfHex

let private threeSamples = [| 0.5f; -0.5f; 1.0f |]

/// <summary>
/// A mono 16-bit file is the header and the three codes, written out byte by byte.
/// </summary>
[<Fact>]
let ``a mono 16-bit file is the bytes written out by hand`` () =
    same
        (hex "52494646 2A000000 57415645 666D7420 10000000 0100 0100 44AC0000 88580100 0200 1000 64617461 06000000 0040 00C0 FF7F")
        (fileOf (grantAt 44100 1 Integer16 Undithered) threeSamples)

/// <summary>
/// A mono 24-bit file of three samples is in the extensible form (the plain form is not sufficient above 16 bits), with 24 valid bits and a mask of zero, and has an odd data length, so it ends in the pad byte that the sizes do not count.
/// </summary>
[<Fact>]
let ``a mono 24-bit file has its pad byte`` () =
    same
        (hex "52494646 46000000 57415645 666D7420 28000000 FEFF 0100 401F0000 C05D0000 0300 1800 1600 1800 00000000 01000000 00001000 800000AA00389B71 64617461 09000000 000040 0000C0 FFFF7F 00")
        (fileOf (grantAt 8000 1 Integer24Packed Undithered) threeSamples)

/// <summary>
/// A stereo file of 24 bits in a 32-bit word is an extensible file of a 32-bit container with 24 valid bits, whose words are the code times 256, the lowest byte zero, two channels in each frame.
/// </summary>
[<Fact>]
let ``a stereo 24-in-32 file is a 32-bit file of words times 256`` () =
    same
        (hex "52494646 4C000000 57415645 666D7420 28000000 FEFF 0200 80BB0000 00DC0500 0800 2000 1600 1800 00000000 01000000 00001000 800000AA00389B71 64617461 10000000 00000040 00000040 000000C0 000000C0")
        (fileOf (grantAt 48000 2 Integer24In32 Undithered) (copiedToTwo [| 0.5f; -0.5f |]))

/// <summary>
/// A mono float32 file is format tag 3 with the samples' own bits.
/// </summary>
[<Fact>]
let ``a mono float32 file is tag 3 with the samples' bits`` () =
    same
        (hex "52494646 30000000 57415645 666D7420 10000000 0300 0100 44AC0000 10B10200 0400 2000 64617461 0C000000 0000003F 000000BF 0000803F")
        (fileOf (grantAt 44100 1 FloatingPoint32 Undithered) threeSamples)

/// <summary>
/// A mono 32-bit integer file is extensible with 32 valid bits and the sub-format of integers: a half is 2^30 and one is clipped to 2^31 less one.
/// </summary>
[<Fact>]
let ``a mono 32-bit integer file has the codes of the integer encoding`` () =
    same
        (hex "52494646 44000000 57415645 666D7420 28000000 FEFF 0100 44AC0000 10B10200 0400 2000 1600 2000 00000000 01000000 00001000 800000AA00389B71 64617461 08000000 00000040 FFFFFF7F")
        (fileOf (grantAt 44100 1 Integer32 Undithered) [| 0.5f; 1.0f |])

/// <summary>
/// Every encoding and channel count is the generic header plus the data of the frame function, so the header fields, the block align and the byte rate follow from the width and the channels: the plain header of sixteen bytes for 16-bit integers and floating point, and the extensible header of forty bytes (valid bits, a mask of zero, the sub-format of integers) for the encodings above 16 bits.
/// </summary>
[<Fact>]
let ``every file is the header of its form around the frames`` () =
    let signal = Array.sub (hashSignal ()) 0 33

    let extensibleAt rate container valid channels data =
        let little count value = Array.init count (fun index -> byte ((value >>> (8 * index)) &&& 0xFF))
        let blockAlign = channels * container / 8
        let length = Array.length data

        Array.concat
            [ "RIFF"B
              little 4 (60 + length + length % 2)
              "WAVE"B
              "fmt "B
              little 4 40
              little 2 0xFFFE
              little 2 channels
              little 4 rate
              little 4 (rate * blockAlign)
              little 2 blockAlign
              little 2 container
              little 2 22
              little 2 valid
              little 4 0
              [| 1uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0x10uy; 0uy; 0x80uy; 0uy; 0uy; 0xAAuy; 0uy; 0x38uy; 0x9Buy; 0x71uy |]
              "data"B
              little 4 length
              data
              Array.zeroCreate (length % 2) ]

    for channels in [ 1; 2 ] do
        let source = if channels = 2 then copiedToTwo signal else signal

        for encoding in encodings do
            for rate in [ 8000; 44100; 192000 ] do
                let grant = grantAt rate channels encoding Undithered
                let data = packedFrames grant 0UL source
                let width = SampleEncoding.bytesPerSample encoding

                let expected =
                    match encoding with
                    | FloatingPoint32 -> plain 3 channels rate width data
                    | Integer16 -> plain 1 channels rate width data
                    | Integer24Packed -> extensibleAt rate 24 24 channels data
                    | Integer24In32 -> extensibleAt rate 32 24 channels data
                    | Integer32 -> extensibleAt rate 32 32 channels data

                same expected (fileOf grant source)

/// <summary>
/// A file of no samples is the header with a data chunk of size zero.
/// </summary>
[<Fact>]
let ``a file of no samples is the header alone`` () =
    same
        (hex "52494646 24000000 57415645 666D7420 10000000 0100 0200 44AC0000 10B10200 0400 1000 64617461 00000000")
        (fileOf (grantAt 44100 2 Integer16 Undithered) [||])

/// <summary>
/// What a file offers, by hand.
/// </summary>
[<Fact>]
let ``a file offers every rate up to the byte-rate limit, 16383 channels and every encoding`` () =
    same
        {
            RatesOffered = RatesUpTo 536870911
            NaturalRate = 22050
            ChannelsOffered = 16383
            NaturalChannels = 1
            EncodingsOffered = encodings
            NaturalEncoding = FloatingPoint32
        }
        (WavFile.destination 22050)

/// <summary>
/// A request for 16 bits at 44 100 Hz in stereo is granted by a file and written: the grant's dither is the default of 16 bits, and the file is the one the independent evaluation stores.
/// </summary>
/// <param name="channels">The channels asked.</param>
/// <param name="encoding">The encoding asked.</param>
/// <returns>The bytes of the stored signal as a file.</returns>
let private storedFile channels encoding =
    let request =
        {
            AskedRate = RateOf 44100
            AskedChannels = ChannelsOf channels
            AskedEncoding = EncodingOf encoding
            AskedDither = DitherAutomatic
            AskedAhead = AheadAutomatic
            SpecificationSeed = 0x1234UL
        }

    let signal = hashSignal ()
    let source = if channels = 2 then copiedToTwo signal else signal
    fileOf (Request.grant request (WavFile.destination 44100)) source

/// <summary>
/// Each file of the stored signal has the hash of the independent evaluation, which builds the header with its own struct packing and the data from its own quantising and noise.
/// </summary>
[<Fact>]
let ``each file of the stored signal has the hash of the independent evaluation`` () =
    for name, channels, encoding in
        [ "float32-mono", 1, FloatingPoint32
          "int16-triangular-mono", 1, Integer16
          "int24-mono", 1, Integer24Packed
          "int24-in-32-mono", 1, Integer24In32
          "int32-mono", 1, Integer32
          "int16-triangular-stereo", 2, Integer16
          "int24-stereo", 2, Integer24Packed ] do
        same (storedHash ("output-wav-" + name)) (hashOf (storedFile channels encoding))

/// <summary>
/// The file read back by the reader: float32 is the samples bit for bit, in one channel or in two.
/// </summary>
[<Fact>]
let ``a float32 file reads back bit for bit`` () =
    let samples =
        [| 0.0f; -0.0f; 1.0f; -1.0f; 1.5f; -3.25f; ofBits 1u; ofBits 0x80000001u; Single.MaxValue; Single.MinValue; scaled 1 -126; 0.1f |]

    for channels in [ 1; 2 ] do
        let source = if channels = 2 then copiedToTwo samples else samples

        match WavReader.read (ReadOnlyMemory(fileOf (grantAt 96000 channels FloatingPoint32 Undithered) source)) with
        | Ok recording ->
            same 96000 (Recording.sampleRate recording)
            same channels (Recording.channelCount recording)

            for channel in Recording.channels recording do
                same (Array.map BitConverter.SingleToInt32Bits samples) (Array.map BitConverter.SingleToInt32Bits channel)
        | Error error -> failwithf "the reader refused the file with %A" error

/// <summary>
/// The file read back by the reader: an integer file gives the exact integer divided by the scale, every code at the ends and near zero.
/// </summary>
[<Fact>]
let ``an integer file reads back the exact integers`` () =
    for encoding, scale, codes in
        [ Integer16, 32768.0f, [ -32768; -32767; -1; 0; 1; 32766; 32767 ]
          Integer24Packed, 8388608.0f, [ -8388608; -8388607; -1; 0; 1; 8388606; 8388607 ]
          Integer24In32, 8388608.0f, [ -8388608; -8388607; -1; 0; 1; 8388606; 8388607 ]
          Integer32, 16777216.0f, [ -8388608; -1; 0; 1; 8388607 ] ] do
        let samples = codes |> List.map (fun code -> float32 code / scale) |> Array.ofList

        for channels in [ 1; 2 ] do
            let source = if channels = 2 then copiedToTwo samples else samples

            match WavReader.read (ReadOnlyMemory(fileOf (grantAt 44100 channels encoding Undithered) source)) with
            | Ok recording ->
                for channel in Recording.channels recording do
                    same (Array.map BitConverter.SingleToInt32Bits samples) (Array.map BitConverter.SingleToInt32Bits channel)
            | Error error -> failwithf "the reader refused the file with %A" error

/// <summary>
/// A dithered 16-bit file read back is each channel's codes, computed from the tested offsets, divided by 32 768.
/// </summary>
[<Fact>]
let ``a dithered file reads back the dithered codes`` () =
    let samples = Array.init 50 (fun index -> scaled (index * 311 % 2001 - 1000) -13)
    let grant = grantAt 44100 2 Integer16 (TriangularFrom 77UL)

    match WavReader.read (ReadOnlyMemory(fileOf grant (copiedToTwo samples))) with
    | Ok recording ->
        Recording.channels recording
        |> Array.iteri (fun channel read ->
            let key = Dither.channelKey 77UL channel

            let expected =
                samples
                |> Array.mapi (fun index sample ->
                    float32 (Packing.quantise 32768.0 (Dither.offsetAt (Triangular key) (uint64 index * 1UL<Fonia.Primitives.sample>)) sample) / 32768.0f)

            same expected read)
    | Error error -> failwithf "the reader refused the file with %A" error

/// <summary>
/// The recording writer and the file function agree: the same samples, rate and format give the same bytes, in one channel and in two identical channels, for the three formats the writer has.
/// </summary>
[<Fact>]
let ``the recording writer and the file function give the same bytes`` () =
    let samples = Array.sub (hashSignal ()) 9 500

    for format, encoding in [ Float32, FloatingPoint32; Pcm16, Integer16; Pcm24, Integer24Packed ] do
        for channels in [ 1; 2 ] do
            let recordingChannels = Array.create channels samples
            let source = if channels = 2 then copiedToTwo samples else samples

            match Recording.create 44100 recordingChannels |> Result.map (fun recording -> WavWriter.write recording format) with
            | Ok(Ok written) -> same (written.ToArray()) (fileOf (grantAt 44100 channels encoding Undithered) source)
            | other -> failwithf "the recording writer gave %A" other

/// <summary>
/// A stream written as blocks of any lengths is the file of the whole stream, dithered, in one channel and in two: the dither is counted from the stream's first frame.
/// </summary>
[<Fact>]
let ``any cut of the stream into blocks gives the same file`` () =
    let signal = hashSignal ()

    for channels in [ 1; 2 ] do
        let grant = grantAt 44100 channels Integer16 (TriangularFrom 0x1234UL)
        let source = if channels = 2 then copiedToTwo signal else signal
        let whole = fileOf grant source

        let ofBlocks lengths =
            let pieces =
                lengths
                |> List.scan (fun at length -> at + length) 0
                |> List.pairwise
                |> List.map (fun (from, until) -> ReadOnlyMemory(source, channels * from, channels * (until - from)))

            match WavFile.ofBlocks grant pieces with
            | Ok bytes -> bytes.ToArray()
            | Error error -> failwithf "refused with %A" error

        for split in [ 0; 1; 2; 9; 10; 64; 4104; 4105 ] do
            same whole (ofBlocks [ split; 4105 - split ])

        same whole (ofBlocks [ 1; 1; 1; 1; 4000; 3; 97; 1 ])
        same whole (ofBlocks [ 0; 4105; 0 ])
        same whole (ofBlocks (List.replicate 4105 1))

/// <summary>
/// A rate whose byte rate does not fit the 32-bit field is refused with the byte rate, and the largest one that fits is written.
/// </summary>
[<Fact>]
let ``a byte rate beyond 32 bits is refused with its value`` () =
    match WavFile.ofSamples (grantAt 536870912 2 Integer32 Undithered) ReadOnlyMemory.Empty with
    | Error(NotFramed(ByteRateTooLarge 4294967296L)) -> ()
    | other -> failwithf "expected the byte rate to be refused but got %A" other

    match WavFile.ofSamples (grantAt 536870911 2 Integer32 Undithered) ReadOnlyMemory.Empty with
    | Ok bytes -> same 68 bytes.Length
    | Error error -> failwithf "refused with %A" error

/// <summary>
/// A dither granted on float32 is the packing's typed refusal, whatever the rest.
/// </summary>
[<Fact>]
let ``a dither on float32 is a typed refusal`` () =
    match WavFile.ofSamples (grantAt 44100 1 FloatingPoint32 (TriangularFrom 1UL)) (ReadOnlyMemory [| 0.5f |]) with
    | Error(NotPacked(DitherNotApplicable FloatingPoint32)) -> ()
    | other -> failwithf "expected the refusal of a dither on float32 but got %A" other

    match WavFile.ofBlocks (grantAt 44100 2 FloatingPoint32 (TriangularFrom 1UL)) [] with
    | Error(NotPacked(DitherNotApplicable FloatingPoint32)) -> ()
    | other -> failwithf "expected the refusal even with no blocks but got %A" other

/// <summary>
/// A file this function wrote and then damaged, one byte of its header at a time, or cut short, is never an exception: the reader gives a recording or a typed error, and a cut file is always an error.
/// </summary>
[<Fact>]
let ``a damaged file is read without a throw and a truncated one is refused`` () =
    let file = fileOf (grantAt 44100 2 Integer24In32 Undithered) (copiedToTwo [| 0.5f; -0.5f; 0.25f |])

    for offset in 0..43 do
        for change in [ (fun _ -> 0uy); (fun _ -> 0xFFuy); (fun value -> value ^^^ 1uy); (fun value -> value ^^^ 0x80uy) ] do
            let damaged = Array.copy file
            damaged[offset] <- change file[offset]
            WavReader.read (ReadOnlyMemory damaged) |> ignore

    for length in 0 .. file.Length - 1 do
        match WavReader.read (ReadOnlyMemory(file[.. length - 1])) with
        | Error _ -> ()
        | Ok _ -> failwithf "a file cut to %d bytes was accepted" length

/// <summary>
/// One field of the header changed at a time is a typed error where the reader's rules name one: the block align, the byte-rate-independent bits, the format tag and the channel count.
/// </summary>
[<Fact>]
let ``a changed block align, bit count, tag or channel count is a typed error`` () =
    let file = fileOf (grantAt 44100 2 Integer16 Undithered) (copiedToTwo [| 0.5f; -0.5f; 0.25f |])

    let withByte offset value =
        let damaged = Array.copy file
        damaged[offset] <- value
        WavReader.read (ReadOnlyMemory damaged)

    match withByte 32 2uy with
    | Error(BlockAlignDiffers(2us, 4)) -> ()
    | other -> failwithf "expected a block align fault but got %A" (other |> Result.map ignore)

    match withByte 34 24uy with
    | Error(BlockAlignDiffers(4us, 6)) -> ()
    | other -> failwithf "expected a block align fault but got %A" (other |> Result.map ignore)

    match withByte 20 7uy with
    | Error(UnsupportedEncoding(7us, 16us)) -> ()
    | other -> failwithf "expected an unsupported encoding but got %A" (other |> Result.map ignore)

    match withByte 22 3uy with
    | Error(UnsupportedChannelCount 3us) -> ()
    | other -> failwithf "expected an unsupported channel count but got %A" (other |> Result.map ignore)

/// <summary>
/// The file writer counts frames by the granted channels: eight frames of sixteen bits are the same file whole or in three blocks, with eight times the channels times two data bytes and a RIFF size of thirty-six more.
/// </summary>
[<Fact>]
let ``the wav file writer counts frames by the granted channels`` () =
    for channels in [ 1; 2 ] do
        let signal = Array.init (8 * channels) (fun index -> scaled (index * 977 % 4001 - 2000) -14)
        let grant = grantAt 44100 channels Integer16 Undithered
        let whole = fileOf grant signal

        let pieces =
            [
                ReadOnlyMemory(signal, 0, 2 * channels)
                ReadOnlyMemory(signal, 2 * channels, 3 * channels)
                ReadOnlyMemory(signal, 5 * channels, 3 * channels)
            ]

        match WavFile.ofBlocks grant pieces with
        | Ok bytes -> same whole (bytes.ToArray())
        | Error error -> failwithf "refused with %A" error

        same (8 * channels * 2) (BitConverter.ToInt32(whole, 40))
        same (36 + 8 * channels * 2) (BitConverter.ToInt32(whole, 4))

/// <summary>
/// A file of one channel more than the block align holds is refused as an unsupported channel count of the granted channels.
/// </summary>
[<Fact>]
let ``a file of more channels than the block align holds is refused as an unsupported channel count`` () =
    for channels, encoding in [ 16384, FloatingPoint32; 21846, Integer24Packed; 32768, Integer16 ] do
        let grant = grantAt 44100 channels encoding Undithered
        let source = Array.create (channels * 2) 0.5f

        match WavFile.ofSamples grant (ReadOnlyMemory source) with
        | Error(NotFramed(ChannelCountUnsupported refused)) -> same channels refused
        | other -> failwithf "expected an unsupported channel count but got %A" other

/// <summary>
/// A grant of no channel is refused as a file in each form that takes a grant, with the typed refusal and no division by zero: the format function's for the streams, the framing's for the header.
/// </summary>
[<Fact>]
let ``a file of no channel is a typed refusal in every form`` () =
    let grant = grantAt 44100 0 FloatingPoint32 Undithered

    for samples in [ [||]; [| 0.5f; 0.25f |] ] do
        match WavFile.ofSamples grant (ReadOnlyMemory samples) with
        | Error(NotPacked(ChannelsNotPositive refused)) -> same 0 refused
        | other -> failwithf "expected the channel count refused but got %A" other

    match WavFile.ofBlocks grant [ ReadOnlyMemory [| 0.5f |]; ReadOnlyMemory [||] ] with
    | Error(NotPacked(ChannelsNotPositive refused)) -> same 0 refused
    | other -> failwithf "expected the channel count refused but got %A" other

    match WavFile.ofBlocks grant [] with
    | Error(NotPacked(ChannelsNotPositive refused)) -> same 0 refused
    | other -> failwithf "expected the channel count refused but got %A" other

    match WavWriter.frame NoStatedPlaces FloatingPoint32 0 44100 0L (fun _ -> ()) with
    | Error(ChannelCountUnsupported refused) -> same 0 refused
    | other -> failwithf "expected the channel count unsupported but got %A" (other |> Result.map fst)
