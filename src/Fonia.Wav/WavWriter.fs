namespace Fonia.Wav

open System
open Fonia.Primitives
open Fonia.Output

/// <summary>
/// How the samples of a file the writer makes are stored.
/// </summary>
/// <remarks>
/// Float32 is IEEE 754 binary32 (format tag 3), Pcm16 and Pcm24 are signed integers (format tag 1). Every format is one
/// the reader reads back.
/// </remarks>
type WavFormat =
    | Float32
    | Pcm16
    | Pcm24

/// <summary>
/// Why a recording cannot be written as a file the reader accepts.
/// </summary>
type WavWriteError =
    | ChannelCountUnsupported of channels: int
    | ByteRateTooLarge of bytesPerSecond: int64
    | FileTooLarge of bytes: int64
    | DataNotPacked of PackRefusal
    | PlacesRefused of MaskFault
    | PlacesCountDiffers of places: int * channels: int

module WavWriter =

    /// <summary>
    /// How a sample is held in the file: the container's bits, the bits of precision and the format tag.
    /// </summary>
    type private Container =
        {
            /// The bits of the container of one sample.
            ContainerBits: int
            /// The bits of precision of one sample, the most significant bits of the container.
            PrecisionBits: int
            /// The format tag of the plain form, and of the sub-format of the extensible form.
            SampleTag: int64
        }

    /// <summary>
    /// The bytes of a whole number, least significant first.
    /// </summary>
    /// <param name="width">The number of bytes.</param>
    /// <param name="value">The number; only its low bits are kept, so a negative number gives its two's complement.</param>
    /// <returns>The bytes.</returns>
    let private littleEndian width value =
        Array.init width (fun index -> byte ((value >>> (8 * index)) &&& 0xFFL))

    /// <summary>
    /// The ASCII bytes of a chunk name.
    /// </summary>
    /// <param name="name">The four characters.</param>
    /// <returns>One byte per character.</returns>
    let private nameBytes name =
        name |> Seq.map byte |> Seq.toArray

    /// <summary>
    /// The container of an encoding.
    /// </summary>
    /// <param name="encoding">The encoding of the samples.</param>
    /// <returns>The container's bits, the bits of precision and the format tag.</returns>
    /// <remarks>
    /// A 24-bit sample in a 32-bit container has 24 bits of precision, left-aligned (white paper on multiple channel audio data, section on valid bits, in wav-extensible-sources.md section 6); every other encoding fills its container.
    /// </remarks>
    let private containerOf encoding =
        match encoding with
        | FloatingPoint32 -> { ContainerBits = 32; PrecisionBits = 32; SampleTag = 3L }
        | Integer16 -> { ContainerBits = 16; PrecisionBits = 16; SampleTag = 1L }
        | Integer24Packed -> { ContainerBits = 24; PrecisionBits = 24; SampleTag = 1L }
        | Integer24In32 -> { ContainerBits = 32; PrecisionBits = 24; SampleTag = 1L }
        | Integer32 -> { ContainerBits = 32; PrecisionBits = 32; SampleTag = 1L }

    /// <summary>
    /// Whether the plain form of the format chunk describes an encoding.
    /// </summary>
    /// <param name="encoding">The encoding of the samples.</param>
    /// <returns>True for 16-bit integers and floating point, false for the encodings above 16 bits.</returns>
    /// <remarks>
    /// The plain structure is sufficient for sample sizes of 8 or 16 bits and describes mono or stereo of 32-bit floating point, and is not sufficient for a sample precision above 16 bits (Microsoft pages on extensible wave format descriptors and on the plain structure, wav-extensible-sources.md section 8): 24 bits packed, 24 bits in 32 and 32-bit integers are written in the extensible form at every channel count. The reader still reads the plain form of those.
    /// </remarks>
    let private plainDescribes encoding =
        match encoding with
        | FloatingPoint32
        | Integer16 -> true
        | Integer24Packed
        | Integer24In32
        | Integer32 -> false

    /// <summary>
    /// The sixteen bytes of the sub-format identifier of a format tag.
    /// </summary>
    /// <param name="tag">The format tag.</param>
    /// <returns>The bytes of the identifier.</returns>
    /// <remarks>
    /// The identifier is the GUID whose first field is the tag, then 0x0000, 0x0010 and the eight bytes 80 00 00 AA 00 38 9B 71 (the rule DEFINE_WAVEFORMATEX_GUID of the Microsoft page on converting between format tags and sub-format GUIDs); the first three fields are stored little-endian and the last eight bytes as written (the Microsoft GUID packet representation). The identifier of IEEE float samples follows from that rule and was cross-checked against a copy of ksmedia.h and a university summary; it was not read as a printed string on a Microsoft page.
    /// </remarks>
    let private subFormat tag =
        Array.concat
            [ littleEndian 4 tag
              littleEndian 2 0x0000L
              littleEndian 2 0x0010L
              [| 0x80uy; 0x00uy; 0x00uy; 0xAAuy; 0x00uy; 0x38uy; 0x9Buy; 0x71uy |] ]

    /// <summary>
    /// The body of the format chunk of one or two channels: the plain form of sixteen bytes.
    /// </summary>
    /// <param name="container">How a sample is held.</param>
    /// <param name="channels">The number of channels.</param>
    /// <param name="rate">The number of frames per second.</param>
    /// <param name="blockAlign">The bytes of one frame.</param>
    /// <returns>The sixteen bytes.</returns>
    let private plainBody container channels rate blockAlign =
        Array.concat
            [ littleEndian 2 container.SampleTag
              littleEndian 2 (int64 channels)
              littleEndian 4 (int64 rate)
              littleEndian 4 (int64 rate * blockAlign)
              littleEndian 2 blockAlign
              littleEndian 2 (int64 container.ContainerBits) ]

    /// <summary>
    /// The body of the format chunk of the extensible form: forty bytes.
    /// </summary>
    /// <param name="container">How a sample is held.</param>
    /// <param name="channels">The number of channels.</param>
    /// <param name="rate">The number of frames per second.</param>
    /// <param name="blockAlign">The bytes of one frame.</param>
    /// <param name="mask">The channel mask, zero when the channels have no stated places.</param>
    /// <returns>The forty bytes.</returns>
    /// <remarks>
    /// The eighteen bytes of the base structure with the tag 0xFFFE and a cbSize of 22 (the sum of the two-byte union, the four-byte mask and the sixteen-byte sub-format), then the valid bits, the mask and the sub-format (Microsoft pages on WAVEFORMATEX and WAVEFORMATEXTENSIBLE, wav-extensible-sources.md sections 2 and 3). The byte rate is the block align times the rate on the container's size, not on the valid bits.
    /// </remarks>
    let private extensibleBody container channels rate blockAlign mask =
        Array.concat
            [ littleEndian 2 0xFFFEL
              littleEndian 2 (int64 channels)
              littleEndian 4 (int64 rate)
              littleEndian 4 (int64 rate * blockAlign)
              littleEndian 2 blockAlign
              littleEndian 2 (int64 container.ContainerBits)
              littleEndian 2 22L
              littleEndian 2 (int64 container.PrecisionBits)
              littleEndian 4 (int64 mask)
              subFormat container.SampleTag ]

    /// <summary>
    /// The bytes of the file before the samples: the RIFF header, the format chunk and the header of the data chunk.
    /// </summary>
    /// <param name="formatBody">The body of the format chunk.</param>
    /// <param name="dataBytes">The number of bytes of samples, without the pad byte.</param>
    /// <returns>The bytes of the header.</returns>
    let private header formatBody dataBytes =
        let headerLength = int64 (12 + 8 + Array.length formatBody + 8)
        let padBytes = dataBytes % 2L

        Array.concat
            [
                nameBytes "RIFF"
                littleEndian 4 (headerLength - 8L + dataBytes + padBytes)
                nameBytes "WAVE"
                nameBytes "fmt "
                littleEndian 4 (int64 (Array.length formatBody))
                formatBody
                nameBytes "data"
                littleEndian 4 dataBytes
            ]

    /// <summary>
    /// The body of the format chunk for some channels, in the plain form when the channels are one or two, no places are stated and the plain form describes the encoding, and in the extensible form otherwise.
    /// </summary>
    /// <param name="places">What each channel is.</param>
    /// <param name="encoding">The encoding of the samples.</param>
    /// <param name="container">How a sample is held.</param>
    /// <param name="channelCount">The number of channels.</param>
    /// <param name="rate">The number of frames per second.</param>
    /// <returns>The body, or why the places have none.</returns>
    let private formatBodyOf places encoding container channelCount rate =
        let blockAlign = int64 channelCount * int64 container.ContainerBits / 8L

        match places, channelCount with
        | NoStatedPlaces, count when count <= 2 && plainDescribes encoding -> Ok(plainBody container channelCount rate blockAlign)
        | NoStatedPlaces, _ -> Ok(extensibleBody container channelCount rate blockAlign 0u)
        | StatedPlaces positions, count when List.length positions <> count -> Error(PlacesCountDiffers(List.length positions, count))
        | StatedPlaces positions, _ ->
            ChannelMask.ofPositions positions
            |> Result.mapError PlacesRefused
            |> Result.map (extensibleBody container channelCount rate blockAlign)

    /// <summary>
    /// Frames a stream as the bytes of a WAV file, leaving the data to the fill.
    /// </summary>
    /// <param name="places">What each channel is.</param>
    /// <param name="encoding">The encoding of the samples.</param>
    /// <param name="channelCount">The number of channels.</param>
    /// <param name="rate">The number of frames per second.</param>
    /// <param name="frames">The number of frames.</param>
    /// <param name="fill">The function that writes the data bytes from index zero.</param>
    /// <returns>The bytes of the whole file and what the fill gave, or why the file cannot be written.</returns>
    /// <remarks>
    /// The file is one array of the whole size, zero filled, with the header copied in and the data passed to the fill; an odd data length keeps its zero pad byte. One or two channels with no stated places of 16-bit integers or floating point give the plain format chunk of sixteen bytes, as before (44 bytes of header); every other case gives the extensible form (68 bytes of header), because the plain form cannot name a place, is not defined for more than two channels (Microsoft, WAVEFORMATEX page) and is not sufficient above 16 bits of precision (24 bits packed, 24 in 32, 32-bit integers). A mask of zero is what channels with no stated places have. No fact chunk is written in either form: the plain float file has none today, and Microsoft's own example of an extensible file has none; where the sources are thin on it, the choice is to write none and to let the reader accept one. The largest number of channels is what the 16-bit block align holds, 65535 bytes of a frame: 16383 channels of 32-bit samples, 21845 of 24-bit packed, 32767 of 16-bit.
    /// </remarks>
    let frame places encoding channelCount rate frames fill =
        let width = SampleEncoding.bytesPerSample encoding
        let container = containerOf encoding
        let dataBytes = frames * int64 channelCount * int64 width
        let byteRate = int64 rate * int64 channelCount * int64 width

        match channelCount with
        | count when count < 1 -> Error(ChannelCountUnsupported count)
        | count when int64 count * int64 container.ContainerBits / 8L > 0xFFFFL -> Error(ChannelCountUnsupported count)
        | _ ->
            formatBodyOf places encoding container channelCount rate
            |> Result.bind (fun formatBody ->
                let headerBytes = header formatBody dataBytes
                let headerLength = int64 (Array.length headerBytes)
                let fileBytes = headerLength + dataBytes + dataBytes % 2L

                match fileBytes with
                | _ when byteRate > 0xFFFFFFFFL -> Error(ByteRateTooLarge byteRate)
                | _ when fileBytes - 8L > 0xFFFFFFFFL || fileBytes > int64 Array.MaxLength -> Error(FileTooLarge fileBytes)
                | _ ->
                    let bytes = Array.zeroCreate (int fileBytes)
                    headerBytes.CopyTo(bytes, 0)
                    let data = Memory<byte>(bytes, int headerLength, int dataBytes)
                    let outcome = fill data
                    Ok(ReadOnlyMemory bytes, outcome))

    /// <summary>
    /// Writes a recording as the bytes of a WAV file.
    /// </summary>
    /// <param name="places">What each channel is.</param>
    /// <param name="recording">The recording to write.</param>
    /// <param name="format">How the samples are stored.</param>
    /// <returns>The bytes of the whole file, or why the recording cannot be written as a file the reader accepts.</returns>
    /// <remarks>
    /// Pure: it returns bytes and touches no file. The file is a RIFF header, a format chunk of sixteen bytes (forty in the extensible form, which Pcm24 always has) and one
    /// data chunk, nothing else; samples are interleaved by channel, channel zero first, little-endian; an odd data
    /// length is followed by one zero pad byte that the data chunk's size does not count. Float32 writes every sample's
    /// bits unchanged, so what the reader reads back is the recording bit for bit. Pcm16 and Pcm24 multiply a sample
    /// by 2 to the power 15 or 23 in double precision (exact), clip the product to the integer range, from minus that
    /// power to that power minus one, and round to the nearest whole number, a value exactly between two whole numbers
    /// going to the even one; there is no dither, and a sample of one or more is stored as the largest integer. What the
    /// reader reads back is the integer divided by that power, so it differs from the sample by at most half a step
    /// (2 to the power -16 or -24) inside the range, the sign of a zero is lost, and a sample outside the range comes
    /// back as the end of the range. Refused: more channels than the block align holds, a byte rate that
    /// does not fit the 32-bit field, and a file whose size does not fit a RIFF size field or an array. More than two channels, or stated places, are written in the extensible form: see frame, which also gives the largest channel count; stated places in an order other than the order of the mask's bits are refused, never reordered. A refusal of the
    /// packing, which an exact target cannot give, is a typed error too.
    /// </remarks>
    let writePlaced places recording format =
        let channels = Recording.channels recording
        let channelCount = Recording.channelCount recording
        let frames = Recording.frameCount recording
        let rate = Recording.sampleRate recording

        let encoding =
            match format with
            | Float32 -> FloatingPoint32
            | Pcm16 -> Integer16
            | Pcm24 -> Integer24Packed

        let width = SampleEncoding.bytesPerSample encoding
        let stride = channelCount * width

        /// <summary>
        /// Packs one channel of the recording into its place in every frame of the data.
        /// </summary>
        /// <param name="data">The data bytes of the file.</param>
        /// <param name="channel">The index of the channel.</param>
        /// <returns>The refusal of the packing, which an exact target cannot give.</returns>
        let packChannel (data: Memory<byte>) channel =
            match Array.length channels[channel] with
            | 0 -> Ok()
            | _ ->
                Packing.packStrided encoding NoDither 0UL<sample> stride (ReadOnlySpan(channels[channel])) (data.Span.Slice(channel * width))

        frame places encoding channelCount rate (int64 frames) (fun data ->
            [ 0 .. channelCount - 1 ]
            |> List.fold (fun outcome channel -> outcome |> Result.bind (fun () -> packChannel data channel)) (Ok()))
        |> Result.bind (fun (bytes, outcome) -> outcome |> Result.map (fun () -> bytes) |> Result.mapError DataNotPacked)

    /// <summary>
    /// Writes a recording as the bytes of a WAV file whose channels have no stated places.
    /// </summary>
    /// <param name="recording">The recording to write.</param>
    /// <param name="format">How the samples are stored.</param>
    /// <returns>The bytes of the whole file, or why the recording cannot be written as a file the reader accepts.</returns>
    let write recording format = writePlaced NoStatedPlaces recording format
