namespace Fonia.Wav

open System
open System.Buffers.Binary

/// <summary>
/// Why the bytes are not a WAV file this reader accepts.
/// </summary>
/// <remarks>
/// Identifiers are the four bytes of a chunk's name read as a little-endian 32-bit number.
/// </remarks>
type WavError =
    | HeaderTruncated of found: int
    | NotRiff of found: uint32
    | NotWave of found: uint32
    | RiffSizeInvalid of declared: uint32 * available: int
    | ChunkBeyondRiff of chunkId: uint32 * declared: uint32 * available: int
    | FormatChunkMissing
    | DataChunkMissing
    | FormatChunkTooShort of size: int
    | UnsupportedEncoding of formatTag: uint16 * bitsPerSample: uint16
    | UnsupportedChannelCount of channels: uint16
    | SampleRateZero
    | SampleRateTooLarge of sampleRate: uint32
    | BlockAlignDiffers of declared: uint16 * expected: int
    | DataNotWholeFrames of dataBytes: int * frameBytes: int
    | NotARecording of RecordingError
    | ExtensibleChunkTooShort of size: int
    | ExtensionSizeInvalid of declared: uint16 * available: int
    | UnsupportedSubFormat of subFormat: Guid
    | ValidBitsZero
    | ValidBitsAboveContainer of valid: uint16 * container: uint16
    | ChannelMaskRefused of MaskFault
    | ChannelMaskCountDiffers of bits: int * channels: int
    | ByteRateDiffers of declared: uint32 * expected: int64

/// <summary>
/// How the samples of a WAV file are stored.
/// </summary>
type StoredEncoding =
    | Integer16Pcm
    | Integer24Pcm
    | Integer32Pcm
    | Float32Ieee

/// <summary>
/// What a WAV file holds: the recording, what each channel is, and how the samples were stored.
/// </summary>
type WavContents =
    {
        /// The sample rate and the samples of every channel.
        ContentsRecording: Recording
        /// What each channel is, from the channel mask of an extensible file; not stated in a plain one.
        ContentsPlaces: ChannelPlaces
        /// How the samples were stored.
        ContentsEncoding: StoredEncoding
        /// The bits of precision of a sample: the container's bits in a plain file.
        ContentsValidBits: int
    }

module WavReader =

    [<Literal>]
    let private RiffIdentifier = 0x46464952u

    [<Literal>]
    let private WaveIdentifier = 0x45564157u

    [<Literal>]
    let private FormatIdentifier = 0x20746D66u

    [<Literal>]
    let private DataIdentifier = 0x61746164u

    /// <summary>
    /// A run of bytes.
    /// </summary>
    type private Octets =
        {
            /// The bytes.
            Content: ReadOnlyMemory<byte>
        }

    /// <summary>
    /// The format of the samples of a WAV file.
    /// </summary>
    type private SampleFormat =
        {
            /// The encoding of one sample.
            FormatEncoding: StoredEncoding
            /// The number of channels: one or two in the plain form, any positive number in the extensible form.
            FormatChannels: uint16
            /// The number of frames per second, positive.
            FormatRate: uint32
            /// The number of bytes in one frame.
            FormatBlockAlign: uint16
            /// What each channel is.
            FormatPlaces: ChannelPlaces
            /// The bits of precision of a sample.
            FormatValidBits: int
        }

    /// <summary>
    /// A walk over the chunks of the RIFF body: the area, the next header to read and the two chunks wanted.
    /// </summary>
    type private Walker =
        {
            /// The bytes the chunks lie in.
            Arena: Octets
            /// The offset of the next chunk header.
            At: int
            /// The first format chunk found, if any.
            Format: Octets option
            /// The first data chunk found, if any.
            Data: Octets option
        }

    /// <summary>
    /// The unsigned 16-bit number at an offset of the bytes.
    /// </summary>
    /// <param name="offset">The offset of the first byte of the number.</param>
    /// <param name="bytes">The bytes holding the number.</param>
    /// <returns>The number.</returns>
    let private uint16At offset bytes =
        BinaryPrimitives.ReadUInt16LittleEndian(bytes.Content.Span.Slice offset)

    /// <summary>
    /// The unsigned 32-bit number at an offset of the bytes.
    /// </summary>
    /// <param name="offset">The offset of the first byte of the number.</param>
    /// <param name="bytes">The bytes holding the number.</param>
    /// <returns>The number.</returns>
    let private uint32At offset bytes =
        BinaryPrimitives.ReadUInt32LittleEndian(bytes.Content.Span.Slice offset)

    /// <summary>
    /// Checks that the bytes hold the twelve bytes of a RIFF header.
    /// </summary>
    /// <param name="bytes">The whole file.</param>
    /// <returns>The bytes, or the number of bytes found.</returns>
    let private headerPresent bytes =
        match bytes.Content.Length with
        | length when length < 12 -> Error(HeaderTruncated length)
        | _ -> Ok bytes

    /// <summary>
    /// Checks the identifiers of the RIFF header and the size it declares, and gives the bytes the chunks lie in.
    /// </summary>
    /// <param name="bytes">The whole file, at least twelve bytes long.</param>
    /// <returns>The chunk area, or the first reason the header is not accepted.</returns>
    let private headerAccepted bytes =
        let length = bytes.Content.Length

        match uint32At 0 bytes, uint32At 8 bytes, uint32At 4 bytes with
        | found, _, _ when found <> RiffIdentifier -> Error(NotRiff found)
        | _, found, _ when found <> WaveIdentifier -> Error(NotWave found)
        | _, _, declared when declared < 4u || int64 declared + 8L > int64 length ->
            Error(RiffSizeInvalid(declared, length - 8))
        | _, _, declared -> Ok { Content = bytes.Content.Slice(12, int declared - 4) }

    /// <summary>
    /// Checks the RIFF header and gives the bytes the chunks lie in.
    /// </summary>
    /// <param name="bytes">The whole file.</param>
    /// <returns>The chunk area, or the first reason the header is not accepted.</returns>
    let private readHeader bytes =
        headerPresent bytes |> Result.bind headerAccepted

    /// <summary>
    /// Walks the chunks until the first format chunk and the first data chunk are found or no whole header remains.
    /// </summary>
    /// <param name="walker">The chunk area and what the walk has found.</param>
    /// <returns>The walker with what it found, or the first chunk that runs past the area.</returns>
    [<TailCall>]
    let rec private collectChunks walker =
        let remaining = walker.Arena.Content.Length - walker.At - 8

        match walker.Format, walker.Data with
        | Some _, Some _ -> Ok walker
        | _ when remaining < 0 -> Ok walker
        | _ ->
            let chunkId = uint32At walker.At walker.Arena
            let chunkSize = uint32At (walker.At + 4) walker.Arena

            if int64 chunkSize > int64 remaining then
                Error(ChunkBeyondRiff(chunkId, chunkSize, remaining))
            else
                let body = { Content = walker.Arena.Content.Slice(walker.At + 8, int chunkSize) }
                let advanced = { walker with At = walker.At + 8 + int chunkSize + int chunkSize % 2 }

                match chunkId with
                | FormatIdentifier when walker.Format.IsNone -> collectChunks { advanced with Format = Some body }
                | DataIdentifier when walker.Data.IsNone -> collectChunks { advanced with Data = Some body }
                | _ -> collectChunks advanced

    /// <summary>
    /// Names the encodings this reader supports.
    /// </summary>
    /// <param name="tag">The format tag and the bits per sample of the format chunk.</param>
    /// <returns>The encoding when the pair is supported.</returns>
    let private (|SupportedEncoding|_|) tag =
        match tag with
        | 1us, 16us -> Some Integer16Pcm
        | 1us, 24us -> Some Integer24Pcm
        | 1us, 32us -> Some Integer32Pcm
        | 3us, 32us -> Some Float32Ieee
        | _, _ -> None

    /// <summary>
    /// Names the channel counts this reader supports.
    /// </summary>
    /// <param name="channels">The channel count of the format chunk.</param>
    /// <returns>True for mono and stereo.</returns>
    let private (|SupportedChannels|_|) channels =
        match channels with
        | 1us
        | 2us -> true
        | _ -> false

    /// <summary>
    /// Checks the sample rate of a format chunk.
    /// </summary>
    /// <param name="rate">The declared frames per second.</param>
    /// <returns>The rate, or why it cannot be used.</returns>
    let private rateAccepted rate =
        match rate with
        | 0u -> Error SampleRateZero
        | found when found > uint32 Int32.MaxValue -> Error(SampleRateTooLarge found)
        | _ -> Ok rate

    /// <summary>
    /// Checks the block align of a format chunk against the channels and the bits.
    /// </summary>
    /// <param name="channels">The channel count.</param>
    /// <param name="bits">The bits per sample.</param>
    /// <param name="blockAlign">The declared bytes per frame.</param>
    /// <returns>The block align, or the number of bytes the other fields imply.</returns>
    let private blockAlignAccepted channels bits blockAlign =
        match int (int64 channels * int64 bits / 8L) with
        | expected when int blockAlign <> expected -> Error(BlockAlignDiffers(blockAlign, expected))
        | _ -> Ok blockAlign

    /// <summary>
    /// Checks the fields of a plain format chunk, one decision after another: encoding, channels, rate, block align.
    /// </summary>
    /// <param name="body">The bytes of the format chunk's body, at least sixteen.</param>
    /// <returns>The format, or the first reason it is not supported.</returns>
    let private plainFormatFrom body =
        let tag = uint16At 0 body
        let channels = uint16At 2 body
        let bits = uint16At 14 body

        let encoding =
            match tag, bits with
            | SupportedEncoding held -> Ok held
            | _ -> Error(UnsupportedEncoding(tag, bits))

        let supportedChannels =
            match channels with
            | SupportedChannels -> Ok channels
            | _ -> Error(UnsupportedChannelCount channels)

        encoding
        |> Result.bind (fun held ->
            supportedChannels
            |> Result.bind (fun _ -> rateAccepted (uint32At 4 body))
            |> Result.bind (fun rate ->
                blockAlignAccepted channels bits (uint16At 12 body)
                |> Result.map (fun blockAlign ->
                    {
                        FormatEncoding = held
                        FormatChannels = channels
                        FormatRate = rate
                        FormatBlockAlign = blockAlign
                        FormatPlaces = NoStatedPlaces
                        FormatValidBits = int bits
                    })))

    /// <summary>
    /// Checks that the extension of an extensible format chunk is at least the 22 bytes the structure needs and lies within the chunk.
    /// </summary>
    /// <param name="body">The bytes of the format chunk's body, at least forty.</param>
    /// <returns>Nothing, or the declared size and the bytes the chunk holds after the eighteen of the base structure.</returns>
    let private extensionAccepted body =
        match uint16At 16 body with
        | declared when declared < 22us || 18 + int declared > body.Content.Length -> Error(ExtensionSizeInvalid(declared, body.Content.Length - 18))
        | _ -> Ok()

    /// <summary>
    /// The format tag an extensible chunk's sub-format identifier stands for.
    /// </summary>
    /// <param name="body">The bytes of the format chunk's body, at least forty.</param>
    /// <returns>The tag, 1 for integer samples or 3 for IEEE float, or the identifier when it is not one of those two with every other bit as the rule fixes them.</returns>
    /// <remarks>
    /// The rule is DEFINE_WAVEFORMATEX_GUID: the first field is the tag as a 32-bit number, then 0x0000, 0x0010 and the bytes 80 00 00 AA 00 38 9B 71.
    /// </remarks>
    let private subFormatTagOf body =
        let identifier = body.Content.Span.Slice(24, 16)
        let fixedTail = [| 0x00uy; 0x00uy; 0x00uy; 0x00uy; 0x10uy; 0x00uy; 0x80uy; 0x00uy; 0x00uy; 0xAAuy; 0x00uy; 0x38uy; 0x9Buy; 0x71uy |]

        match identifier.Slice(2).SequenceEqual(ReadOnlySpan fixedTail), BinaryPrimitives.ReadUInt16LittleEndian identifier with
        | true, (1us | 3us as tag) -> Ok tag
        | _ -> Error(UnsupportedSubFormat(Guid identifier))

    /// <summary>
    /// Checks the valid bits against the container.
    /// </summary>
    /// <param name="valid">The declared bits of precision.</param>
    /// <param name="container">The declared bits of the container.</param>
    /// <returns>Nothing, or why the valid bits cannot be.</returns>
    let private validBitsAccepted valid container =
        match valid with
        | 0us -> Error ValidBitsZero
        | found when found > container -> Error(ValidBitsAboveContainer(found, container))
        | _ -> Ok()

    /// <summary>
    /// Checks the byte rate against the rate and the block align.
    /// </summary>
    /// <param name="declared">The declared bytes per second.</param>
    /// <param name="rate">The frames per second.</param>
    /// <param name="blockAlign">The bytes of one frame.</param>
    /// <returns>Nothing, or the declared byte rate and the one the other fields imply.</returns>
    let private byteRateAccepted declared rate blockAlign =
        match int64 rate * int64 blockAlign with
        | expected when int64 declared <> expected -> Error(ByteRateDiffers(declared, expected))
        | _ -> Ok()

    /// <summary>
    /// What the channel mask says each channel is.
    /// </summary>
    /// <param name="mask">The declared channel mask.</param>
    /// <param name="channels">The channel count.</param>
    /// <returns>No stated places for a mask of zero, the places in the order of the bits when their number is the channel count, or why the mask is refused.</returns>
    /// <remarks>
    /// The sources say that extra bits are ignored and that fewer bits leave the other channels unassigned; this reader refuses both, so that no channel is taken for another.
    /// </remarks>
    let private placesOf mask channels =
        match ChannelMask.positionsOf mask with
        | Error fault -> Error(ChannelMaskRefused fault)
        | Ok [] -> Ok NoStatedPlaces
        | Ok positions when List.length positions <> int channels -> Error(ChannelMaskCountDiffers(List.length positions, int channels))
        | Ok positions -> Ok(StatedPlaces positions)

    /// <summary>
    /// Checks the fields of an extensible format chunk, one decision after another: size of the extension, sub-format, encoding, channels, rate, valid bits, block align, byte rate, channel mask.
    /// </summary>
    /// <param name="body">The bytes of the format chunk's body, at least forty.</param>
    /// <returns>The format, or the first reason it is not supported.</returns>
    let private extensibleFormatFrom body =
        let channels = uint16At 2 body
        let bits = uint16At 14 body

        extensionAccepted body
        |> Result.bind (fun () -> subFormatTagOf body)
        |> Result.bind (fun tag ->
            match tag, bits with
            | SupportedEncoding held -> Ok held
            | _ -> Error(UnsupportedEncoding(tag, bits)))
        |> Result.bind (fun held ->
            match channels with
            | 0us -> Error(UnsupportedChannelCount channels)
            | _ -> rateAccepted (uint32At 4 body) |> Result.map (fun rate -> held, rate))
        |> Result.bind (fun (held, rate) ->
            validBitsAccepted (uint16At 18 body) bits
            |> Result.bind (fun () -> blockAlignAccepted channels bits (uint16At 12 body))
            |> Result.bind (fun blockAlign ->
                byteRateAccepted (uint32At 8 body) rate blockAlign
                |> Result.bind (fun () -> placesOf (uint32At 20 body) channels)
                |> Result.map (fun places ->
                    {
                        FormatEncoding = held
                        FormatChannels = channels
                        FormatRate = rate
                        FormatBlockAlign = blockAlign
                        FormatPlaces = places
                        FormatValidBits = int (uint16At 18 body)
                    })))

    /// <summary>
    /// Checks the fields of a format chunk of either form.
    /// </summary>
    /// <param name="body">The bytes of the format chunk's body.</param>
    /// <returns>The format, or the first reason it is not supported.</returns>
    let private formatFrom body =
        match body.Content.Length with
        | size when size < 16 -> Error(FormatChunkTooShort size)
        | size when uint16At 0 body = 0xFFFEus && size < 40 -> Error(ExtensibleChunkTooShort size)
        | _ when uint16At 0 body = 0xFFFEus -> extensibleFormatFrom body
        | _ -> plainFormatFrom body

    /// <summary>
    /// The number of bytes of one sample in an encoding.
    /// </summary>
    /// <param name="encoding">The encoding of one sample.</param>
    /// <returns>The number of bytes.</returns>
    let private sampleBytes encoding =
        match encoding with
        | Integer16Pcm -> 2
        | Integer24Pcm -> 3
        | Integer32Pcm -> 4
        | Float32Ieee -> 4

    /// <summary>
    /// The value of a sixteen-bit signed sample at an offset, divided by 2^15.
    /// </summary>
    /// <param name="body">The bytes of the data chunk.</param>
    /// <param name="offset">The offset of the sample's first byte.</param>
    /// <returns>The sample as a float32.</returns>
    let private pcm16At body offset =
        float32 (BinaryPrimitives.ReadInt16LittleEndian(body.Content.Span.Slice offset)) / 32768.0f

    /// <summary>
    /// The value of a twenty-four-bit signed sample at an offset, sign-extended and divided by 2^23.
    /// </summary>
    /// <param name="body">The bytes of the data chunk.</param>
    /// <param name="offset">The offset of the sample's first byte.</param>
    /// <returns>The sample as a float32.</returns>
    let private pcm24At body offset =
        let raw =
            int (body.Content.Span[offset])
            ||| (int (body.Content.Span[offset + 1]) <<< 8)
            ||| (int (body.Content.Span[offset + 2]) <<< 16)

        let signed = if raw >= 0x800000 then raw - 0x1000000 else raw
        float32 signed / 8388608.0f

    /// <summary>
    /// The value of a thirty-two-bit signed sample at an offset, rounded once to a float32 and divided by 2^31.
    /// </summary>
    /// <param name="body">The bytes of the data chunk.</param>
    /// <param name="offset">The offset of the sample's first byte.</param>
    /// <returns>The sample as a float32.</returns>
    let private pcm32At body offset =
        float32 (BinaryPrimitives.ReadInt32LittleEndian(body.Content.Span.Slice offset)) / 2147483648.0f

    /// <summary>
    /// The value of a thirty-two-bit IEEE float sample at an offset, bit for bit.
    /// </summary>
    /// <param name="body">The bytes of the data chunk.</param>
    /// <param name="offset">The offset of the sample's first byte.</param>
    /// <returns>The sample.</returns>
    let private floating32At body offset =
        BinaryPrimitives.ReadSingleLittleEndian(body.Content.Span.Slice offset)

    /// <summary>
    /// The value of a sample at an offset in an encoding.
    /// </summary>
    /// <param name="encoding">The encoding of one sample.</param>
    /// <param name="body">The bytes of the data chunk.</param>
    /// <param name="offset">The offset of the sample's first byte.</param>
    /// <returns>The sample as a float32.</returns>
    let private sampleAt encoding body offset =
        match encoding with
        | Integer16Pcm -> pcm16At body offset
        | Integer24Pcm -> pcm24At body offset
        | Integer32Pcm -> pcm32At body offset
        | Float32Ieee -> floating32At body offset

    /// <summary>
    /// Deinterleaves the frames of the data body into one array per channel.
    /// </summary>
    /// <param name="format">The format the format chunk declares.</param>
    /// <param name="body">The bytes of the data chunk.</param>
    /// <returns>One array per channel, all of the same length.</returns>
    let private channelsFrom format body =
        let frameBytes = int format.FormatBlockAlign
        let frames = body.Content.Length / frameBytes
        let bytes = sampleBytes format.FormatEncoding

        Array.init (int format.FormatChannels) (fun channel ->
            Array.init frames (fun frame -> sampleAt format.FormatEncoding body (frame * frameBytes + channel * bytes)))

    /// <summary>
    /// Reads the bytes of a WAV file into a recording and what describes it.
    /// </summary>
    /// <param name="bytes">The whole file.</param>
    /// <returns>The contents, or the first reason the bytes are not accepted.</returns>
    /// <remarks>
    /// The first format chunk and the first data chunk are used, and everything from the point both are found is not
    /// read; a fact chunk, or any other, is skipped, and a file reads the same with or without one. Both forms of the format chunk are read: the plain
    /// one of one or two channels, and the extensible one of any positive number of channels, whose sub-format names
    /// integer or float samples, whose valid bits are at least one and at most the container's, and whose channel mask
    /// is zero (no stated places) or has as many bits as channels, all of them among the eighteen the sources record.
    /// The block align, and in the extensible form the byte rate, must be what the other fields imply. Signed integer
    /// samples become a float32 by dividing the integer by two to the power of the container's bits minus one (32768,
    /// 8388608 and 2147483648); a thirty-two-bit integer is first rounded to the nearest float32, and the division by a
    /// power of two is exact. A twenty-four-bit sample is sign-extended from three bytes; 24 valid bits in a 32-bit
    /// container are read as the 32-bit word, which is the same value. IEEE float samples are used bit for bit, without
    /// clipping or scaling. Samples are interleaved by channel, channel zero first.
    /// </remarks>
    let readDescribed bytes =
        readHeader { Content = bytes }
        |> Result.bind (fun chunks -> collectChunks { Arena = chunks; At = 0; Format = None; Data = None })
        |> Result.bind (fun walker ->
            match walker.Format, walker.Data with
            | None, None
            | None, Some _ -> Error FormatChunkMissing
            | Some _, None -> Error DataChunkMissing
            | Some formatBody, Some dataBody -> Ok(formatBody, dataBody))
        |> Result.bind (fun (formatBody, dataBody) ->
            formatFrom formatBody
            |> Result.bind (fun format ->
                let frameBytes = int format.FormatBlockAlign

                if dataBody.Content.Length % frameBytes <> 0 then
                    Error(DataNotWholeFrames(dataBody.Content.Length, frameBytes))
                else
                    channelsFrom format dataBody
                    |> Recording.create (int format.FormatRate)
                    |> Result.mapError NotARecording
                    |> Result.map (fun recording ->
                        {
                            ContentsRecording = recording
                            ContentsPlaces = format.FormatPlaces
                            ContentsEncoding = format.FormatEncoding
                            ContentsValidBits = format.FormatValidBits
                        })))

    /// <summary>
    /// Reads the bytes of a WAV file into a recording.
    /// </summary>
    /// <param name="bytes">The whole file.</param>
    /// <returns>The recording, or the first reason the bytes are not accepted.</returns>
    /// <remarks>
    /// What readDescribed reads, without the places, the encoding and the valid bits.
    /// </remarks>
    let read bytes =
        readDescribed bytes |> Result.map _.ContentsRecording
