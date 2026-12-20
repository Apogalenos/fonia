namespace Fonia.Device.Windows

/// <summary>
/// What the samples of a format are.
/// </summary>
type SampleKind =
    | IeeeFloat
    | IntegerPcm
    | OtherSamples of tag: int

/// <summary>
/// A wave format as the endpoint reports it: the fields of WAVEFORMATEX and, where the format is extensible, of WAVEFORMATEXTENSIBLE.
/// </summary>
type MixFormat =
    {
        /// What the samples are.
        Samples: SampleKind
        /// The channels of a frame.
        Channels: int
        /// The frames a second.
        Rate: int
        /// The bits of the container of one sample.
        ContainerBits: int
        /// The bits of the sample that hold information; the container's for a format that is not extensible.
        ValidBits: int
        /// The speaker positions as the system's mask; zero for a format without one.
        ChannelMask: uint32
    }

/// <summary>
/// Why bytes are not a wave format.
/// </summary>
type FormatFault =
    | TooShort of have: int
    | ExtensionTruncated of have: int * need: int
    | ExtensionSizeWrong of size: int
    | RateOutOfRange of rate: uint32
    | BlockAlignDisagrees of stated: int * computed: int
    | ByteRateDisagrees of stated: uint32 * computed: uint32

module SampleKind =

    /// <summary>
    /// The name of a kind of samples, as its case is written.
    /// </summary>
    /// <param name="kind">The kind.</param>
    /// <returns>The case's name, with the tag where the case carries one.</returns>
    let name kind =
        match kind with
        | IeeeFloat -> "IeeeFloat"
        | IntegerPcm -> "IntegerPcm"
        | OtherSamples tag -> $"OtherSamples {tag}"

module MixFormat =

    open System

    let private standardBase =
        [| 0x00uy; 0x00uy
           0x10uy; 0x00uy
           0x80uy; 0x00uy; 0x00uy; 0xAAuy; 0x00uy; 0x38uy; 0x9Buy; 0x71uy |]

    /// <summary>
    /// Whether the sub-format of an extensible format has the standard base outside Data1.
    /// </summary>
    /// <param name="bytes">The forty bytes of a WAVEFORMATEXTENSIBLE.</param>
    /// <returns>True when Data2, Data3 and Data4 are the standard base's.</returns>
    let private hasStandardBase bytes = Array.skip 28 bytes = standardBase

    /// <summary>
    /// What the samples of an extensible format are.
    /// </summary>
    /// <param name="bytes">The forty bytes of a WAVEFORMATEXTENSIBLE.</param>
    /// <returns>The sample kind named by its sub-format.</returns>
    let private extensibleSamples bytes =
        let data1 = BitConverter.ToUInt32(bytes, 24)
        match hasStandardBase bytes, data1 with
        | true, 1u -> IntegerPcm
        | true, 3u -> IeeeFloat
        | _, _ -> OtherSamples(int data1)

    /// <summary>
    /// What the samples of a plain format are.
    /// </summary>
    /// <param name="tag">The format tag.</param>
    /// <returns>The sample kind named by the tag.</returns>
    let private plainSamples tag =
        match tag with
        | 1us -> IntegerPcm
        | 3us -> IeeeFloat
        | _ -> OtherSamples(int tag)

    /// <summary>
    /// Why a plain format's extension does not fit its bytes, if it does not.
    /// </summary>
    /// <param name="bytes">The bytes of a WAVEFORMATEX.</param>
    /// <returns>None when the bytes leave room for the stated extension, otherwise the fault.</returns>
    let private extensionFault bytes =
        let have = Array.length bytes
        match have < 18 with
        | true -> None
        | false ->
            let size = int (BitConverter.ToUInt16(bytes, 16))
            match size > have - 18 with
            | true -> Some(ExtensionTruncated(have, 18 + size))
            | false -> None

    /// <summary>
    /// The first field of the sub-format GUID a sample kind is written as.
    /// </summary>
    /// <param name="samples">The sample kind.</param>
    /// <returns>The tag in Data1.</returns>
    let private sampleTag samples =
        match samples with
        | IeeeFloat -> 3u
        | IntegerPcm -> 1u
        | OtherSamples tag -> uint32 tag

    /// <summary>
    /// Reads a wave format from the bytes of its structure.
    /// </summary>
    /// <param name="bytes">The bytes of a WAVEFORMATEX or a WAVEFORMATEXTENSIBLE.</param>
    /// <returns>The format, or why the bytes are not one.</returns>
    let parse bytes =
        let have = Array.length bytes
        match have < 16 with
        | true -> Error(TooShort have)
        | false ->
            let tag = BitConverter.ToUInt16(bytes, 0)
            let containerBits = int (BitConverter.ToUInt16(bytes, 14))
            let header =
                match tag with
                | 0xFFFEus ->
                    match have < 40 with
                    | true -> Error(ExtensionTruncated(have, 40))
                    | false ->
                        let size = int (BitConverter.ToUInt16(bytes, 16))
                        match size = 22 with
                        | false -> Error(ExtensionSizeWrong size)
                        | true ->
                            let statedValid = int (BitConverter.ToUInt16(bytes, 18))
                            let validBits =
                                match statedValid with
                                | 0 -> containerBits
                                | _ -> statedValid
                            Ok(extensibleSamples bytes, validBits, BitConverter.ToUInt32(bytes, 20))
                | _ ->
                    match extensionFault bytes with
                    | Some fault -> Error fault
                    | None -> Ok(plainSamples tag, containerBits, 0u)
            match header with
            | Error fault -> Error fault
            | Ok(samples, validBits, channelMask) ->
                let rate = BitConverter.ToUInt32(bytes, 4)
                match rate > 0x7FFFFFFFu with
                | true -> Error(RateOutOfRange rate)
                | false ->
                    let channels = int (BitConverter.ToUInt16(bytes, 2))
                    let statedAlign = int (BitConverter.ToUInt16(bytes, 12))
                    let computedAlign = channels * containerBits / 8
                    match statedAlign = computedAlign with
                    | false -> Error(BlockAlignDisagrees(statedAlign, computedAlign))
                    | true ->
                        let statedByteRate = BitConverter.ToUInt32(bytes, 8)
                        let computedByteRate = int64 (int rate) * int64 computedAlign
                        match computedByteRate <= int64 UInt32.MaxValue && uint32 computedByteRate = statedByteRate with
                        | true ->
                            Ok
                                { Samples = samples
                                  Channels = channels
                                  Rate = int rate
                                  ContainerBits = containerBits
                                  ValidBits = validBits
                                  ChannelMask = channelMask }
                        | false -> Error(ByteRateDisagrees(statedByteRate, uint32 computedByteRate))

    /// <summary>
    /// The bytes of a format as a WAVEFORMATEXTENSIBLE.
    /// </summary>
    /// <param name="format">The format.</param>
    /// <returns>The forty bytes of the structure.</returns>
    let toBytes format =
        let blockAlign = format.Channels * format.ContainerBits / 8
        let byteRate = int64 format.Rate * int64 blockAlign
        Array.concat
            [ BitConverter.GetBytes 0xFFFEus
              BitConverter.GetBytes(uint16 format.Channels)
              BitConverter.GetBytes(uint32 format.Rate)
              BitConverter.GetBytes(uint32 byteRate)
              BitConverter.GetBytes(uint16 blockAlign)
              BitConverter.GetBytes(uint16 format.ContainerBits)
              BitConverter.GetBytes 22us
              BitConverter.GetBytes(uint16 format.ValidBits)
              BitConverter.GetBytes format.ChannelMask
              BitConverter.GetBytes(sampleTag format.Samples)
              standardBase ]
