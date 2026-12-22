namespace Fonia.Device.Linux

open System
open Fonia
open Fonia.Output
open Fonia.Device

/// <summary>
/// The system's reads for describing the output, apart from the playing seams so that one the system refuses costs one detail only.
/// </summary>
/// <remarks>
/// The real record is made by `DescriptionSystem.calls`; a test makes another that answers what it is told. The reads open no stream and start nothing.
/// </remarks>
[<NoEquality; NoComparison>]
type LinuxDescriptionCalls =
    {
        /// What the sound server says of its default sink; nothing when it has no default sink.
        ServerSink: unit -> Result<DescribedSink option, Failure>
        /// The text of the ALSA cards file, when it can be read.
        CardsText: unit -> string option
        /// The names of the codec files of an ALSA card.
        CodecFiles: int -> string list
        /// The text of one codec file of an ALSA card, when it can be read.
        ReadCodec: int -> string -> string option
    }

/// <summary>
/// What one codec file says of whether its codec is an HDMI one and which chip it is.
/// </summary>
type private CodecKind =
    | HdmiCodec
    | OtherCodec of vendor: uint32
    | UnknownCodec

module LinuxDescription =

    /// <summary>
    /// A name the system states, when it is more than blanks.
    /// </summary>
    /// <param name="stated">What the system states.</param>
    /// <returns>The name without surrounding blanks, or nothing.</returns>
    let private meaningful stated =
        stated
        |> Option.map (fun text -> (string text).Trim())
        |> Option.filter (String.IsNullOrEmpty >> not)

    /// <summary>
    /// The connection a bus and a form factor state.
    /// </summary>
    /// <param name="bus">The device.bus property, when stated.</param>
    /// <param name="formFactor">The device.form_factor property, when stated.</param>
    /// <returns>Built-in when the form factor is internal, otherwise the bus's connection, an unknown word as stated, and not stated when neither says one.</returns>
    let private connectionOf bus formFactor =
        let wordOf stated =
            stated
            |> Option.map (fun text -> (string text).Trim())
            |> Option.filter (String.IsNullOrEmpty >> not)

        match wordOf formFactor with
        | Some "internal" -> BuiltIn
        | Some _
        | None ->
            match wordOf bus with
            | None -> ConnectionNotStated
            | Some "pci" -> Pci
            | Some "usb" -> Usb
            | Some "bluetooth" -> Bluetooth
            | Some other -> OtherConnection other

    /// <summary>
    /// The samples of a sample format of the library.
    /// </summary>
    /// <param name="format">The format's number.</param>
    /// <returns>The samples of plain whole or floating samples, and not stated for any other format.</returns>
    /// <remarks>The numbers are `pa_sample_format_t` in pulse/sample.h: U8 is 0, S16LE and S16BE are 3 and 4, FLOAT32LE and FLOAT32BE are 5 and 6, S32LE and S32BE are 7 and 8, S24LE and S24BE are 9 and 10, S24_32LE and S24_32BE are 11 and 12, and ALAW and ULAW are 1 and 2.</remarks>
    let private samplesOf format =
        match format with
        | 0 -> WholeSamples 8
        | 3
        | 4 -> WholeSamples 16
        | 5
        | 6 -> FloatingSamples 32
        | 7
        | 8 -> WholeSamples 32
        | 9
        | 10
        | 11
        | 12 -> WholeSamples 24
        | _ -> SampleFormatNotStated

    /// <summary>
    /// The format a program is granted on a sink of a rate and channels.
    /// </summary>
    /// <param name="rate">The sink's rate in hertz.</param>
    /// <param name="channels">The sink's channels.</param>
    /// <returns>The sink's rate, up to two of its channels and float32, when the rate and channels are stated.</returns>
    let private programOf rate channels =
        match rate > 0, channels > 0 with
        | true, true ->
            let sink =
                {
                    SinkName = ""
                    SinkRate = rate
                    SinkChannels = channels
                }

            let granted = Request.grant (Request.automatic 7UL) (Offer.destination sink)

            Some
                {
                    ProgramFrequency = granted.GrantedRate * 1<Hz>
                    ProgramChannels = granted.GrantedChannels
                    ProgramSamples = FloatingSamples 32
                }
        | false, _
        | _, false -> None

    /// <summary>
    /// The number decimal digits state.
    /// </summary>
    /// <param name="text">The digits.</param>
    /// <returns>The number, or nothing when the text is empty, holds another character or is beyond an int.</returns>
    let private decimalNumber text =
        let digitOf letter =
            match letter >= '0' && letter <= '9' with
            | true -> Some(int letter - int '0')
            | false -> None

        let step total letter =
            match total, digitOf letter with
            | Some value, Some digit when value <= (Int32.MaxValue - digit) / 10 -> Some(value * 10 + digit)
            | Some _, Some _
            | Some _, None
            | None, _ -> None

        match String.length (string text) > 0 with
        | true -> text |> Seq.fold step (Some 0)
        | false -> None

    /// <summary>
    /// The card number the alsa.card property states.
    /// </summary>
    /// <param name="stated">The property's value, when stated.</param>
    /// <returns>The card number, or nothing when the property states no number of a card.</returns>
    let private cardNumberOf stated =
        stated
        |> Option.map (fun text -> (string text).Trim())
        |> Option.bind decimalNumber

    /// <summary>
    /// The value of a labelled line of a codec file.
    /// </summary>
    /// <param name="label">The label with its colon.</param>
    /// <param name="text">The file's text.</param>
    /// <returns>The trimmed text after the first line that starts with the label, or nothing when no line does.</returns>
    let private lineValue label text =
        (string text).Split('\n')
        |> Array.map (fun line -> line.Trim())
        |> Array.tryPick (fun line ->
            match line.StartsWith(label, StringComparison.Ordinal) with
            | true -> Some(line.Substring(String.length label).Trim())
            | false -> None)

    /// <summary>
    /// The number hexadecimal digits state.
    /// </summary>
    /// <param name="text">The hexadecimal digits.</param>
    /// <returns>The number, or nothing when a character is not a hexadecimal digit.</returns>
    let private hexNumber text =
        let digitOf letter =
            match letter with
            | letter when letter >= '0' && letter <= '9' -> Some(uint32 (int letter - int '0'))
            | letter when letter >= 'a' && letter <= 'f' -> Some(uint32 (int letter - int 'a' + 10))
            | letter when letter >= 'A' && letter <= 'F' -> Some(uint32 (int letter - int 'A' + 10))
            | _ -> None

        let step total letter =
            match total, digitOf letter with
            | Some value, Some digit -> Some(value * 16u + digit)
            | Some _, None
            | None, _ -> None

        text |> Seq.fold step (Some 0u)

    /// <summary>
    /// The codec's vendor identification from a codec file.
    /// </summary>
    /// <param name="text">The file's text.</param>
    /// <returns>The number of the Vendor Id line, when it carries 0x and eight hexadecimal digits.</returns>
    let private vendorOf text =
        match lineValue "Vendor Id:" text with
        | Some value when value.StartsWith("0x", StringComparison.OrdinalIgnoreCase) && value.Length = 10 ->
            hexNumber (value.Substring(2))
        | Some _
        | None -> None

    /// <summary>
    /// What a codec file says of its codec.
    /// </summary>
    /// <param name="text">The file's text.</param>
    /// <returns>An HDMI codec, another codec with its vendor identification, or a codec whose lines are missing, damaged or have no vendor identification.</returns>
    let private codecKind text =
        match lineValue "Codec:" text with
        | Some name when name.Contains("HDMI", StringComparison.OrdinalIgnoreCase) -> HdmiCodec
        | Some name when name <> "" ->
            match vendorOf text with
            | Some vendor -> OtherCodec vendor
            | None -> UnknownCodec
        | Some _
        | None -> UnknownCodec

    /// <summary>
    /// The chip behind an output, from the one non-HDMI codec of its stated card.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <param name="connection">How the output is connected.</param>
    /// <param name="cardNumber">The alsa.card property, when stated.</param>
    /// <returns>The chip of the card's one codec file that is not an HDMI codec and states its vendor identification; otherwise not stated.</returns>
    let private chipOf calls connection cardNumber =
        match connection with
        | BuiltIn
        | Pci ->
            match cardNumberOf cardNumber with
            | Some card ->
                let kinds =
                    calls.CodecFiles card
                    |> List.map (fun file ->
                        calls.ReadCodec card file
                        |> Option.map codecKind
                        |> Option.defaultValue UnknownCodec)

                let candidates =
                    kinds
                    |> List.filter (function
                        | HdmiCodec -> false
                        | OtherCodec _
                        | UnknownCodec -> true)

                match candidates with
                | [ OtherCodec vendor ] -> AudioChip.ofCodec vendor
                | _ -> ChipNotStated
            | None -> ChipNotStated
        | Usb
        | DisplayPort
        | Hdmi
        | Bluetooth
        | AirPlay
        | Thunderbolt
        | Virtual
        | Aggregate
        | OtherConnection _
        | ConnectionNotStated -> ChipNotStated

    /// <summary>
    /// The name a card line of the ALSA cards file states.
    /// </summary>
    /// <param name="line">One line of the file.</param>
    /// <returns>The name after the driver's dash, or nothing when the line is not a complete card line.</returns>
    let private cardLine line =
        let trimmed = (string line).Trim()

        match trimmed.IndexOf('['), trimmed.IndexOf("]:", StringComparison.Ordinal) with
        | left, right when left > 0 && right > left ->
            let head = trimmed.Substring(0, left).Trim()
            let numbered = head.Length > 0 && head |> Seq.forall (fun letter -> letter >= '0' && letter <= '9')

            match numbered with
            | true ->
                let rest = trimmed.Substring(right + 2).Trim()

                match rest.IndexOf(" -", StringComparison.Ordinal) with
                | -1 -> None
                | separator -> Some(rest.Substring(separator + 2).Trim())
            | false -> None
        | _ -> None

    /// <summary>
    /// The default card's name from the ALSA cards file.
    /// </summary>
    /// <param name="text">The file's text.</param>
    /// <returns>The first card line's name, possibly blank, or nothing when no complete card line is there.</returns>
    let private alsaCardName text =
        (string text).Split('\n')
        |> Array.tryFind (fun line ->
            let trimmed = line.TrimStart()
            trimmed.Length > 0 && Char.IsDigit trimmed[0])
        |> Option.bind cardLine

    /// <summary>
    /// The description of a sink the sound server states.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <param name="sink">What the server says of the sink.</param>
    /// <returns>The description.</returns>
    let private descriptionOfSink calls sink =
        let connection = connectionOf sink.DescribedDeviceBus sink.DescribedDeviceFormFactor

        let rate =
            match sink.DescribedRate > 0 with
            | true -> Some(sink.DescribedRate * 1<Hz>)
            | false -> None

        let channels =
            match sink.DescribedChannels > 0 with
            | true -> Some sink.DescribedChannels
            | false -> None

        {
            DeviceName = meaningful sink.DescribedDescription |> Option.orElse (meaningful sink.DescribedDeviceDescription)
            DeviceMaker = meaningful sink.DescribedDeviceVendor
            Chip = chipOf calls connection sink.DescribedAlsaCard
            Connection = connection
            Frequency = rate
            HardwareSamples = samplesOf sink.DescribedFormat
            HardwareChannels = channels
            Program = programOf sink.DescribedRate sink.DescribedChannels
            HardwareBuffer = None
            Delay = None
        }

    /// <summary>
    /// Whether a failed server read means that the server has no such sink.
    /// </summary>
    /// <param name="failure">The failed read.</param>
    /// <returns>True for a sink read that the server answered with no such entity.</returns>
    let private sinkMissing failure =
        match failure.FailedCall with
        | ReadSink ->
            match failure.Outcome with
            | Returned NoEntity -> true
            | LibraryAbsent _
            | Returned _
            | NoAnswer
            | Unreadable _ -> false
        | Connect
        | ReadServer
        | OpenStream
        | CloseStream
        | Disconnect
        | ReadLatency -> false

    /// <summary>
    /// The fault of an absent server when no ALSA card names the output either.
    /// </summary>
    /// <param name="name">The absent system's name.</param>
    /// <param name="failure">The failed server read.</param>
    /// <returns>An absent library as that absence, otherwise no output device.</returns>
    let private noServerFault name failure =
        match failure.Outcome with
        | LibraryAbsent _ -> Error(DescriptionRefused(SystemAbsent name))
        | Returned _
        | NoAnswer
        | Unreadable _ -> Error NoOutputDevice

    /// <summary>
    /// What reads the details of the default output device.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <returns>A function that reads them, or says why not. It opens no stream, starts nothing and makes no sound.</returns>
    /// <remarks>
    /// Each property the system refuses is not stated in the description and is no fault of the whole. The sound server is asked first, and when no server answers the ALSA cards file names the output with nothing else guessed. A device of no channels, no default device and a server with no default sink are no output device; an absent library is told as absent unless ALSA names a card.
    /// </remarks>
    let describeWith calls =
        fun () ->
            match calls.ServerSink () with
            | Ok(Some sink) ->
                match sink.DescribedChannels with
                | channels when channels < 1 -> Error NoOutputDevice
                | _ -> Ok(descriptionOfSink calls sink)
            | Ok None -> Error NoOutputDevice
            | Error failure ->
                match sinkMissing failure with
                | true -> Error NoOutputDevice
                | false ->
                    match Faults.atPulseOpening failure with
                    | SystemAbsent name ->
                        match calls.CardsText () |> Option.bind alsaCardName with
                        | Some card ->
                            Ok
                                {
                                    OutputDescription.unstated () with
                                        DeviceName = meaningful (Some card)
                                }
                        | None -> noServerFault name failure
                    | fault -> Error(DescriptionRefused fault)
