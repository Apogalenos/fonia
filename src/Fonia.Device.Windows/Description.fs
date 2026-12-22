namespace Fonia.Device.Windows

open System
open System.Text.RegularExpressions
open Fonia
open Fonia.Output
open Fonia.Device

/// <summary>
/// The details of the default render endpoint that the description reads, each on its own so that one the system refuses costs one detail only.
/// </summary>
/// <remarks>
/// The real record is made by `System.description`; a test makes another that answers what it is told. Each read opens the endpoint it needs and releases every interface and every string it holds; nothing registers a stream, initialises a stream or starts one.
/// </remarks>
[<NoEquality; NoComparison>]
type WindowsDescriptionCalls =
    {
        /// The default render endpoint, or why it cannot be reached.
        DefaultDevice: unit -> Result<unit, Failure>
        /// The endpoint's friendly name.
        NameOf: unit -> string option
        /// The endpoint's manufacturer.
        MakerOf: unit -> string option
        /// The endpoint's enumerator name.
        EnumeratorOf: unit -> string option
        /// The endpoint's form factor.
        FormFactorOf: unit -> int option
        /// The endpoint's device format bytes, a WAVEFORMATEXTENSIBLE.
        DeviceFormatOf: unit -> byte[] option
        /// The endpoint's device instance path.
        InstanceIdOf: unit -> string option
        /// The shared-mode mix format of the endpoint.
        MixFormatOf: unit -> MixFormat option
        /// The default device period in units of a hundred nanoseconds.
        DevicePeriodOf: unit -> int64 option
    }

module WindowsDescription =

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
    /// The connection an enumerator name and form factor state.
    /// </summary>
    /// <param name="enumerator">The enumerator name, when the system states one.</param>
    /// <param name="formFactor">The form factor, when the system states one.</param>
    /// <returns>The connection; a blank enumerator name is not stated and an unknown one is kept as stated.</returns>
    /// <remarks>
    /// The form factor of nine is the DigitalAudioDisplayDevice of the system's endpoint form factors, which turns a High Definition Audio enumerator into HDMI rather than built-in.
    /// </remarks>
    let private connectionOf enumerator formFactor =
        match meaningful enumerator, formFactor with
        | Some "HDAUDIO", Some 9 -> Hdmi
        | Some "INTELAUDIO", Some 9 -> Hdmi
        | Some "HDAUDIO", _
        | Some "INTELAUDIO", _ -> BuiltIn
        | Some "USB", _ -> Usb
        | Some "BTHENUM", _
        | Some "BTHHFENUM", _ -> Bluetooth
        | Some "ROOT", _
        | Some "SWD", _ -> Virtual
        | Some word, _ -> OtherConnection word
        | None, _ -> ConnectionNotStated

    /// <summary>
    /// The codec number a device instance path of an HD Audio function states.
    /// </summary>
    /// <param name="instanceId">The device's instance path.</param>
    /// <returns>The maker's number in the upper sixteen bits and the device's in the lower, when the path names function 01 of an HD Audio adapter.</returns>
    let private (|CodecNumber|_|) instanceId =
        let found = Regex.Match(string instanceId, @"^HDAUDIO\\FUNC_01&VEN_([0-9A-Fa-f]{4})&DEV_([0-9A-Fa-f]{4})(?:&|$)")

        match found.Success with
        | true ->
            let maker = Convert.ToUInt32(found.Groups[1].Value, 16)
            let device = Convert.ToUInt32(found.Groups[2].Value, 16)
            Some((maker <<< 16) ||| device)
        | false -> None

    /// <summary>
    /// The chip behind an output.
    /// </summary>
    /// <param name="connection">How the output is connected.</param>
    /// <param name="instanceId">The endpoint's device instance path, when the system states one.</param>
    /// <returns>The chip of the HD Audio codec the instance path names for a built-in output; otherwise not stated.</returns>
    /// <remarks>
    /// The path read is PKEY_Device_InstanceId from the endpoint's property store. It ties a codec to this output only when the endpoint is built-in and its own property store gives the path of an HDAUDIO function 01 adapter; the property store of an endpoint normally holds the SWD\MMDEVAPI path of the endpoint instead, and then the chip is not stated. An output over USB, DisplayPort, HDMI, Bluetooth or a virtual device never gets it.
    /// </remarks>
    let private chipOf connection instanceId =
        match connection, instanceId with
        | BuiltIn, Some(CodecNumber number) -> AudioChip.ofCodec number
        | _ -> ChipNotStated

    /// <summary>
    /// The hardware's own samples and channels from its device format bytes.
    /// </summary>
    /// <param name="bytes">The bytes of PKEY_AudioEngine_DeviceFormat, when the system states them.</param>
    /// <returns>The sample format and the channel count, each not stated when the bytes are damaged or state no channel or no rate.</returns>
    let private hardwareFormat bytes =
        match bytes with
        | None -> SampleFormatNotStated, None
        | Some data ->
            match MixFormat.parse data with
            | Ok format when format.Channels > 0 && format.Rate > 0 ->
                let samples =
                    match format.Samples, format.ValidBits with
                    | IntegerPcm, bits when bits > 0 -> WholeSamples bits
                    | IeeeFloat, bits when bits > 0 -> FloatingSamples bits
                    | _ -> SampleFormatNotStated

                samples, Some format.Channels
            | Ok _
            | Error _ -> SampleFormatNotStated, None

    /// <summary>
    /// The frequency and the program format of the endpoint's mix format.
    /// </summary>
    /// <param name="mix">The mix format, when the system states one.</param>
    /// <returns>The rate in hertz, when positive, and the format a program is granted by an automatic request at that rate and channel count.</returns>
    let private mixReading mix =
        let rate =
            mix
            |> Option.map _.Rate
            |> Option.filter (fun hertz -> hertz > 0)

        let program =
            match mix, rate with
            | Some format, Some _ when format.Channels > 0 ->
                let reading =
                    { EndpointId = ""
                      Mix = format
                      DefaultPeriod = 0L
                      MinimumPeriod = 0L }

                let granted = Request.grant (Request.automatic 7UL) (Offer.destination reading)

                Some
                    { ProgramFrequency = granted.GrantedRate * 1<Hz>
                      ProgramChannels = granted.GrantedChannels
                      ProgramSamples = FloatingSamples 32 }
            | _ -> None

        rate, program

    /// <summary>
    /// The delay of the output from the device period.
    /// </summary>
    /// <param name="rate">The rate in hertz, when stated.</param>
    /// <param name="period">The default device period in units of a hundred nanoseconds, when stated.</param>
    /// <returns>The period's frames at the rate and those frames in seconds, when both the rate and the period are positive.</returns>
    let private delayOf rate period =
        match rate, period with
        | Some hertz, Some period when period > 0L ->
            match Offer.periodFrames hertz period with
            | frames when frames > 0 ->
                Some
                    { DelayFrames = frames
                      DelayTime = float frames / float hertz * 1.0<s> }
            | _ -> None
        | _ -> None

    /// <summary>
    /// The description of the default output.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <returns>The description.</returns>
    /// <remarks>The hardware's buffer is not stated, since the system gives its frames only for a stream that has been initialised to play.</remarks>
    let private description calls =
        let mix = calls.MixFormatOf()
        let rate, program = mixReading mix
        let hardwareSamples, hardwareChannels = hardwareFormat (calls.DeviceFormatOf())
        let connection = connectionOf (calls.EnumeratorOf()) (calls.FormFactorOf())

        { DeviceName = meaningful (calls.NameOf())
          DeviceMaker = meaningful (calls.MakerOf())
          Chip = chipOf connection (calls.InstanceIdOf())
          Connection = connection
          Frequency = rate |> Option.map (fun hertz -> hertz * 1<Hz>)
          HardwareSamples = hardwareSamples
          HardwareChannels = hardwareChannels
          Program = program
          HardwareBuffer = None
          Delay = delayOf rate (calls.DevicePeriodOf()) }

    /// <summary>
    /// What reads the details of the default output device.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <returns>A function that reads them, or says why not. It opens and starts nothing.</returns>
    /// <remarks>A property the system refuses is not stated in the description and is no fault of the whole. No default device, a device the system has lost and a mix format with no channels are no output device. A library that is absent is told as absent.</remarks>
    let describeWith calls =
        fun () ->
            match calls.DefaultDevice() with
            | Error failure ->
                match WindowsDevice.systemFault failure with
                | DeviceGone -> Error NoOutputDevice
                | fault -> Error(DescriptionRefused fault)
            | Ok() ->
                match calls.MixFormatOf() with
                | Some mix when mix.Channels <= 0 -> Error NoOutputDevice
                | _ -> Ok(description calls)
