module Fonia.Device.Linux.Tests.DescriptionTests

open System
open Xunit
open Fonia
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// What the fake of the system's description reads answers.
/// </summary>
type private Answers =
    {
        /// What the sound server says of its default sink.
        Server: Result<DescribedSink option, Failure>
        /// The text of the ALSA cards file.
        Cards: string option
        /// The codec file names of each card.
        CodecFiles: Map<int, string list>
        /// The text of each codec file.
        Codecs: Map<int * string, string>
    }

let private sink =
    {
        DescribedName = Some "alsa_output.pci-0000_00_1f.3.analogue-stereo"
        DescribedDescription = Some "Built-in Audio Analogue Stereo"
        DescribedFormat = 5
        DescribedRate = 48000
        DescribedChannels = 2
        DescribedDeviceDescription = Some "Built-in Audio"
        DescribedDeviceVendor = Some "Intel Corporation"
        DescribedDeviceBus = Some "pci"
        DescribedDeviceFormFactor = Some "internal"
        DescribedAlsaCard = Some "0"
    }

let private cardsText =
    " 0 [PCH            ]: HDA-Intel - HDA Intel PCH\n                      HDA Intel PCH at 0xf7f10000 irq 27\n"

let private codecText = "Codec: Realtek ALC1220\nVendor Id: 0x10ec1220\n"

let private hdmiCodecText = "Codec: Intel Kabylake HDMI\nVendor Id: 0x80862816\n"

let private answers =
    {
        Server = Ok(Some sink)
        Cards = Some cardsText
        CodecFiles = Map [ 0, [ "codec#0" ] ]
        Codecs = Map [ (0, "codec#0"), codecText ]
    }

let private expected =
    {
        DeviceName = Some "Built-in Audio Analogue Stereo"
        DeviceMaker = Some "Intel Corporation"
        Chip = ChipNamed("Realtek", "ALC1220")
        Connection = BuiltIn
        Frequency = Some 48000<Hz>
        HardwareSamples = FloatingSamples 32
        HardwareChannels = Some 2
        Program =
            Some
                {
                    ProgramFrequency = 48000<Hz>
                    ProgramChannels = 2
                    ProgramSamples = FloatingSamples 32
                }
        HardwareBuffer = None
        Delay = None
    }

/// <summary>
/// A failure of a call that came to a status.
/// </summary>
/// <param name="call">The call.</param>
/// <param name="status">The status.</param>
/// <returns>The failure.</returns>
let private failing call status =
    {
        FailedCall = call
        Outcome = Returned status
    }

/// <summary>
/// A fake that answers what it is told and logs the reads it was asked for.
/// </summary>
/// <param name="first">What it answers at first.</param>
/// <returns>The calls, the cell of the answers and the log, oldest first.</returns>
let private fake first =
    let current = ref first
    let log = ref []

    let calls =
        {
            ServerSink =
                fun () ->
                    log.Value <- "server" :: log.Value
                    current.Value.Server
            CardsText =
                fun () ->
                    log.Value <- "cards" :: log.Value
                    current.Value.Cards
            CodecFiles =
                fun card ->
                    log.Value <- $"codec files {card}" :: log.Value
                    Map.tryFind card current.Value.CodecFiles |> Option.defaultValue []
            ReadCodec =
                fun card file ->
                    log.Value <- $"codec {card}/{file}" :: log.Value
                    Map.tryFind (card, file) current.Value.Codecs
        }

    calls, current, (fun () -> List.rev log.Value)

/// <summary>
/// What a fake that answers these is described as.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The answer of the description.</returns>
let private described told =
    let calls, _, _ = fake told
    LinuxDescription.describeWith calls ()

/// <summary>
/// What a fake that answers these is described as, failing the test on a fault.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The description.</returns>
let private descriptionOf told =
    match described told with
    | Ok description -> description
    | Error fault -> failwith $"expected a description but got %A{fault}"

/// <summary>
/// What a fake that answers these has as its chip.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The chip.</returns>
let private chipOf told = (descriptionOf told).Chip

/// <summary>
/// What a fake that answers these has as its connection.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The connection.</returns>
let private connectionOf told = (descriptionOf told).Connection

/// <summary>
/// Every property known gives exactly the description written by hand.
/// </summary>
[<Fact>]
let ``every property known gives the description written by hand`` () = same (Ok expected) (described answers)

/// <summary>
/// Each property the system refuses becomes its not stated case and never a fault of the whole.
/// </summary>
[<Fact>]
let ``each property the system refuses is not stated and the rest stands`` () =
    same (Ok { expected with DeviceName = Some "Built-in Audio" }) (described { answers with Server = Ok(Some { sink with DescribedDescription = None }) })
    same (Ok expected) (described { answers with Server = Ok(Some { sink with DescribedDeviceDescription = None }) })

    same
        (Ok { expected with DeviceName = None })
        (described { answers with Server = Ok(Some { sink with DescribedDescription = None; DescribedDeviceDescription = None }) })

    same (Ok { expected with DeviceMaker = None }) (described { answers with Server = Ok(Some { sink with DescribedDeviceVendor = None }) })
    same (Ok expected) (described { answers with Server = Ok(Some { sink with DescribedName = None }) })

    same
        (Ok { expected with Connection = Pci })
        (described { answers with Server = Ok(Some { sink with DescribedDeviceFormFactor = None }) })

    same
        (Ok { expected with Connection = Usb; Chip = ChipNotStated })
        (described
            { answers with
                Server = Ok(Some { sink with DescribedDeviceBus = Some "usb"; DescribedDeviceFormFactor = None }) })

    same
        (Ok { expected with Connection = ConnectionNotStated; Chip = ChipNotStated })
        (described
            { answers with
                Server = Ok(Some { sink with DescribedDeviceBus = None; DescribedDeviceFormFactor = None }) })

    same
        (Ok { expected with Chip = ChipNotStated })
        (described { answers with Server = Ok(Some { sink with DescribedAlsaCard = None }) })

    same
        (Ok { expected with Chip = ChipNotStated })
        (described { answers with Server = Ok(Some { sink with DescribedAlsaCard = Some "not a card" }) })

    same
        (Ok { expected with HardwareSamples = SampleFormatNotStated })
        (described { answers with Server = Ok(Some { sink with DescribedFormat = 1 }) })

    same
        (Ok { expected with Frequency = None; Program = None })
        (described { answers with Server = Ok(Some { sink with DescribedRate = 0 }) })

    same
        (Ok { expected with Frequency = None; Program = None })
        (described { answers with Server = Ok(Some { sink with DescribedRate = -48000 }) })

    same
        (Ok { expected with Chip = ChipNotStated })
        (described { answers with CodecFiles = Map [ 0, [] ] })

    same
        (Ok { expected with Chip = ChipNotStated })
        (described { answers with Codecs = Map.empty })

/// <summary>
/// Every connection word has its connection, an unknown word is kept as stated, internal wins over a bus and a blank is not stated.
/// </summary>
[<Fact>]
let ``every connection word has its connection and an unknown one is kept as stated`` () =
    let viaBus word =
        connectionOf { answers with Server = Ok(Some { sink with DescribedDeviceBus = word; DescribedDeviceFormFactor = None }) }

    for word, connection in
        [ "pci", Pci
          " pci ", Pci
          "usb", Usb
          "bluetooth", Bluetooth
          "firewire", OtherConnection "firewire"
          " network ", OtherConnection "network"
          "", ConnectionNotStated
          "   ", ConnectionNotStated ] do
        same connection (viaBus (Some word))

    same ConnectionNotStated (viaBus None)

    same
        BuiltIn
        (connectionOf { answers with Server = Ok(Some { sink with DescribedDeviceBus = Some "pci"; DescribedDeviceFormFactor = Some "internal" }) })

    same
        BuiltIn
        (connectionOf { answers with Server = Ok(Some { sink with DescribedDeviceBus = Some "usb"; DescribedDeviceFormFactor = Some "internal" }) })

    same
        BuiltIn
        (connectionOf { answers with Server = Ok(Some { sink with DescribedDeviceBus = None; DescribedDeviceFormFactor = Some "internal" }) })

    same
        Usb
        (connectionOf { answers with Server = Ok(Some { sink with DescribedDeviceBus = Some "usb"; DescribedDeviceFormFactor = Some "headset" }) })

/// <summary>
/// An empty name, or one of blanks alone, is not stated.
/// </summary>
[<Fact>]
let ``an empty name is not stated`` () =
    for empty in [ ""; "   " ] do
        same
            (Ok { expected with DeviceName = None; DeviceMaker = None })
            (described
                { answers with
                    Server = Ok(Some { sink with DescribedDescription = Some empty; DescribedDeviceDescription = None; DescribedDeviceVendor = Some empty }) })

        same
            (Ok { expected with DeviceName = None })
            (described
                { answers with
                    Server = Ok(Some { sink with DescribedDescription = None; DescribedDeviceDescription = Some empty }) })

/// <summary>
/// No default sink, a sink of no channels and a missing sink are the fault of no output device, an absent library is told as absent and a refusal with its call and status.
/// </summary>
[<Fact>]
let ``no default output is a typed fault`` () =
    same (Error NoOutputDevice) (described { answers with Server = Ok None })
    same (Error NoOutputDevice) (described { answers with Server = Ok(Some { sink with DescribedChannels = 0 }) })
    same (Error NoOutputDevice) (described { answers with Server = Ok(Some { sink with DescribedChannels = -2 }) })
    same (Error NoOutputDevice) (described { answers with Server = Error(failing ReadSink NoEntity) })

    same
        (Error(DescriptionRefused(SystemAbsent "libpulse.so.0")))
        (described
            { answers with
                Server = Error { FailedCall = Connect; Outcome = LibraryAbsent "libpulse.so.0" }
                Cards = None })

    same
        (Error NoOutputDevice)
        (described { answers with Server = Error(failing Connect ConnectionRefused); Cards = None })

    same
        (Error(DescriptionRefused(SystemRefused { Call = "pa_context_connect"; Code = PulseStatus.code Access })))
        (described { answers with Server = Error(failing Connect Access) })

/// <summary>
/// When no server answers the default ALSA card names the output and nothing else is guessed.
/// </summary>
[<Fact>]
let ``when no server answers the default ALSA card names the output`` () =
    let fromAlsa = Ok { OutputDescription.unstated () with DeviceName = Some "HDA Intel PCH" }

    same
        fromAlsa
        (described { answers with Server = Error(failing Connect ConnectionRefused); Cards = Some cardsText })

    same
        fromAlsa
        (described
            { answers with
                Server = Error { FailedCall = Connect; Outcome = LibraryAbsent "libpulse.so.0" }
                Cards = Some cardsText })

    let twoCards =
        " 0 [PCH            ]: HDA-Intel - HDA Intel PCH\n 1 [HDMI           ]: HDA-Intel - HDA Intel HDMI\n"

    same fromAlsa (described { answers with Server = Error(failing Connect ConnectionRefused); Cards = Some twoCards })

    same
        (Ok { OutputDescription.unstated () with DeviceName = None })
        (described
            { answers with
                Server = Error(failing Connect ConnectionRefused)
                Cards = Some " 0 [PCH            ]: HDA-Intel - \n" })

    same
        (Error NoOutputDevice)
        (described { answers with Server = Error(failing Connect ConnectionRefused); Cards = Some " 0 [PCH" })

    same
        (Error NoOutputDevice)
        (described { answers with Server = Error(failing Connect ConnectionRefused); Cards = Some "" })

    same
        (Error NoOutputDevice)
        (described { answers with Server = Error(failing Connect ConnectionRefused); Cards = None })

    same
        (Error(DescriptionRefused(SystemAbsent "libpulse.so.0")))
        (described
            { answers with
                Server = Error { FailedCall = Connect; Outcome = LibraryAbsent "libpulse.so.0" }
                Cards = Some " 0 [PCH" })

    same
        (Error(DescriptionRefused(SystemRefused { Call = "pa_context_get_server_info"; Code = PulseStatus.code NoData })))
        (described
            { answers with
                Server = Error(failing ReadServer NoData)
                Cards = Some cardsText })

/// <summary>
/// The hardware's samples follow the sample format codes of the server, and an unknown or compressed code is not stated.
/// </summary>
[<Fact>]
let ``the hardware format follows the server's sample format`` () =
    let samples format =
        (descriptionOf { answers with Server = Ok(Some { sink with DescribedFormat = format }) }).HardwareSamples

    for format, expectedSamples in
        [ 0, WholeSamples 8
          3, WholeSamples 16
          4, WholeSamples 16
          5, FloatingSamples 32
          6, FloatingSamples 32
          7, WholeSamples 32
          8, WholeSamples 32
          9, WholeSamples 24
          10, WholeSamples 24
          11, WholeSamples 24
          12, WholeSamples 24
          1, SampleFormatNotStated
          2, SampleFormatNotStated
          -1, SampleFormatNotStated
          99, SampleFormatNotStated ] do
        same expectedSamples (samples format)

/// <summary>
/// The program is granted the sink's rate, up to two channels and float32.
/// </summary>
[<Fact>]
let ``the program is granted the sink's rate, up to two channels and float32`` () =
    let single =
        descriptionOf
            { answers with
                Server =
                    Ok(
                        Some
                            { sink with
                                DescribedRate = 44100
                                DescribedChannels = 1 }) }

    same
        (Some { ProgramFrequency = 44100<Hz>; ProgramChannels = 1; ProgramSamples = FloatingSamples 32 })
        single.Program

    same
        (Some { ProgramFrequency = 48000<Hz>; ProgramChannels = 2; ProgramSamples = FloatingSamples 32 })
        (descriptionOf { answers with Server = Ok(Some { sink with DescribedChannels = 6 }) }).Program

    same
        (Some 6)
        (descriptionOf { answers with Server = Ok(Some { sink with DescribedChannels = 6 }) }).HardwareChannels

    same
        None
        (descriptionOf { answers with Server = Ok(Some { sink with DescribedRate = 0 }) }).Program

/// <summary>
/// The chip is stated only for a built-in or PCI output whose card has exactly one codec file that is not an HDMI codec.
/// </summary>
[<Fact>]
let ``the chip is stated only when the card ties one non-HDMI codec to the output`` () =
    let withConnection connection =
        match connection with
        | Pci -> { sink with DescribedDeviceBus = Some "pci"; DescribedDeviceFormFactor = None }
        | Usb -> { sink with DescribedDeviceBus = Some "usb"; DescribedDeviceFormFactor = None }
        | Bluetooth -> { sink with DescribedDeviceBus = Some "bluetooth"; DescribedDeviceFormFactor = None }
        | OtherConnection word -> { sink with DescribedDeviceBus = Some word; DescribedDeviceFormFactor = None }
        | ConnectionNotStated -> { sink with DescribedDeviceBus = None; DescribedDeviceFormFactor = None }
        | BuiltIn
        | DisplayPort
        | Hdmi
        | AirPlay
        | Thunderbolt
        | Virtual
        | Aggregate -> sink

    same (ChipNamed("Realtek", "ALC1220")) (chipOf answers)
    same (ChipNamed("Realtek", "ALC1220")) (chipOf { answers with Server = Ok(Some(withConnection Pci)) })

    for connection in [ Usb; Bluetooth; OtherConnection "firewire"; ConnectionNotStated ] do
        same ChipNotStated (chipOf { answers with Server = Ok(Some(withConnection connection)) })

    same
        (ChipNamed("Realtek", "ALC1220"))
        (chipOf
            { answers with
                CodecFiles = Map [ 0, [ "codec#0"; "codec#1" ] ]
                Codecs = Map [ (0, "codec#0"), codecText; (0, "codec#1"), hdmiCodecText ] })

    same
        ChipNotStated
        (chipOf
            { answers with
                CodecFiles = Map [ 0, [ "codec#0" ] ]
                Codecs = Map [ (0, "codec#0"), hdmiCodecText ] })

    same
        ChipNotStated
        (chipOf
            { answers with
                CodecFiles = Map [ 0, [ "codec#0"; "codec#1" ] ]
                Codecs =
                    Map
                        [ (0, "codec#0"), codecText
                          (0, "codec#1"), "Codec: Realtek ALC892\nVendor Id: 0x10ec0892\n" ] })

    same
        ChipNotStated
        (chipOf
            { answers with
                CodecFiles = Map [ 0, [ "codec#0"; "codec#1" ] ]
                Codecs = Map [ (0, "codec#1"), codecText ] })

    same
        ChipNotStated
        (chipOf
            { answers with
                Codecs = Map [ (0, "codec#0"), "Vendor Id: 0x10ec1220\n" ] })

    same
        ChipNotStated
        (chipOf
            { answers with
                Codecs = Map [ (0, "codec#0"), "Codec: Realtek ALC1220\nVendor Id: 0x10ec12\n" ] })

    same
        ChipNotStated
        (chipOf
            { answers with
                Codecs = Map [ (0, "codec#0"), "Codec: Realtek ALC1220\nVendor Id: 0x10e\n" ] })

    same
        ChipNotStated
        (chipOf
            { answers with
                Codecs = Map [ (0, "codec#0"), "Codec: Realtek ALC1220\nVendor Id: 0x00000000\n" ] })

    same
        (ChipNumbered(0x10EC, 0x9999))
        (chipOf
            { answers with
                Codecs = Map [ (0, "codec#0"), "Codec: Realtek ALC9999\nVendor Id: 0x10ec9999\n" ] })

    same
        (ChipNamed("Realtek", "ALC1220"))
        (chipOf
            { answers with
                Codecs = Map [ (0, "codec#0"), "Codec: Realtek ALC1220\r\nVendor Id: 0x10EC1220\r\n" ] })

/// <summary>
/// The codec files are not read for an output that is not built in or PCI.
/// </summary>
[<Fact>]
let ``the codec files are not read for an output that is not built in or pci`` () =
    let calls, _, log =
        fake
            { answers with
                Server = Ok(Some { sink with DescribedDeviceBus = Some "usb"; DescribedDeviceFormFactor = None }) }

    match LinuxDescription.describeWith calls () with
    | Ok description -> same ChipNotStated description.Chip
    | Error fault -> Assert.Fail $"%A{fault}"

    same [ "server" ] (log ())

/// <summary>
/// The real reads answer a typed result and never throw, and a system without the library is the typed absence.
/// </summary>
[<Fact>]
let ``the real reads answer a typed result and never throw on a system without the libraries`` () =
    let outcome = LinuxDescription.describeWith DescriptionSystem.calls ()

    match OperatingSystem.IsLinux(), outcome with
    | false, Error(DescriptionRefused(SystemAbsent "libpulse.so.0")) -> ()
    | true, Ok description ->
        same true (description.Frequency |> Option.forall (fun frequency -> frequency > 0<Hz>))
        same true (description.HardwareChannels |> Option.forall (fun channels -> channels > 0))
    | true, Error NoOutputDevice -> ()
    | true, Error(DescriptionRefused(SystemAbsent _)) -> ()
    | true, Error(DescriptionRefused(SystemRefused _)) -> ()
    | _ -> Assert.Fail $"expected a typed result but got %A{outcome}"
