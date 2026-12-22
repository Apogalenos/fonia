module Fonia.Device.Windows.Tests.DescriptionTests

open Xunit
open Fonia
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support

/// <summary>
/// What a fake of the system answers.
/// </summary>
type private Answers =
    {
        /// The default device, or the failure of the read.
        Default: Result<unit, Failure>
        /// The endpoint's friendly name.
        Name: string option
        /// The endpoint's manufacturer.
        Maker: string option
        /// The endpoint's enumerator name.
        Enumerator: string option
        /// The endpoint's form factor.
        FormFactor: int option
        /// The endpoint's device format bytes.
        DeviceFormat: byte[] option
        /// The endpoint's device instance path.
        InstanceId: string option
        /// The endpoint's mix format.
        Mix: MixFormat option
        /// The endpoint's default device period in units of a hundred nanoseconds.
        Period: int64 option
    }

let private hardware =
    { Samples = IntegerPcm
      Channels = 2
      Rate = 44100
      ContainerBits = 32
      ValidBits = 24
      ChannelMask = 3u }

let private mix =
    { Samples = IeeeFloat
      Channels = 2
      Rate = 48000
      ContainerBits = 32
      ValidBits = 32
      ChannelMask = 3u }

let private deviceFormat = MixFormat.toBytes hardware

let private answers =
    { Default = Ok()
      Name = Some "Speakers (Realtek(R) Audio)"
      Maker = Some "Realtek"
      Enumerator = Some "HDAUDIO"
      FormFactor = Some 2
      DeviceFormat = Some deviceFormat
      InstanceId = Some "HDAUDIO\\FUNC_01&VEN_10EC&DEV_1220&SUBSYS_10438731&REV_1000"
      Mix = Some mix
      Period = Some 100000L }

let private expected =
    { DeviceName = Some "Speakers (Realtek(R) Audio)"
      DeviceMaker = Some "Realtek"
      Chip = ChipNamed("Realtek", "ALC1220")
      Connection = BuiltIn
      Frequency = Some 48000<Hz>
      HardwareSamples = WholeSamples 24
      HardwareChannels = Some 2
      Program =
        Some
            { ProgramFrequency = 48000<Hz>
              ProgramChannels = 2
              ProgramSamples = FloatingSamples 32 }
      HardwareBuffer = None
      Delay =
        Some
            { DelayFrames = 480
              DelayTime = 480.0<s> / 48000.0 } }

/// <summary>
/// A fake that answers what it is told.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The calls.</returns>
let private fake told =
    { WindowsDescriptionCalls.DefaultDevice = fun () -> told.Default
      NameOf = fun () -> told.Name
      MakerOf = fun () -> told.Maker
      EnumeratorOf = fun () -> told.Enumerator
      FormFactorOf = fun () -> told.FormFactor
      DeviceFormatOf = fun () -> told.DeviceFormat
      InstanceIdOf = fun () -> told.InstanceId
      MixFormatOf = fun () -> told.Mix
      DevicePeriodOf = fun () -> told.Period }

/// <summary>
/// What a fake that answers these is described as.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The answer of the description.</returns>
let private described told = WindowsDescription.describeWith (fake told) ()

/// <summary>
/// The chip of what a fake that answers these is described as.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The chip of the description.</returns>
let private chip told =
    match described told with
    | Ok description -> description.Chip
    | Error fault -> failwith $"%A{fault}"

/// <summary>
/// A refusal of a read with a status.
/// </summary>
/// <param name="status">The status.</param>
/// <returns>The failure.</returns>
let private refused status =
    { FailedCall = ReadEndpoint
      Outcome = Returned status }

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
    same (Ok { expected with DeviceName = None }) (described { answers with Name = None })
    same (Ok { expected with DeviceMaker = None }) (described { answers with Maker = None })

    same
        (Ok
            { expected with
                Connection = ConnectionNotStated
                Chip = ChipNotStated })
        (described { answers with Enumerator = None })

    same (Ok expected) (described { answers with FormFactor = None })
    same (Ok { expected with Chip = ChipNotStated }) (described { answers with InstanceId = None })

    same
        (Ok
            { expected with
                HardwareSamples = SampleFormatNotStated
                HardwareChannels = None })
        (described { answers with DeviceFormat = None })

    same
        (Ok
            { expected with
                Frequency = None
                Program = None
                Delay = None })
        (described { answers with Mix = None })

    same (Ok { expected with Delay = None }) (described { answers with Period = None })

/// <summary>
/// The frequency, the program format and the delay follow the mix format's rate and channels and the device period.
/// </summary>
[<Fact>]
let ``the program format is granted from the mix format's rate and channels`` () =
    same
        (Ok
            { expected with
                Frequency = Some 96000<Hz>
                Program =
                    Some
                        { ProgramFrequency = 96000<Hz>
                          ProgramChannels = 6
                          ProgramSamples = FloatingSamples 32 }
                Delay =
                    Some
                        { DelayFrames = 960
                          DelayTime = 960.0<s> / 96000.0 } })
        (described { answers with Mix = Some { mix with Rate = 96000; Channels = 6 } })

    same
        (Ok
            { expected with
                Frequency = Some 44101<Hz>
                Program =
                    Some
                        { ProgramFrequency = 44101<Hz>
                          ProgramChannels = 2
                          ProgramSamples = FloatingSamples 32 }
                Delay =
                    Some
                        { DelayFrames = 442
                          DelayTime = 442.0<s> / 44101.0 } })
        (described { answers with Mix = Some { mix with Rate = 44101 } })

/// <summary>
/// Every enumerator name and form factor has its connection, an unknown word is kept as stated and a blank one is not stated.
/// </summary>
[<Fact>]
let ``every connection word has its connection and an unknown one is kept as stated`` () =
    let connection enumerator formFactor =
        match described { answers with Enumerator = enumerator; FormFactor = formFactor } with
        | Ok description -> description.Connection
        | Error fault -> failwith $"%A{fault}"

    for enumerator, formFactor, expected in
        [ Some "HDAUDIO", Some 2, BuiltIn
          Some "INTELAUDIO", Some 2, BuiltIn
          Some "HDAUDIO", Some 9, Hdmi
          Some "INTELAUDIO", Some 9, Hdmi
          Some "USB", Some 2, Usb
          Some "BTHENUM", Some 2, Bluetooth
          Some "BTHHFENUM", Some 2, Bluetooth
          Some "ROOT", Some 2, Virtual
          Some "SWD", Some 2, Virtual
          Some "ACME", Some 2, OtherConnection "ACME"
          None, Some 9, ConnectionNotStated
          Some "   ", Some 2, ConnectionNotStated ] do
        same expected (connection enumerator formFactor)

/// <summary>
/// The chip is stated only for a built-in output whose device instance path is an HD Audio function's.
/// </summary>
[<Fact>]
let ``the chip is stated only when the endpoint's adapter is HD Audio`` () =
    same (ChipNamed("Realtek", "ALC1220")) (chip answers)
    same ChipNotStated (chip { answers with Enumerator = Some "USB" })
    same ChipNotStated (chip { answers with Enumerator = Some "HDAUDIO"; FormFactor = Some 9 })
    same ChipNotStated (chip { answers with Enumerator = Some "BTHENUM" })
    same ChipNotStated (chip { answers with Enumerator = Some "ROOT" })

    same
        (ChipNumbered(0x10EC, 0x9999))
        (chip { answers with InstanceId = Some "HDAUDIO\\FUNC_01&VEN_10EC&DEV_9999&SUBSYS_00000000&REV_1000" })

    same ChipNotStated (chip { answers with InstanceId = Some "USB\\VID_1234&DEV_5678" })
    same ChipNotStated (chip { answers with InstanceId = Some "HDAUDIO\\FUNC_02&VEN_10EC&DEV_1220" })
    same ChipNotStated (chip { answers with InstanceId = Some "HDAUDIO\\FUNC_01&VEN_10EC&DEV_122" })
    same ChipNotStated (chip { answers with InstanceId = Some "HDAUDIO\\FUNC_01&VEN_0000&DEV_0000" })

/// <summary>
/// An empty name, or one of blanks alone, is not stated.
/// </summary>
[<Fact>]
let ``an empty name is not stated`` () =
    for blank in [ ""; "   " ] do
        same
            (Ok
                { expected with
                    DeviceName = None
                    DeviceMaker = None })
            (described { answers with Name = Some blank; Maker = Some blank })

/// <summary>
/// No default device, a device of no channels and a device that is gone are the fault of no output device, and another refusal is told with the call and the status.
/// </summary>
[<Fact>]
let ``no default output is a typed fault`` () =
    same (Error NoOutputDevice) (described { answers with Default = Error(refused ElementNotFound) })
    same (Error NoOutputDevice) (described { answers with Default = Error(refused DeviceInvalidated) })
    same (Error NoOutputDevice) (described { answers with Default = Error(refused ServiceNotRunning) })
    same (Error NoOutputDevice) (described { answers with Mix = Some { mix with Channels = 0 } })

    same
        (Error(DescriptionRefused(SystemRefused { Call = "IMMDeviceEnumerator::GetDefaultAudioEndpoint"; Code = Hresult.code AccessDenied })))
        (described { answers with Default = Error(refused AccessDenied) })

    same
        (Error(DescriptionRefused(SystemAbsent "ole32.dll")))
        (described
            { answers with
                Default =
                    Error
                        { FailedCall = ReadEndpoint
                          Outcome = LibraryAbsent } })

/// <summary>
/// A rate of zero or less, a period of zero or less and a damaged or odd device format are not stated, and with them nothing that rests on them.
/// </summary>
[<Fact>]
let ``damaged and odd values are not stated`` () =
    same
        (Ok
            { expected with
                Frequency = None
                Program = None
                Delay = None })
        (described { answers with Mix = Some { mix with Rate = 0 } })

    same (Ok { expected with Delay = None }) (described { answers with Period = Some 0L })
    same (Ok { expected with Delay = None }) (described { answers with Period = Some -100000L })

    same
        (Ok
            { expected with
                HardwareSamples = SampleFormatNotStated
                HardwareChannels = None })
        (described { answers with DeviceFormat = Some(Array.empty) })

    same
        (Ok
            { expected with
                HardwareSamples = SampleFormatNotStated
                HardwareChannels = None })
        (described { answers with DeviceFormat = Some(deviceFormat |> Array.truncate 12) })

    same
        (Ok
            { expected with
                HardwareSamples = SampleFormatNotStated
                HardwareChannels = None })
        (described { answers with DeviceFormat = Some(MixFormat.toBytes { hardware with Channels = 0 }) })

    same
        (Ok
            { expected with
                HardwareSamples = SampleFormatNotStated
                HardwareChannels = None })
        (described { answers with DeviceFormat = Some(MixFormat.toBytes { hardware with Rate = 0 }) })

    same
        (Ok
            { expected with
                HardwareSamples = SampleFormatNotStated
                HardwareChannels = None })
        (described
            { answers with
                DeviceFormat =
                    Some(
                        Array.concat
                            [ deviceFormat |> Array.take 12
                              [| 99uy; 0uy |]
                              deviceFormat |> Array.skip 14 ]
                    ) })

    same
        (Ok
            { expected with
                HardwareSamples = FloatingSamples 32 })
        (described
            { answers with
                DeviceFormat =
                    Some(
                        MixFormat.toBytes
                            { hardware with
                                Samples = IeeeFloat
                                Rate = 48000
                                ValidBits = 32 }
                    ) })

    same
        (Ok
            { expected with
                HardwareSamples = SampleFormatNotStated
                HardwareChannels = Some 2 })
        (described
            { answers with
                DeviceFormat = Some(MixFormat.toBytes { hardware with Samples = OtherSamples 146 }) })
