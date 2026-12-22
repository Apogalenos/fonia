module Fonia.Device.Ios.Tests.DescriptionTests

open Xunit
open Fonia
open Fonia.Device
open Fonia.Device.Ios
open Fonia.Device.Ios.Tests.FakeSystem

/// <summary>
/// What a fake of the session's description reads answers.
/// </summary>
type private Answers =
    {
        /// What the session claims, or why it could not be read.
        Session: Result<SessionReading, IosFailure>
        /// The type of the current route's output port.
        PortType: string option
        /// The name of the current route's output port.
        PortName: string option
    }

let private session =
    {
        ClaimedRate = 48000.0
        BufferSeconds = 0.01
        LatencySeconds = 0.0001
        OutputChannels = 2
        Route = "BuiltInSpeaker Speaker"
    }

let private answers =
    {
        Session = Ok session
        PortType = Some "BuiltInSpeaker"
        PortName = Some "Speaker"
    }

let private expected =
    {
        DeviceName = Some "Speaker"
        DeviceMaker = None
        Chip = ChipNotStated
        Connection = BuiltIn
        Frequency = Some 48000<Hz>
        HardwareSamples = SampleFormatNotStated
        HardwareChannels = Some 2
        Program =
            Some
                {
                    ProgramFrequency = 48000<Hz>
                    ProgramChannels = 2
                    ProgramSamples = FloatingSamples 32
                }
        HardwareBuffer = Some 480
        Delay =
            Some
                {
                    DelayFrames = 485
                    DelayTime = 485.0<s> / 48000.0
                }
    }

/// <summary>
/// What a fake that answers these is described as.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The answer of the description.</returns>
let private described told =
    IosDescription.describeWith
        { Session = fun () -> told.Session
          PortType = fun () -> told.PortType
          PortName = fun () -> told.PortName }
        ()

/// <summary>
/// Every property known gives exactly the description written by hand.
/// </summary>
[<Fact>]
let ``every property known gives the description written by hand`` () = same (Ok expected) (described answers)

/// <summary>
/// Each property the session refuses or does not give becomes its not stated case and the rest stands.
/// </summary>
[<Fact>]
let ``each property the session refuses or does not give is not stated and the rest stands`` () =
    same (Ok { expected with DeviceName = None }) (described { answers with PortName = None })
    same (Ok { expected with Connection = ConnectionNotStated }) (described { answers with PortType = None })

    same
        (Ok
            {
                expected with
                    Frequency = None
                    Program = None
                    HardwareBuffer = None
                    Delay = None
            })
        (described { answers with Session = Ok { session with ClaimedRate = 0.0 } })

    same
        (Ok
            {
                expected with
                    Frequency = None
                    Program = None
                    HardwareBuffer = None
                    Delay = None
            })
        (described { answers with Session = Ok { session with ClaimedRate = -48000.0 } })

    same
        (Ok
            {
                expected with
                    Frequency = None
                    Program = None
                    HardwareBuffer = None
                    Delay = None
            })
        (described { answers with Session = Ok { session with ClaimedRate = nan } })

    same
        (Ok
            {
                expected with
                    Frequency = None
                    Program = None
                    HardwareBuffer = None
                    Delay = None
            })
        (described { answers with Session = Ok { session with ClaimedRate = infinity } })

    same
        (Ok
            {
                expected with
                    HardwareBuffer = None
                    Delay =
                        Some
                            {
                                DelayFrames = 5
                                DelayTime = 5.0<s> / 48000.0
                            }
            })
        (described { answers with Session = Ok { session with BufferSeconds = 0.0 } })

    same
        (Ok
            {
                expected with
                    Delay =
                        Some
                            {
                                DelayFrames = 480
                                DelayTime = 480.0<s> / 48000.0
                            }
            })
        (described { answers with Session = Ok { session with LatencySeconds = 0.0 } })

    same
        (Ok { expected with HardwareBuffer = None; Delay = None })
        (described
            { answers with
                Session =
                    Ok
                        { session with
                            BufferSeconds = 0.0
                            LatencySeconds = 0.0 } })

    same
        (Ok
            {
                expected with
                    HardwareBuffer = None
                    Delay =
                        Some
                            {
                                DelayFrames = 5
                                DelayTime = 5.0<s> / 48000.0
                            }
            })
        (described { answers with Session = Ok { session with BufferSeconds = nan } })

    same
        (Ok
            {
                expected with
                    Delay =
                        Some
                            {
                                DelayFrames = 480
                                DelayTime = 480.0<s> / 48000.0
                            }
            })
        (described { answers with Session = Ok { session with LatencySeconds = nan } })

    same
        (Ok
            {
                expected with
                    Delay =
                        Some
                            {
                                DelayFrames = 480
                                DelayTime = 480.0<s> / 48000.0
                            }
            })
        (described { answers with Session = Ok { session with LatencySeconds = infinity } })

/// <summary>
/// Every port type the system can say has its connection, an unknown one is kept as stated and a blank one is not stated.
/// </summary>
[<Fact>]
let ``every connection word has its connection and an unknown one is kept as stated`` () =
    let connection portType =
        match described { answers with PortType = portType } with
        | Ok description -> description.Connection
        | Error fault -> failwith $"%A{fault}"

    for word, expectedConnection in
        [ Some "BuiltInSpeaker", BuiltIn
          Some "BuiltInReceiver", BuiltIn
          Some "Headphones", OtherConnection "Headphones"
          Some "BluetoothA2DPOutput", Bluetooth
          Some "BluetoothLE", Bluetooth
          Some "BluetoothHFP", Bluetooth
          Some "AirPlay", AirPlay
          Some "HDMI", Hdmi
          Some "USBAudio", Usb
          Some "CarAudio", OtherConnection "CarAudio"
          Some "  ", ConnectionNotStated
          None, ConnectionNotStated ] do
        same expectedConnection (connection word)

/// <summary>
/// An empty name, or one of blanks alone, is not stated.
/// </summary>
[<Fact>]
let ``an empty name is not stated`` () =
    for empty in [ ""; "   " ] do
        same (Ok { expected with DeviceName = None }) (described { answers with PortName = Some empty })

/// <summary>
/// No output channels is the fault of no output device, and a refused session is told with its call and number.
/// </summary>
[<Fact>]
let ``no default output is a typed fault`` () =
    same (Error NoOutputDevice) (described { answers with Session = Ok { session with OutputChannels = 0 } })
    same (Error NoOutputDevice) (described { answers with Session = Ok { session with OutputChannels = -2 } })

    same
        (Error(DescriptionRefused(SystemAbsent "AVFoundation")))
        (described { answers with Session = Error { Call = ReadSession; Cause = LibraryAbsent } })

    same
        (Error(DescriptionRefused(SystemRefused { Call = "AVAudioSession.properties"; Code = 7 })))
        (described { answers with Session = Error { Call = ReadSession; Cause = SessionRefused 7 } })

/// <summary>
/// The frequency, the program, the buffer and the delay follow the session's rate, channels, buffer duration and latency.
/// </summary>
[<Fact>]
let ``the program, the buffer and the delay follow the session's figures`` () =
    same
        (Ok
            {
                expected with
                    Frequency = Some 96000<Hz>
                    HardwareChannels = Some 6
                    Program =
                        Some
                            {
                                ProgramFrequency = 96000<Hz>
                                ProgramChannels = 2
                                ProgramSamples = FloatingSamples 32
                            }
                    HardwareBuffer = Some 480
                    Delay =
                        Some
                            {
                                DelayFrames = 500
                                DelayTime = 500.0<s> / 96000.0
                            }
            })
        (described
            { answers with
                Session =
                    Ok
                        { session with
                            ClaimedRate = 96000.0
                            OutputChannels = 6
                            BufferSeconds = 0.005
                            LatencySeconds = 0.0002 } })

    same
        (Ok
            {
                expected with
                    Frequency = Some 44101<Hz>
                    HardwareChannels = Some 1
                    Program =
                        Some
                            {
                                ProgramFrequency = 44101<Hz>
                                ProgramChannels = 1
                                ProgramSamples = FloatingSamples 32
                            }
                    HardwareBuffer = Some 441
                    Delay =
                        Some
                            {
                                DelayFrames = 442
                                DelayTime = 442.0<s> / 44101.0
                            }
            })
        (described
            { answers with
                Session =
                    Ok
                        { session with
                            ClaimedRate = 44101.0
                            OutputChannels = 1
                            LatencySeconds = 0.0 } })

    same
        (Ok
            {
                expected with
                    Frequency = Some 44100<Hz>
                    Program = Some { expected.Program.Value with ProgramFrequency = 44100<Hz> }
                    HardwareBuffer = Some 441
                    Delay =
                        Some
                            {
                                DelayFrames = 446
                                DelayTime = 446.0<s> / 44100.0
                            }
            })
        (described { answers with Session = Ok { session with ClaimedRate = 44100.4 } })

/// <summary>
/// An output over USB, HDMI or another port never states the hardware's samples or a chip.
/// </summary>
[<Fact>]
let ``the hardware samples and the chip are never stated`` () =
    for portType in [ "USBAudio"; "HDMI"; "BluetoothA2DPOutput"; "BuiltInSpeaker" ] do
        match described { answers with PortType = Some portType } with
        | Error fault -> Assert.Fail $"%A{fault}"
        | Ok description ->
            same ChipNotStated description.Chip
            same SampleFormatNotStated description.HardwareSamples
