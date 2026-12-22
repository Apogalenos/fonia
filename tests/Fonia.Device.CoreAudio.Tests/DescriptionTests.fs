module Fonia.Device.CoreAudio.Tests.DescriptionTests

open System
open Xunit
open Fonia
open Fonia.Device
open Fonia.Device.CoreAudio

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The number of four characters, the first in the high byte, as the frameworks write them.
/// </summary>
/// <param name="text">Four characters.</param>
/// <returns>The number.</returns>
let private four text =
    text |> Seq.fold (fun total letter -> (total <<< 8) ||| uint32 letter) 0u

/// <summary>
/// What a fake of the system answers.
/// </summary>
type private Answers =
    {
        /// The default device, or the failure of the read.
        Device: Result<uint32, Failure>
        /// The device's name.
        Name: string option
        /// Its maker.
        Maker: string option
        /// Its persistent identifier.
        Identifier: string option
        /// The transport's characters as a number.
        Transport: uint32 option
        /// Its rate.
        Rate: float option
        /// Its output channels.
        Channels: int option
        /// Its buffer.
        Frames: int option
        /// Its latency.
        Latency: int option
        /// Its safety offset.
        Safety: int option
        /// Its streams.
        Streams: StreamFormat list
        /// The codecs of the computer.
        Codecs: Codec list
    }

let private stream =
    { StreamNumber = 61u
      FormatCode = "lpcm"
      FloatingNumbers = false
      StreamChannels = 2
      SampleBits = 24 }

let private answers =
    { Device = Ok 113u
      Name = Some "Built-in Line Output"
      Maker = Some "Apple Inc."
      Identifier = Some "AppleHDAEngineOutput:1F,3,0,1,2:0"
      Transport = Some(four "bltn")
      Rate = Some 44100.0
      Channels = Some 2
      Frames = Some 512
      Latency = Some 30
      Safety = Some 10
      Streams = [ stream ]
      Codecs =
        [ { CodecLocation = "1F,3,0"
            CodecNumber = 283906592u } ] }

let private expected =
    { DeviceName = Some "Built-in Line Output"
      DeviceMaker = Some "Apple Inc."
      Chip = ChipNamed("Realtek", "ALC1220")
      Connection = BuiltIn
      Frequency = Some 44100<Hz>
      HardwareSamples = WholeSamples 24
      HardwareChannels = Some 2
      Program =
        Some
            { ProgramFrequency = 44100<Hz>
              ProgramChannels = 2
              ProgramSamples = FloatingSamples 32 }
      HardwareBuffer = Some 512
      Delay =
        Some
            { DelayFrames = 552
              DelayTime = 552.0<s> / 44100.0 } }

/// <summary>
/// A fake that answers what it is told, keeps the listener it is given and logs the watches.
/// </summary>
/// <param name="first">What it answers at first.</param>
/// <returns>The calls, the cell of the answers, the listeners' log and the listener last given.</returns>
let private fake first =
    let current = ref first
    let log = ref []
    let listener = ref None

    let named watch =
        match watch with
        | WatchDefaultOutput -> "default"
        | WatchAlive device -> $"alive {device}"
        | WatchRate device -> $"rate {device}"
        | WatchFormat number -> $"format {number}"

    let calls =
        { DefaultDevice = fun () -> current.Value.Device
          NameOf = fun _ -> current.Value.Name
          MakerOf = fun _ -> current.Value.Maker
          IdentifierOf = fun _ -> current.Value.Identifier
          TransportOf = fun _ -> current.Value.Transport
          RateOf = fun _ -> current.Value.Rate
          ChannelsOf = fun _ -> current.Value.Channels
          BufferOf = fun _ -> current.Value.Frames
          LatencyOf = fun _ -> current.Value.Latency
          SafetyOffsetOf = fun _ -> current.Value.Safety
          StreamsOf = fun _ -> current.Value.Streams
          Codecs = fun () -> current.Value.Codecs
          ListenTo =
            fun watch handler ->
                log.Value <- $"listen {named watch}" :: log.Value
                listener.Value <- Some handler
                Ok()
          UnlistenFrom =
            fun watch _ ->
                log.Value <- $"unlisten {named watch}" :: log.Value
                Ok() }

    calls, current, log, listener

/// <summary>
/// What a fake that answers these is described as.
/// </summary>
/// <param name="told">What it answers.</param>
/// <returns>The answer of the description.</returns>
let private described told =
    let calls, _, _, _ = fake told
    CoreAudioDescription.describeWith calls ()

/// <summary>
/// A refusal of a read with a status.
/// </summary>
/// <param name="status">The status.</param>
/// <returns>The failure.</returns>
let private refused status =
    { FailedCall = ReadDefaultOutput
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
    same (Ok { expected with Chip = ChipNotStated }) (described { answers with Identifier = None })

    same
        (Ok
            { expected with
                Connection = ConnectionNotStated
                Chip = ChipNotStated })
        (described { answers with Transport = None })

    same
        (Ok
            { expected with
                Frequency = None
                Program = None
                Delay = None })
        (described { answers with Rate = None })

    same
        (Ok
            { expected with
                HardwareChannels = Some 2
                Program = None })
        (described { answers with Channels = None })

    same (Ok { expected with HardwareBuffer = None; Delay = Some { DelayFrames = 40; DelayTime = 40.0<s> / 44100.0 } }) (described { answers with Frames = None })
    same (Ok { expected with Delay = Some { DelayFrames = 522; DelayTime = 522.0<s> / 44100.0 } }) (described { answers with Latency = None })
    same (Ok { expected with Delay = Some { DelayFrames = 542; DelayTime = 542.0<s> / 44100.0 } }) (described { answers with Safety = None })

    same
        (Ok
            { expected with
                HardwareSamples = SampleFormatNotStated
                HardwareChannels = None })
        (described { answers with Streams = [] })

    same (Ok { expected with Chip = ChipNotStated }) (described { answers with Codecs = [] })

    same
        (Ok { expected with Delay = None; HardwareBuffer = None })
        (described
            { answers with
                Frames = None
                Latency = None
                Safety = None })

/// <summary>
/// Every transport code has its connection, an unknown code is kept as stated and zero is not stated.
/// </summary>
[<Fact>]
let ``every transport code has its connection and an unknown one is kept as stated`` () =
    let connection code =
        match described { answers with Transport = Some code } with
        | Ok description -> description.Connection
        | Error fault -> failwith $"%A{fault}"

    for code, expected in
        [ "bltn", BuiltIn
          "usb ", Usb
          "dprt", DisplayPort
          "hdmi", Hdmi
          "blue", Bluetooth
          "blea", Bluetooth
          "airp", AirPlay
          "thun", Thunderbolt
          "pci ", Pci
          "virt", Virtual
          "grup", Aggregate
          "fgrp", Aggregate
          "zzzz", OtherConnection "zzzz" ] do
        same expected (connection (four code))

    same ConnectionNotStated (connection 0u)

/// <summary>
/// An empty name, or one of blanks alone, is not stated.
/// </summary>
[<Fact>]
let ``an empty name is not stated`` () =
    for empty in [ ""; "   " ] do
        same (Ok { expected with DeviceName = None; DeviceMaker = None }) (described { answers with Name = Some empty; Maker = Some empty })

/// <summary>
/// No default device, a device of no channels and a device that is gone are the fault of no output device, and another refusal is told with the call and the status.
/// </summary>
[<Fact>]
let ``no default output is a typed fault`` () =
    same (Error NoOutputDevice) (described { answers with Device = Ok 0u })
    same (Error NoOutputDevice) (described { answers with Channels = Some 0 })
    same (Error NoOutputDevice) (described { answers with Device = Error(refused BadObject) })
    same (Error NoOutputDevice) (described { answers with Device = Error(refused BadDevice) })

    same
        (Error(DescriptionRefused(SystemRefused { Call = "AudioObjectGetPropertyData"; Code = Status.code UnsupportedOperation })))
        (described { answers with Device = Error(refused UnsupportedOperation) })

    same
        (Error(DescriptionRefused(SystemAbsent "CoreAudio")))
        (described
            { answers with
                Device =
                    Error
                        { FailedCall = ReadDefaultOutput
                          Outcome = FrameworkAbsent } })

/// <summary>
/// The chip is stated only for a built-in output whose identifier places it where one codec is.
/// </summary>
[<Fact>]
let ``the chip is stated only when the registry ties a codec to the output`` () =
    let chip told =
        match described told with
        | Ok description -> description.Chip
        | Error fault -> failwith $"%A{fault}"

    for transport in [ "usb "; "dprt"; "blue"; "hdmi" ] do
        same ChipNotStated (chip { answers with Transport = Some(four transport) })

    same ChipNotStated (chip { answers with Identifier = Some "BuiltInSpeakerDevice" })
    same ChipNotStated (chip { answers with Identifier = Some "AppleHDAEngineOutput:1B,0,1,1:0" })
    same ChipNotStated (chip { answers with Identifier = Some "AppleHDAEngineOutput:" })
    same ChipNotStated (chip { answers with Codecs = [ { CodecLocation = "1F,3,1"; CodecNumber = 283906592u } ] })

    same
        (ChipNamed("Realtek", "ALC892"))
        (chip
            { answers with
                Codecs =
                    [ { CodecLocation = "1,0,0"; CodecNumber = 0x10EC1220u }
                      { CodecLocation = "1F,3,0"; CodecNumber = 0x10EC0892u } ] })

    same
        ChipNotStated
        (chip
            { answers with
                Codecs =
                    [ { CodecLocation = "1F,3,0"; CodecNumber = 0x10EC1220u }
                      { CodecLocation = "1F,3,0"; CodecNumber = 0x10EC0892u } ] })

    same (ChipNumbered(0x8086, 0x2816)) (chip { answers with Codecs = [ { CodecLocation = "1F,3,0"; CodecNumber = 0x80862816u } ] })
    same ChipNotStated (chip { answers with Codecs = [ { CodecLocation = "1F,3,0"; CodecNumber = 0u } ] })

/// <summary>
/// A rate of zero or less is not stated, and with it nothing that rests on it.
/// </summary>
[<Fact>]
let ``a rate of zero is not stated`` () =
    same
        (Ok
            { expected with
                Frequency = None
                Program = None
                Delay = None })
        (described { answers with Rate = Some 0.0 })

/// <summary>
/// The hardware's samples are stated when the streams are plain samples that agree.
/// </summary>
[<Fact>]
let ``streams that disagree or are not plain samples leave the hardware format not stated`` () =
    let samples streams =
        match described { answers with Streams = streams } with
        | Ok description -> description.HardwareSamples, description.HardwareChannels
        | Error fault -> failwith $"%A{fault}"

    same (WholeSamples 24, Some 4) (samples [ stream; { stream with StreamNumber = 62u } ])
    same (FloatingSamples 32, Some 2) (samples [ { stream with FloatingNumbers = true; SampleBits = 32 } ])
    same (SampleFormatNotStated, Some 4) (samples [ stream; { stream with SampleBits = 16 } ])
    same (SampleFormatNotStated, Some 2) (samples [ { stream with FormatCode = "cac3" } ])
    same (SampleFormatNotStated, Some 2) (samples [ { stream with SampleBits = 0 } ])
    same (WholeSamples 24, None) (samples [ { stream with StreamChannels = 0 } ])

/// <summary>
/// The bit rate is the product of the hardware's bits, channels and frequency, and nothing when one is missing.
/// </summary>
[<Fact>]
let ``the bit rate follows from the hardware format`` () =
    same (Some 2116800L) (OutputDescription.bitRate expected)
    same None (OutputDescription.bitRate { expected with HardwareChannels = None })
    same None (OutputDescription.bitRate { expected with HardwareSamples = SampleFormatNotStated })
    same None (OutputDescription.bitRate (OutputDescription.unstated ()))

/// <summary>
/// The codec number of this kind of computer names its chip.
/// </summary>
[<Fact>]
let ``a codec number names its chip when both numbers are known`` () =
    same (ChipNamed("Realtek", "ALC1220")) (AudioChip.ofCodec 283906592u)
    same (ChipNumbered(0x10EC, 0x9999)) (AudioChip.ofCodec 0x10EC9999u)
    same ChipNotStated (AudioChip.ofCodec 0u)

/// <summary>
/// A change that alters the description is told once, an unrelated notice tells nothing, a change of the default device moves the watches, and nothing is told after stopping.
/// </summary>
[<Fact>]
let ``a change of the output is told once and nothing after the stop`` () =
    let calls, current, log, listener = fake answers
    let told = ref []

    match CoreAudioDescription.followWith calls (fun now -> told.Value <- now :: told.Value) with
    | Error fault -> failwith $"%A{fault}"
    | Ok stop ->
        same [ "listen default"; "listen rate 113"; "listen alive 113"; "listen format 61" ] (List.rev log.Value)
        let notice () = listener.Value.Value.Invoke(1u, 1u, 0n, 0n) |> ignore
        notice ()
        same [] told.Value

        current.Value <- { answers with Rate = Some 48000.0 }
        notice ()
        notice ()

        let at48 =
            { expected with
                Frequency = Some 48000<Hz>
                Program = Some { expected.Program.Value with ProgramFrequency = 48000<Hz> }
                Delay = Some { DelayFrames = 552; DelayTime = 552.0<s> / 48000.0 } }

        same [ Ok at48 ] told.Value

        current.Value <-
            { current.Value with
                Device = Ok 200u
                Name = Some "Other"
                Streams = [ { stream with StreamNumber = 70u } ] }

        log.Value <- []
        notice ()
        same [ Ok { at48 with DeviceName = Some "Other" }; Ok at48 ] told.Value

        same
            [ "unlisten rate 113"; "unlisten alive 113"; "unlisten format 61"; "listen rate 200"; "listen alive 200"; "listen format 70" ]
            (List.rev log.Value)

        current.Value <- { current.Value with Device = Ok 0u }
        notice ()
        same (Error NoOutputDevice) told.Value.Head
        log.Value <- []
        stop ()
        stop ()
        same [ "unlisten default" ] (List.rev log.Value)
        current.Value <- answers
        notice ()
        same 3 told.Value.Length

/// <summary>
/// The real default output is read and only what holds on every machine is asserted; nothing is opened and nothing sounds.
/// </summary>
[<Fact>]
let ``the real default output of this Mac is read`` () =
    if OperatingSystem.IsMacOS() then
        match CoreAudioDescription.describeWith System.description () with
        | Error fault -> same NoOutputDevice fault
        | Ok description ->
            Assert.True(description.Frequency |> Option.forall (fun frequency -> frequency > 0<Hz>))
            Assert.True(description.HardwareChannels |> Option.forall (fun channels -> channels > 0))
            Assert.True(description.HardwareBuffer |> Option.forall (fun frames -> frames > 0))
            Assert.True(description.Delay |> Option.forall (fun delay -> delay.DelayFrames > 0 && delay.DelayTime > 0.0<s>))
