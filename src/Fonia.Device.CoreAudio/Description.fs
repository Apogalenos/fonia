namespace Fonia.Device.CoreAudio

open System
open System.Runtime.InteropServices
open System.Text.RegularExpressions
open Fonia
open Fonia.Output
open Fonia.Device

module CoreAudioDescription =

    /// <summary>
    /// The four characters of a number, the high byte first.
    /// </summary>
    /// <param name="number">The number.</param>
    /// <returns>The characters.</returns>
    let private characters number =
        String [| for shift in [ 24; 16; 8; 0 ] -> char ((number >>> shift) &&& 255u) |]

    /// <summary>
    /// The connection a transport code states.
    /// </summary>
    /// <param name="transport">The code, when the system states one.</param>
    /// <returns>The connection; an unknown code is kept as stated.</returns>
    let private connectionOf transport =
        match transport with
        | None
        | Some 0u -> ConnectionNotStated
        | Some number ->
            match characters number with
            | "bltn" -> BuiltIn
            | "usb " -> Usb
            | "dprt" -> DisplayPort
            | "hdmi" -> Hdmi
            | "blue"
            | "blea" -> Bluetooth
            | "airp" -> AirPlay
            | "thun" -> Thunderbolt
            | "pci " -> Pci
            | "virt" -> Virtual
            | "grup"
            | "fgrp" -> Aggregate
            | unknown -> OtherConnection unknown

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
    /// The samples of one stream.
    /// </summary>
    /// <param name="stream">The stream.</param>
    /// <returns>Its format when it is plain samples of a stated size.</returns>
    let private samplesOf stream =
        match stream.FormatCode, stream.SampleBits, stream.FloatingNumbers with
        | "lpcm", bits, true when bits > 0 -> FloatingSamples bits
        | "lpcm", bits, false when bits > 0 -> WholeSamples bits
        | _ -> SampleFormatNotStated

    /// <summary>
    /// The place in the registry of the codec behind a built-in output's identifier.
    /// </summary>
    /// <param name="identifier">The device's persistent identifier.</param>
    /// <returns>The device, function and address of the codec, when the identifier carries them.</returns>
    /// <remarks>The identifier of Apple's High Definition Audio driver is its name, a colon, then the codec's place followed by the numbers of the engine.</remarks>
    let private (|CodecPlace|_|) identifier =
        let found = Regex.Match(string identifier, "^AppleHDAEngineOutput:([^,:]+,[^,:]+,[^,:]+)[,:]")

        match found.Success with
        | true -> Some found.Groups[1].Value
        | false -> None

    /// <summary>
    /// The chip behind an output.
    /// </summary>
    /// <param name="connection">How the output is connected.</param>
    /// <param name="identifier">The device's persistent identifier.</param>
    /// <param name="codecs">What reads the codecs of the computer.</param>
    /// <returns>The chip of the one codec at the place a built-in output's identifier states; otherwise not stated.</returns>
    let private chipOf connection identifier codecs =
        match connection, identifier with
        | BuiltIn, Some(CodecPlace place) ->
            match codecs () |> List.filter (fun codec -> codec.CodecLocation = place) with
            | [ codec ] -> AudioChip.ofCodec codec.CodecNumber
            | _ -> ChipNotStated
        | _ -> ChipNotStated

    /// <summary>
    /// The description of a device that is there.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <param name="device">The device.</param>
    /// <param name="channels">The channels its output streams have, when stated.</param>
    /// <returns>The description.</returns>
    let private description calls device channels =
        let connection = connectionOf (calls.TransportOf device)

        let rate =
            calls.RateOf device |> Option.map (round >> int) |> Option.filter (fun rate -> rate > 0)

        let streams = calls.StreamsOf device

        let reading =
            { DeviceId = device
              NominalRate = rate |> Option.map float |> Option.defaultValue 0.0
              OutputChannels = defaultArg channels 0
              BufferFrames = defaultArg (calls.BufferOf device) 0
              LatencyFrames = defaultArg (calls.LatencyOf device) 0
              SafetyOffsetFrames = defaultArg (calls.SafetyOffsetOf device) 0
              Alive = true }

        { DeviceName = meaningful (calls.NameOf device)
          DeviceMaker = meaningful (calls.MakerOf device)
          Chip = chipOf connection (calls.IdentifierOf device) calls.Codecs
          Connection = connection
          Frequency = rate |> Option.map (fun hertz -> hertz * 1<Hz>)
          HardwareSamples =
            match streams |> List.map samplesOf |> List.distinct with
            | [ one ] -> one
            | _ -> SampleFormatNotStated
          HardwareChannels =
            match streams |> List.sumBy _.StreamChannels with
            | 0 -> None
            | total -> Some total
          Program =
            Option.map2
                (fun _ _ ->
                    let granted = Request.grant (Request.automatic 7UL) (Offer.destination reading)

                    { ProgramFrequency = granted.GrantedRate * 1<Hz>
                      ProgramChannels = granted.GrantedChannels
                      ProgramSamples = FloatingSamples 32 })
                rate
                channels
          HardwareBuffer =
            match reading.BufferFrames with
            | frames when frames > 0 -> Some frames
            | _ -> None
          Delay =
            rate
            |> Option.bind (fun hertz ->
                match Offer.latency 0 reading with
                | LatencyReported latency ->
                    let frames = Latency.frames hertz latency

                    Some
                        { DelayFrames = frames
                          DelayTime = float frames / float hertz * 1.0<s> }
                | LatencyNotReported
                | LatencyNotYetKnown -> None) }

    /// <summary>
    /// What reads the details of the default output device.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <returns>A function that reads them, or says why not. It opens and starts nothing.</returns>
    /// <remarks>A property the system refuses is not stated in the description and is no fault of the whole. A device of no channel, no default device and a device the system has lost are no output device.</remarks>
    let describeWith calls =
        fun () ->
            match calls.DefaultDevice() with
            | Error failure ->
                match CoreAudioDevice.systemFault failure with
                | DeviceGone -> Error NoOutputDevice
                | fault -> Error(DescriptionRefused fault)
            | Ok 0u -> Error NoOutputDevice
            | Ok device ->
                match calls.ChannelsOf device with
                | Some 0 -> Error NoOutputDevice
                | channels -> Ok(description calls device channels)

    /// <summary>
    /// The properties of the default device that a change of its description goes with.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <returns>The watches of the default device now; none when there is none.</returns>
    let private watchesOfDevice calls =
        match calls.DefaultDevice() with
        | Ok device when device <> 0u ->
            [ yield WatchRate device
              yield WatchAlive device
              for stream in calls.StreamsOf device do
                  yield WatchFormat stream.StreamNumber ]
        | _ -> []

    /// <summary>
    /// What tells a program the description again when the default output or its format changes.
    /// </summary>
    /// <param name="calls">The system's reads.</param>
    /// <returns>A function that takes what is told, and returns what stops the telling.</returns>
    /// <remarks>
    /// The program is told once for each change that alters the description, on a thread of the system's, never after the stop has returned. A handler that throws there ends the process, as any exception out of a system's thread does. The watches follow the default device.
    /// </remarks>
    let followWith calls =
        let describe = describeWith calls

        fun notify ->
            let gate = obj ()
            let listener = ref None
            let watched = ref []
            let last = ref (Error NoOutputDevice)
            let stopped = ref false

            /// <summary>
            /// Moves the watches of the device to the default device now.
            /// </summary>
            /// <param name="handler">The listener.</param>
            let rewatch handler =
                let wanted = watchesOfDevice calls

                watched.Value
                |> List.except wanted
                |> List.iter (fun watch -> calls.UnlistenFrom watch handler |> ignore)

                wanted
                |> List.except watched.Value
                |> List.iter (fun watch -> calls.ListenTo watch handler |> ignore)

                watched.Value <- wanted

            /// <summary>
            /// Reads the description again and tells it when it is not the one told last.
            /// </summary>
            let react () =
                lock gate (fun () ->
                    match stopped.Value, listener.Value with
                    | false, Some handler ->
                        rewatch handler
                        let now = describe ()

                        if now <> last.Value then
                            last.Value <- now
                            notify now
                    | _ -> ())

            let handler =
                PropertyListener(fun _ _ _ _ ->
                    react ()
                    0)

            match calls.ListenTo WatchDefaultOutput handler with
            | Error failure -> Error(DescriptionRefused(CoreAudioDevice.systemFault failure))
            | Ok() ->
                let kept = GCHandle.Alloc handler

                lock gate (fun () ->
                    listener.Value <- Some handler
                    rewatch handler
                    last.Value <- describe ())

                Ok(fun () ->
                    lock gate (fun () ->
                        if not stopped.Value then
                            stopped.Value <- true

                            WatchDefaultOutput :: watched.Value
                            |> List.iter (fun watch -> calls.UnlistenFrom watch handler |> ignore)

                            kept.Free()))
