namespace Fonia.Device.Ios

open System
open Fonia
open Fonia.Output
open Fonia.Device
open Fonia.Device.CoreAudio

/// <summary>
/// What reads the details of the iOS output without activating the session or opening a unit.
/// </summary>
/// <remarks>
/// The real reads are made by `IosSystem.description`; a test makes another that answers what it is told.
/// </remarks>
[<NoEquality; NoComparison>]
type IosDescriptionCalls =
    {
        /// What the session claims, or why it could not be read.
        Session: unit -> Result<SessionReading, IosFailure>
        /// The type of the current route's output port, when there is one.
        PortType: unit -> string option
        /// The name of the current route's output port, when there is one.
        PortName: unit -> string option
    }

module IosDescription =

    /// <summary>
    /// A name the session states, when it is more than blanks.
    /// </summary>
    /// <param name="stated">What the session states.</param>
    /// <returns>The name without surrounding blanks, or nothing when it is empty or only blanks.</returns>
    let private meaningful stated =
        stated
        |> Option.map string
        |> Option.filter (String.IsNullOrWhiteSpace >> not)
        |> Option.map (fun text -> text.Trim())

    /// <summary>
    /// The connection an output port type states.
    /// </summary>
    /// <param name="portType">The port type, when the session states one.</param>
    /// <returns>Built-in for the speaker and receiver, Headphones as stated, Bluetooth for the Bluetooth outputs, AirPlay, HDMI or USB by their names, an unknown port type as stated and a blank one not stated.</returns>
    let private connectionOf portType =
        match meaningful portType with
        | Some "BuiltInSpeaker"
        | Some "BuiltInReceiver" -> BuiltIn
        | Some "Headphones" -> OtherConnection "Headphones"
        | Some "BluetoothA2DPOutput"
        | Some "BluetoothLE"
        | Some "BluetoothHFP" -> Bluetooth
        | Some "AirPlay" -> AirPlay
        | Some "HDMI" -> Hdmi
        | Some "USBAudio" -> Usb
        | Some other -> OtherConnection other
        | None -> ConnectionNotStated

    /// <summary>
    /// The frequency the session's rate states, rounded to whole hertz.
    /// </summary>
    /// <param name="claimed">The session's rate in hertz.</param>
    /// <returns>The rounded rate, when it is positive and finite and rounds above zero; nothing otherwise.</returns>
    let private frequencyOf claimed =
        match Double.IsFinite claimed && claimed > 0.0 with
        | false -> None
        | true ->
            match int (round claimed) with
            | hertz when hertz > 0 -> Some hertz
            | _ -> None

    /// <summary>
    /// The buffer frames the session's IO buffer duration states at the frequency.
    /// </summary>
    /// <param name="rate">The frequency, when stated.</param>
    /// <param name="seconds">The session's IO buffer duration in seconds.</param>
    /// <returns>The rounded frames, when the frequency and duration are positive and the frames above zero; nothing otherwise.</returns>
    let private bufferOf rate seconds =
        match rate, Double.IsFinite seconds && seconds > 0.0 with
        | Some hertz, true ->
            match int (round (seconds * float hertz)) with
            | frames when frames > 0 -> Some frames
            | _ -> None
        | Some _, false
        | None, _ -> None

    /// <summary>
    /// The format a program is granted when it opens the output with an automatic request at the session's rate and channels.
    /// </summary>
    /// <param name="rate">The frequency, when stated.</param>
    /// <param name="channels">The output channels, when stated.</param>
    /// <returns>The rate, up to two channels and float32, when the frequency and channels are stated.</returns>
    let private programOf rate channels =
        match rate, channels with
        | Some hertz, Some count ->
            let reading =
                { DeviceId = 0u
                  NominalRate = float hertz
                  OutputChannels = count
                  BufferFrames = 0
                  LatencyFrames = 0
                  SafetyOffsetFrames = 0
                  Alive = true }

            let granted = Request.grant (Request.automatic 7UL) (Offer.destination reading)

            Some
                { ProgramFrequency = granted.GrantedRate * 1<Hz>
                  ProgramChannels = granted.GrantedChannels
                  ProgramSamples = FloatingSamples 32 }
        | Some _, None
        | None, _ -> None

    /// <summary>
    /// The delay the session's latency figures state at the frequency.
    /// </summary>
    /// <param name="rate">The frequency, when stated.</param>
    /// <param name="session">What the session claims.</param>
    /// <returns>The figures added and rounded up to frames at the frequency, and those frames in seconds, when the frequency is stated and the session reports a latency.</returns>
    let private delayOf rate session =
        match rate, Session.latency session with
        | Some hertz, LatencyReported latency ->
            let frames = Latency.frames hertz latency

            match frames > 0 with
            | true ->
                Some
                    { DelayFrames = frames
                      DelayTime = float frames / float hertz * 1.0<s> }
            | false -> None
        | Some _, LatencyNotReported
        | Some _, LatencyNotYetKnown
        | None, LatencyReported _
        | None, LatencyNotReported
        | None, LatencyNotYetKnown -> None

    /// <summary>
    /// What reads the details of the default output device.
    /// </summary>
    /// <param name="calls">The session's reads.</param>
    /// <returns>A function that reads them, or says why not. It activates nothing, opens no unit and makes no sound.</returns>
    /// <remarks>
    /// Each property the session does not state is not stated in the description and is no fault of the whole. The hardware's sample format and the chip are not stated. A session with no output channel, a session that is gone and an absent framework are faults of the whole.
    /// </remarks>
    let describeWith calls =
        fun () ->
            match calls.Session() with
            | Error failure ->
                match IosControl.systemFault failure with
                | DeviceGone -> Error NoOutputDevice
                | fault -> Error(DescriptionRefused fault)
            | Ok session ->
                match session.OutputChannels with
                | channels when channels <= 0 -> Error NoOutputDevice
                | channels ->
                    let rate = frequencyOf session.ClaimedRate
                    let outputChannels = Some channels

                    Ok
                        { DeviceName = meaningful (calls.PortName())
                          DeviceMaker = None
                          Chip = ChipNotStated
                          Connection = connectionOf (calls.PortType())
                          Frequency = rate |> Option.map (fun hertz -> hertz * 1<Hz>)
                          HardwareSamples = SampleFormatNotStated
                          HardwareChannels = outputChannels
                          Program = programOf rate outputChannels
                          HardwareBuffer = bufferOf rate session.BufferSeconds
                          Delay = delayOf rate session }
