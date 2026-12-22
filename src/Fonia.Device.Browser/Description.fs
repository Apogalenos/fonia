namespace Fonia.Device.Browser

open System
open Fonia
open Fonia.Output
open Fonia.Device

/// <summary>
/// What a page states of an audio context made for describing the output.
/// </summary>
type BrowserContextReading =
    {
        /// The context's sample rate in hertz.
        ContextRate: int
        /// The destination's greatest channel count.
        ContextChannels: int
        /// The context's base latency in seconds.
        ContextBaseLatency: float
        /// The context's output latency in seconds.
        ContextOutputLatency: float
    }

/// <summary>
/// What reads the details of the browser's output without starting it.
/// </summary>
/// <remarks>
/// The real reads are made by `BrowserSystem.descriptionOf`; a test makes another that answers what it is told. Making a context connects no node and starts nothing, so it makes no sound.
/// </remarks>
[<NoEquality; NoComparison>]
type BrowserDescriptionCalls =
    {
        /// Makes a suspended context and reads what the page states of it, or why the page could not.
        Output: unit -> Result<BrowserContextReading, PageFault>
    }

module BrowserDescription =

    /// <summary>
    /// The fault a page's refusal comes to in a description.
    /// </summary>
    /// <param name="fault">The page's refusal.</param>
    /// <returns>The absence of the audio context or worklet as an absent system, and every other refusal with its case and reason.</returns>
    let private faultOf fault =
        match fault with
        | AudioNotAvailable -> SystemAbsent "AudioContext"
        | WorkletNotAvailable -> SystemAbsent "AudioWorklet"
        | ContextRefused reason -> DeviceFaulted("ContextRefused", reason)
        | ModuleRefused reason -> DeviceFaulted("ModuleRefused", reason)
        | NodeRefused reason -> DeviceFaulted("NodeRefused", reason)
        | ShapeRefused _ -> DeviceFaulted("ShapeRefused", "the shape was refused")
        | PageRefused reason -> DeviceFaulted("PageRefused", reason)

    /// <summary>
    /// The format a program is granted when it opens the context with an automatic request.
    /// </summary>
    /// <param name="reading">What the page states of the context.</param>
    /// <returns>The context's rate, up to two channels and float32, when the rate and channels are positive.</returns>
    let private programOf reading =
        match reading.ContextRate > 0, reading.ContextChannels > 0 with
        | true, true ->
            let destination =
                { RatesOffered = OnlyRate reading.ContextRate
                  NaturalRate = reading.ContextRate
                  ChannelsOffered = max 1 reading.ContextChannels
                  NaturalChannels = min 2 (max 1 reading.ContextChannels)
                  EncodingsOffered = [ FloatingPoint32 ]
                  NaturalEncoding = FloatingPoint32 }

            let granted = Request.grant (Request.automatic 7UL) destination

            Some
                { ProgramFrequency = granted.GrantedRate * 1<Hz>
                  ProgramChannels = granted.GrantedChannels
                  ProgramSamples = FloatingSamples 32 }
        | false, _
        | _, false -> None

    /// <summary>
    /// The delay the context's base and output latencies state at its rate.
    /// </summary>
    /// <param name="rate">The context's rate, when stated.</param>
    /// <param name="baseLatency">The context's base latency in seconds.</param>
    /// <param name="outputLatency">The context's output latency in seconds.</param>
    /// <returns>The figures added and rounded up to frames at the rate, and those frames in seconds, when any figure is positive and finite.</returns>
    let private delayOf rate baseLatency outputLatency =
        let figures =
            [ { Covers = Buffer; Amount = InSeconds baseLatency }
              { Covers = Device; Amount = InSeconds outputLatency } ]
            |> List.filter (fun figure ->
                match figure.Amount with
                | InSeconds seconds -> Double.IsFinite seconds && seconds > 0.0
                | InFrames _ -> false)

        match rate, Latency.create figures with
        | Some hertz, Ok latency ->
            let frames = Latency.frames hertz latency

            match frames > 0 with
            | true ->
                Some
                    { DelayFrames = frames
                      DelayTime = float frames / float hertz * 1.0<s> }
            | false -> None
        | Some _, Error _
        | None, _ -> None

    /// <summary>
    /// What reads the details of the default output device.
    /// </summary>
    /// <param name="calls">The page's reads.</param>
    /// <returns>A function that reads them, or says why not. It starts nothing and makes no sound.</returns>
    /// <remarks>
    /// Each property the context does not state is not stated in the description and is no fault of the whole. A destination of no channels and a page without an audio context are no output device or an absent system, as each fault says.
    /// </remarks>
    let describeWith calls =
        fun () ->
            match calls.Output() with
            | Error fault -> Error(DescriptionRefused(faultOf fault))
            | Ok reading ->
                match reading.ContextChannels > 0 with
                | false -> Error NoOutputDevice
                | true ->
                    let rate =
                        match reading.ContextRate > 0 with
                        | true -> Some reading.ContextRate
                        | false -> None

                    Ok
                        { DeviceName = None
                          DeviceMaker = None
                          Chip = ChipNotStated
                          Connection = ConnectionNotStated
                          Frequency = rate |> Option.map (fun hertz -> hertz * 1<Hz>)
                          HardwareSamples = SampleFormatNotStated
                          HardwareChannels = Some reading.ContextChannels
                          Program = programOf reading
                          HardwareBuffer = None
                          Delay = delayOf rate reading.ContextBaseLatency reading.ContextOutputLatency }
