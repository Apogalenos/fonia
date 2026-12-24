namespace Fonia.Device.Browser

open System
open System.Threading.Tasks
open Fonia.Device
open Fonia.Output

/// <summary>
/// How a browser device is made besides the request.
/// </summary>
type OpenSettings =
    {
        /// The frames the ring holds: what the pump may be ahead of the worklet, and so how long a stall of the page's one thread the sound survives.
        RingFrames: int
        /// The most frames one tick of the pump writes, which bounds the time one tick takes on the page's thread.
        ChunkFrames: int
    }

/// <summary>
/// Why a browser device could not be opened.
/// </summary>
type OpenFault =
    | PageFailed of fault: PageFault
    | SettingsRefused of fault: ShapeFault
    | ChunkNotPositive of frames: int

/// <summary>
/// An opened browser device: the port, and what the port has no place for.
/// </summary>
[<NoEquality; NoComparison>]
type Opened =
    {
        /// The port.
        Device: IDevice
        /// How the frames reach the worklet: the shared ring when the page allows it.
        Delivery: Delivery
        /// Why the shared ring was not used although the page is isolated, when that is so.
        SharedRefusal: PageFault option
        /// One tick of the pump: the host calls it every few milliseconds while the device runs; the frames written. While the context waits for a gesture the source is not called and nothing is written.
        Tick: unit -> int
        /// The gesture: the host calls it from a click handler. It lets the pump fill the ring at once, then asks the browser to resume the context.
        Resume: unit -> Task<ContextState>
        /// The quanta the worklet could not fill since the device was started.
        Underruns: unit -> int
        /// Closes the device: releases the ring and closes the context. Total and idempotent.
        Close: unit -> Task
    }

/// <summary>
/// What a device is doing.
/// </summary>
[<NoEquality; NoComparison>]
type private Phase =
    | Idle
    | Playing of fill: (float32[] -> int -> int)
    | Lost
    | Broken of exceptionType: string * message: string

module OpenSettings =

    /// <summary>
    /// The settings for a rate: a quarter of a second of ring and a tick of at most a thousand frames.
    /// </summary>
    /// <param name="rate">The context's rate in hertz.</param>
    /// <returns>The settings.</returns>
    let standard rate = { RingFrames = max 1 (rate / 4); ChunkFrames = 1024 }

module BrowserDevice =

    /// <summary>
    /// What a browser offers: its context's rate only, up to the destination's channels, float32 only.
    /// </summary>
    /// <param name="context">The context.</param>
    /// <returns>The offer.</returns>
    let destination context =
        { RatesOffered = OnlyRate context.Rate
          NaturalRate = context.Rate
          ChannelsOffered = max 1 context.MaxChannels
          NaturalChannels = min 2 (max 1 context.MaxChannels)
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }

    /// <summary>
    /// What a change of the context's state means to the port.
    /// </summary>
    /// <param name="playing">Whether the device was started.</param>
    /// <param name="before">The state seen before.</param>
    /// <param name="after">The state seen now.</param>
    /// <returns>The event, if the change is one the port reports.</returns>
    let private eventOf playing before after =
        match before, after with
        | Suspended, Running when playing -> Some GestureGiven
        | Running, Held when playing -> Some InterruptionBegan
        | Held, Running when playing -> Some InterruptionEnded
        | (Suspended | Running | Held), Closed -> Some DeviceRemoved
        | Suspended, Running
        | Running, Held
        | Held, Running -> None
        | Suspended, Suspended
        | Running, Running
        | Held, Held
        | Closed, Closed -> None
        | Suspended, Held
        | Running, Suspended
        | Held, Suspended -> None
        | Closed, (Suspended | Running | Held) -> None

    /// <summary>
    /// Whether a phase is the pump running.
    /// </summary>
    /// <param name="phase">The phase.</param>
    /// <returns>True for playing.</returns>
    let private isPlaying phase =
        match phase with
        | Playing _ -> true
        | Idle
        | Lost
        | Broken _ -> false

    /// <summary>
    /// The latency the context reports, from its two figures.
    /// </summary>
    /// <param name="base'">The context's base latency in seconds, zero when it says none.</param>
    /// <param name="output">The context's output latency in seconds, zero until it runs.</param>
    /// <returns>The latency answer: the figures that are positive, or nothing reported.</returns>
    let private latencyOf base' output =
        let figures =
            [ { Covers = Buffer; Amount = InSeconds base' }; { Covers = Device; Amount = InSeconds output } ]
            |> List.filter (fun figure ->
                match figure.Amount with
                | InSeconds seconds -> seconds > 0.0 && not (Double.IsNaN seconds || Double.IsInfinity seconds)
                | InFrames frames -> frames > 0)

        match Latency.create figures with
        | Ok latency -> LatencyReported latency
        | Error _ -> LatencyNotReported

    /// <summary>
    /// Attaches the worklet by the delivery the page allows, and falls back to messages when the shared ring is refused.
    /// </summary>
    /// <param name="context">The context.</param>
    /// <param name="isolated">Whether the page is isolated.</param>
    /// <param name="ring">The ring's shape.</param>
    /// <returns>The sink, how it delivers and why the shared ring was not used, or the page's last refusal.</returns>
    let private attach context isolated ring =
        task {
            match isolated with
            | false ->
                let! messages = context.Attach Messages ring
                return messages |> Result.map (fun sink -> sink, Messages, None)
            | true ->
                let! shared = context.Attach SharedRing ring

                match shared with
                | Ok sink -> return Ok(sink, SharedRing, None)
                | Error refusal ->
                    let! messages = context.Attach Messages ring
                    return messages |> Result.map (fun sink -> sink, Messages, Some refusal)
        }

    /// <summary>
    /// Opens the browser's default output through a page.
    /// </summary>
    /// <param name="page">What the page offers: the real one, or a fake.</param>
    /// <param name="settings">The ring's length and the tick's block.</param>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>A task that ends with the opened device, or why not; a failure leaves the context closed.</returns>
    /// <remarks>
    /// The device offers its context's own rate only, up to the destination's channels, float32 only (ADR-0004 rules A and F; a different rate asked is refused with its reason in the grant, never converted). A context starts suspended until a gesture: that is the port's state WaitingForGesture, not a fault. Start is accepted, the source is not called and nothing is written while the context waits, and the host's gesture (Opened.Resume, from a click handler) lets the pump fill the ring before the browser runs the context, so that the sound begins with its first frame; the port then raises GestureGiven. The browser's other states are the port's: held by the system is Interrupted, closed is Gone, and a worklet that reports an error or a source that throws is Faulted, once, with the event CallbackFaulted. Every cell here is changed by the host's calls and the pump's ticks, which run one at a time on the page's one thread. The one handler that catches every exception stands at the source's edge in the tick: an exception that left the timer's callback would end the page's runtime.
    /// </remarks>
    let openWith page settings request =
        task {
            match settings.ChunkFrames, Protocol.shape settings.RingFrames 1 with
            | chunk, _ when chunk < 1 -> return Error(ChunkNotPositive chunk)
            | _, Error fault -> return Error(SettingsRefused fault)
            | _, Ok _ ->
                match page.Create() with
                | Error fault -> return Error(PageFailed fault)
                | Ok context ->
                    let granted = Request.grant request (destination context)

                    match Protocol.shape settings.RingFrames granted.GrantedChannels with
                    | Error fault ->
                        do! context.Close()
                        return Error(SettingsRefused fault)
                    | Ok ring ->
                        let! attached = attach context (page.Isolated()) ring

                        match attached with
                        | Error fault ->
                            do! context.Close()
                            return Error(PageFailed fault)
                        | Ok(sink, delivery, refusal) ->
                            let phase = ref Idle
                            let write = ref 0
                            let seen = ref (context.State())
                            let baseline = ref 0
                            let events = ref []
                            let gestured = ref false
                            let closed = ref false
                            let block = Array.zeroCreate<float32> (settings.ChunkFrames * ring.Channels)

                            let post event = events.Value <- event :: events.Value

                            let observe () =
                                let now = context.State()

                                match eventOf (isPlaying phase.Value) seen.Value now with
                                | None -> seen.Value <- now
                                | Some event ->
                                    seen.Value <- now
                                    post event

                                    match now with
                                    | Closed -> phase.Value <- Lost
                                    | Suspended
                                    | Running
                                    | Held -> ()

                                match sink.Failed(), phase.Value with
                                | true, Playing _ ->
                                    phase.Value <- Broken("WorkletError", "the worklet reported an error")
                                    post (CallbackFaulted("WorkletError", "the worklet reported an error"))
                                | true, (Idle | Lost | Broken _)
                                | false, _ -> ()

                            let pumping fill =
                                try
                                    let struct (next, given) = Pump.tick fill block ring sink write.Value
                                    write.Value <- next
                                    given
                                with failure ->
                                    phase.Value <- Broken(failure.GetType().Name, failure.Message)
                                    post (CallbackFaulted(failure.GetType().Name, failure.Message))
                                    0

                            let tick () =
                                observe ()

                                match phase.Value with
                                | Idle
                                | Lost
                                | Broken _ -> 0
                                | Playing fill ->
                                    match seen.Value, gestured.Value with
                                    | Suspended, false -> 0
                                    | Suspended, true
                                    | Running, _
                                    | Held, _
                                    | Closed, _ -> pumping fill

                            let prime attempts =
                                match phase.Value with
                                | Playing fill -> [ 1..attempts ] |> List.fold (fun going _ -> going && pumping fill <> 0) true |> ignore
                                | Idle
                                | Lost
                                | Broken _ -> ()

                            let resume () =
                                gestured.Value <- true
                                prime (ring.Frames / settings.ChunkFrames + 2)
                                context.Resume()

                            let stateNow () =
                                observe ()

                                match phase.Value with
                                | Idle -> Stopped
                                | Lost -> Gone
                                | Broken(kind, message) -> Faulted(kind, message)
                                | Playing _ ->
                                    match seen.Value with
                                    | Suspended -> WaitingForGesture
                                    | Running -> Started
                                    | Held -> Interrupted
                                    | Closed -> Gone

                            let close () =
                                match closed.Value with
                                | true -> Task.CompletedTask
                                | false ->
                                    closed.Value <- true
                                    phase.Value <- Lost

                                    task {
                                        do! sink.Release()
                                        do! context.Close()
                                    }

                            return
                                Ok
                                    { Device =
                                        { new IDevice with
                                            /// <summary>What the device offers.</summary>
                                            member _.Offered = destination context
                                            /// <summary>The grant of the request.</summary>
                                            member _.Granted = granted
                                            /// <summary>The state.</summary>
                                            /// <returns>The state.</returns>
                                            member _.State() = stateNow ()
                                            /// <summary>Starts the pump's source.</summary>
                                            /// <param name="source">Where the frames come from.</param>
                                            /// <returns>Unit, or the fault.</returns>
                                            member _.Start source =
                                                observe ()

                                                match phase.Value with
                                                | Playing _ -> Error AlreadyStarted
                                                | Lost -> Error DeviceGone
                                                | Broken(kind, message) -> Error(DeviceFaulted(kind, message))
                                                | Idle ->
                                                    baseline.Value <- sink.Underruns()

                                                    phase.Value <-
                                                        Playing(fun filled frames ->
                                                            source.Fill(Span<float32>(filled, 0, frames * ring.Channels)))

                                                    match seen.Value with
                                                    | Suspended -> context.Resume() |> ignore
                                                    | Running
                                                    | Held
                                                    | Closed -> ()

                                                    Ok()
                                            /// <summary>Stops the pump.</summary>
                                            /// <returns>Unit, or the fault.</returns>
                                            member _.Stop() =
                                                observe ()

                                                match phase.Value with
                                                | Idle -> Error NotStarted
                                                | Lost -> Error DeviceGone
                                                | Broken(kind, message) -> Error(DeviceFaulted(kind, message))
                                                | Playing _ ->
                                                    phase.Value <- Idle
                                                    Ok()
                                            /// <summary>Takes the events since the last call, oldest first.</summary>
                                            /// <returns>The events.</returns>
                                            member _.TakeEvents() =
                                                observe ()
                                                let taken = List.rev events.Value
                                                events.Value <- []
                                                taken
                                            /// <summary>What the device holds of the sound it was handed.</summary>
                                            /// <returns>The reading.</returns>
                                            member _.Ahead() = PlaysAsAsked
                                            /// <summary>The platform's means to run a thread ahead of others.</summary>
                                            /// <param name="frames">The frames of a turn.</param>
                                            /// <returns>The means.</returns>
                                            member _.Urgency _ = Urgency.none
                                            /// <summary>What the context reports of its latency.</summary>
                                            /// <returns>The answer: not yet known while the context is suspended.</returns>
                                            member _.Latency() =
                                                observe ()

                                                match seen.Value with
                                                | Suspended -> LatencyNotYetKnown
                                                | Running
                                                | Held
                                                | Closed ->
                                                    latencyOf context.BaseLatency (context.OutputLatency()) }
                                      Delivery = delivery
                                      SharedRefusal = refusal
                                      Tick = tick
                                      Resume = resume
                                      Underruns = fun () -> max 0 (sink.Underruns() - baseline.Value)
                                      Close = close }
        }
