namespace Fonia.Device.Linux

open System.Diagnostics
open System.Threading
open Fonia.Device
open Fonia.Output

/// <summary>
/// Why a device could not be opened.
/// </summary>
type OpenFault =
    | CouldNotOpen of failure: Failure
    | SinkFormatUnusable of sink: SinkReading

/// <summary>
/// What the server and its sink were when the device was opened.
/// </summary>
type ServerReport =
    {
        /// The server's name, version and default sink.
        ReportedServer: ServerReading
        /// The sink the device plays on.
        ReportedSink: SinkReading
    }

/// <summary>
/// An open device on a PulseAudio or PipeWire server, with what only this backend can tell.
/// </summary>
[<NoEquality; NoComparison>]
type PulseDevice =
    {
        /// The port.
        Port: IDevice
        /// The server and the sink.
        Report: ServerReport
        /// The events since the device was opened, oldest first.
        Events: unit -> Fonia.Device.Linux.DeviceEvent list
        /// The blocks the source filled with fewer frames than were asked.
        Underruns: unit -> int64
        /// The buffer attributes the server granted the stream now playing, if one is.
        Buffer: unit -> BufferGranted option
        /// Stops what plays and disconnects from the server; the device is of no use afterwards.
        Close: unit -> Result<unit, Failure>
    }

/// <summary>
/// What a device is doing: idle, making a stream, playing one, holding one the server has suspended, stopping it, silenced for good by a source that threw (with the stream it may still hold), lost to a failure with the stream it may still hold, or closed.
/// </summary>
type private Phase =
    | Idle
    | Starting
    | Playing of stream: OpenedStream
    | Suspended of stream: OpenedStream
    | Stopping
    | Broken of held: OpenedStream option * exceptionType: string * message: string
    | Lost of held: OpenedStream option
    | Closed

module Pulse =

    /// <summary>
    /// The fault of the port that stands for a failure to open a device on the server.
    /// </summary>
    /// <param name="fault">Why the device could not be opened.</param>
    /// <returns>That the library or the server is absent, or the call the server refused and the number it answered.</returns>
    /// <remarks>
    /// A sink whose rate or channel count is not a number a stream can take is a refusal of the call that read it, with the status `NoData`: the call answered, and what it answered cannot be played on.
    /// </remarks>
    let faultOf fault =
        match fault with
        | CouldNotOpen failure -> Faults.atPulseOpening failure
        | SinkFormatUnusable _ ->
            SystemRefused
                {
                    Call = Faults.pulseCall ReadSink
                    Code = PulseStatus.code NoData
                }

    /// <summary>
    /// Opens a device on the server the library finds.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="buffering">How much to buffer.</param>
    /// <param name="request">The request for the format.</param>
    /// <returns>The device, or why it could not be opened.</returns>
    /// <remarks>
    /// The stream is made when the device is started and released when it is stopped, so that the pull is attached to the source the caller gives. A failure that is not a refused format, while starting, leaves the device gone, with the failure as an event; an event that ends the connection or the stream, whenever it comes, does the same and keeps the stream for the next stop or close to release.
    /// </remarks>
    let openDevice calls buffering request =
        let phase = ref Idle
        let events = ref (List.empty<Fonia.Device.Linux.DeviceEvent>)
        let happenings = Mailbox.make ()

        let swap before after =
            obj.ReferenceEquals(Interlocked.CompareExchange(&phase.contents, after, before), before)

        let rec push event =
            let before = Volatile.Read(&events.contents)

            match obj.ReferenceEquals(Interlocked.CompareExchange(&events.contents, event :: before, before), before) with
            | true -> ()
            | false -> push event

        let happen event =
            Mailbox.post event happenings |> ignore

        let rec markLost () =
            let before = Volatile.Read(&phase.contents)

            let after =
                match before with
                | Playing stream
                | Suspended stream -> Some(Lost(Some stream))
                | Broken(held, _, _) -> Some(Lost held)
                | Idle
                | Starting
                | Stopping -> Some(Lost None)
                | Lost _
                | Closed -> None

            match after with
            | Some lost ->
                match swap before lost with
                | true -> happen DeviceRemoved
                | false -> markLost ()
            | None -> ()

        let rec suspend () =
            match Volatile.Read(&phase.contents) with
            | Playing stream as before ->
                match swap before (Suspended stream) with
                | true -> happen InterruptionBegan
                | false -> suspend ()
            | Idle
            | Starting
            | Suspended _
            | Stopping
            | Broken _
            | Lost _
            | Closed -> ()

        let rec resume () =
            match Volatile.Read(&phase.contents) with
            | Suspended stream as before ->
                match swap before (Playing stream) with
                | true -> happen InterruptionEnded
                | false -> resume ()
            | Idle
            | Starting
            | Playing _
            | Stopping
            | Broken _
            | Lost _
            | Closed -> ()

        let rec silence exceptionType message =
            let before = Volatile.Read(&phase.contents)

            let after =
                match before with
                | Playing stream
                | Suspended stream -> Some(Broken(Some stream, exceptionType, message))
                | Starting -> Some(Broken(None, exceptionType, message))
                | Idle
                | Stopping
                | Broken _
                | Lost _
                | Closed -> None

            match after with
            | Some broken ->
                match swap before broken with
                | true -> happen (CallbackFaulted(exceptionType, message))
                | false -> silence exceptionType message
            | None -> ()

        let halted () =
            match Volatile.Read(&phase.contents) with
            | Broken _ -> true
            | Idle
            | Starting
            | Playing _
            | Suspended _
            | Stopping
            | Lost _
            | Closed -> false

        let telling = ref ValueNone

        let release connection stream =
            telling.Value |> ValueOption.iter (fun told -> AheadCells.stopped told.Told (Stopwatch.GetTimestamp()))

            calls.ClosePlayback connection stream.Stream
            |> Result.mapError (fun failure ->
                push (StopRefused failure)
                failure)

        let ranOut () =
            match Volatile.Read(&phase.contents), telling.Value with
            | Playing _, ValueSome told -> AheadCells.ranOut told.Told
            | Playing _, ValueNone
            | (Idle | Starting | Suspended _ | Stopping | Broken _ | Lost _ | Closed), _ -> ()

        let onEvent event =
            push event

            match event with
            | ContextFailed _
            | ContextTerminated
            | StreamFailed _
            | StreamTerminated
            | StreamKilled -> markLost ()
            | StreamMoved _ -> happen DefaultOutputChanged
            | StreamSuspended -> suspend ()
            | StreamResumed -> resume ()
            | StreamUnderflow -> ranOut ()
            | StartRefused _
            | StopRefused _ -> ()

        let unusable sink = sink.SinkRate < 1 || sink.SinkChannels < 1

        match calls.ConnectServer onEvent with
        | Error failure -> Error(CouldNotOpen failure)
        | Ok connection ->
            let reading =
                calls.ReadServerInfo connection
                |> Result.bind (fun server ->
                    calls.ReadSinkInfo connection server.DefaultSinkName
                    |> Result.map (fun sink -> server, sink))

            match reading with
            | Error failure ->
                calls.DisconnectServer connection |> ignore
                Error(CouldNotOpen failure)
            | Ok(_, sink) when unusable sink ->
                calls.DisconnectServer connection |> ignore
                Error(SinkFormatUnusable sink)
            | Ok(server, sink) ->
                let offered = Offer.destination sink
                let granted = Request.grant request offered
                let underruns = Pull.noUnderruns ()

                let ask =
                    {
                        StreamRate = granted.GrantedRate
                        StreamChannels = granted.GrantedChannels
                        StreamBuffer = Buffering.ask granted.GrantedRate granted.GrantedChannels buffering
                    }

                let handing = Handing.forBuffer granted.GrantedRate granted.GrantedChannels ask.StreamBuffer
                telling.Value <- handing

                let matches stream =
                    stream.SpecRate = ask.StreamRate && stream.SpecChannels = ask.StreamChannels

                let rec settle stream =
                    match Volatile.Read(&phase.contents) with
                    | Starting as before ->
                        match swap before (Playing stream) with
                        | true -> Ok()
                        | false -> settle stream
                    | Broken(None, exceptionType, message) as before ->
                        match swap before (Broken(Some stream, exceptionType, message)) with
                        | true -> Ok()
                        | false -> settle stream
                    | Idle
                    | Playing _
                    | Suspended _
                    | Stopping
                    | Broken(Some _, _, _)
                    | Lost _
                    | Closed ->
                        release connection stream |> ignore
                        Error DeviceGone

                let start source =
                    match Volatile.Read(&phase.contents) with
                    | Closed
                    | Lost _ -> Error DeviceGone
                    | Broken(_, exceptionType, message) -> Error(DeviceFaulted(exceptionType, message))
                    | Starting
                    | Playing _
                    | Suspended _
                    | Stopping -> Error AlreadyStarted
                    | Idle as before ->
                        match swap before Starting with
                        | false -> Error AlreadyStarted
                        | true ->
                            handing |> ValueOption.iter (fun told -> AheadCells.starting told.Told)

                            let pulled = { PulledSource = source; PulledChannels = granted.GrantedChannels; PulledUnderruns = underruns }

                            let told =
                                match handing with
                                | ValueNone -> pulled
                                | ValueSome told -> { pulled with PulledSource = Handing.telling told pulled }

                            let pull = Pull.guarded halted silence told

                            match calls.OpenPlayback connection ask pull with
                            | Error { Outcome = Returned status } when PulseStatus.meansFormatRefused status ->
                                swap Starting Idle |> ignore
                                Error(FormatRefused granted)
                            | Error failure ->
                                push (StartRefused failure)

                                match Faults.onPulseCall failure with
                                | LosesDevice ->
                                    markLost ()
                                    Error DeviceGone
                                | RefusesCall fault ->
                                    swap Starting Idle |> ignore
                                    Error fault
                            | Ok stream when not (matches stream) ->
                                release connection stream |> ignore
                                swap Starting Idle |> ignore
                                Error(FormatRefused granted)
                            | Ok stream ->
                                handing |> ValueOption.iter (fun told -> Volatile.Write(&told.Kept.contents, stream.StreamGranted.TargetLength / (4 * granted.GrantedChannels)))
                                settle stream

                let stop () =
                    match Volatile.Read(&phase.contents) with
                    | Idle
                    | Starting
                    | Stopping -> Error NotStarted
                    | Closed -> Error DeviceGone
                    | Lost None -> Error DeviceGone
                    | Broken(None, exceptionType, message) -> Error(DeviceFaulted(exceptionType, message))
                    | Broken(Some stream, exceptionType, message) as before ->
                        match swap before (Broken(None, exceptionType, message)) with
                        | true -> release connection stream |> ignore
                        | false -> ()

                        Error(DeviceFaulted(exceptionType, message))
                    | Lost(Some stream) as before ->
                        swap before (Lost None) |> ignore
                        release connection stream |> ignore
                        Error DeviceGone
                    | Playing stream
                    | Suspended stream as before ->
                        match swap before Stopping with
                        | false -> Error NotStarted
                        | true ->
                            match release connection stream with
                            | Ok() ->
                                swap Stopping Idle |> ignore
                                Ok()
                            | Error failure ->
                                markLost ()
                                Error(Faults.faultOf (Faults.onPulseCall failure))

                let state () =
                    match Volatile.Read(&phase.contents) with
                    | Idle -> Stopped
                    | Starting
                    | Playing _
                    | Stopping -> Started
                    | Suspended _ -> Interrupted
                    | Broken(_, exceptionType, message) -> Faulted(exceptionType, message)
                    | Lost _
                    | Closed -> Gone

                let close () =
                    match Volatile.Read(&phase.contents) with
                    | Closed -> Ok()
                    | before ->
                        let held =
                            match before with
                            | Playing stream
                            | Suspended stream
                            | Lost(Some stream) -> Some stream
                            | Broken(held, _, _) -> held
                            | Idle
                            | Starting
                            | Stopping
                            | Lost None
                            | Closed -> None

                        Volatile.Write(&phase.contents, Closed)
                        held |> Option.iter (fun stream -> release connection stream |> ignore)
                        calls.DisconnectServer connection

                let buffer () =
                    match Volatile.Read(&phase.contents) with
                    | Playing stream
                    | Suspended stream -> Some stream.StreamGranted
                    | Idle
                    | Starting
                    | Stopping
                    | Broken _
                    | Lost _
                    | Closed -> None

                let latency () =
                    let holds stream () =
                        match Volatile.Read(&phase.contents) with
                        | Playing held
                        | Suspended held -> obj.ReferenceEquals(held, stream)
                        | Idle
                        | Starting
                        | Stopping
                        | Broken _
                        | Lost _
                        | Closed -> false

                    match Volatile.Read(&phase.contents) with
                    | Playing stream
                    | Suspended stream ->
                        match calls.ReadStreamLatency connection stream (holds stream) with
                        | Ok reading -> Latencies.ofPulse reading
                        | Error _ -> LatencyNotReported
                    | Idle
                    | Starting
                    | Stopping
                    | Broken _
                    | Lost _
                    | Closed -> LatencyNotReported

                Ok
                    {
                        Port =
                            { new IDevice with
                                /// <summary>What the sink offers.</summary>
                                member _.Offered = offered
                                /// <summary>The grant of the request.</summary>
                                member _.Granted = granted
                                /// <summary>The state, derived from the phase.</summary>
                                /// <returns>The state.</returns>
                                member _.State() = state ()
                                /// <summary>Makes the stream whose pull is the source.</summary>
                                /// <param name="source">Where the frames come from.</param>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Start source = start source
                                /// <summary>Releases the stream; the source is not called after this returns.</summary>
                                /// <returns>Unit, or the fault.</returns>
                                member _.Stop() = stop ()
                                /// <summary>Takes what happened to the device since the last call, oldest first.</summary>
                                /// <returns>The events, each once.</returns>
                                member _.TakeEvents() = Mailbox.takeAll happenings
                                /// <summary>What the device holds of the sound it was handed.</summary>
                                /// <returns>The reading.</returns>
                                member _.Ahead() =
                                    match handing with
                                    | ValueNone -> PlaysAsAsked
                                    | ValueSome told -> AheadCells.read told.Told (Stopwatch.GetTimestamp())
                                /// <summary>The platform's means to run a thread ahead of others.</summary>
                                /// <param name="frames">The frames of a turn.</param>
                                /// <returns>The means.</returns>
                                member _.Urgency _ = calls.Urgency
                                /// <summary>Asks the server for the latency of the stream that plays.</summary>
                                /// <returns>The latency the server reports, not yet known, or not reported.</returns>
                                member _.Latency() = latency () }
                        Report =
                            {
                                ReportedServer = server
                                ReportedSink = sink
                            }
                        Events = fun () -> List.rev (Volatile.Read(&events.contents))
                        Underruns = fun () -> Pull.counted underruns
                        Buffer = buffer
                        Close = close
                    }
