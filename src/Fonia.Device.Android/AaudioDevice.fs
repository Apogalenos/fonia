namespace Fonia.Device.Android

open System
open System.Threading
open Fonia.Device
open Fonia.Output
open Fonia.Primitives

/// <summary>
/// Why a stream could not be opened.
/// </summary>
type OpenFault =
    | SystemFailed of failure: Failure
    | EncodingNotUsable of facts: StreamFacts
    | ClientFormatRefused of refused: Grant

/// <summary>
/// An opened AAudio stream: the port, and what the port has no place for.
/// </summary>
[<NoEquality; NoComparison>]
type Opened =
    {
        /// The port.
        Device: IDevice
        /// What the system reported of the stream when it was opened: its burst, buffer, performance and sharing mode among them.
        Reading: StreamFacts
        /// Takes the events since the last call, oldest first; each is delivered once.
        TakeEvents: unit -> StreamEvent list
        /// The counts the writing thread keeps.
        Counts: unit -> Counts
        /// Closes the stream: stops it if it runs and closes it. Total and idempotent; the second call does nothing.
        Close: unit -> Failure list
    }

module AaudioDevice =

    /// <summary>
    /// The fault of the port a failure of the system comes to, for a call that has no format to grant.
    /// </summary>
    /// <param name="failure">The failure.</param>
    /// <returns>SystemAbsent with the library's name, or the export's, when the library or an export is absent; DeviceGone when the status says the stream or the service is lost; otherwise SystemRefused with the name of the library's function and the code.</returns>
    let systemFault failure =
        match failure.Outcome with
        | LibraryAbsent name
        | ExportAbsent name -> SystemAbsent name
        | Returned status ->
            match Status.meansStreamLost status with
            | true -> DeviceGone
            | false -> SystemRefused { Call = Call.name failure.FailedCall; Code = Status.code status }

    /// <summary>
    /// The fault of the port a failed call comes to.
    /// </summary>
    /// <param name="granted">The format granted.</param>
    /// <param name="failure">The failure.</param>
    /// <returns>The format refused when the system says so; for every other failure what `systemFault` says.</returns>
    let faultOf granted failure =
        match failure.Outcome with
        | Returned status when Status.meansFormatRefused status -> FormatRefused granted
        | Returned _
        | LibraryAbsent _
        | ExportAbsent _ -> systemFault failure

    /// <summary>
    /// The fault of the port that a stream that could not be opened comes to.
    /// </summary>
    /// <param name="offered">What the caller takes the system to offer, for the grant a refused format is told with: AAudio reports no offer until a stream is open, so a refusal at the open has none of its own.</param>
    /// <param name="request">What the caller asked for.</param>
    /// <param name="fault">Why the stream was not opened.</param>
    /// <returns>The format refused, with the pure grant of the request over what the caller takes the system to offer, for a format the system refused or the library cannot carry; otherwise what `systemFault` says.</returns>
    let faultOfOpening offered request fault =
        match fault with
        | ClientFormatRefused granted -> FormatRefused granted
        | EncodingNotUsable _ -> FormatRefused(Request.grant request offered)
        | SystemFailed failure ->
            match failure.Outcome with
            | Returned status when Status.meansFormatRefused status -> FormatRefused(Request.grant request offered)
            | Returned _
            | LibraryAbsent _
            | ExportAbsent _ -> systemFault failure

    /// <summary>
    /// The latency a stream reports: the buffer in use and the frames the device takes at a time.
    /// </summary>
    /// <param name="facts">What the stream reported when it was opened.</param>
    /// <param name="bufferSize">The size of the buffer in use, in frames.</param>
    /// <returns>The two figures, in frames; nothing reported when a figure is not positive. A figure of the system's own timestamps is not read: the probe did not show it readable.</returns>
    let latencyOf facts bufferSize =
        match Latency.create [ { Covers = Buffer; Amount = InFrames bufferSize }; { Covers = Device; Amount = InFrames facts.FramesPerBurst } ] with
        | Ok latency -> LatencyReported latency
        | Error _ -> LatencyNotReported

    /// <summary>
    /// Waits, off the writing thread, until the run's thread has ended, for at most the milliseconds given.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="milliseconds">The longest wait.</param>
    /// <returns>Whether the thread ended.</returns>
    let private awaitEnded shared milliseconds =
        match Volatile.Read(&shared.ThreadCell.contents) with
        | Some thread -> thread.Join(millisecondsTimeout = milliseconds)
        | None -> true

    /// <summary>
    /// Opens an output stream through a set of system calls.
    /// </summary>
    /// <param name="calls">The system's calls: the real ones, or a fake.</param>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The opened stream, or why not; a failure leaves nothing acquired.</returns>
    /// <remarks>
    /// The stream is asked for what the caller asked and the system's answer is the grant: the pure grant of an offer of exactly what the stream reports. The frames are handed to the system by a thread of the backend's own, which blocks in the system's write; the system calls nothing back. A refusal of a write loses the device and posts the event; the host reads the state and takes the events.
    /// </remarks>
    let openWith calls request =
        match calls.Open(Offer.ask request) with
        | Error failure -> Error(SystemFailed failure)
        | Ok handle ->
            let facts = calls.Read handle

            let closeAndFail fault =
                calls.Close handle |> ignore
                Error fault

            match facts.StreamEncoding with
            | None -> closeAndFail (EncodingNotUsable facts)
            | Some encoding ->
                let granted = Offer.grant request facts encoding

                let formatUsable =
                    granted.GrantedChannels > 0
                    && Frames.pack granted 0UL<sample> (ReadOnlySpan<float32>(Array.zeroCreate<float32> granted.GrantedChannels)) (Span<byte>(Array.zeroCreate<byte> (int (Frames.byteCount granted 1)))) = Ok()

                match formatUsable with
                | false -> closeAndFail (ClientFormatRefused granted)
                | true ->
                    let shared = Loop.make facts.BufferSize
                    let events = Mailbox.make ()
                    let portEvents = Mailbox.make ()

                    let post event =
                        Mailbox.post event events |> ignore

                        match event with
                        | StreamLost _ -> Mailbox.post DeviceRemoved portEvents |> ignore
                        | SourceFailed(name, message) -> Mailbox.post (CallbackFaulted(name, message)) portEvents |> ignore
                        | StartRefused _
                        | StopRefused _
                        | WriterStillRunning
                        | BufferGrown _
                        | ResizeRefused _ -> ()

                    let stopStream () =
                        let waited = awaitEnded shared 2000

                        let stopped =
                            match calls.Stop handle with
                            | Ok() -> []
                            | Error failure ->
                                post (StopRefused failure)
                                [ failure ]

                        match waited with
                        | true -> ()
                        | false -> post WriterStillRunning

                        stopped

                    let rec start source =
                        match Volatile.Read(&shared.PhaseCell.contents) with
                        | Running -> Error AlreadyStarted
                        | Lost
                        | Closed -> Error DeviceGone
                        | Broke(exceptionType, message) -> Error(DeviceFaulted(exceptionType, message))
                        | Idle as seen ->
                            Volatile.Write(&shared.SourceCell.contents, source)

                            match Loop.swap shared seen Running with
                            | false -> start source
                            | true ->
                                match calls.Start handle with
                                | Ok() ->
                                    let thread = Thread(ThreadStart(fun () -> Loop.run calls handle facts granted shared post), IsBackground = true, Name = "Fonia AAudio writer")
                                    Volatile.Write(&shared.ThreadCell.contents, Some thread)
                                    thread.Start()
                                    Ok()
                                | Error failure ->
                                    post (StartRefused failure)

                                    match failure.Outcome with
                                    | Returned status when Status.meansStreamLost status ->
                                        post (StreamLost status)
                                        Loop.swap shared Running Lost |> ignore
                                    | Returned _
                                    | LibraryAbsent _
                                    | ExportAbsent _ -> Loop.swap shared Running Idle |> ignore

                                    Error(faultOf granted failure)

                    let rec stop () =
                        match Volatile.Read(&shared.PhaseCell.contents) with
                        | Idle -> Error NotStarted
                        | Lost
                        | Closed -> Error DeviceGone
                        | Broke(exceptionType, message) -> Error(DeviceFaulted(exceptionType, message))
                        | Running as seen ->
                            match Loop.swap shared seen Idle with
                            | false -> stop ()
                            | true ->
                                match stopStream () with
                                | [] -> Ok()
                                | failure :: _ -> Error(faultOf granted failure)

                    let state () =
                        match Volatile.Read(&shared.PhaseCell.contents) with
                        | Idle -> Stopped
                        | Running -> Started
                        | Broke(exceptionType, message) -> Faulted(exceptionType, message)
                        | Lost
                        | Closed -> Gone

                    let close () =
                        match Interlocked.Exchange(&shared.PhaseCell.contents, Closed) with
                        | Closed -> []
                        | Running ->
                            let stopped = stopStream ()
                            stopped @ (calls.Close handle |> function Ok() -> [] | Error failure -> [ failure ])
                        | Idle
                        | Lost
                        | Broke _ ->
                            awaitEnded shared 2000 |> ignore
                            calls.Close handle |> function Ok() -> [] | Error failure -> [ failure ]

                    Ok
                        {
                            Device =
                                { new IDevice with
                                    /// <summary>What the stream offers.</summary>
                                    member _.Offered = Offer.destination facts encoding
                                    /// <summary>The grant of the request.</summary>
                                    member _.Granted = granted
                                    /// <summary>The state.</summary>
                                    /// <returns>The state.</returns>
                                    member _.State() = state ()
                                    /// <summary>Starts the stream and its writing thread.</summary>
                                    /// <param name="source">Where the frames come from.</param>
                                    /// <returns>Unit, or the fault.</returns>
                                    member _.Start source = start source
                                    /// <summary>Stops the writing thread and the stream.</summary>
                                    /// <returns>Unit, or the fault.</returns>
                                    member _.Stop() = stop ()
                                    /// <summary>The port's events: the removal of the stream and a source's failure with its type and message; the backend's own are in Opened.TakeEvents.</summary>
                                    /// <returns>The events since the last call, oldest first.</returns>
                                    member _.TakeEvents() = Mailbox.takeAll portEvents
                                    /// <summary>What the device holds of the sound it was handed.</summary>
                                    /// <returns>The reading.</returns>
                                    member _.Ahead() = PlaysAsAsked
                                    /// <summary>The platform's means to run a thread ahead of others.</summary>
                                    /// <param name="frames">The frames of a turn.</param>
                                    /// <returns>The means.</returns>
                                    member _.Urgency _ = Urgency.none
                                    /// <summary>The port's latency: the buffer in use and the burst, in frames.</summary>
                                    /// <returns>The figures while the stream is whole; nothing reported once it is lost, faulted or closed.</returns>
                                    member _.Latency() =
                                        match Volatile.Read(&shared.PhaseCell.contents) with
                                        | Idle
                                        | Running -> latencyOf facts (Volatile.Read(&shared.BufferCell.contents))
                                        | Lost
                                        | Broke _
                                        | Closed -> LatencyNotReported }
                            Reading = facts
                            TakeEvents = fun () -> Mailbox.takeAll events
                            Counts = fun () -> Loop.counts shared
                            Close = close
                        }
