namespace Fonia.Device.Windows

open System
open System.Diagnostics
open System.Threading
open Fonia.Output
open Fonia.Device

/// <summary>
/// Why a device could not be opened.
/// </summary>
type OpenFault =
    | SystemFailed of failure: Failure
    | MixFormatRefused of reason: MixRefusal
    | ClientFormatRefused of granted: Grant
    | BufferUnusable of frames: int

/// <summary>
/// What the system granted of the stream when it was opened.
/// </summary>
type StreamReading =
    {
        /// The frames the system's buffer holds.
        BufferFrames: int
        /// The frames of the default device period at the mix rate, rounded up.
        PeriodFrames: int
        /// The stream's latency in units of a hundred nanoseconds.
        LatencyHns: int64
    }

/// <summary>
/// The bounds of the waits the backend makes.
/// </summary>
type Timing =
    {
        /// The waits that time out one after another before the device is given up.
        SilentWaitLimit: int
        /// The milliseconds a stop waits for the loop's thread to end.
        JoinMilliseconds: int
        /// The fewest milliseconds a wait for the event lasts.
        LeastWaitMilliseconds: int
    }

/// <summary>
/// An opened WASAPI device: the port, and what the port has no place for.
/// </summary>
[<NoEquality; NoComparison>]
type Opened =
    {
        /// The port.
        Device: IDevice
        /// What the system reported of the endpoint when it was opened.
        Reading: EndpointReading
        /// What the system granted of the stream.
        Stream: StreamReading
        /// Takes the backend's own account of what happened since the last call, oldest first, with every failure; each is delivered once. The port's `TakeEvents` gives the host the events that have a place in the port.
        TakeEvents: unit -> SystemEvent list
        /// Reads the default endpoint again and, when it is another or its mix format changed, posts the event and gives the device up: the host calls it about once a second.
        Poll: unit -> unit
        /// The counts the loop keeps.
        Counts: unit -> Counts
        /// Closes the device: stops it if it runs, releases the render client and the audio client, closes the event. Total and idempotent; the second call does nothing.
        Close: unit -> Failure list
    }

module Timing =

    let standard =
        {
            SilentWaitLimit = 3
            JoinMilliseconds = 1000
            LeastWaitMilliseconds = 10
        }

module WindowsDevice =

    /// <summary>
    /// The fault of the port a failure of the system comes to, for a call that has no format to grant.
    /// </summary>
    /// <param name="failure">The failure.</param>
    /// <returns>SystemAbsent with the library's name when the library is absent; DeviceGone when the code says the device is lost (invalidated, the audio service stopped, resources invalidated, element not found, the proxy disconnected) and when the system's answer could not be read; otherwise SystemRefused with the name of the call and the number: the HRESULT, or the Win32 error.</returns>
    let systemFault failure =
        match failure.Outcome with
        | LibraryAbsent -> SystemAbsent(Call.library failure.FailedCall)
        | Returned named when Hresult.meansDeviceLost named -> DeviceGone
        | Returned named -> SystemRefused { Call = Call.name failure.FailedCall; Code = Hresult.code named }
        | Win32Error code -> SystemRefused { Call = Call.name failure.FailedCall; Code = code }
        | FormatDamaged _ -> DeviceGone

    /// <summary>
    /// The fault of the port a failed call comes to.
    /// </summary>
    /// <param name="granted">The format granted.</param>
    /// <param name="failure">The failure.</param>
    /// <returns>The format refused when the system says so; for every other failure what `systemFault` says: the device gone only for the codes that name a lost device, the refusal with the call's name and the number for the rest.</returns>
    let faultOf granted failure =
        match failure.Outcome with
        | Returned named when Hresult.meansFormatRefused named -> FormatRefused granted
        | Returned _
        | LibraryAbsent
        | Win32Error _
        | FormatDamaged _ -> systemFault failure

    /// <summary>
    /// The fault of the port that a device that could not be opened comes to.
    /// </summary>
    /// <param name="fault">Why the device was not opened.</param>
    /// <returns>The format refused with its grant; a failure of the system as `systemFault` says; an endpoint whose mix format the backend refuses, and a buffer that holds no frame, as the device gone, since the port has no case for an endpoint it cannot play on.</returns>
    let faultOfOpening fault =
        match fault with
        | ClientFormatRefused granted -> FormatRefused granted
        | SystemFailed failure -> systemFault failure
        | MixFormatRefused _
        | BufferUnusable _ -> DeviceGone

    /// <summary>
    /// What the system reports of the latency of the stream.
    /// </summary>
    /// <param name="reading">What the endpoint reported.</param>
    /// <param name="stream">What the system granted of the stream.</param>
    /// <returns>The figures the system gives, each with what it covers and in the unit it gives it: the buffer in frames, the default device period and the stream's latency in seconds (the system gives both in units of a hundred nanoseconds); a figure that is not positive is left out, since the system then says nothing; nothing reported when no figure is left.</returns>
    /// <remarks>
    /// A reading made once, at opening: the stream's buffer and latency do not change. The figures are reported as the system gives them and overlap in what they cover (a latency of the stream includes buffering): the whole in frames that `Latency.frames` gives is their sum, not a delay measured. The device is opened with these read, so the answer is never "not yet known".
    /// </remarks>
    let latency reading stream =
        let seconds hundredNanoseconds = float hundredNanoseconds / 1.0e7

        let figures =
            [ { Covers = Covers.Buffer; Amount = InFrames stream.BufferFrames }
              { Covers = Covers.Device; Amount = InSeconds(seconds reading.DefaultPeriod) }
              { Covers = Covers.Stream; Amount = InSeconds(seconds stream.LatencyHns) } ]
            |> List.filter (fun figure ->
                match figure.Amount with
                | InFrames frames -> frames > 0
                | InSeconds amount -> amount > 0.0)

        match Latency.create figures with
        | Ok latency -> LatencyReported latency
        | Error _ -> LatencyNotReported

    /// <summary>
    /// Whether a failure of the format check or of the initialisation means the format was not taken, which includes the closest match the system offers in its place.
    /// </summary>
    /// <param name="failure">The failure.</param>
    /// <returns>True for an unsupported format and for S_FALSE.</returns>
    let private refusesFormat failure =
        match failure.Outcome with
        | Returned SFalse -> true
        | Returned named -> Hresult.meansFormatRefused named
        | LibraryAbsent
        | Win32Error _
        | FormatDamaged _ -> false

    /// <summary>
    /// The milliseconds a wait for the event lasts: twice the default period, rounded up, and not less than the least.
    /// </summary>
    /// <param name="timing">The bounds.</param>
    /// <param name="period">The default period in units of a hundred nanoseconds.</param>
    /// <returns>The milliseconds.</returns>
    let waitMilliseconds timing period =
        max timing.LeastWaitMilliseconds (2 * int ((period + 9_999L) / 10_000L))

    /// <summary>
    /// The length of the endpoint's buffer to ask for.
    /// </summary>
    /// <param name="period">The default period in units of a hundred nanoseconds.</param>
    /// <param name="asked">The sound to be held ahead.</param>
    /// <returns>The length in units of a hundred nanoseconds: the default period, which the system rounds up to its own buffer, when nothing is asked, and otherwise the length asked and never less than three periods.</returns>
    let bufferDuration period asked =
        match asked with
        | AheadAutomatic -> period
        | AheadOf _ -> max (3L * period) (int64 (ceil (AheadRequest.seconds 0.0 asked * 1.0e7)))

    /// <summary>
    /// What the opening does once the client is made and the format is taken: makes the event, binds it, reads the buffer and the latency and gets the render client; any failure releases what was made.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="client">The audio client.</param>
    /// <param name="reading">What the endpoint reported.</param>
    /// <returns>The event, the stream's calls and what the system granted, or the failure; a failure leaves the event closed.</returns>
    let private streamOn calls client reading =
        match calls.MakeEvent() with
        | Error failure -> Error failure
        | Ok signal ->
            let streamed =
                calls.BindEvent client signal
                |> Result.bind (fun () -> calls.BufferFrames client)
                |> Result.bind (fun frames -> calls.StreamLatency client |> Result.map (fun latency -> frames, latency))
                |> Result.bind (fun (frames, latency) -> calls.OpenStream client signal |> Result.map (fun stream -> frames, latency, stream))

            match streamed with
            | Error failure ->
                calls.CloseEvent signal |> ignore
                Error failure
            | Ok(frames, latency, stream) ->
                Ok(
                    signal,
                    stream,
                    {
                        BufferFrames = frames
                        PeriodFrames = Offer.periodFrames reading.Mix.Rate reading.DefaultPeriod
                        LatencyHns = latency
                    }
                )

    /// <summary>
    /// The means to run a thread by the multimedia scheduler's characteristics, as the loop of the device runs.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <returns>The means, for one thread: the cell of how to leave is written and read by that thread only.</returns>
    let private urgencyOf calls =
        let entered = ref None

        { Raise =
            fun () ->
                match calls.Enter() with
                | Ok scope when scope.Refused.IsNone ->
                    entered.Value <- Some scope
                    true
                | Ok scope ->
                    scope.Leave()
                    false
                | Error _ -> false
          Lower =
            fun () ->
                entered.Value |> Option.iter (fun scope -> scope.Leave())
                entered.Value <- None
          Milliseconds = fun () -> Environment.TickCount64 }

    /// <summary>
    /// Makes the opened device over a stream that is ready: the phase, the loop's context, and the functions of the port.
    /// </summary>
    /// <param name="timing">The bounds of the waits.</param>
    /// <param name="calls">The system's calls.</param>
    /// <param name="reading">What the endpoint reported.</param>
    /// <param name="asked">The sound to be held ahead.</param>
    /// <param name="granted">The format granted.</param>
    /// <param name="client">The audio client.</param>
    /// <param name="signal">The event.</param>
    /// <param name="stream">The stream's calls.</param>
    /// <param name="streamReading">What the system granted of the stream.</param>
    /// <returns>The opened device.</returns>
    let private assemble timing calls reading asked granted client signal stream streamReading =
        let shared = Loop.make granted.GrantedChannels reading.Mix.Channels streamReading.BufferFrames
        let events = Mailbox.make ()
        let portEvents = Mailbox.make ()

        let post event =
            Mailbox.post event events |> ignore

            match Offer.portEvent reading event with
            | Some portEvent -> Mailbox.post portEvent portEvents |> ignore
            | None -> ()

        let worker = ref None

        let handing =
            match asked with
            | AheadAutomatic -> ValueNone
            | AheadOf _ -> ValueSome(AheadCells.make granted.GrantedRate)

        let context =
            {
                Shared = shared
                Stream = stream
                BufferFrames = streamReading.BufferFrames
                WaitMilliseconds = waitMilliseconds timing reading.DefaultPeriod
                SilentWaitLimit = timing.SilentWaitLimit
                Post = post
                Handing = handing
                BeyondFrames = int (float streamReading.LatencyHns * float granted.GrantedRate / 1.0e7)
            }

        let stopClient () =
            handing |> ValueOption.iter (fun cells -> AheadCells.stopped cells (Stopwatch.GetTimestamp()))
            stream.Wake()

            match Volatile.Read(&worker.contents) |> Option.map (fun running -> running.Join timing.JoinMilliseconds) with
            | Some false -> post LoopStillInside
            | Some true
            | None -> ()

            Volatile.Write(&worker.contents, None)

            let stopped =
                match calls.Stop client with
                | Ok() -> []
                | Error failure ->
                    post (StopRefused failure)
                    [ failure ]

            match calls.Reset client with
            | Ok() -> stopped
            | Error failure ->
                post (StopRefused failure)
                stopped @ [ failure ]

        let rec start source =
            match Volatile.Read(&shared.PhaseCell.contents) with
            | Running -> Error AlreadyStarted
            | Lost
            | LostRunning
            | Closed -> Error DeviceGone
            | Broken(exceptionType, message)
            | BrokenRunning(exceptionType, message) -> Error(DeviceFaulted(exceptionType, message))
            | Idle as seen ->
                Volatile.Write(&shared.SourceCell.contents, source)

                match Loop.swap shared seen Running with
                | false -> start source
                | true ->
                    Volatile.Write(&shared.SilentWaits.contents, 0)
                    handing |> ValueOption.iter AheadCells.starting

                    match calls.Start client with
                    | Ok() ->
                        Volatile.Write(&worker.contents, Some(calls.Spawn(Loop.guarded calls context)))
                        Ok()
                    | Error failure ->
                        post (StartRefused failure)
                        Loop.swap shared Running Idle |> ignore
                        Error(faultOf granted failure)

        let rec stop () =
            match Volatile.Read(&shared.PhaseCell.contents) with
            | Idle -> Error NotStarted
            | Lost
            | Closed -> Error DeviceGone
            | Broken(exceptionType, message) -> Error(DeviceFaulted(exceptionType, message))
            | BrokenRunning(exceptionType, message) as seen ->
                match Loop.swap shared seen (Broken(exceptionType, message)) with
                | false -> stop ()
                | true ->
                    stopClient () |> ignore
                    Error(DeviceFaulted(exceptionType, message))
            | LostRunning as seen ->
                match Loop.swap shared seen Lost with
                | false -> stop ()
                | true ->
                    stopClient () |> ignore
                    Error DeviceGone
            | Running as seen ->
                match Loop.swap shared seen Idle with
                | false -> stop ()
                | true ->
                    match stopClient () with
                    | [] -> Ok()
                    | failure :: _ -> Error(faultOf granted failure)

        let state () =
            match Volatile.Read(&shared.PhaseCell.contents) with
            | Idle -> Stopped
            | Running -> Started
            | Broken(exceptionType, message)
            | BrokenRunning(exceptionType, message) -> Faulted(exceptionType, message)
            | Lost
            | LostRunning
            | Closed -> Gone

        let release stopped =
            stream.Release()
            calls.ReleaseClient client

            let closed =
                match calls.CloseEvent signal with
                | Ok() -> []
                | Error failure -> [ failure ]

            Volatile.Write(&shared.SourceCell.contents, Loop.silence)
            stopped @ closed

        let close () =
            match Interlocked.Exchange(&shared.PhaseCell.contents, Closed) with
            | Closed -> []
            | Running
            | LostRunning
            | BrokenRunning _ -> release (stopClient ())
            | Idle
            | Lost
            | Broken _ -> release []

        let poll () =
            match Volatile.Read(&shared.PhaseCell.contents) with
            | Closed
            | Lost
            | LostRunning
            | Broken _
            | BrokenRunning _ -> ()
            | Idle
            | Running ->
                match Offer.change reading (calls.Read()) with
                | Some event ->
                    Loop.endWith shared post event Loop.becomeLost
                | None -> ()

        {
            Device =
                { new IDevice with
                    /// <summary>What the device offers.</summary>
                    member _.Offered = Offer.destination reading
                    /// <summary>The grant of the request.</summary>
                    member _.Granted = granted
                    /// <summary>The state.</summary>
                    /// <returns>The state.</returns>
                    member _.State() = state ()
                    /// <summary>Starts the stream and the loop.</summary>
                    /// <param name="source">Where the frames come from.</param>
                    /// <returns>Unit, or the fault.</returns>
                    member _.Start source = start source
                    /// <summary>Stops the loop and the stream.</summary>
                    /// <returns>Unit, or the fault.</returns>
                    member _.Stop() = stop ()
                    /// <summary>The events of the port since the last call.</summary>
                    /// <returns>The events, oldest first, each once.</returns>
                    member _.TakeEvents() = Mailbox.takeAll portEvents
                    /// <summary>What the device holds of the sound it was handed.</summary>
                    /// <returns>The reading.</returns>
                    member _.Ahead() =
                        match handing with
                        | ValueNone -> PlaysAsAsked
                        | ValueSome cells -> AheadCells.read cells (Stopwatch.GetTimestamp())
                    /// <summary>The platform's means to run a thread ahead of others.</summary>
                    /// <param name="frames">The frames of a turn.</param>
                    /// <returns>The means.</returns>
                    member _.Urgency _ = urgencyOf calls
                    /// <summary>What the system reports of the latency of the stream.</summary>
                    /// <returns>The latency the system gave when the stream was opened.</returns>
                    member _.Latency() = latency reading streamReading }
            Reading = reading
            Stream = streamReading
            TakeEvents = fun () -> Mailbox.takeAll events
            Poll = poll
            Counts = fun () -> Loop.counts shared
            Close = close
        }

    /// <summary>
    /// Takes the client through the format check, the initialisation and the stream, releasing it on any failure.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="reading">What the endpoint reported.</param>
    /// <param name="asked">The sound to be held ahead.</param>
    /// <param name="granted">The format granted, for the refusal that carries it.</param>
    /// <param name="client">The audio client.</param>
    /// <returns>The event, the stream's calls and what the system granted, or why not; a failure leaves the client released and the event closed.</returns>
    let private negotiate calls reading asked granted client =
        let refuse failure =
            calls.ReleaseClient client

            match refusesFormat failure with
            | true -> Error(ClientFormatRefused granted)
            | false -> Error(SystemFailed failure)

        match calls.Supports client reading.Mix |> Result.bind (fun () -> calls.Initialise client reading.Mix (bufferDuration reading.DefaultPeriod asked)) with
        | Error failure -> refuse failure
        | Ok() ->
            match streamOn calls client reading with
            | Error failure -> refuse failure
            | Ok(signal, stream, streamReading) when streamReading.BufferFrames < 1 ->
                stream.Release()
                calls.CloseEvent signal |> ignore
                calls.ReleaseClient client
                Error(BufferUnusable streamReading.BufferFrames)
            | Ok(signal, stream, streamReading) -> Ok(signal, stream, streamReading)

    /// <summary>
    /// Opens the default render endpoint through a set of system calls.
    /// </summary>
    /// <param name="timing">The bounds of the waits.</param>
    /// <param name="calls">The system's calls: the real ones, or a fake.</param>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The opened device, or why not; a failure leaves nothing acquired.</returns>
    /// <remarks>
    /// The device offers the mix format's rate and channels and float32; the grant is the pure grant of that offer. A grant of fewer channels than the endpoint's is served by the backend's own channel map (one channel is copied to every channel, several fill the first ones and the rest are silent), because the shared-mode engine takes the mix format and the system's converter is not used. The client is initialised with the mix format exactly as the endpoint reported it, shared, event driven, with the default period as the buffer duration, or the length the request asks to be held ahead; a client that says it would play something else in its place (S_FALSE, unsupported) is a refusal of the format. The loop's thread is made at start, not here. Nothing is called in a turn of the loop that opening did not make ready.
    /// </remarks>
    let openTimed timing calls request =
        match calls.Read() with
        | Error failure -> Error(SystemFailed failure)
        | Ok reading ->
            match Offer.check reading with
            | Error reason -> Error(MixFormatRefused reason)
            | Ok() ->
                let granted = Request.grant request (Offer.destination reading)

                match calls.Activate() with
                | Error failure -> Error(SystemFailed failure)
                | Ok client ->
                    match negotiate calls reading request.AskedAhead granted client with
                    | Error fault -> Error fault
                    | Ok(signal, stream, streamReading) -> Ok(assemble timing calls reading request.AskedAhead granted client signal stream streamReading)

    /// <summary>
    /// Opens the default render endpoint of this machine with the standard bounds.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The opened device, or why not.</returns>
    let openWith calls request = openTimed Timing.standard calls request
