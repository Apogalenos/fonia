namespace Fonia.Device.CoreAudio

open System
open System.Diagnostics
open System.Runtime.InteropServices
open System.Threading
open Fonia.Output
open Fonia.Device

/// <summary>
/// Why a device could not be opened.
/// </summary>
type OpenFault =
    | SystemFailed of failure: Failure
    | DeviceWithoutOutput
    | ClientFormatRefused of refused: Grant

/// <summary>
/// An opened Core Audio device: the port, and what the port has no place for.
/// </summary>
[<NoEquality; NoComparison>]
type Opened =
    {
        /// The port.
        Port: IDevice
        /// What the system reported of the device when it was opened: its buffer, latency and safety offset among them.
        Reading: DeviceReading
        /// Takes the backend's own account of the events since the last call, oldest first: a change of device or of rate, a refusal of a call with its failure; each is delivered once. The port's events, which are a part of this account told in the port's words, are taken through the port.
        TakeEvents: unit -> SystemEvent list
        /// The counts the callback keeps.
        Counts: unit -> Counts
        /// Closes the device: stops it if it runs, removes the listeners and disposes the queue. Total and idempotent; the second call does nothing.
        Close: unit -> Failure list
    }

/// <summary>
/// One thing done in opening, and how to undo it.
/// </summary>
type private Step =
    {
        /// Does it.
        Perform: unit -> Result<unit, Failure>
        /// Undoes it, for a failure later in the opening; a failure of the undoing is not reported.
        Undo: unit -> unit
    }

module CoreAudioDevice =

    /// <summary>
    /// The fault of the port a failure of the system comes to, for a call that has no format to grant.
    /// </summary>
    /// <param name="failure">The failure.</param>
    /// <returns>SystemAbsent with the framework's name when the framework is absent; DeviceGone when the status says the device is lost; otherwise SystemRefused with the name of the call and the status number.</returns>
    let systemFault failure =
        match failure.Outcome with
        | FrameworkAbsent -> SystemAbsent(Call.framework failure.FailedCall)
        | Returned status ->
            match Status.meansDeviceLost status with
            | true -> DeviceGone
            | false -> SystemRefused { Call = Call.name failure.FailedCall; Code = Status.code status }

    /// <summary>
    /// The fault of the port a failed call comes to.
    /// </summary>
    /// <param name="granted">The format granted.</param>
    /// <param name="failure">The failure.</param>
    /// <returns>The format refused when the system says so; for every other failure what `systemFault` says: the device gone only for the five statuses that name a lost device, the refusal with the call's name and the status for the rest.</returns>
    let faultOf granted failure =
        match failure.Outcome with
        | Returned status when Status.meansFormatRefused status -> FormatRefused granted
        | Returned _
        | FrameworkAbsent -> systemFault failure

    /// <summary>
    /// The fault of the port that a device that could not be opened comes to.
    /// </summary>
    /// <param name="fault">Why the device was not opened.</param>
    /// <returns>The format refused with its grant; a failure of the system as `systemFault` says; no output device as the device gone, since a Mac with nothing to play on has no device there.</returns>
    let faultOfOpening fault =
        match fault with
        | ClientFormatRefused granted -> FormatRefused granted
        | SystemFailed failure -> systemFault failure
        | DeviceWithoutOutput -> DeviceGone

    /// <summary>
    /// Does the steps in order and, at the first failure, undoes the ones done, last first.
    /// </summary>
    /// <param name="steps">The steps still to do.</param>
    /// <param name="finished">The steps done, last first.</param>
    /// <returns>Unit, or the first failure.</returns>
    [<TailCall>]
    let rec private run steps finished =
        match steps with
        | [] -> Ok()
        | step :: rest ->
            match step.Perform() with
            | Ok() -> run rest (step :: finished)
            | Error failure ->
                finished |> List.iter (fun done' -> done'.Undo())
                Error failure

    /// <summary>
    /// Makes buffers of a queue, at the most the number given.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="queue">The queue.</param>
    /// <param name="bytes">The bytes of each.</param>
    /// <param name="left">The buffers left to make.</param>
    /// <param name="made">Those made.</param>
    /// <returns>The buffers, or the first failure; the queue disposes of those made.</returns>
    [<TailCall>]
    let rec private allocated calls queue bytes left made =
        match left with
        | 0 -> Ok(List.rev made)
        | _ ->
            match calls.Allocate queue bytes with
            | Error failure -> Error failure
            | Ok buffer -> allocated calls queue bytes (left - 1) (buffer :: made)

    /// <summary>
    /// Waits, off the audio thread, until no callback is inside the source, for at most a second.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="tries">The waits left, a millisecond each.</param>
    /// <returns>Whether the source was quiet.</returns>
    [<TailCall>]
    let rec private awaitQuiet shared tries =
        match Volatile.Read(&shared.Inside.contents), tries with
        | 0, _ -> true
        | _, 0 -> false
        | _, left ->
            Thread.Sleep 1
            awaitQuiet shared (left - 1)

    /// <summary>
    /// Opens the default output device through a set of system calls, with a queue of a stated shape.
    /// </summary>
    /// <param name="shapeOf">The buffers of the queue, for the rate granted and the frames of the device's own buffer.</param>
    /// <param name="calls">The system's calls: the real ones, or a fake.</param>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The opened device, or why not; a failure leaves nothing acquired.</returns>
    /// <remarks>
    /// The device offers its own nominal rate, up to its output channels and float32; the grant is the pure grant of that offer. The queue is handed float32 interleaved in the granted channels at the granted rate, which is the device's, so the system converts nothing of ours. The sound is handed over ahead of time and played by the system's own thread, which runs none of our code: while the program is held up, by a pause of the collector or a busy processor, the queue plays on (ADR-0023). The function given the empty buffers is one delegate made here and kept alive by a handle until the device is closed; the listeners are a second. A change of the default device, of the device's rate or of its being alive makes the device gone, posts the event, and from then on no buffer is refilled.
    /// </remarks>
    let openShaped shapeOf calls request =
        match calls.Read() with
        | Error failure -> Error(SystemFailed failure)
        | Ok reading when reading.OutputChannels < 1 -> Error DeviceWithoutOutput
        | Ok reading ->
            let granted = Request.grant request (Offer.destination reading)
            let shape = shapeOf granted.GrantedRate reading.BufferFrames
            let shared = Callback.make granted.GrantedChannels
            let cells = AheadCells.make granted.GrantedRate
            let events = Mailbox.make ()
            let portEvents = Mailbox.make ()

            let post now event =
                Mailbox.post event events |> ignore

                match Offer.portEvent now event with
                | Some portEvent -> Mailbox.post portEvent portEvents |> ignore
                | None -> ()

            let react () =
                let now = calls.Read()

                match Offer.change reading now with
                | Some event ->
                    post now event
                    Lifecycle.becomeLost shared
                | None -> ()

            let fault kind message =
                post (Ok reading) (SystemEvent.CallbackFaulted(kind, message))
                Lifecycle.becomeBroken shared kind message

            let refused failure =
                match Volatile.Read(&shared.PhaseCell.contents) with
                | Running ->
                    post (Ok reading) (HandingRefused failure)
                    Lifecycle.becomeLost shared
                | Idle
                | Suspended
                | Lost
                | LostRunning
                | Broken _
                | BrokenRunning _
                | Closed -> ()

            let leadAtFirst = float (2 * reading.BufferFrames + reading.SafetyOffsetFrames)

            let refilling =
                { Shared = shared
                  System = calls
                  Cells = cells
                  DeviceFrames = reading.BufferFrames
                  BeyondFrames = reading.LatencyFrames
                  LeadMost = float (4 * reading.BufferFrames + reading.SafetyOffsetFrames + reading.LatencyFrames)
                  Ends = ref 0.0
                  Lead = ref leadAtFirst
                  OnRefused = refused }

            let returned = BufferReturned(fun _ queue buffer -> Refill.returned refilling fault queue buffer)

            let listener =
                PropertyListener(fun _ _ _ _ ->
                    react ()
                    0)

            let watches = [ WatchDefaultOutput; WatchAlive reading.DeviceId; WatchRate reading.DeviceId ]

            let steps =
                watches
                |> List.map (fun watch ->
                    { Perform = fun () -> calls.Listen watch listener
                      Undo = fun () -> calls.Unlisten watch listener |> ignore })

            match calls.New (float granted.GrantedRate) granted.GrantedChannels returned with
            | Error failure ->
                match failure.Outcome with
                | Returned status when Status.meansFormatRefused status -> Error(ClientFormatRefused granted)
                | Returned _
                | FrameworkAbsent -> Error(SystemFailed failure)
            | Ok handle ->
                let made =
                    allocated calls handle (shape.FramesEach * granted.GrantedChannels * 4) shape.Buffers []
                    |> Result.bind (fun buffers -> run steps [] |> Result.map (fun () -> buffers))

                match made with
                | Error failure ->
                    calls.Dispose handle |> ignore
                    Error(SystemFailed failure)
                | Ok buffers ->
                    let keepCallback = GCHandle.Alloc returned
                    let keepListener = GCHandle.Alloc listener

                    let stopUnit () =
                        AheadCells.stopped cells (Stopwatch.GetTimestamp())

                        let stopped =
                            match calls.Stop handle with
                            | Ok() -> []
                            | Error failure ->
                                post (Ok reading) (StopRefused failure)
                                [ failure ]

                        match awaitQuiet shared 1000 with
                        | true -> ()
                        | false -> post (Ok reading) CallbackStillInside

                        stopped

                    let begun () =
                        AheadCells.starting cells
                        refilling.Ends.Value <- 0.0
                        refilling.Lead.Value <- leadAtFirst
                        buffers |> List.iter (fun buffer -> Marshal.WriteInt64(buffer, 24, 0L))
                        Refill.prime refilling fault handle buffers |> Result.bind (fun () -> calls.Start handle)

                    let rec start source =
                        match Volatile.Read(&shared.PhaseCell.contents) with
                        | Running
                        | Suspended -> Error AlreadyStarted
                        | Lost
                        | LostRunning
                        | Closed -> Error DeviceGone
                        | Broken(exceptionType, message)
                        | BrokenRunning(exceptionType, message) -> Error(DeviceFaulted(exceptionType, message))
                        | Idle as seen ->
                            Volatile.Write(&shared.SourceCell.contents, source)

                            match Lifecycle.swap shared seen Running with
                            | false -> start source
                            | true ->
                                match begun () with
                                | Ok() -> Ok()
                                | Error failure ->
                                    AheadCells.stopped cells (Stopwatch.GetTimestamp())
                                    calls.Stop handle |> ignore
                                    post (Ok reading) (StartRefused failure)
                                    Lifecycle.swap shared Running Idle |> ignore
                                    Error(faultOf granted failure)

                    let rec stop () =
                        match Volatile.Read(&shared.PhaseCell.contents) with
                        | Idle -> Error NotStarted
                        | Lost
                        | Closed -> Error DeviceGone
                        | Suspended as seen ->
                            match Lifecycle.swap shared seen Idle with
                            | false -> stop ()
                            | true -> Ok()
                        | Broken(exceptionType, message) -> Error(DeviceFaulted(exceptionType, message))
                        | BrokenRunning(exceptionType, message) as seen ->
                            match Lifecycle.swap shared seen (Broken(exceptionType, message)) with
                            | false -> stop ()
                            | true ->
                                stopUnit () |> ignore
                                Error(DeviceFaulted(exceptionType, message))
                        | LostRunning as seen ->
                            match Lifecycle.swap shared seen Lost with
                            | false -> stop ()
                            | true ->
                                stopUnit () |> ignore
                                Error DeviceGone
                        | Running as seen ->
                            match Lifecycle.swap shared seen Idle with
                            | false -> stop ()
                            | true ->
                                match stopUnit () with
                                | [] -> Ok()
                                | failure :: _ -> Error(faultOf granted failure)

                    let state () =
                        match Volatile.Read(&shared.PhaseCell.contents) with
                        | Idle -> Stopped
                        | Running -> Started
                        | Suspended -> Interrupted
                        | Broken(exceptionType, message)
                        | BrokenRunning(exceptionType, message) -> Faulted(exceptionType, message)
                        | Lost
                        | LostRunning
                        | Closed -> Gone

                    let release stopped =
                        let released =
                            [ yield! watches |> List.map (fun watch -> calls.Unlisten watch listener)
                              yield calls.Dispose handle ]
                            |> List.choose (function
                                | Ok() -> None
                                | Error failure -> Some failure)

                        keepCallback.Free()
                        keepListener.Free()
                        Volatile.Write(&shared.SourceCell.contents, Callback.silence)
                        stopped @ released

                    let close () =
                        match Interlocked.Exchange(&shared.PhaseCell.contents, Closed) with
                        | Closed -> []
                        | Running
                        | LostRunning
                        | BrokenRunning _ -> release (stopUnit ())
                        | Idle
                        | Suspended
                        | Lost
                        | Broken _ -> release []

                    Ok
                        {
                            Port =
                                { new IDevice with
                                    /// <summary>What the device offers.</summary>
                                    member _.Offered = Offer.destination reading
                                    /// <summary>The grant of the request.</summary>
                                    member _.Granted = granted
                                    /// <summary>The state.</summary>
                                    /// <returns>The state.</returns>
                                    member _.State() = state ()
                                    /// <summary>Starts the unit.</summary>
                                    /// <param name="source">Where the frames come from.</param>
                                    /// <returns>Unit, or the fault.</returns>
                                    member _.Start source = start source
                                    /// <summary>Stops the unit.</summary>
                                    /// <returns>Unit, or the fault.</returns>
                                    member _.Stop() = stop ()
                                    /// <summary>The port's events since the last call, oldest first, each once.</summary>
                                    /// <returns>The events.</returns>
                                    member _.TakeEvents() = Mailbox.takeAll portEvents
                                    /// <summary>What the device holds of the sound it was handed.</summary>
                                    /// <returns>The reading.</returns>
                                    member _.Ahead() = AheadCells.read cells (Stopwatch.GetTimestamp())
                                    /// <summary>The platform's means to run a thread ahead of others.</summary>
                                    /// <param name="frames">The frames of a turn.</param>
                                    /// <returns>The means.</returns>
                                    member _.Urgency frames = calls.Urgency(1000.0 * float frames / float granted.GrantedRate)
                                    /// <summary>What the system reports of the latency of the device.</summary>
                                    /// <returns>The figures the system gave when the device was opened, and the sound that waits in the queue now.</returns>
                                    member _.Latency() =
                                        match AheadCells.read cells (Stopwatch.GetTimestamp()) with
                                        | PlaysAsAsked
                                        | PlaysAhead(_, _, Int32.MaxValue, _) -> Offer.latency 0 reading
                                        | PlaysAhead(_, queued, _, _) -> Offer.latency queued reading }
                            Reading = reading
                            TakeEvents = fun () -> Mailbox.takeAll events
                            Counts = fun () -> Callback.counts shared
                            Close = close
                        }

    /// <summary>
    /// Opens the default output device through a set of system calls.
    /// </summary>
    /// <param name="calls">The system's calls: the real ones, or a fake.</param>
    /// <param name="request">What the caller asks for, the sound to be held ahead among it; a fifth of a second when it leaves that to the device.</param>
    /// <returns>The opened device, or why not; a failure leaves nothing acquired.</returns>
    let openWith calls request =
        openShaped (fun rate deviceFrames -> QueueShape.holding rate deviceFrames request.AskedAhead) calls request

    /// <summary>
    /// Opens the default output device of this Mac through the real frameworks.
    /// </summary>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The opened device, or why not.</returns>
    let openDefault request = openWith System.real request
