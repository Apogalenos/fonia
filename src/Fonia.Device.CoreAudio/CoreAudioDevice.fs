namespace Fonia.Device.CoreAudio

open System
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
        /// Closes the device: stops it if it runs, removes the listeners, uninitialises and disposes the unit. Total and idempotent; the second call does nothing.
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
    /// Opens the default output device through a set of system calls.
    /// </summary>
    /// <param name="calls">The system's calls: the real ones, or a fake.</param>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The opened device, or why not; a failure leaves nothing acquired.</returns>
    /// <remarks>
    /// The device offers its own nominal rate, up to its output channels and float32; the grant is the pure grant of that offer. The unit is handed float32 interleaved in the granted channels at the granted rate, which is the device's, so the system converts nothing of ours. The callback is one delegate made here and kept alive by a handle until the device is closed; the listeners are a second. A change of the default device, of the device's rate or of its being alive makes the device gone, posts the event, and from then on the callback answers silence.
    /// </remarks>
    let openWith calls request =
        match calls.Read() with
        | Error failure -> Error(SystemFailed failure)
        | Ok reading when reading.OutputChannels < 1 -> Error DeviceWithoutOutput
        | Ok reading ->
            let granted = Request.grant request (Offer.destination reading)
            let shared = Callback.make granted.GrantedChannels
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

            let callback = RenderCallback(fun _ flags _ _ frames list -> Callback.guarded shared fault flags (int frames) list)

            let listener =
                PropertyListener(fun _ _ _ _ ->
                    react ()
                    0)

            let watches = [ WatchDefaultOutput; WatchAlive reading.DeviceId; WatchRate reading.DeviceId ]

            let stepsOn handle =
                [ { Perform = fun () -> calls.SetFormat handle (float granted.GrantedRate) granted.GrantedChannels
                    Undo = ignore }
                  { Perform = fun () -> calls.SetCallback handle callback
                    Undo = ignore }
                  { Perform = fun () -> calls.Initialise handle
                    Undo = fun () -> calls.Uninitialise handle |> ignore } ]
                @ (watches
                   |> List.map (fun watch ->
                       { Perform = fun () -> calls.Listen watch listener
                         Undo = fun () -> calls.Unlisten watch listener |> ignore }))

            match calls.New() with
            | Error failure -> Error(SystemFailed failure)
            | Ok handle ->
                match run (stepsOn handle) [] with
                | Error failure ->
                    calls.Dispose handle |> ignore

                    match failure.Outcome with
                    | Returned status when failure.FailedCall = SetClientFormat && Status.meansFormatRefused status ->
                        Error(ClientFormatRefused granted)
                    | Returned _
                    | FrameworkAbsent -> Error(SystemFailed failure)
                | Ok() ->
                    let keepCallback = GCHandle.Alloc callback
                    let keepListener = GCHandle.Alloc listener

                    let stopUnit () =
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
                                match calls.Start handle with
                                | Ok() -> Ok()
                                | Error failure ->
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
                              yield calls.Uninitialise handle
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
                                    /// <summary>What the system reports of the latency of the device.</summary>
                                    /// <returns>The figures the system gave when the device was opened.</returns>
                                    member _.Latency() = Offer.latency reading }
                            Reading = reading
                            TakeEvents = fun () -> Mailbox.takeAll events
                            Counts = fun () -> Callback.counts shared
                            Close = close
                        }

    /// <summary>
    /// Opens the default output device of this Mac through the real frameworks.
    /// </summary>
    /// <param name="request">What the caller asks for.</param>
    /// <returns>The opened device, or why not.</returns>
    let openDefault request = openWith System.real request
