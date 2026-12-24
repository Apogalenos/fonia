namespace Fonia.Device.CoreAudio

open System.Threading
open Fonia.Device
open Fonia.Output

/// <summary>
/// One thing done in opening, and how to undo it.
/// </summary>
type OpeningStep<'failure> =
    {
        /// Does it.
        Perform: unit -> Result<unit, 'failure>
        /// Undoes it, for a failure later in the opening; a failure of the undoing is not reported.
        Undo: unit -> unit
    }

/// <summary>
/// What the lifecycle of a device needs of the system it runs on, for one kind of failure.
/// </summary>
[<NoEquality; NoComparison>]
type Control<'failure> =
    {
        /// What the device offers.
        Offered: Destination
        /// The format granted.
        Granted: Grant
        /// Starts the unit, once the phase says running; a failure leaves the phase idle.
        StartUnit: unit -> Result<unit, 'failure>
        /// Stops the unit.
        StopUnit: unit -> Result<unit, 'failure>
        /// Undoes the opening, in the reverse order, after the unit has been stopped; answers the failures it met.
        Release: unit -> 'failure list
        /// The fault of the port that a failed call of the system comes to.
        FaultOf: 'failure -> DeviceFault
        /// Told of a start the system refused.
        OnStartRefused: 'failure -> unit
        /// Told of a stop the system refused.
        OnStopRefused: 'failure -> unit
        /// Told that a callback was still inside the source a second after the stop.
        OnStillInside: unit -> unit
        /// Takes the port's events since the last call, oldest first, each delivered once.
        TakeEvents: unit -> DeviceEvent list
        /// What the system says of the latency.
        Latency: unit -> LatencyAnswer
    }

module Lifecycle =

    /// <summary>
    /// Makes a step of an opening.
    /// </summary>
    /// <param name="perform">Does it.</param>
    /// <param name="undo">Undoes it.</param>
    /// <returns>The step.</returns>
    let step perform undo = { Perform = perform; Undo = undo }

    /// <summary>
    /// Changes the phase from one to another if it still holds the first.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="before">The phase expected.</param>
    /// <param name="after">The phase wanted.</param>
    /// <returns>Whether the change was made.</returns>
    let swap shared before after =
        obj.ReferenceEquals(Interlocked.CompareExchange(&shared.PhaseCell.contents, after, before), before)

    /// <summary>
    /// Makes the device gone, from whatever it was doing, unless it already is or is closed.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    [<TailCall>]
    let rec becomeLost shared =
        let seen = Volatile.Read(&shared.PhaseCell.contents)

        match seen with
        | Idle ->
            match swap shared seen Lost with
            | true -> ()
            | false -> becomeLost shared
        | Running ->
            match swap shared seen LostRunning with
            | true -> ()
            | false -> becomeLost shared
        | Suspended ->
            match swap shared seen Lost with
            | true -> ()
            | false -> becomeLost shared
        | Lost
        | LostRunning
        | Broken _
        | BrokenRunning _
        | Closed -> ()

    /// <summary>
    /// Makes the device faulted, from whatever it was doing, when the source threw on the system's thread.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="exceptionType">The type name of the exception.</param>
    /// <param name="message">The exception's message.</param>
    /// <remarks>
    /// A device that is gone, faulted already or closed stays what it is: the first thing that ended the device is what it reports.
    /// </remarks>
    [<TailCall>]
    let rec becomeBroken shared exceptionType message =
        let seen = Volatile.Read(&shared.PhaseCell.contents)

        match seen with
        | Idle ->
            match swap shared seen (Broken(exceptionType, message)) with
            | true -> ()
            | false -> becomeBroken shared exceptionType message
        | Running ->
            match swap shared seen (BrokenRunning(exceptionType, message)) with
            | true -> ()
            | false -> becomeBroken shared exceptionType message
        | Suspended ->
            match swap shared seen (Broken(exceptionType, message)) with
            | true -> ()
            | false -> becomeBroken shared exceptionType message
        | Lost
        | LostRunning
        | Broken _
        | BrokenRunning _
        | Closed -> ()

    /// <summary>
    /// Does the steps in order and, at the first failure, undoes the ones done, last first.
    /// </summary>
    /// <param name="steps">The steps still to do.</param>
    /// <param name="finished">The steps done, last first.</param>
    /// <returns>Unit, or the first failure.</returns>
    [<TailCall>]
    let rec run steps finished =
        match steps with
        | [] -> Ok()
        | step :: rest ->
            match step.Perform() with
            | Ok() -> run rest (step :: finished)
            | Error failure ->
                finished |> List.iter (fun done' -> done'.Undo())
                Error failure

    /// <summary>
    /// Waits, off the audio thread, until no callback is inside the source, for at most the tries given.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="tries">The waits left, a millisecond each.</param>
    /// <returns>Whether the source was quiet.</returns>
    [<TailCall>]
    let rec awaitQuiet shared tries =
        match Volatile.Read(&shared.Inside.contents), tries with
        | 0, _ -> true
        | _, 0 -> false
        | _, left ->
            Thread.Sleep 1
            awaitQuiet shared (left - 1)

    /// <summary>
    /// Stops the unit, then waits until no callback is inside the source.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="control">What the device needs of its system.</param>
    /// <returns>The failures of the stop, none or one.</returns>
    /// <remarks>
    /// The phase has been changed before this is called, so a callback that starts after it finds the device not running and does not enter the source; the wait is for the ones already inside.
    /// </remarks>
    let stopUnit shared control =
        let stopped =
            match control.StopUnit() with
            | Ok() -> []
            | Error failure ->
                control.OnStopRefused failure
                [ failure ]

        match awaitQuiet shared 1000 with
        | true -> ()
        | false -> control.OnStillInside()

        stopped

    /// <summary>
    /// Takes a running device out of its run without making it gone: the system has taken the audio, as it does for a call or an alarm, and may give it back.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="control">What the device needs of its system.</param>
    /// <returns>Whether the device was running and now is suspended; false when it was not running, in which case nothing is done.</returns>
    /// <remarks>
    /// The source is not called after the phase has changed and the callbacks inside it have finished. The device keeps its source, and `resume` runs it again.
    /// </remarks>
    let rec suspend shared control =
        match Volatile.Read(&shared.PhaseCell.contents) with
        | Running as seen ->
            match swap shared seen Suspended with
            | true ->
                stopUnit shared control |> ignore
                true
            | false -> suspend shared control
        | Idle
        | Suspended
        | Lost
        | LostRunning
        | Broken _
        | BrokenRunning _
        | Closed -> false

    /// <summary>
    /// Runs a suspended device again with the source it had, after the system gives the audio back.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="control">What the device needs of its system.</param>
    /// <returns>Whether the device is running again; false when it was not suspended (the host stopped it, or it is gone), or when the system refused the start, in which case the device is stopped and the refusal is told.</returns>
    let rec resume shared control =
        match Volatile.Read(&shared.PhaseCell.contents) with
        | Suspended as seen ->
            match swap shared seen Running with
            | false -> resume shared control
            | true ->
                match control.StartUnit() with
                | Ok() -> true
                | Error failure ->
                    control.OnStartRefused failure
                    swap shared Running Idle |> ignore
                    false
        | Idle
        | Running
        | Lost
        | LostRunning
        | Broken _
        | BrokenRunning _
        | Closed -> false

    /// <summary>
    /// Makes the port of a device and the function that closes it, over what the system does and the phase the callback shares.
    /// </summary>
    /// <param name="shared">What is shared with the callback.</param>
    /// <param name="control">What the device needs of its system.</param>
    /// <returns>The device, and the close: total and idempotent, it stops the unit if it runs, undoes the opening and answers the failures met.</returns>
    let device shared control =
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

                match swap shared seen Running with
                | false -> start source
                | true ->
                    match control.StartUnit() with
                    | Ok() -> Ok()
                    | Error failure ->
                        control.OnStartRefused failure
                        swap shared Running Idle |> ignore
                        Error(control.FaultOf failure)

        let rec stop () =
            match Volatile.Read(&shared.PhaseCell.contents) with
            | Idle -> Error NotStarted
            | Lost
            | Closed -> Error DeviceGone
            | Suspended as seen ->
                match swap shared seen Idle with
                | false -> stop ()
                | true -> Ok()
            | Broken(exceptionType, message) -> Error(DeviceFaulted(exceptionType, message))
            | BrokenRunning(exceptionType, message) as seen ->
                match swap shared seen (Broken(exceptionType, message)) with
                | false -> stop ()
                | true ->
                    stopUnit shared control |> ignore
                    Error(DeviceFaulted(exceptionType, message))
            | LostRunning as seen ->
                match swap shared seen Lost with
                | false -> stop ()
                | true ->
                    stopUnit shared control |> ignore
                    Error DeviceGone
            | Running as seen ->
                match swap shared seen Idle with
                | false -> stop ()
                | true ->
                    match stopUnit shared control with
                    | [] -> Ok()
                    | failure :: _ -> Error(control.FaultOf failure)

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

        let close () =
            match Interlocked.Exchange(&shared.PhaseCell.contents, Closed) with
            | Closed -> []
            | Running
            | LostRunning
            | BrokenRunning _ ->
                let stopped = stopUnit shared control
                let released = control.Release()
                Volatile.Write(&shared.SourceCell.contents, Callback.silence)
                stopped @ released
            | Idle
            | Suspended
            | Lost
            | Broken _ ->
                let released = control.Release()
                Volatile.Write(&shared.SourceCell.contents, Callback.silence)
                released

        { new IDevice with
            /// <summary>What the device offers.</summary>
            member _.Offered = control.Offered
            /// <summary>The grant of the request.</summary>
            member _.Granted = control.Granted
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
            member _.TakeEvents() = control.TakeEvents()
            /// <summary>What the device holds of the sound it was handed.</summary>
            /// <returns>The reading.</returns>
            member _.Ahead() = PlaysAsAsked
            /// <summary>The platform's means to run a thread ahead of others.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The means.</returns>
            member _.Urgency _ = Urgency.none
            /// <summary>What the system says of the latency.</summary>
            /// <returns>The answer.</returns>
            member _.Latency() = control.Latency() },
        close
