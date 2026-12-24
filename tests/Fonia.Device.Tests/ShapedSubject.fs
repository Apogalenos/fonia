module Fonia.Device.Tests.ShapedSubject

open System
open Fonia.Device
open Fonia.Device.Contract

/// <summary>
/// What the model device is doing: idle, holding a source until the gesture, running, held by the system, or faulted.
/// </summary>
type private Phase =
    | Idle
    | Waiting of held: IFrameSource
    | Running
    | Held
    | Broken of exceptionType: string * message: string

/// <summary>
/// The phase and the events not yet taken, newest first.
/// </summary>
type private Cell =
    {
        /// What the device is doing.
        Phase: Phase
        /// The events raised and not taken.
        Raised: DeviceEvent list
    }

/// <summary>
/// A source that stops a source's exception at the edge: silence, and the fault handed to a function.
/// </summary>
/// <param name="fault">What to do with the exception's type name and message.</param>
/// <param name="broken">Whether the source has thrown already: it is then not called again.</param>
/// <param name="inner">The source.</param>
/// <returns>The guarded source.</returns>
let private guarded fault broken (inner: IFrameSource) =
    { new IFrameSource with
        /// <summary>Fills from the source, or with silence when it throws.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>The frames written.</returns>
        member _.Fill target =
            match broken () with
            | true ->
                target.Clear()
                0
            | false ->
                try
                    inner.Fill target
                with :? InvalidOperationException as failure ->
                    target.Clear()
                    fault (failure.GetType().Name) failure.Message
                    0 }

let subject =
    { SimulatedSubject.subject with
        Name = "the model of every shape"
        Shapes = [ RefusesWithStatus; CanBeAbsent; WaitsForGesture; ReportsLatencyInSeconds; MayReportNothing; CanBeInterrupted; StopsFaultingSource ]
        Open =
            fun plan request ->
                match plan.Admission with
                | InterfaceAbsent name -> Error(SystemAbsent name)
                | _ ->
                    SimulatedSubject.subject.Open plan request
                    |> Result.map (fun inner ->
                        let cell = ref { Phase = Idle; Raised = [] }
                        let gate = obj ()

                        let change update =
                            lock gate (fun () ->
                                let before = cell.Value
                                let after, answer = update before
                                cell.Value <- after
                                answer)

                        let fault kind message =
                            change (fun now -> { Phase = Broken(kind, message); Raised = CallbackFaulted(kind, message) :: now.Raised }, ())

                        let isBroken () =
                            match change (fun now -> now, now.Phase) with
                            | Broken _ -> true
                            | Idle
                            | Waiting _
                            | Running
                            | Held -> false

                        let runInner source =
                            inner.Device.Start(guarded fault isBroken source)

                        let start source =
                            match change (fun now -> now, now.Phase) with
                            | Idle ->
                                match plan.Admission with
                                | RefusesStart status -> Error(SystemRefused status)
                                | AdmittedAfterGesture ->
                                    change (fun now -> { now with Phase = Waiting source }, ())
                                    Ok()
                                | Admitted
                                | InterfaceAbsent _ ->
                                    change (fun now -> { now with Phase = Running }, ())
                                    runInner source
                            | Broken(kind, message) -> Error(DeviceFaulted(kind, message))
                            | Waiting _
                            | Running
                            | Held -> Error AlreadyStarted

                        let stop () =
                            match change (fun now -> now, now.Phase) with
                            | Idle -> Error NotStarted
                            | Waiting _ ->
                                change (fun now -> { now with Phase = Idle }, ())
                                Ok()
                            | Running
                            | Held ->
                                change (fun now -> { now with Phase = Idle }, ())
                                inner.Device.Stop()
                            | Broken(kind, message) -> Error(DeviceFaulted(kind, message))

                        let happen happening =
                            match happening, change (fun now -> now, now.Phase) with
                            | GestureMade, Waiting source ->
                                change (fun now -> { Phase = Running; Raised = GestureGiven :: now.Raised }, ())
                                runInner source |> ignore
                            | CallTaken, Running ->
                                change (fun now -> { Phase = Held; Raised = InterruptionBegan :: now.Raised }, ())
                            | CallEnded, Held ->
                                change (fun now -> { Phase = Running; Raised = InterruptionEnded :: now.Raised }, ())
                            | GestureMade, _
                            | CallTaken, _
                            | CallEnded, _ -> ()

                        {
                            inner with
                                Happen = happen
                                Device =
                                    { new IDevice with
                                        /// <summary>The inner device's offer.</summary>
                                        member _.Offered = inner.Device.Offered
                                        /// <summary>The inner device's grant.</summary>
                                        member _.Granted = inner.Device.Granted
                                        /// <summary>The state from the phase.</summary>
                                        /// <returns>The state.</returns>
                                        member _.State() =
                                            match change (fun now -> now, now.Phase) with
                                            | Idle -> inner.Device.State()
                                            | Waiting _ -> WaitingForGesture
                                            | Running ->
                                                match inner.Device.State() with
                                                | Gone -> Gone
                                                | Stopped
                                                | Started
                                                | WaitingForGesture
                                                | Interrupted
                                                | Faulted _ -> Started
                                            | Held -> Interrupted
                                            | Broken(kind, message) -> Faulted(kind, message)
                                        /// <summary>Starts, as the admission says.</summary>
                                        /// <param name="source">Where the frames come from.</param>
                                        /// <returns>Unit, or the fault.</returns>
                                        member _.Start source = start source
                                        /// <summary>Stops.</summary>
                                        /// <returns>Unit, or the fault.</returns>
                                        member _.Stop() = stop ()
                                        /// <summary>Takes the events, oldest first.</summary>
                                        /// <returns>The events.</returns>
                                        member _.TakeEvents() = change (fun now -> { now with Raised = [] }, List.rev now.Raised)
                                        /// <summary>What the device holds of the sound it was handed.</summary>
                                        /// <returns>The reading.</returns>
                                        member _.Ahead() = PlaysAsAsked
                                        /// <summary>The platform's means to run a thread ahead of others.</summary>
                                        /// <param name="frames">The frames of a turn.</param>
                                        /// <returns>The means.</returns>
                                        member _.Urgency _ = Urgency.none
                                        /// <summary>The latency the plan reports, unknown while waiting.</summary>
                                        /// <returns>The answer.</returns>
                                        member _.Latency() =
                                            match change (fun now -> now, now.Phase), plan.Reports with
                                            | Waiting _, _ -> LatencyNotYetKnown
                                            | _, Some latency -> LatencyReported latency
                                            | _, None -> LatencyNotReported }
                        }) }
