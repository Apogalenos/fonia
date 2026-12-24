module Fonia.Device.Linux.Tests.PulseSubject

open System
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.FakePulse

/// <summary>
/// The rate a plan's offer stands for: its only rate, or its highest.
/// </summary>
/// <param name="offer">What the system reports it offers.</param>
/// <returns>The rate in hertz.</returns>
let private rateOf offer =
    match offer.RatesOffered with
    | OnlyRate rate -> rate
    | RatesUpTo most -> most

/// <summary>
/// The fake's answer to the reading of a stream's latency: the plan's stream figure in seconds as microseconds, or the working answer when the plan reports no such figure.
/// </summary>
/// <param name="reports">The latency the plan reports, when it reports one.</param>
/// <returns>The answer.</returns>
let private latencyAnswerOf reports =
    match reports with
    | None -> working.LatencyAnswer
    | Some latency ->
        Latency.figures latency
        |> List.tryPick (fun figure ->
            match figure.Covers = Stream, figure.Amount with
            | true, InSeconds seconds -> Some(Ok(Microseconds(int64 (round (seconds * 1000000.0)))))
            | true, InFrames _
            | false, _ -> None)
        |> Option.defaultValue working.LatencyAnswer

/// <summary>
/// What the fake of the PulseAudio client library answers for a plan: a sink of the plan's rate and channels, a library that may be absent, a stream the server may refuse, and the latency the plan reports.
/// </summary>
/// <param name="plan">What the system does.</param>
/// <returns>The script.</returns>
/// <remarks>
/// A plan that refuses the start with a status is not scripted: the call name of the contract's status is a macOS call of its own, which no other backend can answer, so this subject does not declare that shape.
/// </remarks>
let private scriptFor plan =
    let sink =
        {
            SinkName = "fonia"
            SinkRate = rateOf plan.Offer
            SinkChannels = plan.Offer.ChannelsOffered
        }

    let connecting =
        match plan.Admission with
        | InterfaceAbsent name -> Error { FailedCall = Connect; Outcome = LibraryAbsent name }
        | Admitted
        | AdmittedAfterGesture
        | RefusesStart _ -> Ok()

    let streaming =
        match plan.Acceptance with
        | AcceptsFormat -> Ok()
        | RefusesFormat -> Error(failing OpenStream Invalid)

    { working with
        SinkAnswer = Ok sink
        Connecting = connecting
        StreamAnswer = streaming
        LatencyAnswer = latencyAnswerOf plan.Reports }

/// <summary>
/// Plays the plan's blocks through the fake as the library would: a pull for each block that is not empty, until the plan says the device goes away.
/// </summary>
/// <param name="plan">What the system does.</param>
/// <param name="fake">The fake of the library.</param>
/// <param name="channels">The granted channels.</param>
/// <returns>The bytes handed to the server, in order.</returns>
let private drive plan fake channels =
    let pulled index frames =
        match plan.Presence with
        | GoneAfter blocks when index >= blocks -> Array.empty
        | Stays
        | GoneBeforeStart
        | GoneAfter _ ->
            match frames with
            | 0 -> Array.empty
            | _ ->
                let buffer = Array.zeroCreate<float32> (frames * channels)

                match fake.Serve.Fill(Span<float32>(buffer)) with
                | -1 -> Array.empty
                | _ -> buffer |> Array.collect BitConverter.GetBytes

    let handed = plan.Blocks |> List.mapi pulled |> Array.concat

    match plan.Presence with
    | GoneAfter blocks when blocks <= List.length plan.Blocks -> fake.Raise StreamKilled
    | Stays
    | GoneBeforeStart
    | GoneAfter _ -> ()

    handed

let private silent =
    { new IFrameSource with
        /// <summary>Gives no frame.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>Zero.</returns>
        member _.Fill target = 0 }

/// <summary>
/// The rig of an opened device: the port with its start driving the plan, and what the contract watches.
/// </summary>
/// <param name="plan">What the system does.</param>
/// <param name="fake">The fake of the library.</param>
/// <param name="opened">The device the backend opened.</param>
/// <returns>The rig.</returns>
let private rigOf plan fake opened =
    let port = opened.Port
    let channels = port.Granted.GrantedChannels
    let heard = ResizeArray<byte>()
    let scratch = Array.zeroCreate<float32> 8192

    let device =
        { new IDevice with
            /// <summary>What the backend offers.</summary>
            member _.Offered = port.Offered
            /// <summary>The grant.</summary>
            member _.Granted = port.Granted
            /// <summary>The state.</summary>
            /// <returns>The state.</returns>
            member _.State() = port.State()
            /// <summary>Starts the backend and, when it accepts, has the fake ask the plan's blocks.</summary>
            /// <param name="source">Where the frames come from.</param>
            /// <returns>The backend's answer.</returns>
            member _.Start source =
                match port.Start source with
                | Ok() ->
                    let handed = drive plan fake channels
                    lock heard (fun () -> heard.AddRange handed)
                    Ok()
                | Error fault -> Error fault
            /// <summary>Stops the backend.</summary>
            /// <returns>The backend's answer.</returns>
            member _.Stop() = port.Stop()
            /// <summary>The backend's events.</summary>
            /// <returns>The events taken.</returns>
            member _.TakeEvents() = port.TakeEvents()
            /// <summary>What the device holds of the sound it was handed.</summary>
            /// <returns>The reading.</returns>
            member _.Ahead() = port.Ahead()
            /// <summary>The platform's means to run a thread ahead of others.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The means.</returns>
            member _.Urgency frames = port.Urgency frames
            /// <summary>The backend's latency.</summary>
            /// <returns>The latency.</returns>
            member _.Latency() = port.Latency() }

    let happen happening =
        match happening with
        | GestureMade -> ()
        | CallTaken -> fake.Raise StreamSuspended
        | CallEnded -> fake.Raise StreamResumed

    {
        Device = device
        Heard = fun () -> lock heard (fun () -> heard.ToArray())
        Callback = Some(fun frames -> fake.Serve.Fill(Span<float32>(scratch, 0, frames * channels)) |> ignore)
        Late = fun () -> fake.Serve.Fill(Span<float32>(scratch, 0, 2)) |> ignore
        Happen = happen
    }

let subject =
    {
        Name = "the Linux backend on the PulseAudio client interface over its fake seam"
        Period = 480
        Encodings = [ FloatingPoint32 ]
        Shapes = [ CanBeAbsent; CanBeInterrupted; StopsFaultingSource; LatencyOnceStarted; ReportsLatencyOf [ ReportedInSeconds Covers.Stream ] ]
        Open =
            fun plan request ->
                match List.tryFind (fun frames -> frames < 0) plan.Blocks with
                | Some frames -> Error(BlockLengthNegative frames)
                | None ->
                    let fake = make (scriptFor plan)

                    match Pulse.openDevice fake.Calls ServerDefault request with
                    | Error fault -> Error(Pulse.faultOf fault)
                    | Ok opened ->
                        match plan.Presence with
                        | GoneBeforeStart -> fake.Raise(ContextFailed ConnectionTerminated)
                        | Stays
                        | GoneAfter _ -> ()

                        match plan.Acceptance with
                        | AcceptsFormat -> Ok(rigOf plan fake opened)
                        | RefusesFormat ->
                            match opened.Port.Start silent with
                            | Error fault -> Error fault
                            | Ok() ->
                                opened.Port.Stop() |> ignore
                                Ok(rigOf plan fake opened)
    }
