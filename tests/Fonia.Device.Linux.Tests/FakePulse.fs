module Fonia.Device.Linux.Tests.FakePulse

open System
open System.Threading
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport

/// <summary>
/// What the fake of the system's calls answers.
/// </summary>
type FakeScript =
    {
        /// The answer to the connection.
        Connecting: Result<unit, Failure>
        /// The answer to the server's information.
        ServerAnswer: Result<ServerReading, Failure>
        /// The answer to the sink's information.
        SinkAnswer: Result<SinkReading, Failure>
        /// The answer to the making of a stream.
        StreamAnswer: Result<unit, Failure>
        /// The rate and channels the fake gives a stream whatever it was asked for, when set.
        SpecGiven: (int * int) option
        /// The answer to the release of a stream.
        ClosingAnswer: Result<unit, Failure>
        /// The answer to the disconnection.
        DisconnectingAnswer: Result<unit, Failure>
        /// The answer to the reading of the latency of a stream the device holds.
        LatencyAnswer: Result<LatencyReading, Failure>
        /// Whether the library calls the pull once, with a small span, before the making of the stream has returned, as it does when the stream becomes ready.
        PullsWhileOpening: bool
    }

/// <summary>
/// A fake of the system's calls, the log of what was called, and the hands of the library: the events it raises and the serving of the pull.
/// </summary>
[<NoEquality; NoComparison>]
type Fake =
    {
        /// The calls to give the backend.
        Calls: SystemCalls
        /// What was called, oldest first.
        Log: unit -> string list
        /// Raises an event as the library would from its thread.
        Raise: DeviceEvent -> unit
        /// The asks of every stream made, oldest first.
        Asked: unit -> StreamAsk list
        /// Calls the pull of the stream that is open, as the library does on its own thread, with a span lent; gives minus one when no stream is open.
        Serve: IFrameSource
    }

let working =
    {
        Connecting = Ok()
        ServerAnswer = Ok server
        SinkAnswer = Ok sink
        StreamAnswer = Ok()
        SpecGiven = None
        ClosingAnswer = Ok()
        DisconnectingAnswer = Ok()
        LatencyAnswer = Ok NoTimingYet
        PullsWhileOpening = false
    }

/// <summary>
/// A failure of a call that came to a status.
/// </summary>
/// <param name="call">The call.</param>
/// <param name="status">The status.</param>
/// <returns>The failure.</returns>
let failing call status =
    { FailedCall = call; Outcome = Returned status }

/// <summary>
/// Makes a fake for a script.
/// </summary>
/// <param name="script">What it answers.</param>
/// <returns>The fake.</returns>
let make script =
    let log = ref []
    let asked = ref []
    let handler = ref ignore
    let current = ref None
    let gate = obj ()

    let note text =
        lock gate (fun () -> log.Value <- text :: log.Value)

    let calls =
        {
            ConnectServer =
                fun onEvent ->
                    note "connect"
                    handler.Value <- onEvent

                    script.Connecting
                    |> Result.map (fun () ->
                        {
                            Loop = 1n
                            Context = 2n
                            ConnectionHolds = obj ()
                            Notify = onEvent
                        })
            ReadServerInfo =
                fun _ ->
                    note "server"
                    script.ServerAnswer
            ReadSinkInfo =
                fun _ name ->
                    note $"sink:{name}"
                    script.SinkAnswer
            OpenPlayback =
                fun _ ask pull ->
                    note $"open:{ask.StreamRate}/{ask.StreamChannels}"

                    lock gate (fun () -> asked.Value <- ask :: asked.Value)

                    script.StreamAnswer
                    |> Result.map (fun () ->
                        lock gate (fun () -> current.Value <- Some pull)

                        match script.PullsWhileOpening with
                        | true -> pull.Fill(Span<float32>(Array.create (ask.StreamChannels * 4) 9.0f)) |> ignore
                        | false -> ()

                        let rate, channels = defaultArg script.SpecGiven (ask.StreamRate, ask.StreamChannels)

                        {
                            Stream = 3n
                            StreamDevice = "fonia"
                            SpecRate = rate
                            SpecChannels = channels
                            StreamGranted = grantedBuffer
                            Holds = obj ()
                        })
            ClosePlayback =
                fun _ _ ->
                    note "close"

                    lock gate (fun () -> current.Value <- None)

                    script.ClosingAnswer
            DisconnectServer =
                fun _ ->
                    note "disconnect"
                    script.DisconnectingAnswer
            ReadStreamLatency =
                fun _ _ holds ->
                    note "latency"

                    match holds () with
                    | true -> script.LatencyAnswer
                    | false -> Ok StreamReleased
            Urgency = Urgency.none
        }

    let serve =
        { new IFrameSource with
            /// <summary>Takes the lock the release takes, and calls the pull of the open stream, or says no stream is open.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The pull's answer, or minus one.</returns>
            member _.Fill target =
                Monitor.Enter gate

                try
                    match current.Value with
                    | Some pull -> pull.Fill target
                    | None -> -1
                finally
                    Monitor.Exit gate }

    {
        Calls = calls
        Log = fun () -> lock gate (fun () -> List.rev log.Value)
        Raise = fun event -> handler.Value event
        Asked = fun () -> lock gate (fun () -> List.rev asked.Value)
        Serve = serve
    }
