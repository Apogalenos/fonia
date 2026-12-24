namespace Fonia.Device.Linux

open System
open System.Diagnostics
open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop
open System.Threading
open System.Threading.Tasks
open Fonia.Device
open Fonia.Output

/// <summary>
/// Why an ALSA device could not be opened.
/// </summary>
type AlsaOpenFault = AlsaCouldNotOpen of failure: AlsaFailure

/// <summary>
/// An open device on ALSA, with what only this backend can tell.
/// </summary>
[<NoEquality; NoComparison>]
type AlsaDevice =
    {
        /// The port.
        AlsaPort: IDevice
        /// What the device said it takes.
        AlsaCapabilities: Capabilities
        /// The events since the device was opened, oldest first.
        AlsaEvents: unit -> AlsaEvent list
        /// The periods the source filled with fewer frames than were asked.
        AlsaUnderruns: unit -> int64
        /// The sizes the device granted the stream now playing, if one is: the period and the buffer in frames.
        AlsaSizes: unit -> (int * int) option
        /// Stops what plays and releases the device; it is of no use afterwards.
        AlsaClose: unit -> Result<unit, AlsaFailure>
    }

/// <summary>
/// What a push loop is: the device it writes to, the native block it fills, the flag that ends it, and the work itself.
/// </summary>
type private Loop =
    {
        /// The opened device.
        Opened: OpenedPcm
        /// The native block, one period of float32 samples.
        Block: nativeint
        /// Set to end the loop.
        Ending: bool ref
    }

/// <summary>
/// A push loop and the task it runs on, on a thread of its own.
/// </summary>
type private Running =
    {
        /// The loop.
        Pumped: Loop
        /// The task.
        Work: Task<unit>
    }

/// <summary>
/// What an ALSA device is doing: idle, opening a device, playing, suspended by the system, stopping, lost to a failure with the loop it may still hold, or closed.
/// </summary>
type private AlsaPhase =
    | Idle
    | Starting
    | Playing of running: Running
    | Suspended of running: Running
    | Stopping
    | Lost of held: Running option
    | Closed

/// <summary>
/// How a write of one period ended.
/// </summary>
type private Written =
    | Whole
    | Failed of status: AlsaStatus

module Alsa =

    /// <summary>
    /// The fault of the port that stands for a failure to open a device on a named ALSA PCM.
    /// </summary>
    /// <param name="name">The PCM's name.</param>
    /// <param name="fault">Why the device could not be opened.</param>
    /// <returns>That the library or the PCM is absent, or the call the library refused and the number it answered.</returns>
    let faultOf name fault =
        match fault with
        | AlsaCouldNotOpen failure -> Faults.atAlsaOpening name failure

    /// <summary>
    /// Opens a device on a named ALSA PCM.
    /// </summary>
    /// <param name="calls">The library's calls.</param>
    /// <param name="name">The PCM's name, for example `default`.</param>
    /// <param name="preferred">The rate the host's render specification names, which a device with a range of rates is offered at when the request names none.</param>
    /// <param name="buffering">How much to buffer.</param>
    /// <param name="request">The request for the format.</param>
    /// <returns>The device, or why it could not be opened.</returns>
    /// <remarks>
    /// ALSA is a push interface: the device is started by a loop on a thread of its own that fills one period from the source (silence where the source gave less, an underrun counted) and writes it, blocking in the library until the device has room. An underrun of the device or a suspended stream is recovered by the library's documented remedy and the write is made again from where it stopped, with an event; any other failure ends the loop and the device is gone. Stopping ends the loop and waits for it, so the source is not called after `Stop` returns.
    /// </remarks>
    let openDevice calls name preferred buffering request =
        match calls.Probe name with
        | Error failure -> Error(AlsaCouldNotOpen failure)
        | Ok capabilities ->
            let offered = Offer.alsa preferred capabilities
            let granted = Request.grant request offered
            let channels = granted.GrantedChannels
            let period, buffer = Buffering.frames granted.GrantedRate buffering
            let phase = ref Idle
            let events = ref (List.empty<AlsaEvent>)
            let happenings = Mailbox.make ()
            let delay = ref Latencies.noDelayYet
            let underruns = Pull.noUnderruns ()

            let ask =
                {
                    PcmRate = granted.GrantedRate
                    PcmChannels = channels
                    PeriodAsked = period
                    BufferAsked = buffer
                }

            let handing =
                match buffer with
                | None -> ValueNone
                | Some _ -> ValueSome(AheadCells.make granted.GrantedRate)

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
                    | Playing running
                    | Suspended running -> Some(Lost(Some running))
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
                | Playing running as before ->
                    match swap before (Suspended running) with
                    | true -> happen InterruptionBegan
                    | false -> suspend ()
                | Idle
                | Starting
                | Suspended _
                | Stopping
                | Lost _
                | Closed -> ()

            let rec resume () =
                match Volatile.Read(&phase.contents) with
                | Suspended running as before ->
                    match swap before (Playing running) with
                    | true -> happen InterruptionEnded
                    | false -> resume ()
                | Idle
                | Starting
                | Playing _
                | Stopping
                | Lost _
                | Closed -> ()

            let rec writeFrom pcm block frames written =
                let answer = calls.Write pcm (block + nativeint (written * channels * 4)) (frames - written)

                match AlsaStatus.ofCode answer with
                | None when written + answer >= frames -> Whole
                | None -> writeFrom pcm block frames (written + answer)
                | Some status ->
                    match AlsaStatus.response status with
                    | WriteAgain -> writeFrom pcm block frames written
                    | RecoverThenWrite ->
                        let suspended = AlsaStatus.meansSuspended status

                        match suspended with
                        | true -> suspend ()
                        | false -> ()

                        match AlsaStatus.ofCode (calls.Recover pcm answer) with
                        | None ->
                            push (PcmRecovered status)

                            match suspended with
                            | true -> resume ()
                            | false -> handing |> ValueOption.iter AheadCells.ranOut

                            writeFrom pcm block frames written
                        | Some unrecovered -> Failed unrecovered
                    | GiveUp -> Failed status

            let tell opened given frames left =
                match handing with
                | ValueNone -> ()
                | ValueSome cells ->
                    let now = Stopwatch.GetTimestamp()
                    AheadCells.handed cells given frames

                    match AheadCells.read cells now with
                    | PlaysAhead(_, queued, Int32.MaxValue, _) when queued < opened.BufferGiven - opened.PeriodGiven -> ()
                    | PlaysAsAsked
                    | PlaysAhead _ when left < 0 -> ()
                    | PlaysAsAsked
                    | PlaysAhead _ -> AheadCells.lasts cells now left

            let finish running =
                handing |> ValueOption.iter (fun cells -> AheadCells.stopped cells (Stopwatch.GetTimestamp()))
                Volatile.Write(&running.Pumped.Ending.contents, true)
                running.Work.Wait()

                let dropped =
                    calls.Drop running.Pumped.Opened.Pcm
                    |> Result.bind (fun () -> calls.Close running.Pumped.Opened.Pcm)

                NativeMemory.Free(running.Pumped.Block.ToPointer())

                dropped
                |> Result.mapError (fun failure ->
                    push (PcmStopRefused failure)
                    failure)

            let start source =
                match Volatile.Read(&phase.contents) with
                | Closed
                | Lost _ -> Error DeviceGone
                | Starting
                | Playing _
                | Suspended _
                | Stopping -> Error AlreadyStarted
                | Idle as before ->
                    match swap before Starting with
                    | false -> Error AlreadyStarted
                    | true ->
                        match calls.Open name ask with
                        | Error { AlsaOutcome = AlsaReturned InvalidArgument } ->
                            swap Starting Idle |> ignore
                            Error(FormatRefused granted)
                        | Error failure ->
                            push (PcmStartRefused failure)

                            match Faults.onAlsaCall failure with
                            | LosesDevice ->
                                markLost ()
                                Error DeviceGone
                            | RefusesCall fault ->
                                swap Starting Idle |> ignore
                                Error fault
                        | Ok opened when opened.PcmRateGiven <> ask.PcmRate || opened.PcmChannelsGiven <> channels ->
                            calls.Close opened.Pcm |> ignore
                            swap Starting Idle |> ignore
                            Error(FormatRefused granted)
                        | Ok opened ->
                            let block = NativeMemory.AllocZeroed(unativeint (opened.PeriodGiven * channels * 4))
                            let pull = Pull.create { PulledSource = source; PulledChannels = channels; PulledUnderruns = underruns }
                            let loop =
                                {
                                    Opened = opened
                                    Block = NativePtr.toNativeInt (NativePtr.ofVoidPtr<byte> block)
                                    Ending = ref false
                                }

                            let rec pump () =
                                match Volatile.Read(&loop.Ending.contents) with
                                | true -> ()
                                | false ->
                                    let frames = opened.PeriodGiven
                                    let given = pull.Fill(Span<float32>(block, frames * channels))

                                    match writeFrom opened.Pcm loop.Block frames 0 with
                                    | Whole ->
                                        let left = calls.Delay opened.Pcm
                                        Volatile.Write(&delay.contents, left)
                                        tell opened given frames left
                                        pump ()
                                    | Failed status ->
                                        push (PcmLost status)
                                        markLost ()

                            let urged () =
                                let hurry = Urgency.enter calls.Urgency
                                pump ()
                                Urgency.leave calls.Urgency hurry

                            let work = new Task<unit>(Func<unit>(urged), TaskCreationOptions.LongRunning)
                            let running = { Pumped = loop; Work = work }

                            Volatile.Write(&delay.contents, Latencies.noDelayYet)
                            handing |> ValueOption.iter AheadCells.starting

                            match swap Starting (Playing running) with
                            | true ->
                                work.Start()
                                Ok()
                            | false ->
                                Volatile.Write(&loop.Ending.contents, true)
                                work.Start()
                                finish running |> ignore
                                Error DeviceGone

            let stop () =
                match Volatile.Read(&phase.contents) with
                | Idle
                | Starting
                | Stopping -> Error NotStarted
                | Closed -> Error DeviceGone
                | Lost None -> Error DeviceGone
                | Lost(Some running) as before ->
                    swap before (Lost None) |> ignore
                    finish running |> ignore
                    Error DeviceGone
                | Playing running
                | Suspended running as before ->
                    match swap before Stopping with
                    | false -> Error NotStarted
                    | true ->
                        match finish running with
                        | Ok() ->
                            swap Stopping Idle |> ignore
                            Ok()
                        | Error failure ->
                            markLost ()
                            Error(Faults.faultOf (Faults.onAlsaCall failure))

            let state () =
                match Volatile.Read(&phase.contents) with
                | Idle -> Stopped
                | Starting
                | Playing _
                | Stopping -> Started
                | Suspended _ -> DeviceState.Interrupted
                | Lost _
                | Closed -> Gone

            let sizes () =
                match Volatile.Read(&phase.contents) with
                | Playing running
                | Suspended running -> Some(running.Pumped.Opened.PeriodGiven, running.Pumped.Opened.BufferGiven)
                | Idle
                | Starting
                | Stopping
                | Lost _
                | Closed -> None

            let close () =
                match Volatile.Read(&phase.contents) with
                | Closed -> Ok()
                | before ->
                    Volatile.Write(&phase.contents, Closed)

                    match before with
                    | Playing running
                    | Suspended running
                    | Lost(Some running) -> finish running
                    | Idle
                    | Starting
                    | Stopping
                    | Lost None
                    | Closed -> Ok()

            let latency () =
                match Volatile.Read(&phase.contents) with
                | Playing _
                | Suspended _ -> Latencies.ofAlsa (Volatile.Read(&delay.contents))
                | Idle
                | Starting
                | Stopping
                | Lost _
                | Closed -> LatencyNotReported

            Ok
                {
                    AlsaPort =
                        { new IDevice with
                            /// <summary>What the device offers.</summary>
                            member _.Offered = offered
                            /// <summary>The grant of the request.</summary>
                            member _.Granted = granted
                            /// <summary>The state, derived from the phase.</summary>
                            /// <returns>The state.</returns>
                            member _.State() = state ()
                            /// <summary>Opens the device and starts the loop that feeds it from the source.</summary>
                            /// <param name="source">Where the frames come from.</param>
                            /// <returns>Unit, or the fault.</returns>
                            member _.Start source = start source
                            /// <summary>Ends the loop, waits for it, and releases the device; the source is not called after this returns.</summary>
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
                                | ValueSome cells -> AheadCells.read cells (Stopwatch.GetTimestamp())
                            /// <summary>The platform's means to run a thread ahead of others.</summary>
                            /// <param name="frames">The frames of a turn.</param>
                            /// <returns>The means.</returns>
                            member _.Urgency _ = calls.Urgency
                            /// <summary>The delay the loop read after the last period it wrote.</summary>
                            /// <returns>The latency, not yet known before the first period was written, or not reported.</returns>
                            member _.Latency() = latency () }
                    AlsaCapabilities = capabilities
                    AlsaEvents = fun () -> List.rev (Volatile.Read(&events.contents))
                    AlsaUnderruns = fun () -> Pull.counted underruns
                    AlsaSizes = sizes
                    AlsaClose = close
                }
