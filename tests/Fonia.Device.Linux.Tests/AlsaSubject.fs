module Fonia.Device.Linux.Tests.AlsaSubject

open System
open System.Threading
open Fonia.Output
open Fonia.Device
open Fonia.Device.Contract
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.FakeAlsa

/// <summary>
/// The rate a plan's offer stands for: its only rate, or its highest.
/// </summary>
/// <param name="offer">What the system reports it offers.</param>
/// <returns>The rate in hertz.</returns>
let private rateOf offer =
    match offer.RatesOffered with
    | OnlyRate rate -> rate
    | RatesUpTo most -> most

[<Literal>]
let private periodFrames = 480

/// <summary>
/// The fake's delay answer for a plan: the plan's stream figure in frames, or the working answer when the plan reports no such figure.
/// </summary>
/// <param name="reports">The latency the plan reports, when it reports one.</param>
/// <returns>The delay in frames, or a negative errno.</returns>
let private delayAnswerOf reports =
    match reports with
    | None -> alsaWorking.DelayAnswer
    | Some latency ->
        Latency.figures latency
        |> List.tryPick (fun figure ->
            match figure.Covers = Stream, figure.Amount with
            | true, InFrames frames -> Some frames
            | true, InSeconds _
            | false, _ -> None)
        |> Option.defaultValue alsaWorking.DelayAnswer

/// <summary>
/// What the fake of ALSA answers for a plan.
/// </summary>
/// <param name="plan">What the system does.</param>
/// <returns>The script.</returns>
let private scriptFor plan =
    let capabilities =
        {
            LowestRate = 8000
            HighestRate = rateOf plan.Offer
            MostChannels = plan.Offer.ChannelsOffered
        }

    let probing =
        match plan.Admission with
        | InterfaceAbsent name -> Error { FailedAlsaCall = ProbeDevice; AlsaOutcome = AlsaLibraryAbsent name }
        | Admitted
        | AdmittedAfterGesture
        | RefusesStart _ -> Ok capabilities

    let opening =
        match plan.Presence, plan.Acceptance with
        | GoneBeforeStart, _ -> Error(alsaFailing OpenPcm NoSuchDevice)
        | (Stays | GoneAfter _), RefusesFormat -> Error(alsaFailing OpenPcm InvalidArgument)
        | (Stays | GoneAfter _), AcceptsFormat -> Ok()

    { alsaWorking with
        ProbeAnswer = probing
        OpenAnswer = opening
        DelayAnswer = delayAnswerOf plan.Reports }

let private silent =
    { new IFrameSource with
        /// <summary>Gives no frame.</summary>
        /// <param name="target">The span lent.</param>
        /// <returns>Zero.</returns>
        member _.Fill target = 0 }

/// <summary>
/// What the subject holds of the fake that the loop and the test share: the permits of periods the loop may ask the source for, the flags the fake's calls read, and the count of periods written.
/// </summary>
type private Control =
    {
        /// The periods the loop may still ask the source for, which is how the plan's blocks are the loop's periods.
        Permits: SemaphoreSlim
        /// Set while the device is being stopped, so that the period the loop was held in is not heard.
        Closing: bool ref
        /// The periods the fake has been handed.
        Written: int ref
        /// The periods written after which the next write finds the device gone.
        GoneAfterPeriods: int option
        /// Set so that the next write answers that the system suspended the device.
        SuspendNext: bool ref
        /// What holds the recovery until the system resumes the device.
        Resumed: ManualResetEventSlim
    }

/// <summary>
/// The calls of the fake with the subject's control over them.
/// </summary>
/// <param name="control">What the subject holds.</param>
/// <param name="period">The frames of a period.</param>
/// <param name="inner">The fake's own calls.</param>
/// <returns>The calls to give the backend.</returns>
let private controlled control period inner =
    let write pcm address frames =
        match Volatile.Read(&control.Closing.contents), Volatile.Read(&control.SuspendNext.contents) with
        | true, _ -> frames
        | false, true ->
            Volatile.Write(&control.SuspendNext.contents, false)
            -86
        | false, false ->
            match control.GoneAfterPeriods with
            | Some periods when Volatile.Read(&control.Written.contents) >= periods -> -19
            | Some _
            | None ->
                let taken = inner.Write pcm address frames
                Interlocked.Increment(&control.Written.contents) |> ignore
                taken

    let recover pcm code =
        control.Resumed.Wait 10000 |> ignore
        inner.Recover pcm code

    { inner with
        Open = fun name ask -> inner.Open name { ask with PeriodAsked = Some period; BufferAsked = Some(period * 4) }
        Write = write
        Recover = recover }

/// <summary>
/// The frames of the plan's blocks that the loop is let write, and whether the device then goes.
/// </summary>
/// <param name="plan">What the system does.</param>
/// <returns>The periods to let through, and the periods after which the device is gone.</returns>
let private periodsOf plan =
    let nonEmpty = plan.Blocks |> List.filter (fun frames -> frames > 0) |> List.length

    match plan.Presence with
    | GoneAfter blocks ->
        let before = plan.Blocks |> List.truncate blocks |> List.filter (fun frames -> frames > 0) |> List.length
        before + 1, Some before
    | Stays
    | GoneBeforeStart -> nonEmpty, None

/// <summary>
/// The rig of an opened device: the port with its start letting the plan's periods through, and what the contract watches.
/// </summary>
/// <param name="plan">What the system does.</param>
/// <param name="control">What the subject holds.</param>
/// <param name="fake">The fake of ALSA.</param>
/// <param name="opened">The device the backend opened.</param>
/// <returns>The rig.</returns>
let private rigOf plan control fake opened =
    let port = opened.AlsaPort
    let allowed, _ = periodsOf plan

    let rec drain () =
        match control.Permits.Wait 0 with
        | true -> drain ()
        | false -> ()

    let settled before expected =
        let written = Volatile.Read(&control.Written.contents) - before >= expected

        match plan.Presence with
        | GoneAfter _ -> written && port.State() = Gone
        | Stays
        | GoneBeforeStart -> written

    let device =
        { new IDevice with
            /// <summary>What the backend offers.</summary>
            member _.Offered = port.Offered
            /// <summary>The grant.</summary>
            member _.Granted = port.Granted
            /// <summary>The state.</summary>
            /// <returns>The state.</returns>
            member _.State() = port.State()
            /// <summary>Starts the backend, lets the plan's periods through and waits until they are written or the device is gone.</summary>
            /// <param name="source">Where the frames come from.</param>
            /// <returns>The backend's answer.</returns>
            member _.Start source =
                drain ()
                Volatile.Write(&control.Closing.contents, false)
                let before = Volatile.Read(&control.Written.contents)

                let gated =
                    { new IFrameSource with
                        /// <summary>Waits for a permit, then asks the caller's source; gives nothing, without waiting, once the device is being stopped, so that the loop is never held when it is asked to end.</summary>
                        /// <param name="target">The span lent.</param>
                        /// <returns>The frames the source gave.</returns>
                        member _.Fill target =
                            match Volatile.Read(&control.Closing.contents) with
                            | true -> 0
                            | false ->
                                control.Permits.Wait()

                                match Volatile.Read(&control.Closing.contents) with
                                | true -> 0
                                | false -> source.Fill target }

                match port.Start gated with
                | Error fault -> Error fault
                | Ok() ->
                    match allowed with
                    | 0 -> ()
                    | periods -> control.Permits.Release periods |> ignore

                    let expected =
                        match plan.Presence with
                        | GoneAfter _ -> allowed - 1
                        | Stays
                        | GoneBeforeStart -> allowed

                    SpinWait.SpinUntil((fun () -> settled before expected), 10000) |> ignore

                    Ok()
            /// <summary>Stops the backend, setting free the period the loop is held in.</summary>
            /// <returns>The backend's answer.</returns>
            member _.Stop() =
                Volatile.Write(&control.Closing.contents, true)
                control.Permits.Release 1 |> ignore
                port.Stop()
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
        | CallTaken ->
            control.Resumed.Reset()
            Volatile.Write(&control.SuspendNext.contents, true)
            control.Permits.Release 1 |> ignore
            SpinWait.SpinUntil((fun () -> port.State() = DeviceState.Interrupted), 10000) |> ignore
        | CallEnded ->
            control.Resumed.Set()
            SpinWait.SpinUntil((fun () -> port.State() = Started), 10000) |> ignore

    {
        Device = device
        Heard = fun () -> fake.Heard() |> Array.collect BitConverter.GetBytes
        Callback = None
        Late = ignore
        Happen = happen
    }

let subject =
    {
        Name = "the Linux backend on ALSA over its fake seam"
        Period = periodFrames
        Encodings = [ FloatingPoint32 ]
        Shapes = [ CanBeAbsent; CanBeInterrupted; OwnPeriod periodFrames; OffersRatesUpTo; LatencyOnceStarted; ReportsLatencyOf [ ReportedInFrames Covers.Stream ] ]
        Open =
            fun plan request ->
                match List.tryFind (fun frames -> frames < 0) plan.Blocks with
                | Some frames -> Error(BlockLengthNegative frames)
                | None ->
                    let fake = makeAlsa (scriptFor plan)
                    let _, goneAfter = periodsOf plan

                    let control =
                        {
                            Permits = new SemaphoreSlim(0)
                            Closing = ref false
                            Written = ref 0
                            GoneAfterPeriods = goneAfter
                            SuspendNext = ref false
                            Resumed = new ManualResetEventSlim(false)
                        }

                    match Alsa.openDevice (controlled control periodFrames fake.AlsaCalls) "fonia" (rateOf plan.Offer) ServerDefault request with
                    | Error fault -> Error(Alsa.faultOf "fonia" fault)
                    | Ok opened ->
                        match plan.Acceptance with
                        | AcceptsFormat -> Ok(rigOf plan control fake opened)
                        | RefusesFormat ->
                            match opened.AlsaPort.Start silent with
                            | Error fault -> Error fault
                            | Ok() ->
                                opened.AlsaPort.Stop() |> ignore
                                Ok(rigOf plan control fake opened)
    }
