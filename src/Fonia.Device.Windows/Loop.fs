namespace Fonia.Device.Windows

open System
open System.Diagnostics
open System.Threading
open Fonia.Device

/// <summary>
/// What an opened device is doing, as the render loop and the host's calls see it.
/// </summary>
type Phase =
    | Idle
    | Running
    | Lost
    | LostRunning
    | Broken of exceptionType: string * message: string
    | BrokenRunning of exceptionType: string * message: string
    | Closed

/// <summary>
/// The counts the render loop keeps: what it was asked and what it gave.
/// </summary>
type Counts =
    {
        /// The turns of the loop so far, saturating.
        Turns: int
        /// The turns in which the source gave fewer frames than the buffer had room for, saturating.
        ShortBlocks: int
        /// The turns answered with silence without asking the source, saturating.
        Silenced: int
        /// The turns in which the buffer had no room, saturating.
        FullTurns: int
        /// The waits that timed out, saturating.
        Timeouts: int
        /// The frames the source really gave.
        FramesGiven: int64
    }

/// <summary>
/// What the render loop shares with the host's calls: every cell is written by one side only or by compare-and-exchange.
/// </summary>
[<NoEquality; NoComparison>]
type Shared =
    {
        /// The phase, changed only by compare-and-exchange.
        PhaseCell: Phase ref
        /// Whether something has already ended the device and told the host, changed once from zero to one by compare-and-exchange.
        EndingCell: int ref
        /// The number of turns inside the source now.
        Inside: int ref
        /// Where the frames come from, set before the phase becomes running.
        SourceCell: IFrameSource ref
        /// The channels of a frame the source is lent.
        Channels: int
        /// The channels of a frame of the system's buffer.
        DeviceChannels: int
        /// The block the source is lent when its frames have fewer channels than the system's buffer; empty when they have as many.
        Scratch: float32[]
        /// The turns so far, written by the loop only.
        TurnCount: int ref
        /// The short blocks so far, written by the loop only.
        ShortCount: int ref
        /// The silenced turns so far, written by the loop only.
        SilencedCount: int ref
        /// The turns without room so far, written by the loop only.
        FullCount: int ref
        /// The waits timed out so far, written by the loop only.
        TimeoutCount: int ref
        /// The waits timed out one after another, written by the loop only and by the start.
        SilentWaits: int ref
        /// The frames given so far, written by the loop only.
        GivenCount: int64 ref
    }

/// <summary>
/// What a turn of the loop needs, made at opening: the shared cells, the stream's calls, the size of the buffer, how long to wait, and how to say what happened.
/// </summary>
[<NoEquality; NoComparison>]
type LoopContext =
    {
        /// What the loop shares with the host.
        Shared: Shared
        /// The stream's calls.
        Stream: Stream
        /// The frames the system's buffer holds.
        BufferFrames: int
        /// The milliseconds a wait for the event lasts at most.
        WaitMilliseconds: int
        /// The waits that time out one after another before the device is given up.
        SilentWaitLimit: int
        /// Posts an event for the host.
        Post: SystemEvent -> unit
        /// What is told of the sound handed over, for a stream asked to hold sound ahead; nothing for the endpoint's own buffer.
        Handing: AheadCells voption
        /// The frames between the system's buffer and the ear.
        BeyondFrames: int
    }

module Loop =

    [<Literal>]
    let private Signalled = 0

    [<Literal>]
    let private TimedOut = 258

    [<Literal>]
    let private SilentFlag = 2

    let silence =
        { new IFrameSource with
            /// <summary>Gives no frame.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Zero.</returns>
            member _.Fill _ = 0 }

    /// <summary>
    /// Makes what the loop and the host share, idle, with the silent source.
    /// </summary>
    /// <param name="channels">The channels of a frame the source is lent: the granted channels.</param>
    /// <param name="deviceChannels">The channels of a frame of the system's buffer: the mix format's.</param>
    /// <param name="bufferFrames">The frames the system's buffer holds.</param>
    /// <returns>The shared cells.</returns>
    let make channels deviceChannels bufferFrames =
        {
            PhaseCell = ref Idle
            EndingCell = ref 0
            Inside = ref 0
            SourceCell = ref silence
            Channels = channels
            DeviceChannels = deviceChannels
            Scratch =
                match channels = deviceChannels with
                | true -> Array.empty
                | false -> Array.zeroCreate (channels * bufferFrames)
            TurnCount = ref 0
            ShortCount = ref 0
            SilencedCount = ref 0
            FullCount = ref 0
            TimeoutCount = ref 0
            SilentWaits = ref 0
            GivenCount = ref 0L
        }

    /// <summary>
    /// The counts so far.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <returns>The counts, each read atomically; they are not read at one instant.</returns>
    let counts shared =
        {
            Turns = Volatile.Read(&shared.TurnCount.contents)
            ShortBlocks = Volatile.Read(&shared.ShortCount.contents)
            Silenced = Volatile.Read(&shared.SilencedCount.contents)
            FullTurns = Volatile.Read(&shared.FullCount.contents)
            Timeouts = Volatile.Read(&shared.TimeoutCount.contents)
            FramesGiven = Volatile.Read(&shared.GivenCount.contents)
        }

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
        | Lost
        | LostRunning
        | Broken _
        | BrokenRunning _
        | Closed -> ()

    /// <summary>
    /// Ends the device with an event, if nothing has ended it before: tells the host and then makes the device take the end.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="post">Tells the host an event.</param>
    /// <param name="event">What ended the device.</param>
    /// <param name="take">Makes the device lost or faulted, as the event says.</param>
    /// <remarks>
    /// The right to end the device is one compare-and-exchange on one cell: of a loop that finds the device invalidated and a poll that finds its endpoint unreadable at the same instant, the one that wins tells the host and the other finds the device already ended and says nothing, so the host is told once. The event is posted before the phase changes, so that a host that sees the device gone finds the reason waiting. No lock, and nothing is allocated on the path of a turn that goes well.
    /// </remarks>
    let endWith shared post event take =
        match Interlocked.CompareExchange(&shared.EndingCell.contents, 1, 0) with
        | 0 ->
            post event
            take shared
        | _ -> ()

    /// <summary>
    /// Makes the device faulted, from whatever it was doing, when the source threw on the render thread.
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
        | Lost
        | LostRunning
        | Broken _
        | BrokenRunning _
        | Closed -> ()

    /// <summary>
    /// The count after one more, stopping at the largest 32-bit integer.
    /// </summary>
    /// <param name="now">The count.</param>
    /// <returns>The next count.</returns>
    let private next now =
        match now = Int32.MaxValue with
        | true -> now
        | false -> now + 1

    /// <summary>
    /// What a code the system returned came to, as an outcome.
    /// </summary>
    /// <param name="code">The code.</param>
    /// <returns>The outcome.</returns>
    let outcomeOfCode code =
        match Hresult.ofCode code with
        | Some named -> Returned named
        | None -> Returned(Unrecognised code)

    /// <summary>
    /// Says that a call of the turn failed and gives the device up.
    /// </summary>
    /// <param name="context">What the turn works with.</param>
    /// <param name="call">The call.</param>
    /// <param name="code">The code it returned.</param>
    let private fail context call code =
        let outcome = outcomeOfCode code
        let failure = { FailedCall = call; Outcome = outcome }

        let event =
            match outcome with
            | Returned named when Hresult.meansDeviceLost named -> Invalidated failure
            | Returned _
            | LibraryAbsent
            | Win32Error _
            | FormatDamaged _ -> CallFailed failure

        endWith context.Shared context.Post event becomeLost

    /// <summary>
    /// The part of the system's buffer lent for a turn.
    /// </summary>
    [<Struct>]
    type private Lent =
        {
            /// The frames lent.
            Frames: int
            /// The address of the first sample.
            Address: nativeint
        }

    /// <summary>
    /// Asks the source for frames into a span of the granted channels and clears what it did not fill.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="target">The span the source fills, of the frames asked at the granted channels.</param>
    /// <param name="frames">The frames asked for.</param>
    /// <returns>The frames the source gave, from none to the frames asked: its answer is clamped.</returns>
    let private pull shared target frames =
        let given = max 0 (min frames (Volatile.Read(&shared.SourceCell.contents).Fill target))
        target.Slice(given * shared.Channels).Clear()
        given

    /// <summary>
    /// Asks the source for frames of the granted channels into the scratch block, and spreads them into the system's buffer: one channel is copied to every channel of the buffer, several are put in the buffer's first channels, and the buffer's other channels are silent.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="lent">The part of the system's buffer lent.</param>
    /// <returns>The frames the source gave.</returns>
    /// <remarks>
    /// This is the channel map of ADR-0004 rule E at its simplest: no mixing and no system converter. A source that gave fewer frames than asked leaves silence in the rest of the buffer.
    /// </remarks>
    let private pullSpread shared lent =
        let granted = shared.Channels
        let wide = shared.DeviceChannels
        let scratch = Span<float32>(shared.Scratch, 0, lent.Frames * granted)
        let given = pull shared scratch lent.Frames
        let target = Span<float32>(lent.Address.ToPointer(), lent.Frames * wide)
        target.Clear()

        for frame in 0 .. given - 1 do
            match granted with
            | 1 -> target.Slice(frame * wide, wide).Fill(scratch[frame])
            | _ -> scratch.Slice(frame * granted, granted).CopyTo(target.Slice(frame * wide, granted))

        given

    /// <summary>
    /// Fills the part of the buffer the system lent, from the source, when the device is running, and silence otherwise.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="lent">The part lent.</param>
    /// <returns>The flags to give the buffer back with: silent when no frame came.</returns>
    /// <remarks>
    /// The body takes no lock and allocates nothing: it reads cells, counts, makes a span over the lent memory and calls the source. The number `Inside` is raised before the phase is read and lowered after the source returns, so that a stop that has set the phase and sees the number at zero knows that no turn is in the source and none will enter it. The source's answer is clamped to what was asked.
    /// </remarks>
    let private fill shared lent =
        Interlocked.Increment(&shared.Inside.contents) |> ignore
        let channels = shared.Channels
        let frames = lent.Frames

        let flags =
            match Volatile.Read(&shared.PhaseCell.contents) with
            | Running ->
                let given =
                    match channels = shared.DeviceChannels with
                    | true -> pull shared (Span<float32>(lent.Address.ToPointer(), frames * channels)) frames
                    | false -> pullSpread shared lent
                Volatile.Write(&shared.GivenCount.contents, Volatile.Read(&shared.GivenCount.contents) + int64 given)

                match given < frames with
                | true -> Volatile.Write(&shared.ShortCount.contents, next (Volatile.Read(&shared.ShortCount.contents)))
                | false -> ()

                match given = 0 with
                | true -> SilentFlag
                | false -> 0
            | Idle
            | Lost
            | LostRunning
            | Broken _
            | BrokenRunning _
            | Closed ->
                Span<byte>(lent.Address.ToPointer(), frames * shared.DeviceChannels * 4).Clear()
                Volatile.Write(&shared.SilencedCount.contents, next (Volatile.Read(&shared.SilencedCount.contents)))
                SilentFlag

        Interlocked.Decrement(&shared.Inside.contents) |> ignore
        flags

    /// <summary>
    /// Says, before the source is asked, how long the buffer lasts, and counts a buffer found empty that had held sound.
    /// </summary>
    /// <param name="context">What the turn works with.</param>
    /// <param name="now">The moment the padding was read.</param>
    /// <param name="padding">The frames the buffer still holds.</param>
    let private look context now padding =
        match context.Handing with
        | ValueNone -> ()
        | ValueSome cells ->
            match AheadCells.read cells now with
            | PlaysAsAsked
            | PlaysAhead(_, _, Int32.MaxValue, _) -> ()
            | PlaysAhead _ ->
                match padding with
                | 0 -> AheadCells.ranOut cells
                | _ -> ()

                AheadCells.lasts cells now (padding + context.BeyondFrames)

    /// <summary>
    /// Says what was handed over in a turn.
    /// </summary>
    /// <param name="context">What the turn works with.</param>
    /// <param name="now">The moment the padding was read.</param>
    /// <param name="given">The frames the source gave.</param>
    /// <param name="room">The frames handed over.</param>
    let private tell context now given room =
        match context.Handing with
        | ValueNone -> ()
        | ValueSome cells ->
            AheadCells.lasts cells now (context.BufferFrames + context.BeyondFrames)
            AheadCells.handed cells given room

    /// <summary>
    /// Plays one buffer's worth: reads the padding, takes what has room, fills it and gives it back.
    /// </summary>
    /// <param name="context">What the turn works with.</param>
    let private play context =
        let shared = context.Shared
        let now = Stopwatch.GetTimestamp()
        let struct (paddingCode, padding) = context.Stream.Padding()

        match Hresult.isFailure paddingCode with
        | true -> fail context ReadPadding paddingCode
        | false ->
            match padding < 0 || padding > context.BufferFrames with
            | true ->
                endWith shared context.Post (PaddingBeyondBuffer(padding, context.BufferFrames)) becomeLost
            | false ->
                let room = context.BufferFrames - padding

                match room with
                | 0 -> Volatile.Write(&shared.FullCount.contents, next (Volatile.Read(&shared.FullCount.contents)))
                | _ ->
                    look context now padding
                    let struct (takeCode, address) = context.Stream.Take room

                    match takeCode with
                    | refused when Hresult.isFailure refused -> fail context TakeBuffer refused
                    | _ when address = 0n -> fail context TakeBuffer (Hresult.code NullPointer)
                    | _ ->
                        let before = Volatile.Read(&shared.GivenCount.contents)
                        let flags = fill shared { Frames = room; Address = address }
                        let giveCode = context.Stream.Give room flags
                        tell context now (int (Volatile.Read(&shared.GivenCount.contents) - before)) room

                        match Hresult.isFailure giveCode with
                        | true -> fail context GiveBuffer giveCode
                        | false -> ()

    /// <summary>
    /// One turn of the loop: waits for the event, and when it came plays; when it did not, counts the silent wait and gives the device up after too many.
    /// </summary>
    /// <param name="context">What the turn works with.</param>
    /// <remarks>
    /// Allocation: none on the path of a signalled wait and a played buffer; an event is posted only where something went wrong. A wait that timed out a few times one after another is an event that never fires: the device is given up and `EventNeverFired` says how many waits, so the loop never hangs.
    /// </remarks>
    let turn context =
        let shared = context.Shared
        Volatile.Write(&shared.TurnCount.contents, next (Volatile.Read(&shared.TurnCount.contents)))

        match context.Stream.Wait context.WaitMilliseconds with
        | Signalled ->
            Volatile.Write(&shared.SilentWaits.contents, 0)
            play context
        | TimedOut ->
            Volatile.Write(&shared.TimeoutCount.contents, next (Volatile.Read(&shared.TimeoutCount.contents)))
            let waits = Volatile.Read(&shared.SilentWaits.contents) + 1
            Volatile.Write(&shared.SilentWaits.contents, waits)

            match waits >= context.SilentWaitLimit with
            | true ->
                endWith shared context.Post (EventNeverFired waits) becomeLost
            | false -> ()
        | other ->
            endWith shared context.Post (WaitFailed other) becomeLost

    /// <summary>
    /// Turns until the device is no longer running.
    /// </summary>
    /// <param name="context">What the turn works with.</param>
    [<TailCall>]
    let rec run context =
        match Volatile.Read(&context.Shared.PhaseCell.contents) with
        | Running ->
            turn context
            run context
        | Idle
        | Lost
        | LostRunning
        | Broken _
        | BrokenRunning _
        | Closed -> ()

    /// <summary>
    /// The body of the render thread: enters the thread, runs the loop, leaves.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="context">What the turn works with.</param>
    /// <returns>The function the thread runs.</returns>
    let body calls context () =
        match calls.Enter() with
        | Error failure ->
            endWith context.Shared context.Post (CallFailed failure) becomeLost
        | Ok scope ->
            scope.Refused |> Option.iter (fun code -> context.Post(NotPrioritised code))

            try
                run context
            finally
                scope.Leave()

    /// <summary>
    /// The body of the render thread with the one handler that stops every exception at the thread's edge: the device is faulted and the host is told what was thrown.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="context">What the turn works with.</param>
    /// <returns>The function the thread runs.</returns>
    /// <remarks>
    /// A managed exception that leaves a thread of ours ends the process. The source of the port is required not to throw, so an exception here is a defect, but a defect in a source supplied by a host must not take the host's process with it: the loop ends, the device is faulted (it reports `Faulted` with the type and the message, and `Start` and `Stop` answer `DeviceFaulted`), the event carries the exception's type and message, and the buffer the system lent, if one was taken and not given back, is left to the system, which plays what it holds or underruns. This is the only handler that catches everything in the backend and the row in guard/exceptions.allowed says so.
    /// </remarks>
    let guarded calls context () =
        try
            body calls context ()
        with failure ->
            let exceptionType = failure.GetType().Name
            endWith context.Shared context.Post (LoopFaulted(exceptionType, failure.Message)) (fun shared -> becomeBroken shared exceptionType failure.Message)
