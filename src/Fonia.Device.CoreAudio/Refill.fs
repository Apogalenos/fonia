namespace Fonia.Device.CoreAudio

open System
open System.Diagnostics
open System.Numerics
open System.Runtime.InteropServices
open System.Threading
open Fonia.Device
open Fonia.Output

/// <summary>
/// The buffers of an audio queue: how many there are and the frames of each. Together they are the sound the system holds beyond its own device's buffer.
/// </summary>
type QueueShape =
    {
        /// The frames of a buffer.
        FramesEach: int
        /// The number of buffers.
        Buffers: int
    }

module QueueShape =

    [<Literal>]
    let natural = 0.2

    /// <summary>
    /// The buffers that hold a length of sound.
    /// </summary>
    /// <param name="rate">The rate in hertz.</param>
    /// <param name="deviceFrames">The frames of the device's own buffer, which the system takes from the queue at one time.</param>
    /// <param name="asked">The length asked.</param>
    /// <returns>Buffers of a power of two of frames, about five milliseconds each, that hold at least the length asked and at least three of the device's buffers.</returns>
    let holding rate deviceFrames asked =
        let wanted = max (3 * deviceFrames) (int (ceil (AheadRequest.seconds natural asked * float rate)))
        let each = max 128 (int (BitOperations.RoundUpToPowerOf2(uint32 (rate / 200))))

        { FramesEach = each
          Buffers = max 3 ((wanted + each - 1) / each) }

/// <summary>
/// What the refilling of a queue's buffers works with: what is shared with the host, the system's calls and where the queue stands on the system's own clock of samples.
/// </summary>
[<NoEquality; NoComparison>]
type Refilling =
    {
        /// What the callback shares with the host.
        Shared: Shared
        /// The system's calls.
        System: SystemCalls
        /// What is told of the sound handed over.
        Cells: AheadCells
        /// The frames of the device's own buffer.
        DeviceFrames: int
        /// The frames between the queue's clock and the ear.
        BeyondFrames: int
        /// The most frames ahead of the ear at which the system can take sound from the queue.
        LeadMost: float
        /// The sample time at which the last buffer handed over ends.
        Ends: float ref
        /// How far ahead of the ear the system takes sound from the queue: two of the device's buffers and its safety offset, or the most frames before its end was heard at which a buffer was given back when that is more.
        Lead: float ref
        /// Told of a buffer the system would not take while the device runs.
        OnRefused: Failure -> unit
    }

module Refill =

    [<Literal>]
    let private Playing = 0

    /// <summary>
    /// Reads where the queue stands when a buffer comes back: how long it lasts from now, and how far ahead of the ear the system takes from it.
    /// </summary>
    /// <param name="refilling">What the refilling works with.</param>
    /// <param name="queue">The queue.</param>
    /// <param name="buffer">The buffer that came back, which holds the sample time at which it ended.</param>
    let private look refilling queue buffer =
        let now = Stopwatch.GetTimestamp()

        match refilling.System.Now queue with
        | struct (Playing, time) ->
            let ended = BitConverter.Int64BitsToDouble(Marshal.ReadInt64(buffer, 24))
            let lead = max refilling.Lead.Value (min refilling.LeadMost (ended - time))
            refilling.Lead.Value <- lead
            AheadCells.taking refilling.Cells (int lead + refilling.BeyondFrames)
            AheadCells.lasts refilling.Cells now (int (refilling.Ends.Value - time) + refilling.BeyondFrames)
        | struct (_, _) -> ()

    /// <summary>
    /// Fills a buffer from the source and hands it to the queue.
    /// </summary>
    /// <param name="refilling">What the refilling works with.</param>
    /// <param name="queue">The queue.</param>
    /// <param name="buffer">The buffer.</param>
    /// <param name="frames">The frames it holds.</param>
    /// <param name="data">The address of its first sample.</param>
    /// <returns>The status: zero when the system took the buffer, or when the device was stopped meanwhile and the buffer was kept.</returns>
    /// <remarks>
    /// The system takes sound from the queue a device's buffer at a time, some way ahead of the ear. When less than that is left, it has already taken silence in place of what was late, and would drop the sound that belongs to the time gone by. The buffer is then placed at the first time the system has not taken yet, so that a hold-up longer than the queue makes a gap and loses nothing, and the gap is counted. A gap shorter than a device's buffer cannot be told from none by the queue's clock and may go uncounted.
    /// </remarks>
    let private hand refilling queue buffer frames data =
        let given = Callback.give refilling.Shared data frames
        Marshal.WriteInt32(buffer, 16, frames * refilling.Shared.Channels * 4)
        let now = Stopwatch.GetTimestamp()
        let struct (status, time) = refilling.System.Now queue
        let lead = refilling.Lead.Value

        let start =
            match status = Playing && refilling.Ends.Value - time < lead - float refilling.DeviceFrames with
            | true ->
                AheadCells.ranOut refilling.Cells
                time + lead + float refilling.DeviceFrames
            | false -> Double.NaN

        match Volatile.Read(&refilling.Shared.PhaseCell.contents) with
        | Running ->
            match refilling.System.Enqueue queue buffer start with
            | struct (0, began) ->
                let ends = began + float frames
                refilling.Ends.Value <- ends
                Marshal.WriteInt64(buffer, 24, BitConverter.DoubleToInt64Bits ends)

                match status with
                | Playing -> AheadCells.lasts refilling.Cells now (int (ends - time) + refilling.BeyondFrames)
                | _ -> ()

                AheadCells.handed refilling.Cells given frames
                0
            | struct (refused, _) -> refused
        | Idle
        | Suspended
        | Lost
        | LostRunning
        | Broken _
        | BrokenRunning _
        | Closed -> 0

    /// <summary>
    /// Refills a buffer when the device is running, and keeps it otherwise.
    /// </summary>
    /// <param name="refilling">What the refilling works with.</param>
    /// <param name="queue">The queue.</param>
    /// <param name="buffer">The buffer, of the system's shape: its size in bytes, the address of its data, the bytes used and a place for the program's own.</param>
    /// <returns>The status of handing it over, zero when it was not handed over.</returns>
    /// <remarks>
    /// The body takes no lock and allocates nothing. It does not throw by its own code: a buffer that is not there, has no data or holds less than a frame is left alone. The number `Inside` is raised before the phase is read and lowered at the end, so that a stop that has set the phase and sees the number at zero knows that no call is in the source and none will enter it.
    /// </remarks>
    let private body refilling queue buffer =
        let shared = refilling.Shared
        Interlocked.Increment(&shared.Inside.contents) |> ignore
        Callback.countCall shared

        let frames, data =
            match buffer with
            | 0n -> 0, 0n
            | _ -> Marshal.ReadInt32 buffer / (4 * shared.Channels), Marshal.ReadIntPtr(buffer, 8)

        let status =
            match frames > 0 && data <> 0n, Volatile.Read(&shared.PhaseCell.contents) with
            | true, Running ->
                look refilling queue buffer
                hand refilling queue buffer frames data
            | true, (Idle | Suspended | Lost | LostRunning | Broken _ | BrokenRunning _ | Closed)
            | false, _ ->
                Callback.countSilenced shared
                0

        Interlocked.Decrement(&shared.Inside.contents) |> ignore
        status

    /// <summary>
    /// The refilling with every exception stopped at the edge: the one place of the queue where a handler may be written that catches the exceptions of the source.
    /// </summary>
    /// <param name="refilling">What the refilling works with.</param>
    /// <param name="onFault">What is done once with the type name and the message of an exception the source threw.</param>
    /// <param name="queue">The queue.</param>
    /// <param name="buffer">The buffer.</param>
    /// <returns>The status of handing the buffer over; zero when the source threw, in which case the buffer was not handed over.</returns>
    /// <remarks>
    /// A managed exception that leaves a function the system called aborts the process. The handler matches the base type of every exception on purpose, as `Callback.guarded` does and for the same reason.
    /// </remarks>
    let guarded refilling onFault queue buffer =
        try
            body refilling queue buffer
        with failure ->
            Interlocked.Decrement(&refilling.Shared.Inside.contents) |> ignore
            onFault (failure.GetType().Name) failure.Message
            0

    /// <summary>
    /// What the system calls when it has done with a buffer: refills it, and tells of a buffer the system would not take.
    /// </summary>
    /// <param name="refilling">What the refilling works with.</param>
    /// <param name="onFault">What is done with an exception the source threw.</param>
    /// <param name="queue">The queue.</param>
    /// <param name="buffer">The buffer.</param>
    /// <remarks>A queue that is being stopped gives its buffers back and takes none; that is no failure.</remarks>
    let returned refilling onFault queue buffer =
        match guarded refilling onFault queue buffer with
        | 0 -> ()
        | code ->
            match Status.ofCode code with
            | None
            | Some EnqueueDuringReset -> ()
            | Some status -> refilling.OnRefused { FailedCall = EnqueueBuffer; Outcome = Returned status }

    /// <summary>
    /// Fills buffers and hands them over before the queue is started, so that the first sound is waiting when the system begins.
    /// </summary>
    /// <param name="refilling">What the refilling works with.</param>
    /// <param name="onFault">What is done with an exception the source threw.</param>
    /// <param name="queue">The queue.</param>
    /// <param name="buffers">The buffers left to fill.</param>
    /// <returns>Unit, or the refusal of one.</returns>
    /// <remarks>It runs on the thread that starts the device. A buffer still in the queue from a stop that overtook its refilling is left there.</remarks>
    [<TailCall>]
    let rec prime refilling onFault queue buffers =
        match buffers with
        | [] -> Ok()
        | buffer :: rest ->
            match Status.ofCode (guarded refilling onFault queue buffer) with
            | None
            | Some BufferInQueue
            | Some BufferEnqueuedTwice -> prime refilling onFault queue rest
            | Some status -> Error { FailedCall = EnqueueBuffer; Outcome = Returned status }
