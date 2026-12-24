namespace Fonia.Device.CoreAudio

open System
open System.Runtime.InteropServices
open System.Threading
open Microsoft.FSharp.NativeInterop
open Fonia.Device

/// <summary>
/// What an opened device is doing, as the callback and the host's calls see it.
/// </summary>
type Phase =
    | Idle
    | Running
    | Suspended
    | Lost
    | LostRunning
    | Broken of exceptionType: string * message: string
    | BrokenRunning of exceptionType: string * message: string
    | Closed

/// <summary>
/// The counts the callback keeps: what it was asked and what it gave.
/// </summary>
type Counts =
    {
        /// The calls of the callback so far, saturating.
        Calls: int
        /// The calls in which the source gave fewer frames than were asked, saturating.
        ShortBlocks: int
        /// The calls answered with silence without asking the source, saturating.
        Silenced: int
        /// The frames the source really gave.
        FramesGiven: int64
    }

/// <summary>
/// What the callback shares with the host's calls: every cell is written by one side only or by compare-and-exchange.
/// </summary>
[<NoEquality; NoComparison>]
type Shared =
    {
        /// The phase, changed only by compare-and-exchange.
        PhaseCell: Phase ref
        /// The number of callbacks inside the source now.
        Inside: int ref
        /// Where the frames come from, set before the phase becomes running.
        SourceCell: IFrameSource ref
        /// The channels the unit was handed.
        Channels: int
        /// The calls so far, written by the callback only.
        CallCount: int ref
        /// The short blocks so far, written by the callback only.
        ShortCount: int ref
        /// The silenced calls so far, written by the callback only.
        SilencedCount: int ref
        /// The frames given so far, written by the callback only.
        GivenCount: int64 ref
    }

module Callback =

    let silence =
        { new IFrameSource with
            /// <summary>Gives no frame.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Zero.</returns>
            member _.Fill _ = 0 }

    /// <summary>
    /// Makes what the callback and the host share, idle, with the silent source.
    /// </summary>
    /// <param name="channels">The channels the unit is handed.</param>
    /// <returns>The shared cells.</returns>
    let make channels =
        {
            PhaseCell = ref Idle
            Inside = ref 0
            SourceCell = ref silence
            Channels = channels
            CallCount = ref 0
            ShortCount = ref 0
            SilencedCount = ref 0
            GivenCount = ref 0L
        }

    /// <summary>
    /// The counts so far.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <returns>The counts, each read atomically; they are not read at one instant.</returns>
    let counts shared =
        {
            Calls = Volatile.Read(&shared.CallCount.contents)
            ShortBlocks = Volatile.Read(&shared.ShortCount.contents)
            Silenced = Volatile.Read(&shared.SilencedCount.contents)
            FramesGiven = Volatile.Read(&shared.GivenCount.contents)
        }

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
    /// Counts one call of the callback.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    let countCall shared =
        Volatile.Write(&shared.CallCount.contents, next (Volatile.Read(&shared.CallCount.contents)))

    /// <summary>
    /// Counts one call answered without asking the source.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    let countSilenced shared =
        Volatile.Write(&shared.SilencedCount.contents, next (Volatile.Read(&shared.SilencedCount.contents)))

    /// <summary>
    /// Fills lent memory from the source, makes the rest of it silent and counts what the source gave.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="address">The address of the first sample.</param>
    /// <param name="asked">The frames the memory holds.</param>
    /// <returns>The frames the source gave, from none to the frames asked: its answer is clamped.</returns>
    let give shared address asked =
        let channels = shared.Channels
        let target = Span<float32>(NativePtr.toVoidPtr (NativePtr.ofNativeInt<float32> address), asked * channels)
        let given = max 0 (min asked (Volatile.Read(&shared.SourceCell.contents).Fill target))
        target.Slice(given * channels).Clear()
        Volatile.Write(&shared.GivenCount.contents, Volatile.Read(&shared.GivenCount.contents) + int64 given)

        match given < asked with
        | true -> Volatile.Write(&shared.ShortCount.contents, next (Volatile.Read(&shared.ShortCount.contents)))
        | false -> ()

        given

    /// <summary>
    /// Makes the lent buffer silent, in the one buffer of an interleaved list or in each buffer of another shape.
    /// </summary>
    /// <param name="list">The address of the list of buffers.</param>
    let private silenceAll list =
        let buffers = Marshal.ReadInt32(list, 0)

        for index in 0 .. min buffers 64 - 1 do
            let place = list + nativeint (8 + 16 * index)
            let address = Marshal.ReadIntPtr(place, 8)
            let bytes = Marshal.ReadInt32(place, 4)

            match address = 0n || bytes <= 0 with
            | true -> ()
            | false -> Span<byte>(address.ToPointer(), bytes).Clear()

    /// <summary>
    /// Says in the action flags that the output is silent, so the system may skip it.
    /// </summary>
    /// <param name="flags">The address of the flags, or zero.</param>
    let private markSilent flags =
        match flags = 0n with
        | true -> ()
        | false -> Marshal.WriteInt32(flags, Marshal.ReadInt32 flags ||| 16)

    /// <summary>
    /// Fills the buffer the system lent, from the source, when the device is running, and answers silence otherwise.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="flags">The address of the action flags.</param>
    /// <param name="asked">The frames asked for.</param>
    /// <param name="list">The address of the list of buffers.</param>
    /// <returns>Zero: the status of success, whatever came, since the buffer is always left defined.</returns>
    /// <remarks>
    /// The body takes no lock and allocates nothing: it reads cells, counts, makes a span over the lent memory and calls the source. It does not throw by its own code: the pointer of the list is checked against zero, the list against one buffer of the granted channels, and the number of frames against the buffer's size, before a span is made; a list of another shape is made silent whole. A source that throws breaks the contract of the port and takes the process with it, as any managed code that throws in a native callback does; the port requires a source that does not. The number `Inside` is raised before the phase is read and lowered after the source returns, so that a stop that has set the phase and sees the number at zero knows that no call is in the source and none will enter it.
    /// </remarks>
    let render shared flags asked list =
        Interlocked.Increment(&shared.Inside.contents) |> ignore
        countCall shared

        let channels = shared.Channels

        match list = 0n with
        | true -> countSilenced shared
        | false ->
            let buffers = Marshal.ReadInt32(list, 0)
            let width = Marshal.ReadInt32(list, 8)
            let bytes = Marshal.ReadInt32(list, 12)
            let address = Marshal.ReadIntPtr(list, 16)
            let room = bytes / (4 * channels)
            let fitting = buffers = 1 && width = channels && address <> 0n && bytes > 0 && asked >= 0 && asked <= room

            match fitting, Volatile.Read(&shared.PhaseCell.contents) with
            | true, Running ->
                match give shared address asked = 0 with
                | true -> markSilent flags
                | false -> ()
            | true, (Idle | Suspended | Lost | LostRunning | Broken _ | BrokenRunning _ | Closed)
            | false, _ ->
                silenceAll list
                countSilenced shared
                markSilent flags

        Interlocked.Decrement(&shared.Inside.contents) |> ignore
        0

    /// <summary>
    /// The render body with every exception stopped at the edge: the one place a handler may be written that catches the exceptions of the source.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="onFault">What is done once with the type name and the message of an exception the body let out: it reports them and makes the device gone.</param>
    /// <param name="flags">The address of the action flags.</param>
    /// <param name="asked">The frames asked for.</param>
    /// <param name="list">The address of the list of buffers.</param>
    /// <returns>Zero, whether or not the body threw.</returns>
    /// <remarks>
    /// A managed exception that leaves a function the system called aborts the process (the runtime's behaviour for an exception out of a native callback, seen by the interop probes of P13.S01). The body is total by construction except for the source it calls, whose exceptions are not ours to name: the handler matches the base type of every exception on purpose, at the one boundary where nothing may leave, lowers the number inside, leaves the buffer silent and reports the exception. The path without an exception costs nothing: a handler is a table of the runtime, not code that runs.
    /// </remarks>
    let guarded shared onFault flags asked list =
        try
            render shared flags asked list
        with failure ->
            Interlocked.Decrement(&shared.Inside.contents) |> ignore
            onFault (failure.GetType().Name) failure.Message
            silenceAll list
            markSilent flags
            0
