namespace Fonia.Device.Android

open System
open System.Threading
open Fonia.Device
open Fonia.Output
open Fonia.Primitives

/// <summary>
/// What an opened stream is doing, as the writing thread and the host's calls see it.
/// </summary>
type Phase =
    | Idle
    | Running
    | Lost
    | Broke of exceptionType: string * message: string
    | Closed

/// <summary>
/// Something that happened to the stream, told once to the host.
/// </summary>
type StreamEvent =
    | StreamLost of status: Status
    | StartRefused of failure: Failure
    | StopRefused of failure: Failure
    | WriterStillRunning
    | SourceFailed of exceptionType: string * message: string
    | BufferGrown of frames: int
    | ResizeRefused of status: Status

/// <summary>
/// The counts the writing thread keeps.
/// </summary>
type Counts =
    {
        /// The blocks asked of the source so far, saturating.
        Blocks: int
        /// The blocks in which the source gave fewer frames than were asked, saturating.
        ShortBlocks: int
        /// The writes the system answered with nothing taken, saturating.
        Timeouts: int
        /// The frames the source really gave.
        FramesGiven: int64
        /// The frames the system took.
        FramesWritten: int64
    }

/// <summary>
/// What the writing thread shares with the host's calls: every cell is written by one side only or by compare-and-exchange.
/// </summary>
[<NoEquality; NoComparison>]
type Shared =
    {
        /// The size of the buffer now, in frames: written by the writing thread when the buffer grows, read by the host.
        BufferCell: int ref
        /// The phase, changed only by compare-and-exchange.
        PhaseCell: Phase ref
        /// The number of fills inside the source now.
        Inside: int ref
        /// Where the frames come from, set before the phase becomes running.
        SourceCell: IFrameSource ref
        /// The thread of the run, set before it starts.
        ThreadCell: Thread option ref
        /// The frames the source has been asked for over every run so far, so that a run begun again continues the stream: written by the writing thread only, read when the next run begins.
        PositionCell: int64 ref
        /// The blocks so far, written by the writing thread only.
        BlockCount: int ref
        /// The short blocks so far, written by the writing thread only.
        ShortCount: int ref
        /// The writes that took nothing so far, written by the writing thread only.
        TimeoutCount: int ref
        /// The frames given so far, written by the writing thread only.
        GivenCount: int64 ref
        /// The frames written so far, written by the writing thread only.
        WrittenCount: int64 ref
    }

module Loop =

    let writeTimeout = 20000000L

    let silence =
        { new IFrameSource with
            /// <summary>Gives no frame.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Zero.</returns>
            member _.Fill _ = 0 }

    /// <summary>
    /// Makes what the writing thread and the host share, idle, with the silent source.
    /// </summary>
    /// <param name="bufferSize">The size of the buffer the stream was opened with, in frames.</param>
    /// <returns>The shared cells.</returns>
    let make bufferSize =
        {
            BufferCell = ref bufferSize
            PhaseCell = ref Idle
            Inside = ref 0
            SourceCell = ref silence
            ThreadCell = ref None
            PositionCell = ref 0L
            BlockCount = ref 0
            ShortCount = ref 0
            TimeoutCount = ref 0
            GivenCount = ref 0L
            WrittenCount = ref 0L
        }

    /// <summary>
    /// The counts so far.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <returns>The counts, each read atomically; they are not read at one instant.</returns>
    let counts shared =
        {
            Blocks = Volatile.Read(&shared.BlockCount.contents)
            ShortBlocks = Volatile.Read(&shared.ShortCount.contents)
            Timeouts = Volatile.Read(&shared.TimeoutCount.contents)
            FramesGiven = Volatile.Read(&shared.GivenCount.contents)
            FramesWritten = Volatile.Read(&shared.WrittenCount.contents)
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
    /// Changes the phase from one to another if it still holds the first.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="before">The phase expected.</param>
    /// <param name="after">The phase wanted.</param>
    /// <returns>Whether the change was made.</returns>
    let swap shared before after =
        obj.ReferenceEquals(Interlocked.CompareExchange(&shared.PhaseCell.contents, after, before), before)

    /// <summary>
    /// Writes frames until the system has taken them all, the phase says to stop, or the system refuses.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="handle">The stream.</param>
    /// <param name="shared">What is shared.</param>
    /// <param name="bytes">The block, packed.</param>
    /// <param name="offset">The byte at which the frames still to write begin.</param>
    /// <param name="frames">The frames still to write.</param>
    /// <param name="width">The bytes of a frame.</param>
    /// <returns>Zero when the block is written or the phase is no longer running, or the negative result code of the system.</returns>
    [<TailCall>]
    let rec private writeAll calls handle shared bytes offset frames width =
        match frames with
        | 0 -> 0
        | _ ->
            match Volatile.Read(&shared.PhaseCell.contents) with
            | Running ->
                match calls.Write handle bytes offset frames writeTimeout with
                | refused when refused < 0 -> refused
                | 0 ->
                    Volatile.Write(&shared.TimeoutCount.contents, next (Volatile.Read(&shared.TimeoutCount.contents)))
                    writeAll calls handle shared bytes offset frames width
                | taken ->
                    Volatile.Write(&shared.WrittenCount.contents, Volatile.Read(&shared.WrittenCount.contents) + int64 taken)
                    writeAll calls handle shared bytes (offset + taken * width) (frames - taken) width
            | Idle
            | Lost
            | Broke _
            | Closed -> 0

    /// <summary>
    /// Asks the source for a block when the phase is running, pads it with silence and packs it.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="granted">The format granted.</param>
    /// <param name="dithers">The dither of each channel, made once.</param>
    /// <param name="scratch">The block of samples lent to the source.</param>
    /// <param name="bytes">The block, packed.</param>
    /// <param name="position">The position in the stream of the block's first frame.</param>
    /// <param name="frames">The frames of the block.</param>
    /// <param name="width">The bytes of a frame.</param>
    /// <returns>True when the block is packed, false when the phase is not running.</returns>
    /// <remarks>
    /// The block is packed by the kernel of each channel that the format function of the library calls, with the dither of each channel made once at the start of the run, so that nothing is allocated for a block; the grant was checked by one call of the library's own function when the stream was opened. The number Inside is raised before the phase is read and lowered after the source returns, so that a stop that has changed the phase and sees the number at zero knows that no fill is in the source and none will enter it.
    /// </remarks>
    let private prepare shared granted dithers scratch bytes position frames width =
        Interlocked.Increment(&shared.Inside.contents) |> ignore
        let channels = granted.GrantedChannels

        let packed =
            match Volatile.Read(&shared.PhaseCell.contents) with
            | Running ->
                let target = Span<float32>(scratch, 0, frames * channels)
                let given = max 0 (min frames (Volatile.Read(&shared.SourceCell.contents).Fill target))
                target.Slice(given * channels).Clear()
                Volatile.Write(&shared.BlockCount.contents, next (Volatile.Read(&shared.BlockCount.contents)))
                Volatile.Write(&shared.GivenCount.contents, Volatile.Read(&shared.GivenCount.contents) + int64 given)

                match given < frames with
                | true -> Volatile.Write(&shared.ShortCount.contents, next (Volatile.Read(&shared.ShortCount.contents)))
                | false -> ()

                let source = ReadOnlySpan<float32>(scratch, 0, frames * channels)
                let sampleWidth = SampleEncoding.bytesPerSample granted.GrantedEncoding

                for channel in 0 .. channels - 1 do
                    Packing.packChannel granted.GrantedEncoding (Array.item channel dithers) position width frames channels channel (channel * sampleWidth) source (Span<byte>(bytes, 0, frames * width))

                true
            | Idle
            | Lost
            | Broke _
            | Closed -> false

        Interlocked.Decrement(&shared.Inside.contents) |> ignore
        packed

    /// <summary>
    /// Asks the system for a buffer of the size wanted when it is larger than the one in use.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="handle">The stream.</param>
    /// <param name="post">Tells the host an event.</param>
    /// <param name="shared">What is shared: the buffer size now is kept there for the host to read.</param>
    /// <param name="size">The buffer size now, in frames.</param>
    /// <param name="wanted">The size the policy wants.</param>
    /// <returns>The buffer size in use afterwards.</returns>
    let private resized calls handle post shared size wanted =
        match wanted > size with
        | false -> size
        | true ->
            match calls.Resize handle wanted with
            | refused when refused < 0 ->
                post (ResizeRefused(Status.ofCode refused))
                size
            | granted ->
                post (BufferGrown granted)
                Volatile.Write(&shared.BufferCell.contents, granted)
                granted

    /// <summary>
    /// Tells the host what happened and makes the device lost, when the phase was running; a phase already changed by the host is left as it is and nothing is told.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="post">Tells the host an event.</param>
    /// <param name="event">What happened.</param>
    /// <remarks>
    /// The event is posted before the phase changes, so that a host that sees the device gone finds the reason waiting.
    /// </remarks>
    let private lose shared post event =
        match Volatile.Read(&shared.PhaseCell.contents) with
        | Running ->
            post event
            swap shared Running Lost |> ignore
        | Idle
        | Lost
        | Broke _
        | Closed -> ()

    /// <summary>
    /// Tells the host that the source raised and makes the device faulted, when the phase was running; a phase already changed by the host is left as it is and nothing is told.
    /// </summary>
    /// <param name="shared">What is shared.</param>
    /// <param name="post">Tells the host an event.</param>
    /// <param name="exceptionType">The name of the exception's type.</param>
    /// <param name="message">The exception's message.</param>
    /// <remarks>
    /// The event is posted before the phase changes, as `lose` does.
    /// </remarks>
    let private breakWith shared post exceptionType message =
        match Volatile.Read(&shared.PhaseCell.contents) with
        | Running ->
            post (SourceFailed(exceptionType, message))
            swap shared Running (Broke(exceptionType, message)) |> ignore
        | Idle
        | Lost
        | Broke _
        | Closed -> ()

    /// <summary>
    /// What one run of the writing thread holds: the calls, the stream and the buffers made before the first block.
    /// </summary>
    type private Run =
        {
            /// The system's calls.
            Calls: SystemCalls
            /// The stream.
            Handle: nativeint
            /// What the stream reports.
            Facts: StreamFacts
            /// The format granted.
            Granted: Grant
            /// What is shared with the host.
            Shared: Shared
            /// Tells the host an event.
            Post: StreamEvent -> unit
            /// The dither of each channel of the grant.
            Dithers: Dither[]
            /// The block of samples lent to the source.
            Scratch: float32[]
            /// The block, packed.
            Bytes: byte[]
            /// The frames of a block.
            BlockFrames: int
            /// The bytes of a frame.
            Width: int
        }

    /// <summary>
    /// Writes block after block from a position until the phase changes or the system refuses.
    /// </summary>
    /// <param name="run">The run's holdings.</param>
    /// <param name="position">The position in the stream of the block's first frame.</param>
    /// <param name="size">The buffer size now, in frames.</param>
    /// <param name="before">The underrun count at the last look.</param>
    /// <param name="count">The blocks written so far in this run.</param>
    [<TailCall>]
    let rec private blocks run position size before count =
        match prepare run.Shared run.Granted run.Dithers run.Scratch run.Bytes position run.BlockFrames run.Width with
        | false -> lose run.Shared run.Post (StreamLost InvalidFormat)
        | true ->
            Volatile.Write(&run.Shared.PositionCell.contents, int64 position + int64 run.BlockFrames)

            match writeAll run.Calls run.Handle run.Shared run.Bytes 0 run.BlockFrames run.Width with
            | 0 ->
                let following = position + uint64 run.BlockFrames * 1UL<sample>

                match count % Tuning.blocksBetweenLooks = Tuning.blocksBetweenLooks - 1 with
                | false -> blocks run following size before (count + 1)
                | true ->
                    let now = run.Calls.UnderrunCount run.Handle
                    let size' = resized run.Calls run.Handle run.Post run.Shared size (Tuning.next run.Facts size before now)
                    blocks run following size' now (count + 1)
            | refused -> lose run.Shared run.Post (StreamLost(Status.ofCode refused))

    /// <summary>
    /// The writing thread's whole run: blocks are asked of the source and written until the phase changes or the system refuses.
    /// </summary>
    /// <param name="calls">The system's calls.</param>
    /// <param name="handle">The stream.</param>
    /// <param name="facts">What the stream reports.</param>
    /// <param name="granted">The format granted.</param>
    /// <param name="shared">What is shared.</param>
    /// <param name="post">Tells the host an event.</param>
    /// <remarks>
    /// The body allocates nothing after the buffers are made: the recursion is a loop, the spans are values on the stack, the cells are made with the device, and the system's write is called with numbers and the one array. It takes no lock. The system's refusal (a disconnect among them) loses the device and is posted; the exceptions that the arithmetic of a block can raise, or a source's contract breach of the same kinds, are stopped at the edge of the run and posted, and any other exception is a defect that propagates.
    /// </remarks>
    let run calls handle facts granted shared post =
        calls.Prioritise()
        let frames = max 1 facts.FramesPerBurst
        let width = int (Frames.byteCount granted 1)

        let held =
            {
                Calls = calls
                Handle = handle
                Facts = facts
                Granted = granted
                Shared = shared
                Post = post
                Dithers = Array.init granted.GrantedChannels (Frames.ditherOf granted)
                Scratch = Array.zeroCreate<float32> (frames * granted.GrantedChannels)
                Bytes = Array.zeroCreate<byte> (frames * width)
                BlockFrames = frames
                Width = width
            }

        let stopAtEdge name message =
            breakWith shared post name message

        try
            blocks held (uint64 (Volatile.Read(&shared.PositionCell.contents)) * 1UL<sample>) facts.BufferSize (calls.UnderrunCount handle) 0
        with
        | :? InvalidOperationException as failure -> stopAtEdge (failure.GetType().Name) failure.Message
        | :? ArgumentException as failure -> stopAtEdge (failure.GetType().Name) failure.Message
        | :? IndexOutOfRangeException as failure -> stopAtEdge (failure.GetType().Name) failure.Message
        | :? OverflowException as failure -> stopAtEdge (failure.GetType().Name) failure.Message
