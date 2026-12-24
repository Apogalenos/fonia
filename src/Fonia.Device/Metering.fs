namespace Fonia.Device

open System
open System.Threading
open Fonia
open Fonia.Primitives

/// <summary>
/// The level of one channel of an output, in decibels of full scale, where full scale is a sample of magnitude one.
/// </summary>
/// <remarks>
/// A channel at or below `OutputLevels.floorLevel`, silence included, reads exactly that floor. A sample above one reads a positive level. A sample that is not a finite number makes both levels positive infinity.
/// </remarks>
type ChannelLevel =
    {
        /// The largest magnitude of a sample.
        PeakLevel: float<dB>
        /// The root of the mean of the squares of the samples.
        RmsLevel: float<dB>
    }

/// <summary>
/// The levels of an output's channels over the last fifty milliseconds heard; on a device that asks for sound only as it plays it, the last handed to it.
/// </summary>
type OutputLevels =
    {
        /// One level for each channel of the device, in channel order.
        ChannelLevels: ChannelLevel list
        /// The number of frames of the device's stream up to the end of what these levels measure; zero before the first ten milliseconds.
        EndFrame: int64<sample>
    }

module OutputLevels =

    [<Literal>]
    let floorLevel = -120.0<dB>

/// <summary>
/// The cells of ten milliseconds an observed port keeps: written by the device's thread alone, read by any thread.
/// </summary>
/// <remarks>
/// A cell is published by raising the count after it is written whole, with a full fence, so that no write of a later cell is seen before the count that allows it.
/// </remarks>
[<NoEquality; NoComparison>]
type private Cells =
    {
        /// The channels of a frame.
        Channels: int
        /// The frames of a cell, ten milliseconds of them.
        CellFrames: int
        /// The largest magnitude of each channel in each slot.
        Peaks: float32[]
        /// The sum of the squares of each channel in each slot.
        Squares: float[]
        /// The number of cells published; the cell of that number is being written.
        Published: int64 ref
    }

module Metering =

    let private slots = 64

    let private windowCells = 5

    let private longestLag = slots - 2 * windowCells

    /// <summary>
    /// The decibels of full scale of a magnitude, never below the floor.
    /// </summary>
    /// <param name="magnitude">The magnitude, from zero; infinity for a signal that is not finite.</param>
    /// <returns>Twenty times the decimal logarithm, or the floor when that is greater.</returns>
    let private decibels magnitude =
        max OutputLevels.floorLevel (20.0 * Math.Log10 magnitude * 1.0<dB>)

    /// <summary>
    /// The frame a published cell ends on.
    /// </summary>
    /// <param name="cells">The cells.</param>
    /// <param name="published">The number of cells published.</param>
    /// <returns>The frames of the stream up to the end of the last of them.</returns>
    let private endOf cells published =
        published * int64 cells.CellFrames * 1L<sample>

    /// <summary>
    /// The levels of every channel at the floor.
    /// </summary>
    /// <param name="cells">The cells.</param>
    /// <returns>The floor on each channel, at the end of what has been published.</returns>
    let private silent cells =
        { ChannelLevels =
            List.replicate
                cells.Channels
                { PeakLevel = OutputLevels.floorLevel
                  RmsLevel = OutputLevels.floorLevel }
          EndFrame = endOf cells (Volatile.Read(&cells.Published.contents)) }

    /// <summary>
    /// The levels over the last published cells, read again when the writer came round to one of them meanwhile.
    /// </summary>
    /// <param name="queued">Reads the frames handed to the device and not yet heard.</param>
    /// <param name="cells">The cells.</param>
    /// <returns>The levels; the floor before the first cell.</returns>
    /// <remarks>
    /// The window ends at what is heard now, held to the newest cells the slots can keep.
    /// The writer writes the slot of a cell only after the count has reached that cell, so a count still below the oldest cell read plus the number of slots proves that no slot read was being written.
    /// </remarks>
    [<TailCall>]
    let rec private read queued cells =
        let handed = Volatile.Read(&cells.Published.contents)
        let published = max 0L (handed - int64 (min longestLag (queued () / cells.CellFrames)))
        let oldest = max 0L (published - int64 windowCells)
        let count = int (published - oldest)
        let slot index = int (index % int64 slots) * cells.Channels

        let levels =
            List.init cells.Channels (fun channel ->
                let peak, squares =
                    seq { oldest .. published - 1L }
                    |> Seq.fold
                        (fun (peak, squares) index ->
                            max peak cells.Peaks[slot index + channel], squares + cells.Squares[slot index + channel])
                        (0.0f, 0.0)

                { PeakLevel = decibels (float peak)
                  RmsLevel = decibels (sqrt (squares / float (max 1 (count * cells.CellFrames)))) })

        Interlocked.MemoryBarrier()

        match Volatile.Read(&cells.Published.contents) < oldest + int64 slots with
        | true ->
            { ChannelLevels = levels
              EndFrame = endOf cells published }
        | false -> read queued cells

    /// <summary>
    /// A port that plays as the one given and measures the frames handed to it.
    /// </summary>
    /// <param name="device">The port whose frames are measured, at the point where they have the device's own channels.</param>
    /// <returns>The port to start, and the function that reads the levels from any thread.</returns>
    /// <remarks>
    /// The observer changes no sample and its source allocates nothing, takes no lock and waits for nothing. A reading is the last five whole cells of ten milliseconds, so it follows the stream by at most ten milliseconds; on a device that plays ahead the five are those heard now, not those handed over last. It reads the floor on every channel while the port's state is not Started: before the start, after the stop or the close, and while the device is gone, interrupted, waiting for a gesture or faulted. The reader takes no clock, so a device that stops asking while it still says it is started keeps the last reading. Start the returned port once.
    /// </remarks>
    let observed (device: IDevice) =
        let channels = device.Granted.GrantedChannels

        let cells =
            { Channels = channels
              CellFrames = max 1 (device.Granted.GrantedRate / 100)
              Peaks = Array.zeroCreate (slots * channels)
              Squares = Array.zeroCreate (slots * channels)
              Published = ref 0L }

        let queued () =
            match device.Ahead() with
            | PlaysAsAsked -> 0
            | PlaysAhead(_, waiting, _, _) -> waiting

        let levels () =
            match device.State() with
            | Started -> read queued cells
            | Stopped
            | Gone
            | WaitingForGesture
            | Interrupted
            | Faulted _ -> silent cells

        { new IDevice with
            /// <summary>What the port behind offers.</summary>
            member _.Offered = device.Offered
            /// <summary>The grant of the port behind.</summary>
            member _.Granted = device.Granted
            /// <summary>The state of the port behind.</summary>
            /// <returns>The state.</returns>
            member _.State() = device.State()
            /// <summary>Starts the port behind with the source watched.</summary>
            /// <param name="source">Where the frames come from.</param>
            /// <returns>The answer of the port behind.</returns>
            member _.Start source =
                let filled = ref 0

                device.Start
                    { new IFrameSource with
                        /// <summary>Fills by the source behind, then folds every frame of the block, those it left as silence.</summary>
                        /// <param name="target">The span lent.</param>
                        /// <returns>What the source behind answered.</returns>
                        member _.Fill target =
                            let given = source.Fill target
                            let frames = target.Length / channels
                            let mutable published = cells.Published.Value

                            for frame in 0 .. frames - 1 do
                                let slot = int (published % int64 slots) * channels

                                for channel in 0 .. channels - 1 do
                                    let sample =
                                        if frame < given then
                                            abs target[frame * channels + channel]
                                        else
                                            0.0f

                                    let magnitude =
                                        if Single.IsFinite sample then
                                            sample
                                        else
                                            Single.PositiveInfinity

                                    cells.Peaks[slot + channel] <- max cells.Peaks[slot + channel] magnitude
                                    cells.Squares[slot + channel] <- cells.Squares[slot + channel] + float magnitude * float magnitude

                                filled.Value <- filled.Value + 1

                                if filled.Value = cells.CellFrames then
                                    filled.Value <- 0
                                    published <- published + 1L
                                    Interlocked.Exchange(&cells.Published.contents, published) |> ignore
                                    let next = int (published % int64 slots) * channels
                                    Array.fill cells.Peaks next channels 0.0f
                                    Array.fill cells.Squares next channels 0.0

                            given }
            /// <summary>Stops the port behind.</summary>
            /// <returns>Its answer.</returns>
            member _.Stop() = device.Stop()
            /// <summary>The events of the port behind.</summary>
            /// <returns>The events.</returns>
            member _.TakeEvents() = device.TakeEvents()
            /// <summary>What the device holds of the sound it was handed.</summary>
            /// <returns>The reading.</returns>
            member _.Ahead() = device.Ahead()
            /// <summary>The platform's means to run a thread ahead of others.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The means.</returns>
            member _.Urgency frames = device.Urgency frames
            /// <summary>The latency of the port behind.</summary>
            /// <returns>The answer.</returns>
            member _.Latency() = device.Latency() },
        levels
