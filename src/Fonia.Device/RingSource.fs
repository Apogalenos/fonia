namespace Fonia.Device

open System.Threading

/// <summary>
/// The frame source over a ring's reader end, and the count of starved blocks it keeps.
/// </summary>
[<NoEquality; NoComparison>]
type RingSource =
    {
        /// <summary>What the device is given: it reads the ring, runs the late stage and says how many frames were real.</summary>
        Source: IFrameSource
        /// <summary>The blocks starved so far; saturates at the largest 32-bit integer; may be called from any thread.</summary>
        Starved: unit -> int
        /// <summary>The frames of sound the device has taken from the ring so far; may be called from any thread.</summary>
        Taken: unit -> int64
    }

module RingSource =

    /// <summary>
    /// Makes a frame source that reads the ring and runs the late stage on what it read.
    /// </summary>
    /// <param name="stage">The late stage, a struct implementing the interface.</param>
    /// <param name="reader">The ring's reader end, used from the device's thread only.</param>
    /// <returns>The source and its count.</returns>
    /// <remarks>
    /// Two cells, both written by the device's thread only. The state of the stage is replaced after each block by a
    /// plain store and read by the same thread. The count is published by a volatile write of a 32-bit integer, which
    /// is atomic on every target, and read by a volatile read from any thread; it saturates at the largest 32-bit
    /// integer (the identity stage's own rule) and does not wrap. A fill allocates nothing: the reader copies into
    /// the lent span, the stage is a struct whose interface is called with the span (a constrained call, no boxing), and the state is a number. The source gives the
    /// frames the ring held, never more than the span; the stage has made the rest silence, so a device that pads
    /// again changes nothing.
    /// </remarks>
    let make<'L when 'L: struct and 'L :> ILateStage<'L>> (stage: 'L) reader =
        let state = ref stage
        let published = ref stage.Starved
        let taken = FrameCell.make 0L

        { Source =
            { new IFrameSource with
                /// <summary>Reads the ring into the lent span, runs the late stage and publishes the count.</summary>
                /// <param name="target">The span lent for this call.</param>
                /// <returns>The frames the ring held.</returns>
                member _.Fill target =
                    let filled = Ring.read reader target
                    state.Value <- state.Value.Run(target, filled, Ring.channelsOfReader reader)
                    Volatile.Write(&published.contents, state.Value.Starved)
                    FrameCell.write taken (FrameCell.read taken + int64 filled)
                    filled }
          Starved = fun () -> Volatile.Read(&published.contents)
          Taken = fun () -> FrameCell.read taken }

/// <summary>
/// The frame source over a block queue's stage, and the two counts the stage keeps.
/// </summary>
[<NoEquality; NoComparison>]
type QueueSource =
    {
        /// <summary>What the device is given: it runs the stage, which reads the queue and renders to the layout, and fills the whole block.</summary>
        Source: IFrameSource
        /// <summary>The blocks the queue could not fill so far; saturates; may be called from any thread.</summary>
        Underruns: unit -> int
        /// <summary>The blocks given up on a refusal so far; saturates; may be called from any thread.</summary>
        Refusals: unit -> int
    }

module QueueSource =

    /// <summary>
    /// Makes a frame source that runs a stage over the block queue.
    /// </summary>
    /// <param name="stage">The stage, a struct implementing IBlockStage of itself, holding the queue's reader end.</param>
    /// <param name="channels">The channels the device was granted.</param>
    /// <returns>The source and its counts.</returns>
    /// <remarks>
    /// The same two cells as RingSource, written by the device's thread only: the stage's state, replaced by a plain store after each block, and the two counts, published by volatile writes of 32-bit integers and read by volatile reads from any thread. A fill allocates nothing and waits for nothing. It gives the frames of the block that were real sound, as the ring's source does; the stage has made the rest of the block silence, so a device that pads again changes nothing.
    /// </remarks>
    let make<'S when 'S: struct and 'S :> IBlockStage<'S>> (stage: 'S) channels =
        let state = ref stage
        let underruns = ref stage.Underruns
        let refusals = ref stage.Refusals

        { Source =
            { new IFrameSource with
                /// <summary>Runs the stage over the lent span, which reads the queue and renders to the layout, and publishes the counts.</summary>
                /// <param name="target">The span lent for this call.</param>
                /// <returns>The frames of the block that were real sound.</returns>
                member _.Fill target =
                    state.Value <- state.Value.Run(target, channels)
                    Volatile.Write(&underruns.contents, state.Value.Underruns)
                    Volatile.Write(&refusals.contents, state.Value.Refusals)
                    state.Value.Filled }
          Underruns = fun () -> Volatile.Read(&underruns.contents)
          Refusals = fun () -> Volatile.Read(&refusals.contents) }
