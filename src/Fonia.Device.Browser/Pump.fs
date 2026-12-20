namespace Fonia.Device.Browser

open System

module Pump =

    /// <summary>
    /// One turn of the pump: asks for as many frames as the ring has room for, up to the block, and copies what the source gave into the ring.
    /// </summary>
    /// <param name="fill">Fills the first frames of the block from the stream, given the block and the frames asked for; says how many whole frames it wrote.</param>
    /// <param name="block">The array the frames are made in, interleaved, holding at least one frame.</param>
    /// <param name="ring">The ring's shape.</param>
    /// <param name="sink">The ring's way into the worklet.</param>
    /// <param name="write">The write index before the turn.</param>
    /// <returns>The write index after the turn, and the frames written.</returns>
    /// <remarks>
    /// The room is read from the worklet's read index as the page last saw it, which can only make the room look smaller than it is. A source that gives fewer frames than asked writes fewer; the worklet then fills what is missing with silence and counts it. The write is one copy or two (when it crosses the end of the storage) and one publication, in that order, so the worklet never reads a frame that was not copied. The turn allocates nothing here.
    /// </remarks>
    let tick fill block ring sink write =
        let room = Protocol.free ring write (sink.ReadIndex())
        let wanted = min room (Array.length block / ring.Channels)

        match wanted with
        | 0 -> struct (write, 0)
        | _ ->
            let given = max 0 (min wanted (fill block wanted))
            let first = Protocol.firstPart ring write given
            let channels = ring.Channels
            sink.CopyIn (Protocol.slot ring write * channels) block 0 (first * channels)

            match given - first with
            | 0 -> ()
            | rest -> sink.CopyIn 0 block (first * channels) (rest * channels)

            let next = Protocol.advance ring write given
            sink.Publish next
            struct (next, given)
