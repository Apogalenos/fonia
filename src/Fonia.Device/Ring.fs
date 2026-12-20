namespace Fonia.Device

open System
open System.Threading

/// <summary>
/// Why a ring could not be made.
/// </summary>
type RingFault =
    | ChannelsNotPositive of channels: int
    | LengthNotPositive of frames: int
    | LengthTooLarge of frames: int * channels: int

/// <summary>
/// What the two ends of a ring share: the storage and the two indices.
/// </summary>
/// <remarks>
/// The frames are interleaved by channel, the length times the channels samples. The write index is where the
/// producer writes next and the read index where the consumer reads next, each in zero to twice the length less one;
/// the producer alone writes the first and the consumer alone the second.
/// </remarks>
type internal RingShared =
    {
        /// The frames, interleaved by channel.
        Storage: float32[]
        /// The number of frames the ring holds.
        Frames: int
        /// The number of channels of a frame.
        Channels: int
        mutable WriteIndex: int
        mutable ReadIndex: int
    }

/// <summary>
/// The producer's end of a ring.
/// </summary>
type RingWriter =
    private
        {
            /// The ring's shared part.
            WriterShares: RingShared
        }

/// <summary>
/// The consumer's end of a ring.
/// </summary>
type RingReader =
    private
        {
            /// The ring's shared part.
            ReaderShares: RingShared
        }

module Ring =

    let longestLength = 1 <<< 29

    /// <summary>
    /// Makes a single-producer single-consumer ring of float32 frames between two threads, with no lock and no allocation after it is made, and its two ends.
    /// </summary>
    /// <remarks>
    /// Contract. Each end is used by one thread at a time: the writer's functions by the producer, the reader's by the
    /// consumer. Calling an end from two threads at once, or in two overlapping calls, is outside the contract and gives
    /// no guarantee: the ends are not linear in the type system, and two overlapping calls on one end break the argument
    /// below (a second reader could free a slot, the producer reuse it and the first reader read the replacement). Moving
    /// an end to another thread needs a synchronised hand-off (a task's start or join, a lock) that orders the last call
    /// of the old thread before the first of the new.
    /// The ring needs two threads that run at once; a target without them (a browser build without shared memory) needs
    /// another arrangement.
    /// The length is any positive number of frames; it need not be a power of two. The indices lie in zero to twice the
    /// length less one and advance modulo twice the length, so their difference modulo twice the length is the fill, from
    /// zero to the length, and no counter can overflow. The length is at most 2^29 frames, so every sum of an index and a
    /// count stays below 2^31 before it is reduced. No reduction uses the remainder operator, whose result keeps the sign
    /// of the dividend: each branches on a negative difference and adds twice the length.
    /// Ordering. The producer copies the samples with plain stores and then publishes the new write index with
    /// Volatile.Write, a release. The consumer reads the write index with Volatile.Read, an acquire, before it loads
    /// those samples, so every sample below the index it saw is visible. The consumer copies the samples out and then
    /// publishes the new read index with Volatile.Write; the producer reads it with Volatile.Read before it stores into
    /// a slot, so it never overwrites a sample not yet copied out. Each end reads its own index plainly, because only it
    /// writes it, and the other's once per call. A stale read of the other's index only makes the fill look smaller than
    /// it is: the producer sees less free room, the consumer sees fewer frames, never more.
    /// A write that does not fit writes what fits and returns that count: unread samples are never overwritten. A read
    /// of more than is there returns what there is. The shortfall in either is the caller's to count and to answer
    /// (silence for an underrun).
    /// The longest ring is 2^29 frames (longestLength), so that twice the length is 2^30.
    /// </remarks>
    /// <param name="channels">The number of channels of a frame.</param>
    /// <param name="frames">The number of frames the ring holds.</param>
    /// <returns>The producer's end and the consumer's end, or why it cannot be made.</returns>
    let make channels frames =
        match channels, frames with
        | _ when channels < 1 -> Error(ChannelsNotPositive channels)
        | _ when frames < 1 -> Error(LengthNotPositive frames)
        | _ when frames > longestLength || int64 frames * int64 channels > int64 Array.MaxLength ->
            Error(LengthTooLarge(frames, channels))
        | _ ->
            let shared =
                {
                    Storage = Array.zeroCreate (frames * channels)
                    Frames = frames
                    Channels = channels
                    WriteIndex = 0
                    ReadIndex = 0
                }

            Ok({ WriterShares = shared }, { ReaderShares = shared })

    /// <summary>
    /// The number of frames between two indices of a ring, from the one behind to the one ahead.
    /// </summary>
    /// <param name="shared">The ring.</param>
    /// <param name="ahead">The index ahead.</param>
    /// <param name="behind">The index behind.</param>
    /// <returns>The frames, in zero to the length.</returns>
    let private fill shared ahead behind =
        match ahead - behind with
        | difference when difference < 0 -> difference + 2 * shared.Frames
        | difference -> difference

    /// <summary>
    /// An index moved on by some frames.
    /// </summary>
    /// <param name="shared">The ring.</param>
    /// <param name="index">The index.</param>
    /// <param name="count">The frames, not more than the length.</param>
    /// <returns>The new index, modulo twice the length.</returns>
    let private advance shared index count =
        match index + count - 2 * shared.Frames with
        | wrapped when wrapped >= 0 -> wrapped
        | _ -> index + count

    /// <summary>
    /// The frame a slot index names: the index modulo the length.
    /// </summary>
    /// <param name="shared">The ring.</param>
    /// <param name="index">The index.</param>
    /// <returns>The frame position in the storage.</returns>
    let private slot shared index =
        match index - shared.Frames with
        | beyond when beyond >= 0 -> beyond
        | _ -> index

    /// <summary>
    /// The number of channels of a ring's frames.
    /// </summary>
    /// <param name="writer">The producer's end.</param>
    /// <returns>The channels.</returns>
    let channelsOf writer = writer.WriterShares.Channels

    /// <summary>
    /// The number of channels of a ring's frames, as the consumer sees them.
    /// </summary>
    /// <param name="reader">The consumer's end.</param>
    /// <returns>The channels.</returns>
    let channelsOfReader reader = reader.ReaderShares.Channels

    /// <summary>
    /// The number of frames the ring holds.
    /// </summary>
    /// <param name="writer">The producer's end.</param>
    /// <returns>The length in frames.</returns>
    let lengthOf writer = writer.WriterShares.Frames

    /// <summary>
    /// The frames the producer can write now, as the producer sees them.
    /// </summary>
    /// <param name="writer">The producer's end.</param>
    /// <returns>The free frames, in zero to the length; never more than are free.</returns>
    let free writer =
        let shared = writer.WriterShares
        shared.Frames - fill shared shared.WriteIndex (Volatile.Read(&shared.ReadIndex))

    /// <summary>
    /// The frames the consumer can read now, as the consumer sees them.
    /// </summary>
    /// <param name="reader">The consumer's end.</param>
    /// <returns>The frames there, in zero to the length; never more than are there.</returns>
    let available reader =
        let shared = reader.ReaderShares
        fill shared (Volatile.Read(&shared.WriteIndex)) shared.ReadIndex

    /// <summary>
    /// Writes as many whole frames of the source as fit.
    /// </summary>
    /// <param name="writer">The producer's end.</param>
    /// <param name="source">The frames, interleaved by channel; a trailing part of a frame is ignored.</param>
    /// <returns>The frames written, from zero to the frames of the source; the rest did not fit.</returns>
    let write writer (source: ReadOnlySpan<float32>) =
        let shared = writer.WriterShares
        let channels = shared.Channels
        let index = shared.WriteIndex
        let room = shared.Frames - fill shared index (Volatile.Read(&shared.ReadIndex))
        let count = min (source.Length / channels) room
        let start = slot shared index
        let first = min count (shared.Frames - start)
        source.Slice(0, first * channels).CopyTo(Span<float32>(shared.Storage, start * channels, first * channels))
        source.Slice(first * channels, (count - first) * channels).CopyTo(Span<float32>(shared.Storage, 0, (count - first) * channels))
        Volatile.Write(&shared.WriteIndex, advance shared index count)
        count

    /// <summary>
    /// Reads as many whole frames as there are, up to what the target holds.
    /// </summary>
    /// <param name="reader">The consumer's end.</param>
    /// <param name="target">Where the frames go, interleaved by channel; a trailing part of a frame is not written.</param>
    /// <returns>The frames read, from zero to the frames of the target; the caller fills the rest with silence and counts an underrun.</returns>
    let read reader (target: Span<float32>) =
        let shared = reader.ReaderShares
        let channels = shared.Channels
        let index = shared.ReadIndex
        let there = fill shared (Volatile.Read(&shared.WriteIndex)) index
        let count = min (target.Length / channels) there
        let start = slot shared index
        let first = min count (shared.Frames - start)
        Span<float32>(shared.Storage, start * channels, first * channels).CopyTo(target.Slice(0, first * channels))
        Span<float32>(shared.Storage, 0, (count - first) * channels).CopyTo(target.Slice(first * channels, (count - first) * channels))
        Volatile.Write(&shared.ReadIndex, advance shared index count)
        count
