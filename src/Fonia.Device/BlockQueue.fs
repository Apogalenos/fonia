namespace Fonia.Device

open System.Threading
open Fonia.Place

/// <summary>
/// Why a block queue could not be made.
/// </summary>
type BlockQueueFault =
    | NoBlocks of count: int
    | TooManyBlocks of count: int * longest: int
    | BlocksRefused of StoreFault

/// <summary>
/// What the two ends of a block queue share: the blocks and the two indices.
/// </summary>
/// <remarks>
/// The write index is the number of the next block the producer fills and the read index the number of the next block the consumer reads, each in zero to twice the blocks less one; the producer alone writes the first and the consumer alone the second.
/// </remarks>
type internal QueueShared =
    {
        /// The preallocated blocks, all of one size.
        Blocks: DryStore[]
        mutable WriteIndex: int
        mutable ReadIndex: int
    }

/// <summary>
/// The producer's end of a block queue.
/// </summary>
type BlockQueueWriter =
    private
        {
            /// The queue's shared part.
            WriterShares: QueueShared
        }

/// <summary>
/// The consumer's end of a block queue.
/// </summary>
type BlockQueueReader =
    private
        {
            /// The queue's shared part.
            ReaderShares: QueueShared
        }

module BlockQueue =

    let longestQueue = 1 <<< 20

    /// <summary>
    /// Makes a single-producer single-consumer queue of preallocated blocks of dry voices between two threads, with no lock and no allocation after it is made, and its two ends.
    /// </summary>
    /// <remarks>
    /// Contract. The queue needs two threads that run at once, one for each end: the writer's functions are called by the producer only, the reader's by the consumer only, never two calls of one end overlapping. Moving an end to another thread needs a synchronised hand-off (a task's start or join, a lock) that orders the last call of the old thread before the first of the new. A target without two threads (a browser build without shared memory) needs another arrangement.
    /// The blocks are DryStore values, all of one size, made here and never replaced: nothing is allocated afterwards on either side. One queue and one pair of indices carry, for a block, the dry samples of every slot, the motion of its source and the bed together, so that samples and motion cannot drift apart.
    /// Indices. The write index counts the blocks published and the read index the blocks released, each modulo twice the length, so each lies in zero to twice the length less one and their difference modulo twice the length is the fill, from zero to the length. The length is at most 2^20 blocks (longestQueue), so twice the length is 2^21 and no index plus one can come near the limit of a 32-bit integer. No reduction uses the remainder operator, whose result keeps the sign of the dividend: each branches on a negative difference and adds twice the length.
    /// Ordering. The producer copies its store into the block at the write index with plain stores and then publishes the new write index with Volatile.Write, a release. The consumer reads the write index with Volatile.Read, an acquire, once in a call, and only then reads the block it names, so everything the producer stored into that block before the publication is visible to it: no block is seen half copied. When the consumer has finished with a block it calls release, which publishes the new read index with Volatile.Write, a release, after its last read of the block. The producer reads the read index with Volatile.Read, an acquire, once in a call, before it stores into any block: a block it sees released is one whose reads have all happened, so its refill cannot be seen by a read of the consumer's, and it never overwrites a block the consumer has not released. Each end reads its own index plainly, since only it writes it, and the other's once per call. A stale read of the other end's index only makes the fill look smaller than it is: the producer sees less free room, the consumer fewer blocks, never more.
    /// A publish into a full queue copies nothing and returns false: an unread block is never overwritten. The consumer must not read a block after releasing it: from the release on the producer may refill it at once.
    /// The only things mutated here are the two indices and, through DryStore.copy, the block the producer owns between reading the read index and publishing the write index.
    /// </remarks>
    /// <param name="count">The number of blocks, from one to longestQueue.</param>
    /// <param name="slots">The voice slots of each block, at least one.</param>
    /// <param name="capacity">The most frames of each block, at least one.</param>
    /// <returns>The producer's end and the consumer's end, or why it cannot be made.</returns>
    let make count slots capacity =
        match count with
        | _ when count < 1 -> Error(NoBlocks count)
        | _ when count > longestQueue -> Error(TooManyBlocks(count, longestQueue))
        | _ ->
            let made = Array.init count (fun _ -> DryStore.make slots capacity)

            match Array.tryPick (function | Error refused -> Some refused | Ok _ -> None) made with
            | Some refused -> Error(BlocksRefused refused)
            | None ->
                let shared =
                    {
                        Blocks = Array.choose (function | Ok store -> Some store | Error _ -> None) made
                        WriteIndex = 0
                        ReadIndex = 0
                    }

                Ok({ WriterShares = shared }, { ReaderShares = shared })

    /// <summary>
    /// The number of blocks between two indices of a queue, from the one behind to the one ahead.
    /// </summary>
    /// <param name="shared">The queue.</param>
    /// <param name="ahead">The index ahead.</param>
    /// <param name="behind">The index behind.</param>
    /// <returns>The blocks, in zero to the length.</returns>
    let private fill shared ahead behind =
        match ahead - behind with
        | difference when difference < 0 -> difference + 2 * Array.length shared.Blocks
        | difference -> difference

    /// <summary>
    /// An index moved on by one block.
    /// </summary>
    /// <param name="shared">The queue.</param>
    /// <param name="index">The index.</param>
    /// <returns>The new index, modulo twice the length.</returns>
    let private advance shared index =
        match index + 1 - 2 * Array.length shared.Blocks with
        | wrapped when wrapped >= 0 -> wrapped
        | _ -> index + 1

    /// <summary>
    /// The block an index names: the index modulo the length.
    /// </summary>
    /// <param name="shared">The queue.</param>
    /// <param name="index">The index.</param>
    /// <returns>The block's position in the array.</returns>
    let private position shared index =
        match index - Array.length shared.Blocks with
        | beyond when beyond >= 0 -> beyond
        | _ -> index

    /// <summary>
    /// The number of blocks the queue holds at most.
    /// </summary>
    /// <param name="writer">The producer's end.</param>
    /// <returns>The length in blocks.</returns>
    let lengthOf writer = Array.length writer.WriterShares.Blocks

    /// <summary>
    /// The blocks the producer can publish now, as the producer sees them.
    /// </summary>
    /// <param name="writer">The producer's end.</param>
    /// <returns>The free blocks, in zero to the length; never more than are free.</returns>
    let free writer =
        let shared = writer.WriterShares
        Array.length shared.Blocks - fill shared shared.WriteIndex (Volatile.Read(&shared.ReadIndex))

    /// <summary>
    /// The blocks the consumer can read now, as the consumer sees them.
    /// </summary>
    /// <param name="reader">The consumer's end.</param>
    /// <returns>The blocks there, in zero to the length; never more than are there.</returns>
    let available reader =
        let shared = reader.ReaderShares
        fill shared (Volatile.Read(&shared.WriteIndex)) shared.ReadIndex

    /// <summary>
    /// Copies the producer's store into the queue's next free block and publishes it.
    /// </summary>
    /// <param name="writer">The producer's end.</param>
    /// <param name="store">The producer's own filled store, of the queue's size; it is not changed and may be refilled at once.</param>
    /// <returns>True when the block was published; false when the queue was full or the store has another size, and then nothing was copied.</returns>
    let tryPublish writer store =
        let shared = writer.WriterShares
        let index = shared.WriteIndex
        let room = Array.length shared.Blocks - fill shared index (Volatile.Read(&shared.ReadIndex))

        match room > 0 with
        | false -> false
        | true ->
            match DryStore.copy store shared.Blocks[position shared index] with
            | Error _ -> false
            | Ok() ->
                Volatile.Write(&shared.WriteIndex, advance shared index)
                true

    /// <summary>
    /// The oldest published block, read in place, without copying.
    /// </summary>
    /// <param name="reader">The consumer's end.</param>
    /// <returns>The block, or nothing when none is published. The same block is returned until it is released.</returns>
    /// <remarks>The caller reads the block through DryStore's readers and never changes it. How far into the block the device has used is the caller's own offset, not the queue's. After release the block belongs to the producer again.</remarks>
    let front reader =
        let shared = reader.ReaderShares
        let index = shared.ReadIndex

        match fill shared (Volatile.Read(&shared.WriteIndex)) index > 0 with
        | true -> ValueSome shared.Blocks[position shared index]
        | false -> ValueNone

    /// <summary>
    /// Gives the front block back to the producer.
    /// </summary>
    /// <param name="reader">The consumer's end.</param>
    /// <remarks>Does nothing when no block is published. The consumer must not read the block after this call: the producer may refill it at once, and the publication of the read index orders the consumer's last read of the block before any store of the producer's into it.</remarks>
    let release reader =
        let shared = reader.ReaderShares
        let index = shared.ReadIndex

        match fill shared (Volatile.Read(&shared.WriteIndex)) index > 0 with
        | true -> Volatile.Write(&shared.ReadIndex, advance shared index)
        | false -> ()
