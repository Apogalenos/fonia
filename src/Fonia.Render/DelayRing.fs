namespace Fonia.Render

open System
open System.Runtime.Intrinsics
open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// What a write stores of the samples it is given.
/// </summary>
/// <remarks>
/// A line that is part of a feedback path stores the cut value (ADR-0009, decision D6 of the reference renders): the cut-off is
/// applied to what is written, never to what is read. A line that feeds nothing back stores the samples as they are.
/// </remarks>
type Storage =
    | Verbatim
    | Cut

/// <summary>
/// Why a ring is refused.
/// </summary>
type DelayRingError =
    | BlockLengthBelowOne of blockLength: int
    | CapacityBelowOne of capacity: int

/// <summary>
/// What a read of a ring did.
/// </summary>
/// <remarks>
/// A read is refused with no write to the target when the distance back is below one or beyond the capacity, or when the block
/// asked for is longer than the distance back, which would read samples that are not written yet.
/// </remarks>
[<Struct>]
type ReadOutcome =
    | Filled
    | AgoOutsideRing
    | BlockLongerThanAgo

/// <summary>
/// What a fractional read of a ring did.
/// </summary>
/// <remarks>
/// A read is refused with no write to the target when the ring cannot reach back as far as the range needs, when the block
/// asked for is longer than the least delay of the range, or when the driving block has fewer values than the target.
/// </remarks>
[<Struct>]
type FractionalOutcome =
    | Interpolated
    | RingShorterThanRange
    | BlockLongerThanLeast
    | DrivingShorterThanBlock

/// <summary>
/// What a write in place did.
/// </summary>
/// <remarks>
/// A write is refused with nothing stored when it would go past the end of the call the ring was made ready for.
/// </remarks>
[<Struct>]
type WriteInPlaceOutcome =
    | Stored
    | BeyondTheCall

/// <summary>
/// What a write allocates, counted in objects, so that a test or a check can turn it into bytes.
/// </summary>
type WriteAllocation =
    {
        /// The new blocks of the full block length that the write fills.
        NewBlocks: int
        /// The length of the new array of references to blocks, zero when the write shares the old one.
        NewReferences: int
        /// The length of the new array that holds the newest, incomplete block, zero when there is none.
        NewTailSamples: int
    }

/// <summary>
/// A delay line as a persistent ring of fixed-size blocks: an immutable value of which a write makes a new value that shares
/// every block it did not have to make.
/// </summary>
/// <remarks>
/// The samples written so far are held as complete blocks of one length, aligned to the absolute clock, and a tail of fewer
/// samples than one block, the newest. No array is written after the ring that holds it is visible, so every older ring stays
/// valid and unchanged. Before the first write the line holds positive zero. `Written` is the number of samples written since the
/// line was made. One exception, for one call of a voice:
/// `beginWriting` makes a ring whose blocks and tail are made for the whole call and whose `Written` counts up to the end of
/// it, which `writeInPlace` fills one inner block after the other and `freeze` turns into the ring the call returns; that ring is reachable from nothing but the state the
/// call is making, and the ring returned shares no array with any other ring but those that were already there.
/// </remarks>
[<NoEquality; NoComparison>]
type DelayRing =
    private
        {
            /// The most samples back a read may reach.
            Capacity: int
            /// The number of samples in a complete block.
            BlockLength: int
            mutable Written: int64
            /// The absolute clock of the first sample of the tail.
            TailStart: int64
            /// The complete blocks, the oldest first, that end where the tail starts and cover at least the capacity with the tail.
            Blocks: float32[][]
            /// The newest samples, fewer than one block.
            Tail: float32[]
        }

module DelayRing =

    [<Literal>]
    let standardBlockLength = 128

    /// <summary>
    /// A body that stores the samples as they are.
    /// </summary>
    [<Struct>]
    type private Unchanged =
        | Unchanged

        interface IMapBody with
            /// <summary>The sample, unchanged.</summary>
            /// <param name="value">The sample.</param>
            /// <returns>The same sample.</returns>
            member _.Number value = value
            /// <summary>Four samples, unchanged.</summary>
            /// <param name="values">The samples.</param>
            /// <returns>The same samples.</returns>
            member _.Lanes values = values

    /// <summary>
    /// A body that stores the samples with the cut-off of ADR-0009 applied.
    /// </summary>
    [<Struct>]
    type private Cutting =
        | Cutting

        interface IMapBody with
            /// <summary>The sample, cut.</summary>
            /// <param name="value">The sample.</param>
            /// <returns>The sample, or positive zero when its magnitude is below the limit.</returns>
            member _.Number value = CutOff.scalar value
            /// <summary>Four samples, cut.</summary>
            /// <param name="values">The samples.</param>
            /// <returns>The samples, each as the scalar form gives it.</returns>
            member _.Lanes values = CutOff.vector values

    /// <summary>
    /// A body that gives positive zero at every index: what a line holds before its first write.
    /// </summary>
    [<Struct>]
    type private Silent =
        | Silent

        interface IIndexBody with
            /// <summary>Positive zero.</summary>
            /// <param name="index">The index from the start of the block.</param>
            /// <returns>Positive zero.</returns>
            member _.Number _ = 0.0f
            /// <summary>Four times positive zero.</summary>
            /// <param name="first">The index of the first lane.</param>
            /// <returns>Four times positive zero.</returns>
            member _.Lanes _ = Vector128<float32>.Zero

    /// <summary>
    /// Makes an empty ring: a line of a stated capacity that holds positive zero.
    /// </summary>
    /// <param name="blockLength">The number of samples in a complete block, at least one.</param>
    /// <param name="capacity">The most samples back a read may reach, at least one.</param>
    /// <returns>The ring, or the first fault.</returns>
    let create blockLength capacity =
        match blockLength < 1, capacity < 1 with
        | true, _ -> Error(BlockLengthBelowOne blockLength)
        | false, true -> Error(CapacityBelowOne capacity)
        | false, false ->
            Ok
                { Capacity = capacity
                  BlockLength = blockLength
                  Written = 0L
                  TailStart = 0L
                  Blocks = Array.empty
                  Tail = Array.empty }

    /// <summary>
    /// The most samples back a read of the ring may reach.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <returns>The capacity.</returns>
    let capacity ring = ring.Capacity

    /// <summary>
    /// The number of samples in a complete block of the ring.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <returns>The block length.</returns>
    let blockLength ring = ring.BlockLength

    /// <summary>
    /// The number of samples written to the ring since it was made, which is the clock of the next sample.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <returns>The number of samples.</returns>
    let written ring = ring.Written

    /// <summary>
    /// The number of complete blocks a ring keeps when its newest, incomplete block has a number of samples.
    /// </summary>
    /// <param name="capacity">The capacity of the ring.</param>
    /// <param name="blockLength">The block length of the ring.</param>
    /// <param name="tailLength">The number of samples of the incomplete block.</param>
    /// <returns>The number of complete blocks that cover the capacity together with the incomplete block.</returns>
    let private blocksKept capacity blockLength tailLength =
        match capacity <= tailLength with
        | true -> 0
        | false -> (capacity - tailLength + blockLength - 1) / blockLength

    /// <summary>
    /// Fills a window of the samples of an old tail followed by a source: the target is the samples from a start position.
    /// </summary>
    /// <param name="storage">What is stored of the source.</param>
    /// <param name="ring">The ring before the write, whose tail comes first in the window, stored as it is.</param>
    /// <param name="source">The samples to store, which come after the old tail.</param>
    /// <param name="start">The position in the two put together of the first sample of the window.</param>
    /// <param name="target">The new array that the window fills; it is not visible to anyone yet.</param>
    let private fillWindow storage ring (source: ReadOnlySpan<float32>) start (target: Span<float32>) =
        let oldTail = ring.Tail
        let fromTail = max 0 (min target.Length (oldTail.Length - start))
        let fromSource = target.Length - fromTail
        let sourceStart = max 0 (start + fromTail - oldTail.Length)
        BlockApplication.mapLanes Unchanged (ReadOnlySpan<float32>(oldTail, min start oldTail.Length, fromTail)) (target.Slice(0, fromTail))

        match storage with
        | Verbatim -> BlockApplication.mapLanes Unchanged (source.Slice(sourceStart, fromSource)) (target.Slice(fromTail, fromSource))
        | Cut -> BlockApplication.mapLanes Cutting (source.Slice(sourceStart, fromSource)) (target.Slice(fromTail, fromSource))

    /// <summary>
    /// Fills the new blocks of a new array of references, one after the other, from an index.
    /// </summary>
    /// <param name="storage">What is stored of the source.</param>
    /// <param name="ring">The ring before the write.</param>
    /// <param name="source">The samples to store.</param>
    /// <param name="blockLength">The block length.</param>
    /// <param name="references">The new array of references; the blocks from the first new one on are still empty.</param>
    /// <param name="firstNew">The index of the first new block.</param>
    /// <param name="windowStart">The position of the first sample of the first new block in the old tail and the source put together.</param>
    /// <param name="index">The index of the next block to fill.</param>
    [<TailCall>]
    let rec private fillNewBlocks storage ring source blockLength (references: float32[][]) firstNew windowStart index =
        match index < references.Length with
        | true ->
            fillWindow storage ring source (windowStart + (index - firstNew) * blockLength) (Span<float32>(references[index]))
            fillNewBlocks storage ring source blockLength references firstNew windowStart (index + 1)
        | false -> ()

    /// <summary>
    /// What a write of a number of samples allocates.
    /// </summary>
    /// <param name="ring">The ring written to.</param>
    /// <param name="count">The number of samples written.</param>
    /// <returns>The new blocks, the length of the new array of references and the length of the new tail.</returns>
    /// <remarks>
    /// A write of nothing allocates nothing. A write that completes no block allocates the new tail and the new ring; the array
    /// of references is shared. A write that completes some allocates the blocks the ring keeps of them, a new array of
    /// references, the new tail when it is not empty, and the new ring.
    /// </remarks>
    let writeAllocation ring count =
        let total = ring.Tail.Length + count
        let completed = total / ring.BlockLength
        let rest = total % ring.BlockLength

        match count, completed with
        | 0, _ -> { NewBlocks = 0; NewReferences = 0; NewTailSamples = 0 }
        | _, 0 -> { NewBlocks = 0; NewReferences = 0; NewTailSamples = rest }
        | _ ->
            let keep = min (ring.Blocks.Length + completed) (blocksKept ring.Capacity ring.BlockLength rest)

            { NewBlocks = min completed keep
              NewReferences = keep
              NewTailSamples = rest }

    /// <summary>
    /// Writes samples to the end of a line: the next ring, which shares every block the write did not have to make.
    /// </summary>
    /// <param name="storage">Whether the samples are stored as they are or cut.</param>
    /// <param name="source">The samples, of any length from none to many blocks.</param>
    /// <param name="ring">The ring before the write, which stays valid and unchanged.</param>
    /// <returns>The ring after the write.</returns>
    /// <remarks>
    /// The newest, incomplete block is never completed in place: a write makes a new array for it that holds the old samples
    /// and the new ones, so a ring made earlier still sees the array it saw. A block that the write completes is a new array
    /// filled once, here, before the new ring is returned, through the block application. The cut-off is applied to the
    /// samples of the source only, never to samples already in the line. Blocks older than the capacity are not kept.
    /// </remarks>
    let write storage (source: ReadOnlySpan<float32>) ring =
        match source.Length with
        | 0 -> ring
        | length ->
            let total = ring.Tail.Length + length
            let completed = total / ring.BlockLength
            let rest = total % ring.BlockLength

            let tail =
                match rest with
                | 0 -> Array.empty
                | _ -> Array.zeroCreate rest

            fillWindow storage ring source (completed * ring.BlockLength) (Span<float32>(tail))

            match completed with
            | 0 ->
                { ring with
                    Written = ring.Written + int64 length
                    Tail = tail }
            | _ ->
                let keep = min (ring.Blocks.Length + completed) (blocksKept ring.Capacity ring.BlockLength rest)
                let fresh = min completed keep
                let oldKept = keep - fresh
                let oldStart = ring.Blocks.Length - oldKept

                let references =
                    match keep with
                    | 0 -> Array.empty
                    | _ ->
                        Array.init keep (fun index ->
                            match index < oldKept with
                            | true -> ring.Blocks[oldStart + index]
                            | false -> Array.zeroCreate ring.BlockLength)

                fillNewBlocks storage ring source ring.BlockLength references oldKept ((completed - fresh) * ring.BlockLength) oldKept

                { ring with
                    Written = ring.Written + int64 length
                    TailStart = ring.Written + int64 length - int64 rest
                    Blocks = references
                    Tail = tail }

    /// <summary>
    /// Makes the ring of a call: the blocks and the tail that the ring will have when the call has written all its samples, made once.
    /// </summary>
    /// <param name="callLength">The number of samples the call writes to this ring, in all its inner blocks.</param>
    /// <param name="ring">The ring before the call, which is not changed.</param>
    /// <returns>A ring that reads what the given ring reads and holds, empty, the blocks and the tail the call will fill; for a call of no samples the ring given.</returns>
    /// <remarks>
    /// The blocks of the given ring are shared, never written. The new blocks and the new tail are made here, the old tail copied
    /// into the first of them, and `writeInPlace` fills them, so no later write of the call allocates. The ring of the call
    /// holds every block the call makes, also those older than the capacity at the end of the call, because the reads of the
    /// call's own inner blocks may still reach them; `freeze` drops them. The new arrays are reachable from nothing but this ring.
    /// </remarks>
    let internal beginWriting callLength ring =
        match callLength < 1 with
        | true -> ring
        | false ->
            let total = ring.Tail.Length + callLength
            let completed = total / ring.BlockLength
            let rest = total % ring.BlockLength
            let known = ring.Blocks.Length

            let blocks =
                match completed with
                | 0 -> ring.Blocks
                | _ ->
                    Array.init (known + completed) (fun index ->
                        match index < known with
                        | true -> ring.Blocks[index]
                        | false -> Array.zeroCreate ring.BlockLength)

            let tail =
                match rest with
                | 0 -> Array.empty
                | _ -> Array.zeroCreate rest

            let heir =
                match completed with
                | 0 -> tail
                | _ -> blocks[known]

            Array.blit ring.Tail 0 heir 0 ring.Tail.Length

            { ring with
                TailStart = ring.TailStart + int64 (completed * ring.BlockLength)
                Blocks = blocks
                Tail = tail }

    /// <summary>
    /// Stores samples into a target, as they are or cut.
    /// </summary>
    /// <param name="storage">What is stored of the samples.</param>
    /// <param name="source">The samples.</param>
    /// <param name="target">The stretch of an array that takes them, as long as the source.</param>
    let private store storage source target =
        match storage with
        | Verbatim -> BlockApplication.mapLanes Unchanged source target
        | Cut -> BlockApplication.mapLanes Cutting source target

    /// <summary>
    /// Stores the samples of a source into the blocks and the tail of a ring being written, from a position of the clock on.
    /// </summary>
    /// <param name="storage">What is stored of the samples.</param>
    /// <param name="ring">The ring being written, whose blocks and tail reach past the end of the source.</param>
    /// <param name="source">The samples not yet stored.</param>
    /// <param name="position">The clock of the first of them.</param>
    [<TailCall>]
    let rec private fillAt storage ring (source: ReadOnlySpan<float32>) position =
        match source.Length with
        | 0 -> ()
        | remaining ->
            match position < ring.TailStart with
            | true ->
                let offset = position - (ring.TailStart - int64 (ring.Blocks.Length * ring.BlockLength))
                let within = int (offset % int64 ring.BlockLength)
                let count = min remaining (ring.BlockLength - within)
                let block = ring.Blocks[int (offset / int64 ring.BlockLength)]
                store storage (source.Slice(0, count)) (Span<float32>(block, within, count))
                fillAt storage ring (source.Slice count) (position + int64 count)
            | false -> store storage source (Span<float32>(ring.Tail, int (position - ring.TailStart), remaining))

    /// <summary>
    /// Writes samples to the end of a ring that `beginWriting` made, into the blocks and the tail it holds, and counts them as written.
    /// </summary>
    /// <param name="storage">Whether the samples are stored as they are or cut.</param>
    /// <param name="source">The samples, of any length from none up to what is left of the call.</param>
    /// <param name="ring">The ring of the call, which changes.</param>
    /// <returns>That the samples were stored, or that they would go past the end of the call, in which case nothing is stored.</returns>
    /// <remarks>
    /// The result is what `write` gives: the same samples at the same clock, the cut-off applied to the samples of the source only.
    /// A ring that was not made by `beginWriting` has nothing left of a call, so a write to it is refused.
    /// </remarks>
    let internal writeInPlace storage (source: ReadOnlySpan<float32>) ring =
        match int64 source.Length > ring.TailStart + int64 ring.Tail.Length - ring.Written with
        | true -> BeyondTheCall
        | false ->
            fillAt storage ring source ring.Written
            ring.Written <- ring.Written + int64 source.Length
            Stored

    /// <summary>
    /// The ring a call returns: the ring of the call with the blocks older than its capacity dropped.
    /// </summary>
    /// <param name="ring">The ring of the call.</param>
    /// <returns>A ring of the same samples that is never written again, or nothing when the call did not write all the samples `beginWriting` was told of.</returns>
    /// <remarks>
    /// The blocks the ring keeps are the newest that cover the capacity with the tail, as `write` keeps them. The ring returned is a
    /// new value: the ring of the call is not given out and is written no more.
    /// </remarks>
    let internal freeze ring =
        match ring.Written = ring.TailStart + int64 ring.Tail.Length with
        | false -> ValueNone
        | true ->
            let known = ring.Blocks.Length
            let keep = min known (blocksKept ring.Capacity ring.BlockLength ring.Tail.Length)

            match keep = known with
            | true -> ValueSome { ring with Written = ring.Written }
            | false ->
                ValueSome
                    { ring with
                        Blocks =
                            match keep with
                            | 0 -> Array.empty
                            | _ -> Array.sub ring.Blocks (known - keep) keep }

    /// <summary>
    /// Fills a target with the samples read from a ring from a clock on, one segment of one array after another.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <param name="clock">The clock of the next sample to read.</param>
    /// <param name="target">The block written.</param>
    /// <param name="filled">The number of samples of the target written so far.</param>
    [<TailCall>]
    let rec private readFrom ring clock (target: Span<float32>) filled =
        match filled < target.Length with
        | false -> ()
        | true ->
            let remaining = target.Length - filled
            let tailStart = ring.TailStart
            let blocksStart = tailStart - int64 (ring.Blocks.Length * ring.BlockLength)

            match clock < blocksStart, clock < tailStart with
            | true, _ ->
                let count = int (min (int64 remaining) (blocksStart - clock))
                BlockApplication.fillLanes Silent (target.Slice(filled, count))
                readFrom ring (clock + int64 count) target (filled + count)
            | false, true ->
                let offset = clock - blocksStart
                let within = int (offset % int64 ring.BlockLength)
                let count = min remaining (ring.BlockLength - within)
                let block = ring.Blocks[int (offset / int64 ring.BlockLength)]
                BlockApplication.mapLanes Unchanged (ReadOnlySpan<float32>(block, within, count)) (target.Slice(filled, count))
                readFrom ring (clock + int64 count) target (filled + count)
            | false, false ->
                let within = int (clock - tailStart)
                let count = min remaining (ring.Tail.Length - within)
                BlockApplication.mapLanes Unchanged (ReadOnlySpan<float32>(ring.Tail, within, count)) (target.Slice(filled, count))
                readFrom ring (clock + int64 count) target (filled + count)

    /// <summary>
    /// The sample written at an absolute clock.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <param name="clock">The clock of the sample, below the number of samples written.</param>
    /// <returns>The sample, or positive zero before the oldest kept block.</returns>
    let private sampleAt ring clock =
        let tailStart = ring.TailStart
        let blocksStart = tailStart - int64 (ring.Blocks.Length * ring.BlockLength)

        match clock < blocksStart, clock < tailStart with
        | true, _ -> 0.0f
        | false, true ->
            let offset = clock - blocksStart
            let within = int (offset % int64 ring.BlockLength)
            ring.Blocks[int (offset / int64 ring.BlockLength)][within]
        | false, false -> ring.Tail[int (clock - tailStart)]

    /// <summary>
    /// What a read at moving positions needs to give the sample at an index.
    /// </summary>
    [<Struct>]
    type private ReadingSource =
        {
            /// The sample rate the driving values, in seconds, are converted at (rule R7).
            Rate: SampleRate
            /// The range the positions are held within.
            Range: DelayRange
            /// The driving values in seconds, one for each sample of the block.
            Driving: ReadOnlyMemory<float32>
            /// The ring read, as it stood before the block.
            Ring: DelayRing
            /// The number of samples of the block, which the tail lanes of the last group do not count.
            Count: int
        }

    /// <summary>
    /// The sample of a block read at moving positions, at one index.
    /// </summary>
    /// <param name="source">What the read needs.</param>
    /// <param name="index">The index from the start of the block; at or beyond the count it gives positive zero.</param>
    /// <returns>The interpolated sample.</returns>
    let private interpolatedAt source index =
        match index < source.Count with
        | false -> 0.0f
        | true ->
            let position = FractionalRead.position source.Range (Duration.narrowedPosition source.Rate source.Driving.Span[index])
            let clock = source.Ring.Written + int64 index - int64 position.WholeSamples
            FractionalRead.interpolate (sampleAt source.Ring clock) (sampleAt source.Ring (clock - 1L)) position.FractionOfSample

    /// <summary>
    /// A body that reads a block of the ring at moving positions before the block is written.
    /// </summary>
    [<Struct>]
    type private Reading =
        {
            /// What the read needs.
            Source: ReadingSource
        }

        interface IIndexBody with
            /// <summary>The sample at one index, interpolated between the two samples around its position.</summary>
            /// <param name="index">The index from the start of the block.</param>
            /// <returns>The interpolated sample.</returns>
            member this.Number index = interpolatedAt this.Source index

            /// <summary>Four samples at four consecutive indices, each as the scalar form gives it.</summary>
            /// <param name="first">The index of the first lane.</param>
            /// <returns>The four interpolated samples.</returns>
            member this.Lanes first =
                Vector128.Create(
                    interpolatedAt this.Source first,
                    interpolatedAt this.Source (first + 1),
                    interpolatedAt this.Source (first + 2),
                    interpolatedAt this.Source (first + 3)
                )

    /// <summary>
    /// Reads a block of consecutive samples from a distance back in the line.
    /// </summary>
    /// <param name="ago">The distance back, in samples, of the first sample of the block, from the next sample to be written.</param>
    /// <param name="ring">The ring.</param>
    /// <param name="target">The block written, as many samples as it holds.</param>
    /// <returns>That the block was filled, or why it was not and was left as it was.</returns>
    /// <remarks>
    /// Sample i of the block is the sample written ago minus i samples before the next one, so with a block no longer than ago
    /// every sample read is already written; a sample from before the first write is positive zero. The ring is not changed.
    /// The block is written through the block application, in one piece for each array it crosses, so a read across the seam
    /// of two blocks, or of the last block and the tail, gives the samples in order.
    /// </remarks>
    let read ago ring (target: Span<float32>) =
        match ago < 1 || ago > ring.Capacity, target.Length > ago with
        | true, _ -> AgoOutsideRing
        | false, true -> BlockLongerThanAgo
        | false, false ->
            readFrom ring (ring.Written - int64 ago) target 0
            Filled

    /// <summary>
    /// Reads a block at moving positions: each sample is interpolated between two samples of the line as it stood before the block.
    /// </summary>
    /// <param name="rate">The sample rate; each driving value is in seconds and is converted to samples by rule R7.</param>
    /// <param name="range">The range the positions are held within, in samples.</param>
    /// <param name="driving">The position of each sample in seconds back, at least as many values as the target.</param>
    /// <param name="ring">The ring.</param>
    /// <param name="target">The block written.</param>
    /// <returns>That the block was filled, or why it was not and was left as it was.</returns>
    /// <remarks>
    /// A read is refused with no write to the target when the ring's capacity is below what the range needs, when the block is
    /// longer than the whole part of the least delay, or when the driving block has fewer values than the target. The samples
    /// read are those of the ring as it is before the block, and the ring is not changed.
    /// </remarks>
    let readFractional rate range driving ring (target: Span<float32>) =
        let body =
            { Source =
                { Rate = rate
                  Range = range
                  Driving = driving
                  Ring = ring
                  Count = target.Length } }

        match ring.Capacity < DelayRange.ringCapacity range, target.Length > DelayRange.longestBlock range, driving.Length < target.Length with
        | true, _, _ -> RingShorterThanRange
        | false, true, _ -> BlockLongerThanLeast
        | false, false, true -> DrivingShorterThanBlock
        | false, false, false ->
            BlockApplication.fillLanes body target
            Interpolated

    /// <summary>
    /// The samples of a ring that a read can reach, the oldest first: the capacity many samples back from the next one.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <returns>A new array of as many samples as the capacity.</returns>
    let contents ring =
        let samples = Array.zeroCreate ring.Capacity
        readFrom ring (ring.Written - int64 ring.Capacity) (Span<float32>(samples)) 0
        samples

    /// <summary>
    /// Whether two rings hold the same samples, bit for bit, whatever blocks they share and however they were written.
    /// </summary>
    /// <param name="first">The first ring.</param>
    /// <param name="second">The second ring.</param>
    /// <returns>True when the capacities are the same and the samples a read can reach are the same.</returns>
    /// <remarks>
    /// ADR-0013 rule 8: equality of two states is by content. The block length and the number of samples written are layout and
    /// history, and no read or write can tell them apart, so they are not compared.
    /// </remarks>
    let equal first second =
        first.Capacity = second.Capacity
        && Array.map BitConverter.SingleToUInt32Bits (contents first) = Array.map BitConverter.SingleToUInt32Bits (contents second)
