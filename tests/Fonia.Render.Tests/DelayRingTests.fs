module Fonia.Render.Tests.DelayRingTests

open System
open FsCheck.Xunit
open Xunit
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A run of samples that no other run of the tests has: the first is the offset plus one, the next the offset plus two, and so on.
/// </summary>
/// <param name="offset">The number before the first sample.</param>
/// <param name="length">The number of samples.</param>
/// <returns>The samples.</returns>
let private counting offset length = Array.init length (fun index -> float32 (offset + index + 1))

/// <summary>
/// Writes runs of the stated lengths one after another to a ring, as a fold that keeps every ring and the history.
/// </summary>
/// <param name="storage">What is stored.</param>
/// <param name="lengths">The length of each write.</param>
/// <param name="ring">The ring before the first write.</param>
/// <returns>Each ring after each write with the history it holds, the newest first, the first being the ring before any write.</returns>
let private writeRuns storage lengths ring =
    lengths
    |> List.fold
        (fun states length ->
            let before, history = List.head states
            let samples = counting (Array.length history) length
            (writeAll storage samples before, Array.append history samples) :: states)
        [ ring, Array.empty ]

/// <summary>
/// A ring that has not been written reads positive zero at every distance.
/// </summary>
[<Fact>]
let ``A ring that has not been written reads positive zero at every distance`` () =
    let ring = ringOf 8 20

    for ago in 1..20 do
        same (Array.zeroCreate<uint32> ago) (bitsOf (readBlock ago ago ring))

/// <summary>
/// A ring made with a block length or a capacity below one is refused.
/// </summary>
[<Fact>]
let ``A ring made with a block length or a capacity below one is refused`` () =
    same (Error(BlockLengthBelowOne 0)) (DelayRing.create 0 5 |> Result.map DelayRing.capacity)
    same (Error(CapacityBelowOne 0)) (DelayRing.create 4 0 |> Result.map DelayRing.capacity)
    same (Error(BlockLengthBelowOne -3)) (DelayRing.create -3 -3 |> Result.map DelayRing.capacity)

/// <summary>
/// A read of one sample after a write of one sample gives that sample at a distance of one.
/// </summary>
[<Fact>]
let ``A read of one sample after a write of one sample gives that sample at a distance of one`` () =
    let ring = ringOf 8 1 |> writeAll Verbatim [| 3.5f |]
    same [| 3.5f |] (readBlock 1 1 ring)

/// <summary>
/// The delays around a block and around several blocks read what the textbook delay reads.
/// </summary>
[<Fact>]
let ``The delays around a block and around several blocks read what the textbook delay reads`` () =
    for delay in [ 1; 7; 8; 9; 15; 16; 17; 23; 24; 25; 37 ] do
        for writeLength in [ 1; 2; 3; 7; 8; 9; delay ] |> List.distinct |> List.filter (fun length -> length <= delay) do
            let runs = List.replicate (4 * delay / writeLength + 3) writeLength
            let states = writeRuns Verbatim runs (ringOf 8 delay)

            for ring, history in states do
                same true (agreesWithPlain history ring)

/// <summary>
/// A delay of one sample written one sample at a time reads each sample one write later.
/// </summary>
[<Fact>]
let ``A delay of one sample written one sample at a time reads each sample one write later`` () =
    let states = writeRuns Verbatim (List.replicate 40 1) (ringOf 8 1)

    for ring, history in states do
        same (bitsOf (plainRead history 1 1)) (bitsOf (readBlock 1 1 ring))

/// <summary>
/// A delay that is no multiple of the block reads across the seam of two blocks in order.
/// </summary>
[<Fact>]
let ``A delay that is no multiple of the block reads across the seam of two blocks in order`` () =
    let ring = ringOf 8 13 |> writeAll Verbatim (counting 0 29)
    same (counting 16 13) (readBlock 13 13 ring)
    same (counting 20 9) (readBlock 9 9 ring)
    same (counting 23 6) (readBlock 6 6 ring)

/// <summary>
/// A read of a block in the middle of a longer delay gives the samples that many writes ago.
/// </summary>
[<Fact>]
let ``A read of a block in the middle of a longer delay gives the samples that many writes ago`` () =
    let ring = ringOf 8 20 |> writeAll Verbatim (counting 0 50)
    same (counting 30 5) (readBlock 20 5 ring)
    same (counting 35 1) (readBlock 15 1 ring)

/// <summary>
/// A read that reaches back before the first write gives positive zero for those samples.
/// </summary>
[<Fact>]
let ``A read that reaches back before the first write gives positive zero for those samples`` () =
    let ring = ringOf 8 20 |> writeAll Verbatim (counting 0 5)
    let expected = Array.append (Array.zeroCreate 15) (counting 0 5)
    same (bitsOf expected) (bitsOf (readBlock 20 20 ring))
    same (bitsOf (Array.append (Array.zeroCreate 3) (counting 0 2))) (bitsOf (readBlock 5 5 (ringOf 8 20 |> writeAll Verbatim (counting 0 2))))

/// <summary>
/// A read of a distance beyond the capacity or below one is refused and leaves the target as it was.
/// </summary>
[<Fact>]
let ``A read of a distance beyond the capacity or below one is refused and leaves the target as it was`` () =
    let ring = ringOf 8 10 |> writeAll Verbatim (counting 0 30)
    let target = Array.create 3 sentinel
    same AgoOutsideRing (DelayRing.read 11 ring (Span<float32>(target)))
    same AgoOutsideRing (DelayRing.read 0 ring (Span<float32>(target)))
    same AgoOutsideRing (DelayRing.read -4 ring (Span<float32>(target)))
    same (bitsOf (Array.create 3 sentinel)) (bitsOf target)

/// <summary>
/// A read of a block longer than its distance is refused and leaves the target as it was.
/// </summary>
[<Fact>]
let ``A read of a block longer than its distance is refused and leaves the target as it was`` () =
    let ring = ringOf 8 10 |> writeAll Verbatim (counting 0 30)
    let target = Array.create 5 sentinel
    same BlockLongerThanAgo (DelayRing.read 4 ring (Span<float32>(target)))
    same (bitsOf (Array.create 5 sentinel)) (bitsOf target)
    same Filled (DelayRing.read 5 ring (Span<float32>(target)))

/// <summary>
/// A read of an empty block is accepted.
/// </summary>
[<Fact>]
let ``A read of an empty block is accepted`` () =
    same Filled (DelayRing.read 3 (ringOf 8 10) (Span<float32>(Array.empty)))

/// <summary>
/// A write of nothing gives the same ring.
/// </summary>
[<Fact>]
let ``A write of nothing gives the same ring`` () =
    let ring = ringOf 8 10 |> writeAll Verbatim (counting 0 12)
    let next = writeAll Verbatim [||] ring
    same true (obj.ReferenceEquals(ring, next))

/// <summary>
/// The number of samples written counts every write.
/// </summary>
[<Fact>]
let ``The number of samples written counts every write`` () =
    let ring = ringOf 8 10 |> writeAll Verbatim (counting 0 12) |> writeAll Verbatim (counting 0 1) |> writeAll Verbatim (counting 0 31)
    same 44L (DelayRing.written ring)

/// <summary>
/// A ring written after an older ring leaves the older ring reading what it read.
/// </summary>
[<Fact>]
let ``A ring written after an older ring leaves the older ring reading what it read`` () =
    let states = writeRuns Verbatim [ 3; 8; 1; 1; 13; 40; 5; 8; 9; 1 ] (ringOf 8 21)

    for ring, history in states do
        same true (agreesWithPlain history ring)

/// <summary>
/// Two writes from the same ring make two rings that do not disturb each other or the first.
/// </summary>
[<Fact>]
let ``Two writes from the same ring make two rings that do not disturb each other or the first`` () =
    let start = ringOf 8 21 |> writeAll Verbatim (counting 0 19)
    let history = counting 0 19
    let left = writeAll Verbatim (counting 100 5) start
    let right = writeAll Verbatim (counting 200 11) start
    let again = writeAll Verbatim (counting 300 2) left
    same true (agreesWithPlain history start)
    same true (agreesWithPlain (Array.append history (counting 100 5)) left)
    same true (agreesWithPlain (Array.append history (counting 200 11)) right)
    same true (agreesWithPlain (Array.concat [ history; counting 100 5; counting 300 2 ]) again)

/// <summary>
/// Any sequence of writes of any lengths reads what the textbook delay reads and leaves every older ring unchanged.
/// </summary>
/// <param name="blockSeed">Chooses the block length of the ring, one to nine.</param>
/// <param name="capacitySeed">Chooses the capacity of the ring, one to forty.</param>
/// <param name="lengths">The lengths of the writes, each cut down to a few blocks.</param>
/// <param name="patterns">The bit patterns the samples are made from.</param>
/// <returns>True when every ring made reads what the textbook delay read when it was made.</returns>
[<Property>]
let ``Any sequence of writes of any lengths reads what the textbook delay reads and leaves every older ring unchanged`` (blockSeed: byte, capacitySeed: byte, lengths: byte list, patterns: uint32 list) =
    let blockLength = 1 + int blockSeed % 9
    let capacity = 1 + int capacitySeed % 40
    let source = Array.ofList patterns |> Array.map BitConverter.UInt32BitsToSingle

    let rings, _ =
        lengths
        |> List.truncate 12
        |> List.fold
            (fun (rings, history) length ->
                let count = int length % (3 * blockLength + 4)
                let samples =
                    Array.init count (fun index ->
                        let clock = Array.length history + index
                        let mixed = uint32 clock * 2654435761u
                        match Array.length source with
                        | 0 -> BitConverter.UInt32BitsToSingle mixed
                        | size -> BitConverter.UInt32BitsToSingle (BitConverter.SingleToUInt32Bits (Array.item (clock % size) source) ^^^ mixed))
                let next = writeAll Verbatim samples (List.head rings |> fst)
                (next, Array.append history samples) :: rings, Array.append history samples)
            ([ ringOf blockLength capacity, Array.empty ], Array.empty)

    rings |> List.forall (fun (ring, held) -> agreesWithPlain held ring)

/// <summary>
/// Two rings made by different writes of the same samples are equal by content.
/// </summary>
/// <param name="blockSeed">Chooses the block length of the ring written in cuts.</param>
/// <param name="otherSeed">Chooses the block length of the ring written at once.</param>
/// <param name="capacitySeed">Chooses the capacity of both rings, one to thirty.</param>
/// <param name="cuts">Chooses the lengths of the cuts, one to eleven samples.</param>
/// <param name="patterns">The bit patterns the samples are made from.</param>
/// <returns>True when the ring written at once equals every ring written in cuts.</returns>
[<Property>]
let ``Two rings made by different writes of the same samples are equal by content`` (blockSeed: byte, otherSeed: byte, capacitySeed: byte, cuts: byte list, patterns: uint32 list) =
    let capacity = 1 + int capacitySeed % 30
    let samples = samplesOf patterns

    let cutAt cut =
        let rec go ring remaining =
            match Array.isEmpty remaining with
            | true -> ring
            | false ->
                let take = min (Array.length remaining) (1 + cut % 11)
                go (writeAll Verbatim (Array.take take remaining) ring) (Array.skip take remaining)

        go (ringOf (1 + int blockSeed % 9) capacity) samples

    let whole = writeAll Verbatim samples (ringOf (1 + int otherSeed % 9) capacity)
    cuts |> List.truncate 4 |> List.forall (fun cut -> DelayRing.equal whole (cutAt (int cut)))

/// <summary>
/// Two rings with the same samples in different blocks are equal and a ring with one sample changed is not.
/// </summary>
[<Fact>]
let ``Two rings with the same samples in different blocks are equal and a ring with one sample changed is not`` () =
    let samples = counting 0 40
    let first = ringOf 8 20 |> writeAll Verbatim samples
    let second = ringOf 5 20 |> writeAll Verbatim (counting 0 7) |> writeAll Verbatim (Array.skip 7 samples)
    let changed = ringOf 8 20 |> writeAll Verbatim (Array.mapi (fun index value -> match index with 25 -> 0.5f | _ -> value) samples)
    let shorter = ringOf 8 19 |> writeAll Verbatim samples
    same true (DelayRing.equal first second)
    same false (DelayRing.equal first changed)
    same false (DelayRing.equal first shorter)

/// <summary>
/// Rings that differ only in the sign of a zero are not equal.
/// </summary>
[<Fact>]
let ``Rings that differ only in the sign of a zero are not equal`` () =
    let positive = ringOf 4 3 |> writeAll Verbatim [| 1.0f; 0.0f; 2.0f |]
    let negative = ringOf 4 3 |> writeAll Verbatim [| 1.0f; -0.0f; 2.0f |]
    same false (DelayRing.equal positive negative)

/// <summary>
/// A cut write stores zero for samples below the limit and keeps the limit, the special values and large ones.
/// </summary>
[<Fact>]
let ``A cut write stores zero for samples below the limit and keeps the limit, the special values and large ones`` () =
    let limit = BitConverter.UInt32BitsToSingle 0x0D800000u
    let below = BitConverter.UInt32BitsToSingle 0x0D7FFFFFu
    let samples = [| below; -below; limit; -limit; 1.0f; Single.PositiveInfinity; Single.NegativeInfinity; BitConverter.UInt32BitsToSingle 0x7FC00001u; 1e-40f; -0.0f; 0.0f |]
    let expected = [| 0.0f; 0.0f; limit; -limit; 1.0f; Single.PositiveInfinity; Single.NegativeInfinity; BitConverter.UInt32BitsToSingle 0x7FC00001u; 0.0f; 0.0f; 0.0f |]
    let ring = ringOf 4 11 |> writeAll Cut samples
    same (bitsOf expected) (bitsOf (readBlock 11 11 ring))

/// <summary>
/// A verbatim write stores the samples as they are, small ones and the sign of a zero included.
/// </summary>
[<Fact>]
let ``A verbatim write stores the samples as they are, small ones and the sign of a zero included`` () =
    let below = BitConverter.UInt32BitsToSingle 0x0D7FFFFFu
    let samples = [| below; -below; 1e-40f; -0.0f; 0.0f |]
    let ring = ringOf 4 5 |> writeAll Verbatim samples
    same (bitsOf samples) (bitsOf (readBlock 5 5 ring))

/// <summary>
/// The cut-off is applied to what is written and not to what is read.
/// </summary>
[<Fact>]
let ``The cut-off is applied to what is written and not to what is read`` () =
    let below = BitConverter.UInt32BitsToSingle 0x0D7FFFFFu
    let cutRing = ringOf 4 3 |> writeAll Cut [| below; 1.0f; below |]
    let plainRing = ringOf 4 3 |> writeAll Verbatim [| below; 1.0f; below |]
    same [| 0.0f; 1.0f; 0.0f |] (readBlock 3 3 cutRing)
    same [| below; 1.0f; below |] (readBlock 3 3 plainRing)
    same [| below; 1.0f; below |] (readBlock 3 3 (writeAll Verbatim [||] plainRing))

/// <summary>
/// A cut write does not cut the samples that an earlier write stored as they were.
/// </summary>
[<Fact>]
let ``A cut write does not cut the samples that an earlier write stored as they were`` () =
    let below = BitConverter.UInt32BitsToSingle 0x0D7FFFFFu
    let ring = ringOf 8 6 |> writeAll Verbatim [| below; below |] |> writeAll Cut [| below; 2.0f |]
    same [| below; below; 0.0f; 2.0f |] (readBlock 4 4 ring)

/// <summary>
/// A cut write of samples that complete a block cuts the new samples and keeps the old tail.
/// </summary>
[<Fact>]
let ``A cut write of samples that complete a block cuts the new samples and keeps the old tail`` () =
    let below = BitConverter.UInt32BitsToSingle 0x0D7FFFFFu
    let ring = ringOf 4 8 |> writeAll Verbatim [| below; 1.0f; below |] |> writeAll Cut [| below; below; 3.0f; below; 4.0f |]
    same [| below; 1.0f; below; 0.0f; 0.0f; 3.0f; 0.0f; 4.0f |] (readBlock 8 8 ring)

/// <summary>
/// A write longer than the capacity keeps only what a read can reach.
/// </summary>
[<Fact>]
let ``A write longer than the capacity keeps only what a read can reach`` () =
    let ring = ringOf 8 10 |> writeAll Verbatim (counting 0 1000)
    same (counting 990 10) (readBlock 10 10 ring)
    same 1000L (DelayRing.written ring)

/// <summary>
/// A write of one sample at a time and a write of all of them at once give equal rings.
/// </summary>
[<Fact>]
let ``A write of one sample at a time and a write of all of them at once give equal rings`` () =
    let samples = counting 0 77
    let once = ringOf 8 30 |> writeAll Verbatim samples
    let single = samples |> Array.fold (fun ring sample -> writeAll Verbatim [| sample |] ring) (ringOf 5 30)
    same true (DelayRing.equal once single)
