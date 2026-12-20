module Fonia.Device.Tests.BlockQueueModelTests

open Xunit
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.BlockQueueSupport

let queueLengths = [ 1; 2; 3; 7; 64 ]

/// <summary>
/// What a run of operations met: the publishes refused for want of room and the fronts asked of an empty queue, to show the generator reaches both edges.
/// </summary>
type EdgesMet =
    {
        /// The publishes refused because the queue was full.
        FullRefusals: int
        /// The front reads that found nothing.
        EmptyFronts: int
    }

/// <summary>
/// Runs seeded operations on one thread against a plain immutable list of the blocks published and not yet released, and checks every answer.
/// </summary>
/// <param name="length">The blocks of the queue.</param>
/// <param name="seed">The seed.</param>
/// <param name="publishChance">The chance in a hundred that an operation is a publish.</param>
/// <returns>The edges the run met.</returns>
let private run length seed publishChance =
    let random = System.Random(seed)
    let writer, reader = queueOf length 3 12
    let own = storeOf 3 12

    let rec step operations number model edges =
        match operations with
        | 0 -> edges
        | _ ->
            same (List.length model) (BlockQueue.available reader)
            same (length - List.length model) (BlockQueue.free writer)

            match random.Next 100 with
            | draw when draw < publishChance ->
                fillNumbered number own
                let accepted = BlockQueue.tryPublish writer own
                same (List.length model < length) accepted

                match accepted with
                | true -> step (operations - 1) (number + 1) (model @ [ contentOf own ]) edges
                | false -> step (operations - 1) number model { edges with FullRefusals = edges.FullRefusals + 1 }
            | draw when draw < publishChance + (100 - publishChance) / 2 ->
                match BlockQueue.front reader, model with
                | ValueNone, [] -> step (operations - 1) number model { edges with EmptyFronts = edges.EmptyFronts + 1 }
                | ValueSome block, expected :: _ ->
                    same expected (contentOf block)
                    step (operations - 1) number model edges
                | ValueNone, _ :: _ -> failwith "the front was nothing in a queue that holds blocks"
                | ValueSome _, [] -> failwith "the front was a block in an empty queue"
            | _ ->
                BlockQueue.release reader
                let rest =
                    match model with
                    | [] -> []
                    | _ :: tail -> tail

                step (operations - 1) number rest edges

    step 3000 0 [] { FullRefusals = 0; EmptyFronts = 0 }

/// <summary>
/// At queue lengths 1, 2, 3, 7 and 64, forty seeds each and three mixes of publishing, the queue gives back the same blocks in the same order as a plain list of immutable blocks, bit for bit, with the fill right at every step, a publish into a full queue refused, and both edges reached.
/// </summary>
[<Fact>]
let ``the queue behaves as a plain list of immutable blocks at every length`` () =
    for length in queueLengths do
        let met =
            [ for seed in 1..40 do
                  for chance in [ 25; 50; 75 ] -> run length (seed * 131 + length) chance ]

        Assert.True(met |> List.sumBy _.FullRefusals > 0, $"length {length}: the queue was never full")
        Assert.True(met |> List.sumBy _.EmptyFronts > 0, $"length {length}: the queue was never empty at a front")

/// <summary>
/// A queue of one block, worked by hand: empty, one publish, a second refused, the front read twice without release, released, empty again, a release of nothing changing nothing.
/// </summary>
[<Fact>]
let ``a queue of one block alternates full and empty`` () =
    let writer, reader = queueOf 1 3 7
    let own = storeOf 3 7
    same 1 (BlockQueue.free writer)
    same 0 (BlockQueue.available reader)
    same true (BlockQueue.front reader).IsNone
    BlockQueue.release reader
    same 1 (BlockQueue.free writer)
    fillNumbered 4 own
    same true (BlockQueue.tryPublish writer own)
    same 0 (BlockQueue.free writer)
    same 1 (BlockQueue.available reader)
    fillNumbered 5 own
    same false (BlockQueue.tryPublish writer own)
    same (contentOfNumber 4) (contentOf (BlockQueue.front reader).Value)
    same (contentOfNumber 4) (contentOf (BlockQueue.front reader).Value)
    BlockQueue.release reader
    same 1 (BlockQueue.free writer)
    same true (BlockQueue.front reader).IsNone
    same true (BlockQueue.tryPublish writer own)
    same (contentOfNumber 5) (contentOf (BlockQueue.front reader).Value)

/// <summary>
/// A publish into a full queue copies nothing: the front block's content and every block drained afterwards are those that were published.
/// </summary>
[<Fact>]
let ``a publish into a full queue changes no block`` () =
    for length in queueLengths do
        let writer, reader = queueOf length 3 7
        let own = storeOf 3 7

        for number in 0 .. length - 1 do
            fillNumbered number own
            same true (BlockQueue.tryPublish writer own)

        let before = contentOf (BlockQueue.front reader).Value

        for number in 100..110 do
            fillNumbered number own
            same false (BlockQueue.tryPublish writer own)
            same before (contentOf (BlockQueue.front reader).Value)

        for number in 0 .. length - 1 do
            same (contentOfNumber number) (contentOf (BlockQueue.front reader).Value)
            BlockQueue.release reader

        same 0 (BlockQueue.available reader)

/// <summary>
/// A store of another size than the queue's is not published and nothing changes.
/// </summary>
[<Fact>]
let ``a store of another size is refused without a change`` () =
    let writer, reader = queueOf 3 3 7
    same false (BlockQueue.tryPublish writer (storeOf 2 7))
    same false (BlockQueue.tryPublish writer (storeOf 3 8))
    same 0 (BlockQueue.available reader)
    same 3 (BlockQueue.free writer)

/// <summary>
/// The queue is refused at the making for no block, a negative count, a count above the longest, and sizes the store refuses; the longest queue is 2^20 blocks.
/// </summary>
[<Fact>]
let ``a queue that cannot be made is refused with the reason`` () =
    let refused count slots capacity =
        match BlockQueue.make count slots capacity with
        | Ok _ -> failwith "it was made"
        | Error fault -> fault

    same (NoBlocks 0) (refused 0 2 4)
    same (NoBlocks -3) (refused -3 2 4)
    same (TooManyBlocks(1048577, 1048576)) (refused 1048577 1 1)
    same (TooManyBlocks(System.Int32.MaxValue, 1048576)) (refused System.Int32.MaxValue 1 1)
    same (BlocksRefused(NoSlotsOrNoRoom(0, 4))) (refused 2 0 4)
    same (BlocksRefused(NoSlotsOrNoRoom(2, 0))) (refused 2 2 0)
    same 1048576 BlockQueue.longestQueue
