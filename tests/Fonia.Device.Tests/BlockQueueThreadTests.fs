module Fonia.Device.Tests.BlockQueueThreadTests

open System
open System.Diagnostics
open System.Threading
open Xunit
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.BlockQueueSupport

let blocksMoved = 1000000

/// <summary>
/// What a thread of a two-thread test reports when it ends.
/// </summary>
type QueueReport =
    {
        /// The blocks the thread moved.
        Moved: int
        /// The tries that found no room (producer) or no block (consumer).
        Waits: int
        /// The first fault the thread saw, as a sentence of facts.
        Fault: string option
    }

/// <summary>
/// Tries to publish the block in the producer's own store until it is taken or the other thread has given up; each failed try slows down and counts a wait, and the first failed try sets the signal.
/// </summary>
/// <param name="writer">The producer's end.</param>
/// <param name="aborted">Whether the other thread has given up, read when called.</param>
/// <param name="random">The schedule's generator.</param>
/// <param name="own">The producer's own store, already filled.</param>
/// <param name="waits">The tries that found no room so far.</param>
/// <param name="signal">The cell set on the first try that found no room.</param>
/// <returns>The waits when the block was published, or the waits when the other thread gave up, as an error.</returns>
[<TailCall>]
let rec private offer writer aborted random own waits signal =
    match BlockQueue.tryPublish writer own with
    | true ->
        slowDown random
        Ok waits
    | false ->
        Volatile.Write(&signal.contents, true)
        slowDown random
        Thread.SpinWait 20

        match aborted () with
        | true -> Error waits
        | false -> offer writer aborted random own (waits + 1) signal

/// <summary>
/// Sends the numbered blocks from one number on, each filled in the producer's own store and published; when the queue is full the same block is tried again after a slowing pause, and the first failed try sets the signal.
/// </summary>
/// <param name="writer">The producer's end.</param>
/// <param name="aborted">Whether the other thread has given up, read when called.</param>
/// <param name="random">The schedule's generator.</param>
/// <param name="own">The producer's own store.</param>
/// <param name="number">The number of the block to send next.</param>
/// <param name="waits">The tries that found no room so far.</param>
/// <param name="signal">The cell set on the first try that found no room.</param>
/// <returns>What the thread did.</returns>
[<TailCall>]
let rec private send writer aborted random own number waits signal =
    match number < blocksMoved && not (aborted ()) with
    | false -> { Moved = number; Waits = waits; Fault = None }
    | true ->
        fillNumbered number own
        let free = BlockQueue.free writer

        match free < 0 || free > BlockQueue.lengthOf writer with
        | true -> { Moved = number; Waits = waits; Fault = Some $"the free blocks were {free}" }
        | false ->
            match offer writer aborted random own waits signal with
            | Ok waited -> send writer aborted random own (number + 1) waited signal
            | Error waited -> { Moved = number; Waits = waited; Fault = None }

/// <summary>
/// Sends the numbered blocks, each filled in the producer's own store and published; when the queue is full the same block is tried again after a slowing pause, and the first failed try sets the signal.
/// </summary>
/// <param name="writer">The producer's end.</param>
/// <param name="abort">Whether the other thread has given up.</param>
/// <param name="seed">The seed of the schedule.</param>
/// <param name="signal">The cell set on the first try that found no room.</param>
/// <returns>What the thread did.</returns>
let private produce writer (abort: bool ref) seed signal =
    let aborted () = Volatile.Read(&abort.contents)
    send writer aborted (Random(seed)) (storeOf 2 8) 0 0 signal

/// <summary>
/// Says what is wrong with a block that came out of the queue as the one with a number, or nothing: the first frame field, the frame count, the bed, and every voiced slot's samples, generation, begin frame and ramp must all be those of that number.
/// </summary>
/// <param name="number">The number the block should have.</param>
/// <param name="block">The block read in place.</param>
/// <returns>The first thing that differs.</returns>
let private tornAt number block =
    let frames = framesOfNumber (DryStore.capacity block) number

    match DryStore.first block = int64 number && DryStore.frames block = frames with
    | false -> Some $"block {number} had first frame {DryStore.first block} and {DryStore.frames block} frames"
    | true ->
        let badBed = Seq.tryFind (fun frame -> RingSupport.numberOf (DryStore.bedAt frame block) <> RingSupport.numberOf (sampleOf number 99 frame)) (seq { 0 .. frames - 1 })

        match badBed with
        | Some frame -> Some $"block {number}: bed frame {frame} held the samples of another block"
        | None ->
            seq { 0 .. DryStore.slotCount block - 1 }
            |> Seq.tryPick (fun slot ->
                match voicedInNumber number slot, DryStore.phase slot block with
                | true, Voiced ->
                    let badDry =
                        Seq.exists (fun frame -> RingSupport.numberOf (DryStore.dryAt slot frame block) <> RingSupport.numberOf (sampleOf number slot frame)) (seq { 0 .. frames - 1 })

                    match badDry
                          || DryStore.generation slot block <> ValueSome(number * 10 + slot)
                          || DryStore.begins slot block <> ValueSome(int64 number * 2L + int64 slot)
                          || DryStore.ramp slot block <> ValueSome(rampOfNumber number slot) with
                    | true -> Some $"block {number}: slot {slot} held another block's voice"
                    | false -> None
                | false, Unvoiced -> None
                | _ -> Some $"block {number}: slot {slot} had the wrong phase")

/// <summary>
/// Takes the blocks in place in order, checks each against its number, releases it; the fill it sees is always zero to the length, and the first try that finds no block sets the signal.
/// </summary>
/// <param name="reader">The consumer's end.</param>
/// <param name="length">The blocks of the queue.</param>
/// <param name="seed">The seed of the schedule.</param>
/// <param name="signal">The cell set on the first try that found no block.</param>
/// <returns>What the thread did.</returns>
let private consume reader length seed signal =
    let random = Random(seed)

    let rec receive number waits signal =
        match number < blocksMoved with
        | false -> { Moved = number; Waits = waits; Fault = None }
        | true ->
            let there = BlockQueue.available reader

            match there < 0 || there > length with
            | true -> { Moved = number; Waits = waits; Fault = Some $"the available blocks were {there} in a queue of {length}" }
            | false ->
                match BlockQueue.front reader with
                | ValueNone ->
                    Volatile.Write(&signal.contents, true)
                    Thread.SpinWait 20
                    slowDown random
                    receive number (waits + 1) signal
                | ValueSome block ->
                    slowDown random

                    match tornAt number block with
                    | Some fault -> { Moved = number; Waits = waits; Fault = Some fault }
                    | None ->
                        BlockQueue.release reader
                        receive (number + 1) waits signal

    receive 0 0 signal

/// <summary>
/// Runs a function on a thread of its own, background so that a hung test cannot hold the process.
/// </summary>
/// <param name="work">The function.</param>
/// <returns>The thread and the cell its result is read from after it has been joined.</returns>
let private startThread work =
    let result = ref None
    let thread = Thread(ThreadStart(fun () -> result.Value <- Some(work ())))
    thread.IsBackground <- true
    thread.Start()
    thread, result

/// <summary>
/// Spins until a condition holds, giving up after about thirty seconds so that a test that cannot go on fails and does not hang.
/// </summary>
/// <param name="condition">The condition.</param>
/// <returns>Whether it held.</returns>
let private awaited condition =
    let limit = TimeSpan.FromSeconds 30.0
    let clock = Stopwatch.StartNew()

    let rec spin () =
        match condition () with
        | true -> true
        | false ->
            match clock.Elapsed < limit with
            | false -> false
            | true ->
                Thread.Yield() |> ignore
                spin ()

    spin ()

/// <summary>
/// Joins a thread within a limit, and gives its report or fails the test.
/// </summary>
/// <param name="thread">The thread.</param>
/// <param name="result">The cell its result is in.</param>
/// <returns>The report.</returns>
let private joined (thread: Thread, result: QueueReport option ref) =
    let ended = thread.Join(TimeSpan.FromMinutes 3.0)
    Assert.True(ended, "a thread did not end within three minutes")
    result.Value |> Option.defaultWith (fun () -> failwith "a thread ended without leaving a report")

/// <summary>
/// Joins the consumer first, tells the producer to give up when the consumer faulted, joins the producer, and gives both reports.
/// </summary>
/// <param name="consumer">The consumer's thread and report cell.</param>
/// <param name="producer">The producer's thread and report cell.</param>
/// <param name="abort">The cell that tells the producer to give up.</param>
/// <returns>The consumer's report and the producer's report.</returns>
let private joinedPair consumer producer abort =
    let heard = joined consumer

    match heard.Fault with
    | Some _ -> Volatile.Write(&abort.contents, true)
    | None -> ()

    heard, joined producer

/// <summary>
/// A million numbered blocks, each with its number in its first frame field and in every sample, through a queue between two real threads, each slowed by a seeded schedule, at three queue lengths, and at each length twice, once starting the consumer and waiting until it has found the queue empty and once starting the producer and waiting until it has found the queue full, so both edges are forced and their waits are asserted to be greater than zero: none lost, none repeated, none out of order, none torn.
/// </summary>
[<Fact>]
let ``a million numbered blocks cross two threads whole and in order at three lengths`` () =
    for length, seed in [ 2, 11; 7, 22; 64, 33 ] do
        let writer, reader = queueOf length 2 8
        let abort = ref false
        let empty = ref false
        let consumer = startThread (fun () -> consume reader length (seed + 1) empty)
        Assert.True(awaited (fun () -> Volatile.Read(&empty.contents)), $"length {length}: the consumer never found the queue empty")
        let producer = startThread (fun () -> produce writer abort seed (ref false))
        let heard, sent = joinedPair consumer producer abort
        Console.WriteLine $"length {length}, empty first: sent {sent.Moved} with {sent.Waits} full tries, received {heard.Moved} with {heard.Waits} empty tries"
        same None heard.Fault
        same None sent.Fault
        same blocksMoved heard.Moved
        same blocksMoved sent.Moved
        same 0 (BlockQueue.available reader)
        Assert.True(heard.Waits > 0, $"length {length}: the consumer counted no empty tries")

        let writer, reader = queueOf length 2 8
        let abort = ref false
        let full = ref false
        let producer = startThread (fun () -> produce writer abort seed full)
        Assert.True(awaited (fun () -> Volatile.Read(&full.contents)), $"length {length}: the producer never found the queue full")
        let consumer = startThread (fun () -> consume reader length (seed + 1) (ref false))
        let heard, sent = joinedPair consumer producer abort
        Console.WriteLine $"length {length}, full first: sent {sent.Moved} with {sent.Waits} full tries, received {heard.Moved} with {heard.Waits} empty tries"
        same None heard.Fault
        same None sent.Fault
        same blocksMoved heard.Moved
        same blocksMoved sent.Moved
        same 0 (BlockQueue.available reader)
        Assert.True(sent.Waits > 0, $"length {length}: the producer counted no full tries")

/// <summary>
/// The indices lie in zero to twice the queue's length less one, so they wrap every twice-length blocks: a million blocks go through queues of length 1, 2, 3, 7 and 64 in bursts of seeded sizes (so the full and empty states fall at every phase of the wrap), and each block comes out as the number it went in as, after the indices have crossed their modulus thousands of times.
/// </summary>
[<Fact>]
let ``blocks keep their content and order across thousands of wraps of the indices`` () =
    for length in BlockQueueModelTests.queueLengths do
        let writer, reader = queueOf length 2 8
        let own = storeOf 2 8
        let random = Random(length)

        let rec drain next expected =
            match BlockQueue.front reader with
            | ValueNone -> expected
            | ValueSome block ->
                same None (tornAt expected block)
                BlockQueue.release reader
                drain next (expected + 1)

        let rec burst published expected =
            match published < blocksMoved with
            | false -> drain published expected |> ignore
            | true ->
                let wanted = random.Next(1, length + 2)

                let rec push count published =
                    match count < wanted && BlockQueue.tryPublish writer (fillNumbered published own |> fun () -> own) with
                    | true -> push (count + 1) (published + 1)
                    | false -> published

                let after = push 0 published

                if after = published then
                    failwith $"no block could be published into a drained queue of {length}"

                burst after (drain after expected)

        burst 0 0
        Assert.True(blocksMoved / (2 * length) >= 1000, "the soak crosses the modulus fewer than a thousand times")
