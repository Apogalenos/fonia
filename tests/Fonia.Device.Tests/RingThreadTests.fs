module Fonia.Device.Tests.RingThreadTests

open System
open System.Diagnostics
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.RingSupport

let framesMoved = 12000000

/// <summary>
/// What a thread of a two-thread test reports when it ends.
/// </summary>
type ThreadReport =
    {
        /// The frames the thread moved.
        Moved: int
        /// The calls that moved fewer frames than asked: overruns for the producer, underruns for the consumer.
        Shortfalls: int
        /// The first fault the thread saw, if any, as a sentence of facts.
        Fault: string option
    }

/// <summary>
/// A pause drawn from a seeded schedule: most calls none, some a short spin, a few a yield of the thread's slice.
/// </summary>
/// <param name="random">The seeded source.</param>
let private slowDown (random: Random) =
    match random.Next 256 with
    | 0 -> Thread.Yield() |> ignore
    | draw when draw < 24 -> Thread.SpinWait(random.Next(1, 600))
    | _ -> ()

/// <summary>
/// Sends the numbers from zero up to a total in chunks of random sizes, each chunk written to the end, waiting for room when the ring is full, and sets the signal the first time a write moves fewer frames than asked.
/// </summary>
/// <param name="writer">The producer's end.</param>
/// <param name="abort">Whether the other thread has given up.</param>
/// <param name="signal">Set the first time the ring was too full to take a whole write.</param>
/// <param name="seed">The seed of the schedule.</param>
/// <returns>What the thread did.</returns>
let private produce writer (abort: bool ref) signal seed =
    let random = Random(seed)
    let chunk = Array.zeroCreate<float32> 301
    let length = Ring.lengthOf writer

    let rec push offset size shortfalls =
        match offset < size && not (Volatile.Read(&abort.contents)) with
        | false -> shortfalls
        | true ->
            let room = Ring.free writer

            match room < 0 || room > length with
            | true -> -1 - shortfalls
            | false ->
                let wrote = Ring.write writer (ReadOnlySpan<float32>(chunk, offset, size - offset))
                let short = wrote < size - offset

                if short then
                    Volatile.Write(&signal.contents, true)

                slowDown random
                push (offset + wrote) size (shortfalls + (if short then 1 else 0))

    let rec chunks sent shortfalls =
        match sent < framesMoved with
        | false -> { Moved = sent; Shortfalls = shortfalls; Fault = None }
        | true ->
            let size = min (random.Next(1, 301)) (framesMoved - sent)

            for index in 0 .. size - 1 do
                chunk[index] <- numbered (uint32 (sent + index))

            match push 0 size shortfalls with
            | counted when counted < 0 -> { Moved = sent; Shortfalls = 0; Fault = Some "the free frames left zero to the length" }
            | counted -> chunks (sent + size) counted

    chunks 0 0

/// <summary>
/// Receives frames in reads of random sizes and checks that the numbers come in order from zero, none lost, none repeated; the fill it sees is always zero to the length, and the signal is set the first time a read moves fewer frames than asked.
/// </summary>
/// <param name="reader">The consumer's end.</param>
/// <param name="length">The length of the ring.</param>
/// <param name="signal">Set the first time the ring was too empty to give a whole read.</param>
/// <param name="seed">The seed of the schedule.</param>
/// <returns>What the thread did.</returns>
let private consume reader length signal seed =
    let random = Random(seed)
    let target = Array.zeroCreate<float32> 257

    let rec receive received shortfalls =
        match received < framesMoved with
        | false -> { Moved = received; Shortfalls = shortfalls; Fault = None }
        | true ->
            let there = Ring.available reader

            match there < 0 || there > length with
            | true -> { Moved = received; Shortfalls = shortfalls; Fault = Some $"the available frames were {there} in a ring of {length}" }
            | false ->
                let asked = min (random.Next(1, 258)) (framesMoved - received)
                let got = Ring.read reader (Span<float32>(target, 0, asked))
                let short = got < asked

                if short then
                    Volatile.Write(&signal.contents, true)

                slowDown random

                let wrong =
                    Seq.tryFind (fun index -> numberOf target[index] <> uint32 (received + index)) (seq { 0 .. got - 1 })

                match wrong with
                | Some index ->
                    { Moved = received; Shortfalls = shortfalls; Fault = Some $"frame {received + index} held the number {numberOf target[index]}" }
                | None -> receive (received + got) (shortfalls + (if short then 1 else 0))

    receive 0 0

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
/// Joins a thread within a limit, and gives its report or fails the test.
/// </summary>
/// <param name="thread">The thread.</param>
/// <param name="result">The cell its result is in.</param>
/// <returns>The report.</returns>
let private joined (thread: Thread, result: ThreadReport option ref) =
    match thread.Join(TimeSpan.FromMinutes 3.0), result.Value with
    | true, Some report -> report
    | _ -> failwith "a thread did not end within three minutes"

/// <summary>
/// Spins with a yield until a condition holds, giving up after thirty seconds so that a test that cannot go on fails and does not hang.
/// </summary>
/// <param name="condition">The condition.</param>
/// <returns>Whether the condition held.</returns>
let private awaited condition =
    let limit = TimeSpan.FromSeconds 30.0
    let clock = Stopwatch.StartNew()

    let rec spin () =
        match condition () with
        | true -> true
        | false ->
            match clock.Elapsed <= limit with
            | false -> false
            | true ->
                Thread.Yield() |> ignore
                spin ()

    spin ()

/// <summary>
/// Joins a phase's consumer and producer, prints what each moved, and fails the test when either faulted, when either did not move every frame, or when the ring is not empty at the end.
/// </summary>
/// <param name="length">The length of the ring.</param>
/// <param name="reader">The consumer's end.</param>
/// <param name="abort">Whether the other thread has given up.</param>
/// <param name="consumer">The consumer's thread and result cell.</param>
/// <param name="producer">The producer's thread and result cell.</param>
/// <returns>What the consumer and the producer reported, in that order.</returns>
let private settle length reader abort consumer producer =
    let heard = joined consumer

    match heard.Fault with
    | Some _ -> Volatile.Write(&abort.contents, true)
    | None -> ()

    let sent = joined producer
    Console.WriteLine $"length {length}: sent {sent.Moved} with {sent.Shortfalls} overruns, received {heard.Moved} with {heard.Shortfalls} underruns"
    same None heard.Fault
    same None sent.Fault
    same framesMoved heard.Moved
    same framesMoved sent.Moved
    same 0 (Ring.available reader)
    heard, sent

/// <summary>
/// Twelve million numbered frames through a ring between two real threads, each slowed by a seeded schedule, at three lengths of ring, one of them no power of two: none lost, none repeated, none out of order, each length run twice with the consumer started first so that it must wait on an empty ring and the producer started first so that it must wait on a full ring, both edges forced by a hand-off and the counts of shortfalls printed and asserted greater than zero.
/// </summary>
[<Fact>]
let ``twelve million numbered frames cross two threads in order at three lengths`` () =
    for length, seed in [ 64, 11; 1000, 22; 4096, 33 ] do
        let writer, reader = ringOf 1 length
        let abort = ref false
        let consumerSignal = ref false
        let producerSignal = ref false
        let consumer = startThread (fun () -> consume reader length consumerSignal (seed + 1))
        Assert.True(awaited (fun () -> Volatile.Read(&consumerSignal.contents)), $"length {length}: the consumer never found the ring empty")
        let producer = startThread (fun () -> produce writer abort producerSignal seed)
        let heard, _ = settle length reader abort consumer producer
        Assert.True(heard.Shortfalls > 0, $"length {length}: the consumer never found the ring empty")

        let writer, reader = ringOf 1 length
        let abort = ref false
        let consumerSignal = ref false
        let producerSignal = ref false
        let producer = startThread (fun () -> produce writer abort producerSignal seed)
        Assert.True(awaited (fun () -> Volatile.Read(&producerSignal.contents)), $"length {length}: the producer never found the ring full")
        let consumer = startThread (fun () -> consume reader length consumerSignal (seed + 1))
        let _, sent = settle length reader abort consumer producer
        Assert.True(sent.Shortfalls > 0, $"length {length}: the producer never found the ring full")

/// <summary>
/// More frames than a 32-bit count holds pass through a ring whose length is no power of two, in blocks that cross its end at every phase: nothing drifts after the indices have wrapped some millions of times.
/// </summary>
[<Fact>]
let ``a ring still gives back what it was given after more frames than a 32-bit count holds`` () =
    let writer, reader = ringOf 1 3001
    let block = Array.zeroCreate<float32> 1000
    let target = Array.zeroCreate<float32> 1000
    let blocks = (1L <<< 32) / 1000L + 5L

    for number in 0L .. blocks - 1L do
        block[0] <- numbered (uint32 number)
        block[999] <- numbered (uint32 (number * 3L))
        same 1000 (Ring.write writer (ReadOnlySpan<float32>(block, 0, 1000)))
        same 1000 (Ring.read reader (Span<float32>(target, 0, 1000)))

        if not (ReadOnlySpan<float32>(block, 0, 1000).SequenceEqual(ReadOnlySpan<float32>(target, 0, 1000))) then
            Assert.Fail $"block {number} came back changed"
