namespace Fonia.Device

open System
open System.Threading
open System.Threading.Tasks
open Fonia.Engine
open Fonia.Patch

/// <summary>
/// What the render thread is given besides the engine.
/// </summary>
[<NoEquality; NoComparison>]
type RenderSettings =
    {
        /// <summary>The largest block a turn renders; the buffers lent to the engine must hold it.</summary>
        Largest: int
        /// <summary>What the thread is told of the room the ring has, given the room it really has; the identity, but in a test that slows the thread.</summary>
        RoomSeen: int -> int
    }

module RenderThread =

    /// <summary>
    /// Waits a little: the one pause of the render thread, and of a player waiting for the thread to fill the ring.
    /// </summary>
    /// <returns>Unit.</returns>
    /// <remarks>
    /// The one place the thread waits, behind one function so that another means can replace it without touching the
    /// loop. It sleeps for one millisecond. The choices were a spin (burns a processor for nothing while the ring is
    /// full, which is most of the time), an event the reader sets (the device's callback would then signal a kernel
    /// object, which is a call that can block or allocate, forbidden to it by ADR-0004 rule 2), and a sleep (costs
    /// the device's callback nothing and the thread one wake-up for each millisecond of a full ring). The ring is
    /// therefore sized to hold well over a few milliseconds of sound. The real granularity of the sleep differs by
    /// platform (a coarse timer can make it fifteen milliseconds on some), which is NOT verified here: no timing is
    /// taken, and a ring that is shorter than the wake-up gap would starve the device however the engine behaves.
    /// </remarks>
    let pause () = Thread.Sleep 1

    /// <summary>
    /// The turns of the loop, until the stop is set.
    /// </summary>
    /// <param name="rendered">The cell the thread writes the engine's clock to after each turn, before the frames go to the ring.</param>
    /// <param name="settings">The settings.</param>
    /// <param name="lent">The buffers lent to the engine.</param>
    /// <param name="writer">The ring's writer end.</param>
    /// <param name="inbox">Where events and admissions of definitions are left for the thread, in the order they were posted.</param>
    /// <param name="outbox">Where the thread leaves the journal of each turn that recorded something.</param>
    /// <param name="stopped">Says whether the thread is to finish.</param>
    /// <param name="block">The block the engine writes to.</param>
    /// <param name="urgency">The platform's means to run the thread ahead of others.</param>
    /// <param name="hurry">Where the thread stands with them.</param>
    /// <param name="engine">The engine before the turn.</param>
    /// <returns>The engine at the end, or the fault that ended the loop.</returns>
    [<TailCall>]
    let rec private turns rendered settings lent writer inbox outbox stopped block urgency hurry engine =
        match stopped () with
        | true ->
            Urgency.leave urgency hurry
            Ok engine
        | false ->
            let struct (entered, lentNow, entries) = RenderLoop.arrive (Mailbox.takeAll inbox) engine lent

            match RenderLoop.turn lentNow settings.Largest block (settings.RoomSeen(Ring.free writer)) [] entered with
            | Error fault ->
                Urgency.leave urgency hurry
                Error fault
            | Ok made ->
                FrameCell.write rendered (int64 (Engine.clock made.Next))
                Ring.write writer (Span<float32>.op_Implicit (block.Span.Slice(0, made.Written))) |> ignore

                let recorded = RenderLoop.recording entries made.Recorded

                match recorded.Entries with
                | [] -> ()
                | _ -> Mailbox.post recorded outbox |> ignore

                match made.Written with
                | 0 -> pause ()
                | _ -> ()

                turns rendered settings lentNow writer inbox outbox stopped block urgency (Urgency.turned urgency (made.Written = 0) hurry) made.Next

    /// <summary>
    /// Starts the render thread.
    /// </summary>
    /// <param name="urgency">The platform's means to run the thread ahead of others, taken at its start and given back at its end or while it cannot rest.</param>
    /// <param name="rendered">The cell the thread writes the engine's clock to after each turn, before the frames go to the ring.</param>
    /// <param name="settings">The settings.</param>
    /// <param name="lent">The buffers lent to the engine.</param>
    /// <param name="writer">The ring's writer end, used from the thread only.</param>
    /// <param name="inbox">Where events and admissions of definitions are left for the thread, in the order they were posted.</param>
    /// <param name="outbox">Where the thread leaves the journal of each turn that recorded something.</param>
    /// <param name="stopped">Says whether the thread is to finish; asked at the start of every turn.</param>
    /// <param name="engine">The engine at the start.</param>
    /// <returns>A task that ends with the engine or the fault that stopped the thread; its thread is its own and ends with it.</returns>
    /// <remarks>
    /// A turn takes what arrived, renders what the ring has room for up to the largest block, writes it to the ring,
    /// leaves the journal if it holds an entry, and waits when it wrote nothing. Beyond what Advance.advance
    /// allocates a turn allocates the cell of its result (40 bytes), the cons cell of a journal it posts, and the
    /// list a take of arrived events makes; none when nothing arrived and nothing was recorded. Events are never
    /// lost at a stop: the caller shuts the inbox and enters what was left into the engine this task returns.
    /// </remarks>
    let startUrgently urgency rendered settings lent writer inbox outbox stopped engine =
        let work =
            new Task<Result<Engine, AdvanceFault>>(
                Func<Result<Engine, AdvanceFault>>(fun () ->
                    turns rendered settings lent writer inbox outbox stopped (Memory<float32>(Array.zeroCreate<float32> (max 1 settings.Largest))) urgency (Urgency.enter urgency) engine),
                TaskCreationOptions.LongRunning
            )

        work.Start()
        work

    /// <summary>
    /// The turns of the loop that publishes to the block queue, until the stop is set.
    /// </summary>
    /// <param name="rendered">The cell the thread writes the engine's clock to after each turn.</param>
    /// <param name="settings">The settings.</param>
    /// <param name="lent">The buffers lent to the engine.</param>
    /// <param name="bedStore">The store a mixed-only engine's output is published through.</param>
    /// <param name="writer">The queue's writer end.</param>
    /// <param name="inbox">Where events and admissions of definitions are left for the thread, in the order they were posted.</param>
    /// <param name="outbox">Where the thread leaves the journal of each turn that recorded something.</param>
    /// <param name="stopped">Says whether the thread is to finish.</param>
    /// <param name="block">The block the engine writes its one-channel output to.</param>
    /// <param name="urgency">The platform's means to run the thread ahead of others.</param>
    /// <param name="hurry">Where the thread stands with them.</param>
    /// <param name="engine">The engine before the turn.</param>
    /// <returns>The engine at the end, or the fault that ended the loop.</returns>
    [<TailCall>]
    let rec private queuedTurns rendered settings lent bedStore writer inbox outbox stopped block urgency hurry engine =
        match stopped () with
        | true ->
            Urgency.leave urgency hurry
            Ok engine
        | false ->
            let struct (entered, lentNow, entries) = RenderLoop.arrive (Mailbox.takeAll inbox) engine lent

            match RenderLoop.turnQueued lentNow bedStore settings.Largest block writer [] entered with
            | Error fault ->
                Urgency.leave urgency hurry
                Error fault
            | Ok made ->
                FrameCell.write rendered (int64 (Engine.clock made.Next))

                let recorded = RenderLoop.recording entries made.Recorded

                match recorded.Entries with
                | [] -> ()
                | _ -> Mailbox.post recorded outbox |> ignore

                match made.Published with
                | 0 -> pause ()
                | _ -> ()

                queuedTurns rendered settings lentNow bedStore writer inbox outbox stopped block urgency (Urgency.turned urgency (made.Published = 0) hurry) made.Next

    /// <summary>
    /// Starts the render thread that publishes to the block queue.
    /// </summary>
    /// <param name="urgency">The platform's means to run the thread ahead of others, taken at its start and given back at its end or while it cannot rest.</param>
    /// <param name="rendered">The cell the thread writes the engine's clock to after each turn.</param>
    /// <param name="settings">The settings; the room the ring has is not used.</param>
    /// <param name="lent">The buffers lent to the engine.</param>
    /// <param name="bedStore">The store a mixed-only engine's output is published through, of the queue's slots and a capacity of at least the largest block.</param>
    /// <param name="writer">The queue's writer end, used from the thread only.</param>
    /// <param name="inbox">Where events and admissions of definitions are left for the thread, in the order they were posted.</param>
    /// <param name="outbox">Where the thread leaves the journal of each turn that recorded something.</param>
    /// <param name="stopped">Says whether the thread is to finish; asked at the start of every turn.</param>
    /// <param name="engine">The engine at the start.</param>
    /// <returns>A task that ends with the engine or the fault that stopped the thread; its thread is its own and ends with it.</returns>
    /// <remarks>A turn takes what arrived, renders what the queue has free blocks for up to the largest block, publishes the blocks, leaves the journal if it holds an entry, and waits when it published nothing (a full queue).</remarks>
    let startQueuedUrgently urgency rendered settings lent bedStore writer inbox outbox stopped engine =
        let work =
            new Task<Result<Engine, QueuedFault>>(
                Func<Result<Engine, QueuedFault>>(fun () ->
                    queuedTurns rendered settings lent bedStore writer inbox outbox stopped (Memory<float32>(Array.zeroCreate<float32> (max 1 settings.Largest))) urgency (Urgency.enter urgency) engine),
                TaskCreationOptions.LongRunning
            )

        work.Start()
        work

    /// <summary>
    /// Starts the render thread without anyone reading where it has got to.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="lent">The buffers lent to the engine.</param>
    /// <param name="writer">The ring's writer end, used from the thread only.</param>
    /// <param name="inbox">Where events and admissions of definitions are left for the thread, in the order they were posted.</param>
    /// <param name="outbox">Where the thread leaves the journal of each turn that recorded something.</param>
    /// <param name="stopped">Says whether the thread is to finish.</param>
    /// <param name="engine">The engine at the start.</param>
    /// <returns>The thread's task, as startUrgently gives it; the thread runs in its ordinary place.</returns>
    let start settings lent writer inbox outbox stopped engine =
        startUrgently Urgency.none (FrameCell.make 0L) settings lent writer inbox outbox stopped engine
