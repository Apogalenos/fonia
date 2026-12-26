namespace Fonia.Device

open System
open Fonia.Engine
open Fonia.Patch

/// <summary>
/// What one turn of the render loop made: the engine after it, how many frames it wrote to the lent block, and what it recorded.
/// </summary>
[<Struct; NoEquality; NoComparison>]
type Turn =
    {
        /// <summary>The engine after the turn.</summary>
        Next: Engine
        /// <summary>The frames written from the start of the lent block, none more than the free space the turn was given.</summary>
        Written: int
        /// <summary>What the turn applied, refused and stole, in order; empty when it recorded nothing.</summary>
        Recorded: Journal<DefinitionKey, Reason>
        /// <summary>The blocks the turn copied into the block queue; zero for a turn that wrote to a ring.</summary>
        Published: int
    }

/// <summary>
/// What crosses to the render thread through the mailbox: events, or new definitions admitted to the engine, in the order they were posted.
/// </summary>
[<NoEquality; NoComparison>]
type Arrival =
    | Events of events: Scheduled<DefinitionKey> list
    | Admit of admission: Admission

/// <summary>
/// Why a turn that publishes to the block queue stopped.
/// </summary>
type QueuedFault =
    | Advanced of fault: AdvanceFault
    | QueueRefusedBlock of published: int * wanted: int
    | BedRefused of fault: Fonia.Place.StoreFault

module RenderLoop =

    /// <summary>
    /// The key an admission fault names.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <returns>The key.</returns>
    let private faultKey fault =
        match fault with
        | HeldAlready key -> key
        | AdmitRateDiffers key -> key

    /// <summary>
    /// Takes what arrived in the order it was posted, over any state: the events that follow one another are entered together, as one batch, and an admission is applied where it stands among them.
    /// </summary>
    /// <param name="enter">Enters a batch of events into the state.</param>
    /// <param name="admit">Applies an admission to the state, or says why it is refused, in which case nothing is taken.</param>
    /// <param name="batches">The batches of events since the last admission, the latest first.</param>
    /// <param name="entries">The entries made so far, the latest first.</param>
    /// <param name="state">The state.</param>
    /// <param name="arrivals">What arrived and is still to take, oldest first.</param>
    /// <returns>The state at the end and the entries, oldest first.</returns>
    [<TailCall>]
    let rec private taken enter admit batches entries state arrivals =
        let flushed () =
            match batches with
            | [] -> state
            | _ -> enter (batches |> List.rev |> List.concat) state

        match arrivals with
        | [] -> struct (flushed (), List.rev entries)
        | Events more :: rest -> taken enter admit (more :: batches) entries state rest
        | Admit admission :: rest ->
            let before = flushed ()

            match admit admission before with
            | Ok after -> taken enter admit [] (Entry.Admitted(Admission.keys admission) :: entries) after rest
            | Error fault ->
                taken enter admit [] (Entry.AdmissionRefused(faultKey fault) :: entries) before rest

    /// <summary>
    /// Takes what arrived into the engine and the buffers, in the order it was posted.
    /// </summary>
    /// <param name="arrivals">What arrived since the last turn, oldest first.</param>
    /// <param name="engine">The engine before the turn.</param>
    /// <param name="lent">The buffers before the turn.</param>
    /// <returns>The engine with the events pending and the definitions admitted, the buffers with their lanes, and an entry for each admission, made or refused (none when nothing arrived, which allocates nothing).</returns>
    let arrive arrivals engine lent =
        match arrivals with
        | [] -> struct (engine, lent, [])
        | _ ->
            let struct (struct (entered, lentNow), entries) =
                taken
                    (fun events (struct (held, buffers)) -> struct (Engine.enter events held, buffers))
                    (fun admission (struct (held, buffers)) -> Admission.apply admission held buffers)
                    []
                    []
                    (struct (engine, lent))
                    arrivals

            struct (entered, lentNow, entries)

    /// <summary>
    /// Takes what was left in a mailbox when its player stopped into the engine the render thread ended with.
    /// </summary>
    /// <param name="arrivals">What was left, oldest first.</param>
    /// <param name="engine">The engine the thread ended with.</param>
    /// <returns>The engine with the events pending and the definitions admitted, and an entry for each admission, made or refused.</returns>
    let settle arrivals engine =
        match arrivals with
        | [] -> struct (engine, [])
        | _ -> taken Engine.enter Admission.applyToEngine [] [] engine arrivals

    /// <summary>
    /// A turn's journal with the entries of the admissions taken before it.
    /// </summary>
    /// <param name="entries">The entries of the admissions, oldest first.</param>
    /// <param name="journal">The journal the turn recorded.</param>
    /// <returns>The entries and then the journal; the journal itself when there is no entry.</returns>
    let recording entries journal =
        match entries with
        | [] -> journal
        | _ -> { Entries = entries @ journal.Entries }

    /// <summary>
    /// One turn of the render loop, as a pure function of the engine, the lent buffers, the room and the events that arrived.
    /// </summary>
    /// <param name="lent">The buffers lent to the engine; their capacity must be at least the largest block.</param>
    /// <param name="largest">The largest block a turn renders, at least one.</param>
    /// <param name="block">The block the frames are written to, at least as long as the largest block.</param>
    /// <param name="free">The frames the ring has room for; a figure below one gives a turn that renders nothing.</param>
    /// <param name="arrived">The events that arrived since the last turn, oldest first.</param>
    /// <param name="engine">The engine before the turn.</param>
    /// <returns>The turn, or the engine's fault.</returns>
    /// <remarks>
    /// The arrived events are entered first, so they are kept even when no frame is rendered. The block is the room
    /// cut to the largest block, so a turn never writes more than the ring can take and a long stretch of room is
    /// rendered in several turns, which gives the same samples as one call (the cut invariance of Advance.advance); an engine that delivers voices
    /// lends a few stores, so the turn is cut where the next range of the call would have none (Advance.framesWithin) and the rest is rendered by the next turn.
    /// An event that is late takes the first sample not yet rendered, which is the engine's clock at this turn, and its
    /// journal entry holds both samples. The turn adds to Advance.advance only the result it returns and, for an engine that delivers voices, the pass of Advance.framesWithin (an engine that delivers only the mix adds nothing).
    /// </remarks>
    let turn lent largest block free arrived engine =
        let entered =
            match arrived with
            | [] -> engine
            | _ -> Engine.enter arrived engine

        let room = max 0 (min free largest)

        match Advance.framesWithin lent entered room with
        | Error fault -> Error fault
        | Ok count ->
            match Advance.advance lent count block entered with
            | Error fault -> Error fault
            | Ok(next, journal) ->
                Ok
                    { Next = next
                      Written = count
                      Recorded = journal
                      Published = 0 }

    /// <summary>
    /// Publishes the stores a call filled, in order, to the block queue.
    /// </summary>
    /// <param name="writer">The queue's writer end.</param>
    /// <param name="lent">The buffers whose stores the call filled.</param>
    /// <param name="index">The number of the store to publish next.</param>
    /// <returns>The number of blocks published, or the fault when the queue refused one.</returns>
    /// <remarks>The caller bounded the call by the queue's free blocks before it ran, so a refusal means a defect, not a full queue; it is a typed fault and the blocks already copied stay in the queue. The stores with frames are the first ones, so the walk ends at the first without.</remarks>
    [<TailCall>]
    let rec private publishedStores writer lent index =
        match Lent.storeAt index lent with
        | ValueNone -> Ok index
        | ValueSome store ->
            match Fonia.Place.DryStore.frames store with
            | 0 -> Ok index
            | _ ->
                match BlockQueue.tryPublish writer store with
                | true -> publishedStores writer lent (index + 1)
                | false -> Error(QueueRefusedBlock(index, index + 1))

    /// <summary>
    /// One turn of the render loop that crosses to the device through the block queue, as a function of the engine, the lent buffers, the queue's room and the events that arrived.
    /// </summary>
    /// <param name="lent">The buffers lent to the engine: for an engine that delivers voices, as many stores as the most ranges one turn may have.</param>
    /// <param name="bedStore">The store an engine that delivers only the mix publishes its output through, as the bed of a block with no voices; its slots and capacity those of the queue's blocks (a copy between stores of another size is refused) and its capacity at least the largest block. Not used for an engine that delivers voices.</param>
    /// <param name="largest">The largest block a turn renders, at least one.</param>
    /// <param name="block">The block the engine writes its one-channel output to, at least as long as the largest block.</param>
    /// <param name="writer">The block queue's writer end.</param>
    /// <param name="arrived">The events that arrived since the last turn, oldest first.</param>
    /// <param name="engine">The engine before the turn.</param>
    /// <returns>The turn, with the number of blocks copied into the queue, or why it stopped.</returns>
    /// <remarks>
    /// The arrived events are entered first, so they are kept even when nothing is rendered. The call is bounded by the queue's free blocks: the stores lent are limited to that number (Lent.limited) and Advance.framesWithin cuts the call where the next range would have no store, so every range the call fills has a free block to be copied into and nothing is ever dropped. A queue with no free block gives a turn that renders nothing and plans nothing, for a thread that waits asks a thousand times a second: the engine returned is the one with the events entered and its clock where it was, so the engine is always the state after exactly the blocks that were queued. An engine that delivers only the mix has no ranges: the turn renders up to the largest block and publishes one block whose bed is that output and whose slots are all unvoiced (rule S39: the bed of a layout), or none when the queue is full. A turn allocates what Advance.advance allocates, the limited buffers' record and array of stores, and the result.
    /// </remarks>
    let turnQueued lent bedStore largest block writer arrived engine =
        let entered =
            match arrived with
            | [] -> engine
            | _ -> Engine.enter arrived engine

        let free = BlockQueue.free writer

        match Engine.delivery entered with
        | WithVoices ->
            let limited = Lent.limited free lent
            let room = match free with | 0 -> 0 | _ -> max 0 (min largest (Lent.callCapacity lent))

            match Advance.framesWithin limited entered room with
            | Error fault -> Error(Advanced fault)
            | Ok count ->
                match Advance.advance limited count block entered with
                | Error fault -> Error(Advanced fault)
                | Ok(next, journal) ->
                    match publishedStores writer limited 0 with
                    | Error fault -> Error fault
                    | Ok published ->
                        Ok
                            { Next = next
                              Written = count
                              Recorded = journal
                              Published = published }
        | MixedOnly ->
            let count = match free with | 0 -> 0 | _ -> max 0 (min largest (Lent.callCapacity lent))

            match Advance.advance lent count block entered with
            | Error fault -> Error(Advanced fault)
            | Ok(next, journal) ->
                match count with
                | 0 ->
                    Ok
                        { Next = next
                          Written = 0
                          Recorded = journal
                          Published = 0 }
                | _ ->
                    match Fonia.Place.DryStore.start (int64 (Engine.clock entered)) count bedStore with
                    | Error fault -> Error(BedRefused fault)
                    | Ok() ->
                        block.Span.Slice(0, count).CopyTo(Fonia.Place.DryStore.bedToWrite bedStore)

                        match BlockQueue.tryPublish writer bedStore with
                        | true ->
                            Ok
                                { Next = next
                                  Written = count
                                  Recorded = journal
                                  Published = 1 }
                        | false -> Error(QueueRefusedBlock(0, 1))
