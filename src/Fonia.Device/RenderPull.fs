namespace Fonia.Device

open System
open Fonia.Engine
open Fonia.Patch

/// <summary>
/// Who renders the blocks of a player of placed sound: a thread of the player's own, ahead of the device, or the device's own pull, where a program has one thread only.
/// </summary>
type RenderedBy =
    | OwnThread
    | DevicePull

/// <summary>
/// An engine that renders into a block queue when it is asked, on the caller's thread.
/// </summary>
[<NoEquality; NoComparison>]
type RenderPull =
    {
        /// <summary>Takes what arrived and renders one turn into the queue; true when blocks were published, false when the queue is full or the engine has ended.</summary>
        Turn: unit -> bool
        /// <summary>The engine after the last turn, or the fault that ended it.</summary>
        Reached: unit -> Result<Engine, QueuedFault>
    }

/// <summary>
/// Where the engine and its buffers are between two turns.
/// </summary>
[<NoEquality; NoComparison>]
type private Standing =
    | Rendering of engine: Engine * lent: Lent
    | Ended of fault: QueuedFault

module RenderPull =

    /// <summary>
    /// Makes an engine that renders on pull.
    /// </summary>
    /// <param name="rendered">The cell the engine's clock is written to after each turn.</param>
    /// <param name="largest">The largest block a turn renders.</param>
    /// <param name="lent">The buffers lent to the engine.</param>
    /// <param name="bedStore">The store a mixed-only engine's output is published through.</param>
    /// <param name="writer">The queue's writer end.</param>
    /// <param name="inbox">Where events and admissions of definitions are left, in the order they were posted.</param>
    /// <param name="outbox">Where the journal of each turn that recorded something is left.</param>
    /// <param name="engine">The engine at the start.</param>
    /// <returns>The pull.</returns>
    /// <remarks>A turn is the turn of the render thread, RenderLoop.arrive and RenderLoop.turnQueued, so the samples are the same; only who calls it differs. The cell of the engine is changed by the turns, which run one at a time on the thread of the device's pull.</remarks>
    let make rendered largest lent bedStore writer inbox outbox engine =
        let block = Memory<float32>(Array.zeroCreate<float32> (max 1 largest))
        let standing = ref (Rendering(engine, lent))

        { Turn =
            fun () ->
                match standing.Value with
                | Ended _ -> false
                | Rendering(current, buffers) ->
                    let struct (entered, lentNow, entries) = RenderLoop.arrive (Mailbox.takeAll inbox) current buffers

                    match RenderLoop.turnQueued lentNow bedStore largest block writer [] entered with
                    | Error fault ->
                        standing.Value <- Ended fault
                        false
                    | Ok made ->
                        FrameCell.write rendered (int64 (Engine.clock made.Next))

                        match (RenderLoop.recording entries made.Recorded).Entries with
                        | [] -> ()
                        | recorded -> Mailbox.post { Entries = recorded } outbox |> ignore

                        standing.Value <- Rendering(made.Next, lentNow)
                        made.Published > 0
          Reached =
            fun () ->
                match standing.Value with
                | Rendering(current, _) -> Ok current
                | Ended fault -> Error fault }

    /// <summary>
    /// Turns until the frames wanted are ready or a turn makes none.
    /// </summary>
    /// <param name="turn">One turn.</param>
    /// <param name="ready">The frames made and not yet taken.</param>
    /// <param name="wanted">The frames wanted.</param>
    /// <returns>The frames ready, no more than wanted.</returns>
    [<TailCall>]
    let rec private readied turn ready wanted =
        match ready () >= wanted with
        | true -> wanted
        | false ->
            match turn () with
            | true -> readied turn ready wanted
            | false -> max 0 (min wanted (ready ()))

    /// <summary>
    /// Fills a block portion by portion, rendering before each what it needs.
    /// </summary>
    /// <param name="turn">One turn.</param>
    /// <param name="ready">The frames made and not yet taken.</param>
    /// <param name="portion">The most frames of a portion.</param>
    /// <param name="channels">The samples of a frame.</param>
    /// <param name="behind">The source over the queue.</param>
    /// <param name="target">The block lent.</param>
    /// <param name="given">The frames filled so far.</param>
    /// <returns>The frames filled.</returns>
    [<TailCall>]
    let rec private portions turn ready portion channels (behind: IFrameSource) (target: Span<float32>) given =
        match readied turn ready (min portion (target.Length / channels - given)) with
        | 0 -> given
        | frames ->
            match behind.Fill(target.Slice(given * channels, frames * channels)) with
            | 0 -> given
            | got -> portions turn ready portion channels behind target (given + got)

    /// <summary>
    /// A source that renders what it is asked for before it gives it.
    /// </summary>
    /// <param name="turn">One turn.</param>
    /// <param name="ready">The frames made and not yet taken.</param>
    /// <param name="portion">The most frames rendered at a time.</param>
    /// <param name="channels">The samples of a frame.</param>
    /// <param name="behind">The source over the queue.</param>
    /// <returns>The source.</returns>
    let source turn ready portion channels behind =
        { new IFrameSource with
            /// <summary>Renders and gives the frames of a block.</summary>
            /// <param name="target">The block lent.</param>
            /// <returns>The frames given.</returns>
            member _.Fill target = portions turn ready portion channels behind target 0 }
