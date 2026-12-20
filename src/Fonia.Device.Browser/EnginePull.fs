namespace Fonia.Device.Browser

open System
open Fonia.Device
open Fonia.Engine
open Fonia.Patch

/// <summary>
/// An engine that renders when it is asked for frames: the source of a device that has no render thread.
/// </summary>
[<NoEquality; NoComparison>]
type EnginePull =
    {
        /// What the device pulls frames from: each call takes the events that arrived and renders one turn of the render loop.
        Source: IFrameSource
        /// Leaves scheduled events for the next turn, oldest first; false once shut.
        Send: Scheduled<DefinitionKey> list -> bool
        /// Takes the journal of everything recorded since the last take.
        TakeJournal: unit -> Journal<DefinitionKey, Reason>
        /// The engine after the last turn, or the fault that ended it.
        Current: unit -> Result<Engine, AdvanceFault>
    }

/// <summary>
/// Where the engine is between two pulls.
/// </summary>
type private Standing =
    | Rendering of engine: Engine
    | Ended of fault: AdvanceFault

module EnginePull =

    /// <summary>
    /// Makes an engine that renders on pull.
    /// </summary>
    /// <param name="lent">The buffers lent to the engine; their capacity must be at least the largest block.</param>
    /// <param name="largest">The largest block a pull renders, at least one.</param>
    /// <param name="engine">The engine at the start.</param>
    /// <returns>The pull.</returns>
    /// <remarks>
    /// A pull is one turn of RenderLoop.turn, the very function the render thread calls, with the room the device asked for: it renders at most the largest block and says how many frames it wrote, so a request for more is served by the device asking again. The turn writes to one block made here, and the frames are copied to the span the device lent. The cell that holds the engine is changed by the pulls, which run one at a time on the page's one thread; a fault ends the stream, every later pull gives no frames, and the fault is read by Current.
    /// </remarks>
    let make lent largest engine =
        let block = Memory<float32>(Array.zeroCreate (max 1 largest))
        let inbox = Mailbox.make ()
        let outbox = Mailbox.make ()
        let standing = ref (Rendering engine)

        { Source =
            { new IFrameSource with
                /// <summary>Renders one turn into the lent span.</summary>
                /// <param name="target">The span lent for this call.</param>
                /// <returns>The frames written.</returns>
                member _.Fill target =
                    match standing.Value with
                    | Ended _ -> 0
                    | Rendering current ->
                        let arrived = Mailbox.takeAll inbox |> List.concat

                        match RenderLoop.turn lent largest block (target.Length / Engine.channels current) arrived current with
                        | Error fault ->
                            standing.Value <- Ended fault
                            0
                        | Ok made ->
                            block.Span.Slice(0, made.Written).CopyTo(target)

                            match made.Recorded.Entries with
                            | [] -> ()
                            | _ -> Mailbox.post made.Recorded outbox |> ignore

                            standing.Value <- Rendering made.Next
                            made.Written / Engine.channels current }
          Send = fun events -> Mailbox.post events inbox
          TakeJournal = fun () -> { Entries = Mailbox.takeAll outbox |> List.collect _.Entries }
          Current =
            fun () ->
                match standing.Value with
                | Rendering current -> Ok current
                | Ended fault -> Error fault }
