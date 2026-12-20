module Fonia.Device.Tests.QueuedLoopTests

open System
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.BlockQueueSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.PublishedSupport

/// <summary>
/// What a run of the queued loop gave: the blocks the reader took, the one-channel outputs of the turns, the journal entries and how many turns rendered nothing because the queue was full.
/// </summary>
type QueuedRun =
    {
        /// <summary>The blocks taken from the queue in the order they were published.</summary>
        RunBlocks: Published list
        /// <summary>The engine's one-channel output of every turn, joined.</summary>
        RunHeard: float32[]
        /// <summary>The journal entries of every turn, in order.</summary>
        RunEntries: Entry<DefinitionKey, Reason> list
        /// <summary>The turns that rendered nothing because the queue had no free block.</summary>
        RunFullTurns: int
        /// <summary>The engine at the end.</summary>
        RunEnded: Engine
    }

/// <summary>
/// Runs the queued loop over a stored placed score until the engine has rendered all of it, the reader taking every available block after each turn that is a multiple of a number, and checks at each full turn that nothing moved.
/// </summary>
/// <param name="name">The score.</param>
/// <param name="queueBlocks">The blocks the queue holds.</param>
/// <param name="largest">The largest block of a turn, which is also the capacity of every store.</param>
/// <param name="readEvery">The reader takes what is available after every turn whose number is a multiple of this; at least one.</param>
/// <returns>The run.</returns>
let private queuedRun name queueBlocks largest readEvery =
    let script = read keyOfLabel name
    let engine = Engine.enter (delivered script) (engineForScript script)
    let total = totalOf script
    let lent = lentWith largest 8 engine
    let writer, reader = queueOf queueBlocks (VoiceTable.slotCount (Engine.table engine)) largest
    let bedStore = storeOf (VoiceTable.slotCount (Engine.table engine)) largest
    let block = Memory<float32>(Array.zeroCreate<float32> largest)
    let heard = Array.zeroCreate<float32> total

    let drain taken =
        let rec go taken =
            match BlockQueue.front reader with
            | ValueNone -> taken
            | ValueSome store ->
                let held = publishedOf store
                BlockQueue.release reader
                go (held :: taken)

        go taken

    let rec turns number rendered taken entries fullTurns engine =
        match rendered >= total with
        | true -> { RunBlocks = List.rev (drain taken); RunHeard = heard; RunEntries = List.concat (List.rev entries); RunFullTurns = fullTurns; RunEnded = engine }
        | false ->
            match RenderLoop.turnQueued lent bedStore (min largest (total - rendered)) block writer [] engine with
            | Error fault -> failwith $"a turn was refused: %A{fault}"
            | Ok made ->
                block.Span.Slice(0, made.Written).CopyTo(Span<float32>(heard, rendered, made.Written))
                let full = made.Written = 0 && BlockQueue.free writer = 0

                match full with
                | true ->
                    same (Engine.clock engine) (Engine.clock made.Next)
                    same 0 made.Published
                | false -> ()

                let afterTurn = if number % readEvery = 0 || full then drain taken else taken
                turns (number + 1) (rendered + made.Written) afterTurn (made.Recorded.Entries :: entries) (if full then fullTurns + 1 else fullTurns) made.Next

    turns 1 0 [] [] 0 engine

/// <summary>
/// Through the queue, in turns of any largest block and a reader that is slow or fast, a stored placed score gives the stored bed, journal and per-frame voices bit for bit: the engine is always the state after exactly the blocks that were queued, and nothing is dropped or repeated.
/// </summary>
/// <param name="name">The score.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
[<InlineData("placed-onechannel")>]
let ``a placed score through the queue gives the stored bed, journal and voices at any queue length and reader`` name =
    for queueBlocks, largest, readEvery in [ 1, 4096, 1; 1, 64, 3; 2, 100, 5; 3, 1, 1000000; 8, 4096, 2; 64, 513, 7 ] do
        let run = queuedRun name queueBlocks largest readEvery
        same (storedBytesOf $"score-{name}" ".samples") (sampleBytesOf run.RunHeard)
        same (storedBytesOf $"score-{name}" ".samples") (sampleBytesOf (run.RunBlocks |> List.toArray |> Array.collect _.PublishedBed))

        match (storedBytesOf $"score-{name}" ".blocks").Length with
        | 0 -> same true (run.RunBlocks |> List.forall (fun block -> List.isEmpty block.PublishedVoices))
        | _ -> same (storedBytesOf $"score-{name}" ".blocks") (tableOf run.RunBlocks)

        same (storedJournalOf name |> List.map byName) (linesOf { Entries = run.RunEntries })

/// <summary>
/// A queue of one block that is read rarely is full for most turns: those turns render nothing, publish nothing and leave the engine's clock where it was.
/// </summary>
[<Fact>]
let ``a full queue gives turns that render nothing and change nothing`` () =
    let run = queuedRun "placed-chord" 1 4096 4
    same true (run.RunFullTurns > 0)

/// <summary>
/// An engine that delivers only the mix publishes its output as the bed of blocks with no voices, in order, and drops nothing at any queue length.
/// </summary>
[<Fact>]
let ``a mixed-only engine publishes its output as the bed of blocks with no voices`` () =
    let _, engine, lent, total = storedScore "chord"
    let slots = VoiceTable.slotCount (Engine.table engine)
    let writer, reader = queueOf 2 slots 4096
    let bedStore = storeOf slots 4096
    let block = Memory<float32>(Array.zeroCreate<float32> 4096)
    let heard = ResizeArray<float32>()
    let firsts = ResizeArray<int64>()

    let rec turns engine =
        match heard.Count >= total with
        | true -> ()
        | false ->
            match RenderLoop.turnQueued lent bedStore 1000 block writer [] engine with
            | Error fault -> failwith $"a turn was refused: %A{fault}"
            | Ok made ->
                let rec take () =
                    match BlockQueue.front reader with
                    | ValueNone -> ()
                    | ValueSome store ->
                        same true ([ 0 .. DryStore.slotCount store - 1 ] |> List.forall (fun slot -> DryStore.phase slot store = Unvoiced))
                        firsts.Add(DryStore.first store)
                        heard.AddRange((DryStore.bed store).ToArray())
                        BlockQueue.release reader
                        take ()

                take ()
                turns made.Next

    turns engine
    let offline = Array.zeroCreate<float32> total
    let _, _ = calledOnce lent offline 0 total engine
    same (sampleBytesOf offline) (sampleBytesOf (heard.ToArray() |> Array.take total))
    same 0L firsts[0]
