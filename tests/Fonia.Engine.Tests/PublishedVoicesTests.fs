module Fonia.Engine.Tests.PublishedVoicesTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Engine
open Fonia.Place
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.PublishedSupport

/// <summary>
/// The cut samples of a whole call of a stored placed score, by hand from the specification (5.8 to 5.10): the effective sample of every event strictly inside the call, refused ones included, and every removal sample.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The samples in increasing order.</returns>
let handCuts name =
    match name with
    | "placed-chord" -> [ 1000; 2000; 5000; 6500; 7000; 7400; 8900; 9400 ]
    | "placed-glide" ->
        [ 2000; 5003; 6000; 6500; 6600; 6700; 7000; 14000; 15000; 15200; 16000; 16500; 17000; 18400; 18900; 19400 ]
    | "placed-steals" ->
        [ 1000; 2000; 3000; 4000; 5000; 5400; 6000; 6200; 6480; 7000; 7480; 9000; 10000; 10500; 11400; 12400; 12900 ]
    | other -> failwith $"a score the test has no cuts for: {other}"

/// <summary>
/// What a placed instance is published as, by hand from the specification: its slot, its generation, its begin and the frame after its last.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>One row for each placed instance: slot, generation, begin, end.</returns>
let handVoices name =
    match name with
    | "placed-chord" -> [ 0, 0, 0L, 7400L; 1, 1, 0L, 7400L; 2, 2, 1000L, 8900L ]
    | "placed-glide" -> [ 0, 0, 0L, 18400L; 2, 2, 6500L, 21000L; 3, 3, 6600L, 21000L; 4, 4, 15000L, 18900L ]
    | "placed-steals" -> [ 0, 0, 0L, 6480L; 2, 2, 2000L, 7480L; 3, 3, 4000L, 11400L; 1, 4, 6000L, 12400L ]
    | other -> failwith $"a score the test has no voices for: {other}"

/// <summary>
/// The lengths of calls that cut a total, drawn from a seed.
/// </summary>
/// <param name="seed">The seed.</param>
/// <param name="total">The samples to cut.</param>
/// <returns>The lengths, at least one sample each, adding up to the total.</returns>
let randomCut seed total =
    let random = Random seed
    let rec cut left =
        match left with
        | 0 -> []
        | _ ->
            let length = min left (1 + random.Next(0, 3000))
            length :: cut (left - length)
    cut total

/// <summary>
/// The cuts of the calls every test of a stored score is run at: fixed ones, one-sample calls inside, and drawn ones.
/// </summary>
/// <param name="total">The samples of the score.</param>
/// <returns>The lists of call lengths.</returns>
let cutsOf total =
    [ [ total ]
      [ 1; total - 1 ]
      [ total / 3; 0; total - total / 3 ]
      [ 63; 64; 65; total - 192 ]
      [ 999; 1; 1; 1; total - 1002 ]
      List.replicate (total / 4096) 4096 @ [ total % 4096 ]
      List.replicate 300 1 @ [ total - 300 ] ]
    @ [ for seed in 1 .. 12 -> randomCut seed total ]

/// <summary>
/// The engine's journal, bed and published voices, flattened to the per-frame table, equal the stored files bit for bit at every cut of the calls.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
[<InlineData("placed-onechannel")>]
let ``a stored placed score gives its bed, its journal and its published voices bit for bit at any cut of the calls`` name =
    let script, engine, lent = scriptWith name 20
    let total = totalOf script
    let events = delivered script
    let storedBed = storedBytesOf $"score-{name}" ".samples"
    let storedBlocks = storedBytesOf $"score-{name}" ".blocks"
    same (storedHashOf $"score-{name}" ".sha256") (hexHashOf storedBed)
    same (storedHashOf $"score-{name}" ".blocks.sha256") (hexHashOf storedBlocks)

    let shown = play lent engine (deliveredFirst events [ total ])
    same (storedJournalOf name |> List.map byName) (shown.Recorded |> List.map (lineOf true >> byName))

    for lengths in cutsOf total do
        let played = playPublishing lent engine (deliveredFirst events lengths)
        same storedBed (sampleBytesOf played.Run.Heard)
        same (storedJournalOf name |> List.map byName) (played.Run.Recorded |> List.map (lineOf true >> byName))
        same storedBlocks (tableOf played.Blocks)
        same (factsOf shown.Ended) (factsOf played.Run.Ended)

/// <summary>
/// Replaying the journal of a placed score gives the same bed, journal and published voices at several cuts.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
[<InlineData("placed-onechannel")>]
let ``replaying the journal of a placed score gives its bed, its journal and its published voices`` name =
    let script, engine, lent = scriptWith name 20
    let total = totalOf script
    let first = playPublishing lent engine script.ScriptCommands
    let events = Journal.replay { Entries = first.Run.Recorded } |> Pending.toList

    for lengths in [ [ total ]; [ 4096; total - 4096 ]; [ 1; total - 1 ] ] do
        let again = playPublishing lent engine (deliveredFirst events lengths)
        same (storedBytesOf $"score-{name}" ".samples") (sampleBytesOf again.Run.Heard)
        same (storedBytesOf $"score-{name}" ".blocks") (tableOf again.Blocks)
        same (first.Run.Recorded |> List.map (lineOf false)) (again.Run.Recorded |> List.map (lineOf true))

/// <summary>
/// The blocks of a call are its ranges: they begin at the call's first sample and at every hand-derived cut strictly inside it, follow one another with no gap, and the stores beyond them hold no frames.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
let ``the blocks of a call begin at its first sample and at every cut inside it and nowhere else`` name =
    let script, engine, lent = scriptWith name 20
    let total = totalOf script
    let events = delivered script

    for lengths in cutsOf total do
        let played = playPublishing lent engine (deliveredFirst events lengths)

        let calls =
            lengths
            |> List.scan (fun from length -> from + length) 0
            |> List.pairwise
            |> List.filter (fun (from, upto) -> upto > from)

        let wanted =
            calls
            |> List.map (fun (from, upto) -> from :: (handCuts name |> List.filter (fun cut -> cut > from && cut < upto)))

        same (wanted |> List.map List.length) (played.BlocksOfCalls |> List.filter (fun count -> count > 0))
        same (List.concat wanted |> List.map int64) (played.Blocks |> List.map _.PublishedFirst)

        let followed =
            played.Blocks
            |> List.pairwise
            |> List.forall (fun (before, after) -> before.PublishedFirst + int64 before.PublishedFrames = after.PublishedFirst)

        same true followed
        same total (played.Blocks |> List.sumBy _.PublishedFrames)

/// <summary>
/// A slot holds one instance for the whole of a block, a generation new to a slot begins at its block's first frame and the same generation carries the same begin in every block, whatever the cut.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
let ``a new generation begins at its block's first frame and every block of an instance carries the same begin`` name =
    let script, engine, lent = scriptWith name 20
    let total = totalOf script
    let events = delivered script

    for lengths in cutsOf total do
        let played = playPublishing lent engine (deliveredFirst events lengths)
        let hand = handVoices name

        for before, after in List.pairwise played.Blocks do
            for voice in after.PublishedVoices do
                match before.PublishedVoices |> List.tryFind (fun each -> each.HeardSlot = voice.HeardSlot) with
                | Some earlier when earlier.HeardGeneration = voice.HeardGeneration -> same earlier.HeardBegin voice.HeardBegin
                | Some _
                | None -> same after.PublishedFirst voice.HeardBegin

        for block in played.Blocks do
            for voice in block.PublishedVoices do
                let _, _, began, _ = hand |> List.find (fun (slot, generation, _, _) -> slot = voice.HeardSlot && generation = voice.HeardGeneration)
                same began voice.HeardBegin
                same true (voice.HeardBegin <= block.PublishedFirst)

/// <summary>
/// The slots, generations and frames of the published voices are those worked out by hand in the specification: each placed instance is Sounding in its slot from its begin to its removal, and no other slot is ever voiced.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
let ``each placed instance is published in its slot from its begin to its removal and nowhere else`` name =
    let script, engine, lent = scriptWith name 20
    let total = totalOf script
    let played = playPublishing lent engine (deliveredFirst (delivered script) [ total ])

    let voiced =
        played.Blocks
        |> List.collect (fun block ->
            [ for frame in 0 .. block.PublishedFrames - 1 do
                  for voice in block.PublishedVoices -> block.PublishedFirst + int64 frame, voice.HeardSlot, voice.HeardGeneration ])

    let wanted =
        [ for slot, generation, began, ending in handVoices name do
              for frame in began .. ending - 1L -> frame, slot, generation ]

    same (List.sort wanted) (List.sort voiced)

/// <summary>
/// A published voice's dry samples are the single render of the instance alone, with no gain: the placed chord's three voices equal the renders of their instances in an engine of their own.
/// </summary>
[<Fact>]
let ``the dry voices of the placed chord are the single renders of their instances with no gain`` () =
    let script, engine, lent = scriptWith "placed-chord" 20
    let total = totalOf script
    let played = playPublishing lent engine (deliveredFirst (delivered script) [ total ])

    for identity, slot in [ 1L, 0; 2L, 1; 3L, 2 ] do
        let mine =
            delivered script
            |> List.choose (fun scheduled ->
                match scheduled.Event with
                | StartPlaced(definition, instance, arguments, _) when instance = InstanceId identity ->
                    Some { scheduled with Event = StartInstance(definition, instance, arguments) }
                | StartInstance(_, instance, _)
                | ReleaseInstance instance when instance = InstanceId identity -> Some scheduled
                | StartPlaced(_, _, _, _)
                | StartInstance(_, _, _)
                | ReleaseInstance _
                | SetParameter(_, _, _)
                | RampParameter(_, _, _, _)
                | SetPlace(_, _)
                | RampPlace(_, _, _)
                | SendFlow(_, _, _, _, _, _)
                | RouteInstance(_, _)
                | DeclareBus(_, _, _)
                | RemoveBus _
                | RemoveModulation(_, _, _)
                | WithdrawPending _
                | SetLevel(_, _)
                | RampLevel(_, _, _)
                | ReplaceDefinition(_, _) -> None)

        let alone = engineOf 8 480
        let aloneLent = lentFor total alone
        let single = play aloneLent alone (deliveredFirst mine [ total ])

        for block in played.Blocks do
            match block.PublishedVoices |> List.tryFind (fun voice -> voice.HeardSlot = slot) with
            | None -> ()
            | Some voice ->
                let from = int block.PublishedFirst
                same (patternsOf (Array.sub single.Heard from block.PublishedFrames)) (patternsOf voice.HeardDry)

/// <summary>
/// A glide cut by the calls carries its own ramp in every block, not a ramp between the block's ends: the position at samples far outside the blocks is the glide's.
/// </summary>
[<Fact>]
let ``a block that cuts a glide carries the glide's own ramp`` () =
    let script, engine, lent = scriptWith "placed-glide" 20
    let events = delivered script
    let played = playPublishing lent engine (deliveredFirst events (List.replicate 2300 1 @ [ 21000 - 2300 ]))
    let inside = played.Blocks |> List.filter (fun block -> block.PublishedFirst >= 2000L && block.PublishedFirst < 2300L)
    same 300 (List.length inside)

    for block in inside do
        let voice = block.PublishedVoices |> List.find (fun each -> each.HeardSlot = 0)
        let struct (x, y, z) = SourceRamp.positionAt voice.HeardRamp 4000L
        same [ 0.25; 0.0; -2.75 ] [ x; y; z ]
        let struct (ex, ey, ez) = SourceRamp.positionAt voice.HeardRamp 10000L
        same [ 1.0; 0.0; -8.0 ] [ ex; ey; ez ]

/// <summary>
/// A store a call published holds one motion segment for each voice that covers all its frames.
/// </summary>
[<Fact>]
let ``a published block holds one motion segment of the whole block for each voice`` () =
    let script, engine, lent = scriptWith "placed-glide" 20
    let total = totalOf script
    let played = playPublishing lent engine (deliveredFirst (delivered script) [ total ])
    same 17 (List.length played.Blocks)

    for store in Lent.stores lent |> Array.filter (fun held -> DryStore.frames held > 0) do
        match DryStore.toBlock store with
        | Error fault -> failwith $"a published store is not a whole block: %A{fault}"
        | Ok block ->
            for slot in DryBlock.slots block do
                match slot with
                | Silent -> ()
                | Sounding voice -> same [ DryStore.frames store ] (voice.VoiceMotion |> List.map _.SegmentLength)

/// <summary>
/// An engine that delivers only the mix publishes nothing: no store is lent, the bed is the whole mix and a call is never refused for blocks.
/// </summary>
[<Fact>]
let ``an engine that delivers only the mix lends no store and publishes nothing`` () =
    let script, engine, lent = scriptWith "placed-onechannel" 3
    same 0 (Lent.blocksLent lent)
    same 0 (Array.length (Lent.stores lent))
    let played = playPublishing lent engine script.ScriptCommands
    same [] played.Blocks
    same 0 (Array.length (tableOf played.Blocks))
    same (storedBytesOf "score-placed-onechannel" ".samples") (sampleBytesOf played.Run.Heard)
    same (Ok 6000) (Advance.framesWithin lent engine 6000)

/// <summary>
/// An engine that delivers voices lends the stores asked for and refuses none below one.
/// </summary>
[<Fact>]
let ``buffers lend one store for each range asked for and none below one`` () =
    let _, engine, lent = scriptWith "placed-chord" 5
    same 5 (Lent.blocksLent lent)
    same (Error(BlocksBelowOne 0)) (Lent.make 100 0 engine |> Result.map ignore)
    same (Error(BlocksBelowOne -2)) (Lent.make 100 -2 engine |> Result.map ignore)
    same (Error(CallLengthBelowOne 0)) (Lent.make 0 3 engine |> Result.map ignore)

/// <summary>
/// A call that needs more ranges than the stores lent is refused whole before anything is written: the output, the stores and the engine are as they were.
/// </summary>
[<Fact>]
let ``a call that needs more blocks than are lent is refused whole and writes nothing`` () =
    let script, engine, lent = scriptWith "placed-chord" 8
    let entered = Engine.enter (delivered script) engine
    let sentinel = Array.create 12000 (BitConverter.UInt32BitsToSingle 0x7FC0DEADu)
    let before = publishedBy lent
    same [] before

    same
        (Error(BlocksBeyondLent(9, 8)))
        (Advance.advance lent 12000 (Memory<float32>(sentinel)) entered |> Result.map ignore)

    same true (sentinel |> Array.forall (fun sample -> BitConverter.SingleToUInt32Bits sample = 0x7FC0DEADu))
    same [] (publishedBy lent)

    let output = Array.zeroCreate<float32> 900
    let next, _ = calledOnce lent output 0 900 entered
    let held = publishedBy lent
    same 1 (List.length held)

    same
        (Error(BlocksBeyondLent(9, 8)))
        (Advance.advance lent 11100 (Memory<float32>(Array.zeroCreate<float32> 11100)) next |> Result.map ignore)

    same (tableOf held) (tableOf (publishedBy lent))
    same (sampleBytesOf (List.head held).PublishedBed) (sampleBytesOf (List.head (publishedBy lent)).PublishedBed)

/// <summary>
/// A call after a call that published many blocks leaves the stores it does not need with no frames, and an empty call publishes nothing.
/// </summary>
[<Fact>]
let ``the stores a call does not fill hold no frames and an empty call publishes nothing`` () =
    let script, engine, lent = scriptWith "placed-chord" 12
    let entered = Engine.enter (delivered script) engine
    let output = Array.zeroCreate<float32> 12000
    let next, _ = calledOnce lent output 0 12000 entered
    same 9 (List.length (publishedBy lent))
    let after, _ = calledOnce lent output 0 100 next
    same [ 12000L ] (publishedBy lent |> List.map _.PublishedFirst)
    same [ 100 ] (publishedBy lent |> List.map _.PublishedFrames)
    calledOnce lent output 0 0 after |> ignore
    same [] (publishedBy lent)

/// <summary>
/// The longest call the stores lent can hold is worked out by hand from the cuts: all of it when every range has a store, otherwise up to the cut where the next range would have none; and a call of that length fits while one sample more does not.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
let ``the longest call that fits is the length up to the cut where the next range would have no store`` name =
    let script = read keyOfLabel name
    let total = totalOf script
    let cuts = handCuts name
    let needed = List.length cuts + 1
    let engine = engineForScript script |> Engine.enter (delivered script)

    for held in [ 1; 2; needed - 1; needed; needed + 3 ] do
        let lent = lentWith total held engine
        let wanted = if held >= needed then total else List.item (held - 1) cuts
        same (Ok wanted) (Advance.framesWithin lent engine total)
        same (Error(CallBeyondLent(total + 5000, total))) (Advance.framesWithin lent engine (total + 5000))

        let fitting =
            Advance.advance lent wanted (Memory<float32>(Array.zeroCreate<float32> wanted)) engine
            |> Result.map ignore

        same (Ok()) fitting
        same true (List.length (publishedBy lent) <= held)

        if wanted < total then
            let beyond =
                Advance.advance lent (wanted + 1) (Memory<float32>(Array.zeroCreate<float32> (wanted + 1))) engine
                |> Result.map ignore

            same (Error(BlocksBeyondLent(held + 1, held))) beyond

    let empty = lentWith total 3 engine
    same (Ok 0) (Advance.framesWithin empty engine 0)

/// <summary>
/// The longest call that fits is asked from an engine that has already run: the cuts are counted from its clock, not from zero.
/// </summary>
[<Fact>]
let ``the longest call that fits counts the cuts from the engine's clock`` () =
    let script, engine, lent = scriptWith "placed-chord" 3
    let entered = Engine.enter (delivered script) engine
    let output = Array.zeroCreate<float32> 12000
    let next, _ = calledOnce lent output 0 1500 entered
    same (Ok 5000) (Advance.framesWithin lent next 12000)
    same (Error(SpanRefused(NegativeCount -1L<sample>))) (Advance.framesWithin lent next -1)
