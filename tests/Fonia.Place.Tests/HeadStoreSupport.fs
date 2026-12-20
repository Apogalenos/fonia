module Fonia.Place.Tests.HeadStoreSupport

open System
open FsCheck.FSharp
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.HeadScenario

/// <summary>
/// A dry store the test knows is acceptable.
/// </summary>
/// <param name="slots">The slots.</param>
/// <param name="capacity">The most frames of a block.</param>
/// <returns>The store.</returns>
let dryStoreOf slots capacity =
    match DryStore.make slots capacity with
    | Ok made -> made
    | Error refused -> failwith $"the dry store of the test was refused: %A{refused}"

/// <summary>
/// Fills a dry store with the facts of a block and a bed: the block's frames and first frame, each Sounding voice with its generation, begin, first ramp and dry samples, and the bed (zeros for an empty bed).
/// </summary>
/// <param name="block">The block, whose voices have one segment each.</param>
/// <param name="bed">The bed, one sample a frame from the block's first, or empty for none.</param>
/// <param name="store">The store, written.</param>
let fillStore block bed store =
    let frames = DryBlock.frames block

    match DryStore.start (DryBlock.first block) frames store with
    | Ok() -> ()
    | Error refused -> failwith $"the block of the test was refused: %A{refused}"

    let target = DryStore.bedToWrite store

    if Array.length bed = 0 then
        target.Clear()
    else
        ReadOnlySpan<float32>(bed, 0, frames).CopyTo target

    DryBlock.slots block
    |> Array.iteri (fun slot content ->
        match content with
        | Silent -> ()
        | Sounding voice ->
            match DryStore.voice slot voice.VoiceGeneration voice.VoiceBegin (List.head voice.VoiceMotion).SegmentRamp store with
            | Ok() -> ReadOnlySpan<float32>(voice.VoiceDry).CopyTo(DryStore.dryToWrite slot store)
            | Error refused -> failwith $"the voice of the test was refused: %A{refused}")

/// <summary>
/// A workspace for the renders of a state kept in a store.
/// </summary>
/// <param name="store">The state store.</param>
/// <param name="largest">The largest block.</param>
/// <returns>The workspace.</returns>
let workspaceOfStore store largest =
    match HeadRenderer.workspaceFor store largest with
    | Ok found -> found
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// A state store that holds the state of a renderer of some slots before any block.
/// </summary>
/// <param name="slots">The number of slots.</param>
/// <returns>The store.</returns>
let storeStarted slots = HeadStateStore.ofState (started slots)

/// <summary>
/// What the renderer of the block form remembers of each slot, as numbers that compare: nothing, or the generation, the tail's bits, the delay's bits, the ramp and the last sample.
/// </summary>
/// <param name="state">The state.</param>
/// <returns>The memories.</returns>
let memoriesAsNumbers state =
    HeadRenderer.memories state
    |> List.map (fun memory ->
        match memory with
        | Vacant -> None
        | Remembered(generation, tail, delay, ramp, last) -> Some(generation, bitsOf tail, patternOf delay, ramp, last))

/// <summary>
/// Renders a block through the store entry, with a bed of one sample a frame or none.
/// </summary>
/// <param name="before">The state store read.</param>
/// <param name="after">The state store written.</param>
/// <param name="block">The block, whose voices have one segment each.</param>
/// <param name="bed">The bed, or empty for none.</param>
/// <param name="trajectory">The trajectory.</param>
/// <returns>The channels, or why it was refused.</returns>
let renderedThroughStore before after block bed trajectory =
    let frames = DryBlock.frames block
    let store = dryStoreOf (HeadStateStore.slotCount before) frames
    fillStore block bed store
    let left = Array.zeroCreate<float32> frames
    let right = Array.zeroCreate<float32> frames

    match HeadRenderer.renderStore before after store trajectory (workspaceOfStore before frames) (Span<float32>(left)) (Span<float32>(right)) with
    | Ok() -> Ok(left, right)
    | Error fault -> Error fault

/// <summary>
/// Renders a scenario of the head tests through the store entry, cut at some frames, the state kept in two stores used in turn.
/// </summary>
/// <param name="cuts">The first frames of the blocks after the first, ascending; the first block starts at zero and the last ends at 600.</param>
/// <param name="bed">The bed of the 600 frames, or empty for none.</param>
/// <returns>Both channels in full and the state after the last block.</returns>
let renderCutThroughStore cuts bed =
    let starts = 0 :: cuts
    let ends = cuts @ [ 600 ]

    let final =
        List.zip starts ends
        |> List.fold
            (fun (before, after, lefts, rights) (first, stop) ->
                let count = stop - first
                let slice = if Array.length bed = 0 then [||] else Array.sub bed first count

                match renderedThroughStore before after (blockOfScenario false first count) slice (trajectoryOfScenario first count) with
                | Ok(left, right) -> after, before, lefts @ [ left ], rights @ [ right ]
                | Error fault -> failwith $"refused: %A{fault}")
            (storeStarted 3, HeadStateStore.spare (storeStarted 3), [], [])

    let last, _, lefts, rights = final
    Array.concat lefts, Array.concat rights, HeadStateStore.toState last

/// <summary>
/// What happens to a slot over a generated stream.
/// </summary>
type Fate =
    | Stays
    | Removed
    | Reused of begins: int

/// <summary>
/// A voice of a generated stream: when it begins, its seed and the ramp of its source.
/// </summary>
type Instancing =
    {
        /// The first frame of the voice.
        InstancingFrame: int
        /// The seed of its dry sound.
        InstancingSeed: int64
        /// Where its source starts, in tenths of a metre.
        InstancingFrom: int * int * int
        /// Where its source ends.
        InstancingTo: int * int * int
        /// The sample the ramp starts at.
        InstancingRampStart: int
        /// The ramp's length in samples.
        InstancingRampLength: int
    }

/// <summary>
/// A slot of a generated stream: its first voice and what becomes of it at the stream's boundary.
/// </summary>
type SlotPlan =
    {
        /// The first voice, generation one.
        PlanVoice: Instancing
        /// What becomes of the slot at the boundary.
        PlanFate: Fate
        /// The second voice of a reused slot, generation two, beginning at or after the boundary.
        PlanSecond: Instancing
    }

/// <summary>
/// A generated stream: the boundary, the slots and the bed.
/// </summary>
type Stream =
    {
        /// The first frame from which a removed or reused slot has no first voice.
        StreamBoundary: int
        /// The slots.
        StreamPlans: SlotPlan list
        /// The seed of the bed, or nothing for a stream with no bed.
        StreamBed: int64 option
        /// The frames at which the stream is cut, ascending, the boundary among them.
        StreamCuts: int list
    }

/// <summary>
/// The frames of a generated stream.
/// </summary>
/// <returns>The number of frames.</returns>
let streamFrames () = 450

/// <summary>
/// The content of a slot in the block of frames first to stop.
/// </summary>
/// <param name="boundary">The boundary.</param>
/// <param name="first">The first frame of the block.</param>
/// <param name="stop">The frame after the block's last.</param>
/// <param name="plan">The slot.</param>
/// <returns>Silent before its voice begins and after it is removed, else the voice.</returns>
let slotOfPlan boundary first stop plan =
    let voice generation instancing =
        let point (x, y, z) = placeAt (float x / 10.0) (float y / 10.0) (float z / 10.0)
        let values = generated instancing.InstancingSeed (streamFrames ())

        let dry =
            Array.init (stop - first) (fun index ->
                let frame = first + index
                if frame >= instancing.InstancingFrame then values[frame] else 0.0f)

        let ramp =
            rampOf
                (int64 instancing.InstancingRampStart)
                (int64 (instancing.InstancingRampStart + instancing.InstancingRampLength))
                (point instancing.InstancingFrom)
                (point instancing.InstancingTo)

        Sounding(voiceBegunAt (int64 instancing.InstancingFrame) generation dry ramp)

    let firstOrNothing () =
        if plan.PlanVoice.InstancingFrame >= stop then Silent else voice 1 plan.PlanVoice

    match plan.PlanFate with
    | Stays -> firstOrNothing ()
    | Removed -> if first >= boundary then Silent else firstOrNothing ()
    | Reused _ ->
        if first < boundary then firstOrNothing ()
        elif plan.PlanSecond.InstancingFrame >= stop then Silent
        else voice 2 plan.PlanSecond

/// <summary>
/// The bed of a stream over a block of frames.
/// </summary>
/// <param name="stream">The stream.</param>
/// <param name="first">The first frame.</param>
/// <param name="stop">The frame after the last.</param>
/// <returns>The bed's samples, or empty for no bed.</returns>
let bedOfStream stream first stop =
    match stream.StreamBed with
    | Some seed -> Array.sub (generated seed (streamFrames ())) first (stop - first)
    | None -> [||]

/// <summary>
/// A generator of streams of three slots whose voices begin anywhere, are removed or reused at a boundary, sound under any ramps, with or without a bed, cut at any frames and often at one frame.
/// </summary>
/// <returns>The generator.</returns>
let streams () =
    let coordinate = Gen.choose (-30, 30)
    let point = Gen.map3 (fun x y z -> x, y, z) coordinate coordinate coordinate

    let instancing =
        gen {
            let! frame = Gen.choose (0, streamFrames () - 2)
            let! seed = Gen.choose (1, 1000)
            let! from = point
            let! target = point
            let! rampStart = Gen.choose (0, streamFrames () - 1)
            let! rampLength = Gen.choose (1, 300)

            return
                { InstancingFrame = frame
                  InstancingSeed = int64 seed
                  InstancingFrom = from
                  InstancingTo = target
                  InstancingRampStart = rampStart
                  InstancingRampLength = rampLength }
        }

    let plan boundary =
        gen {
            let! voice = instancing
            let! second = instancing
            let! secondFrame = Gen.choose (boundary, streamFrames () - 2)
            let! fate = Gen.elements [ 0; 1; 2 ]

            return
                { PlanVoice = voice
                  PlanFate =
                    match fate with
                    | 0 -> Stays
                    | 1 -> Removed
                    | _ -> Reused secondFrame
                  PlanSecond = { second with InstancingFrame = secondFrame } }
        }

    let frame =
        Gen.frequency
            [ 3, Gen.choose (1, streamFrames () - 1)
              1, Gen.choose (1, 12) ]

    gen {
        let! boundary = Gen.choose (60, 300)
        let! plans = Gen.listOfLength 3 (plan boundary)
        let! seed = Gen.choose (1, 1000)
        let! withBed = Gen.elements [ true; false ]
        let! count = Gen.choose (0, 40)
        let! cuts = Gen.listOfLength count frame

        return
            { StreamBoundary = boundary
              StreamPlans = plans
              StreamBed = if withBed then Some(int64 seed) else None
              StreamCuts = boundary :: cuts |> List.filter (fun cut -> cut < streamFrames ()) |> List.distinct |> List.sort }
    }

/// <summary>
/// Renders a stream through the block entry and the store entry, block by block, and says where they first differ.
/// </summary>
/// <param name="stream">The stream.</param>
/// <returns>Nothing when both channels, bit for bit, and the memory of every slot agree after every block, else the first difference.</returns>
let firstDifference stream =
    let starts = 0 :: stream.StreamCuts
    let ends = stream.StreamCuts @ [ streamFrames () ]
    let slots = List.length stream.StreamPlans

    let step (state, before, after, found) (first, stop) =
        match found with
        | Some _ -> state, before, after, found
        | None ->
            let count = stop - first
            let block = blockOf count (int64 first) [ for plan in stream.StreamPlans -> slotOfPlan stream.StreamBoundary first stop plan ]
            let bed = bedOfStream stream first stop
            let trajectory = trajectoryOfScenario first count
            let left = Array.zeroCreate<float32> count
            let right = Array.zeroCreate<float32> count

            let valued = HeadRenderer.render state block trajectory (ReadOnlySpan<float32>(bed)) (workspaceOf state (streamFrames ())) (Span<float32>(left)) (Span<float32>(right))
            let stored = renderedThroughStore before after block bed trajectory

            match valued, stored with
            | Ok next, Ok(storedLeft, storedRight) ->
                let difference =
                    if bitsOf left <> bitsOf storedLeft then Some $"block {first}..{stop}: left channels differ"
                    elif bitsOf right <> bitsOf storedRight then Some $"block {first}..{stop}: right channels differ"
                    elif memoriesAsNumbers next <> memoriesAsNumbers (HeadStateStore.toState after) then Some $"block {first}..{stop}: memories differ"
                    else None

                next, after, before, difference
            | Error fault, Error storedFault when fault = storedFault -> state, before, after, Some $"block {first}..{stop}: both refused {fault}"
            | valuedResult, storedResult -> state, before, after, Some $"block {first}..{stop}: the entries disagree: {Result.map ignore valuedResult} and {Result.map ignore storedResult}"

    List.zip starts ends
    |> List.fold step (started slots, storeStarted slots, HeadStateStore.spare (storeStarted slots), None)
    |> fun (_, _, _, found) -> found
