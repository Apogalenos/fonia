module Fonia.Place.Tests.HeadWorkspaceTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.HeadScenario

/// <summary>
/// The delay between the ears, in samples, that the scenario's third slot asks for at a frame, worked from the pose and the source's place with the formula written out: the offset to the source, its share along the head's right axis, Woodworth's delay of that share.
/// </summary>
/// <param name="sample">The frame.</param>
/// <returns>The delay in double.</returns>
let private askedAt sample =
    match Trajectory.poseAt (trajectoryOfScenario 0 600) sample with
    | Some pose ->
        let (Point.Axes(px, py, pz)) = pose.Position
        let (Quaternion.Components(w, x, y, z)) = pose.Orientation
        let dx = 3.0 - px
        let dy = 0.0 - py
        let dz = 0.0 - pz
        let across = dx * (1.0 - 2.0 * (y * y + z * z)) + dy * (2.0 * (x * y + w * z)) + dz * (2.0 * (x * z - w * y))
        Woodworth.delaySamples (head ()) (across / sqrt (dx * dx + dy * dy + dz * dz))
    | None -> failwith "no pose"

/// <summary>
/// The delay a slot remembers after a block that holds the first frame of its voice, the voice being the scenario's third slot's, with a dry sound of silence and a source that waits at its place until its begin.
/// </summary>
/// <param name="first">The first frame of the block, at most 150.</param>
/// <param name="count">The frames of the block, reaching at least to frame 150.</param>
/// <returns>The remembered delay.</returns>
let private delayRemembered first count =
    let voice = voiceBegunAt 150L 1 (Array.zeroCreate count) (rampOf 150L 450L (placeAt 3.0 0.0 0.0) (placeAt -3.0 0.0 0.0))
    let done' = rendered (started 1) (blockOf count (int64 first) [ Sounding voice ]) (trajectoryOfScenario first count)

    match HeadRenderer.memories done'.RenderedState with
    | [ Remembered(_, _, delay, _, _) ] -> delay
    | other -> failwith $"unexpected memory %A{other}"

/// <summary>
/// The state of a voice begins at the voice's own first frame: whether the block that first holds it starts at the frame, fifty frames before it or at the very start of the stream, the delay it remembers after its first frame is the geometry's own at that frame, because the head moves faster than the slew lets a state follow.
/// </summary>
[<Fact>]
let ``the delay of a voice begins at the geometry of its own first frame whatever block it is met in`` () =
    let asked = askedAt 150L
    same true (abs (askedAt 150L - askedAt 100L) > 50.0 / 32.0 + 1.0)

    for first, count in [ 150, 1; 100, 51; 149, 2; 0, 151 ] do
        let delay = delayRemembered first count
        same true (abs (float delay - asked) < 2.5e-6)

    same (BitConverter.SingleToUInt32Bits(delayRemembered 150 1)) (BitConverter.SingleToUInt32Bits(delayRemembered 0 151))

/// <summary>
/// What the scenario's stream renders to when cut at some frames and each block is rendered with a workspace that the function chooses.
/// </summary>
/// <param name="workspaceFor">The workspace for the block with this number, given the state.</param>
/// <param name="cuts">The first frames of the blocks after the first.</param>
/// <returns>The channels and the state after the last block.</returns>
let private renderCutWith workspaceFor cuts =
    let starts = 0 :: cuts
    let ends = cuts @ [ 600 ]

    List.zip starts ends
    |> List.indexed
    |> List.fold
        (fun (state, lefts, rights) (number, (first, stop)) ->
            let count = stop - first
            let left = Array.zeroCreate<float32> count
            let right = Array.zeroCreate<float32> count

            match HeadRenderer.render state (blockOfScenario false first count) (trajectoryOfScenario first count) (ReadOnlySpan<float32>()) (workspaceFor number state) (Span<float32>(left)) (Span<float32>(right)) with
            | Ok next -> next, lefts @ [ left ], rights @ [ right ]
            | Error fault -> failwith $"refused: %A{fault}")
        (started 3, [], [])
    |> fun (state, lefts, rights) ->
        { RenderedLeft = Array.concat lefts
          RenderedRight = Array.concat rights
          RenderedState = state }

/// <summary>
/// A workspace that another stream has filled with loud numbers.
/// </summary>
/// <param name="state">The state the workspace is made for.</param>
/// <returns>The workspace, used.</returns>
let private soiled state =
    let workspace = workspaceOf state 600
    let loud = blockOf 600 0L [ for slot in 1..3 -> Sounding(voiceOf slot (Array.create 600 0.9f) (staysAt 5.0 -4.0 2.0)) ]

    match HeadRenderer.render state loud (trajectoryOfScenario 0 600) (ReadOnlySpan<float32>()) workspace (Span<float32>(Array.zeroCreate 600)) (Span<float32>(Array.zeroCreate 600)) with
    | Ok _ -> workspace
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The memory lent to a render is not part of its result and is not kept: a workspace that another stream has soiled, a different workspace for each block, and one workspace for all of them give the same bits, the same memory, as a fresh workspace for each block.
/// </summary>
[<Fact>]
let ``the lent memory is not kept between calls and what it held before means nothing`` () =
    let cuts = [ 150; 300; 450 ]
    let reference = renderCutWith (fun _ state -> workspaceOf state 600) cuts

    let memories result =
        HeadRenderer.memories result.RenderedState
        |> List.map (fun memory ->
            match memory with
            | Vacant -> None
            | Remembered(generation, tail, delay, _, _) -> Some(generation, bitsOf tail, BitConverter.SingleToUInt32Bits delay))

    let shared = lazy (workspaceOf (started 3) 600)
    let soiledOnce = lazy (soiled (started 3))
    let alternating = [| lazy (soiled (started 3)); lazy (workspaceOf (started 3) 600) |]

    for what, result in
        [ "one workspace for every block", renderCutWith (fun _ _ -> shared.Value) cuts
          "a soiled workspace", renderCutWith (fun _ _ -> soiledOnce.Value) cuts
          "a different workspace each block", renderCutWith (fun number _ -> alternating[number % 2].Value) cuts ] do
        if bitsOf result.RenderedLeft <> bitsOf reference.RenderedLeft || bitsOf result.RenderedRight <> bitsOf reference.RenderedRight then
            Assert.Fail $"{what}: the channels differ"

        if memories result <> memories reference then
            Assert.Fail $"{what}: the memory differs"

    same true (Array.exists (fun value -> value <> 0.0f) reference.RenderedLeft)

/// <summary>
/// A workspace is made for at least one frame, and a render refuses, writing nothing, a workspace of another number of slots, of another capacity or of a shorter block, and a voice that is new to its slot and begins outside the block.
/// </summary>
[<Fact>]
let ``a workspace that does not fit and a voice that begins outside the block are refused and write nothing`` () =
    let identity = orientation 1.0 0.0 0.0 0.0
    let ahead = staysAt 0.0 0.0 -1.0

    let attempt state block workspace =
        let left = Array.create 100 7.0f
        let right = Array.create 100 7.0f
        let result = HeadRenderer.render state block (stillHead 0.0 0.0 0.0 identity (DryBlock.first block) (int64 (DryBlock.frames block))) (ReadOnlySpan<float32>()) workspace (Span<float32>(left)) (Span<float32>(right))
        Result.map ignore result, left, right

    same (Error(LargestBlockBelowOne 0)) (HeadRenderer.workspace (started 1) 0 |> Result.map ignore)

    let one = started 1
    let block = blockOf 10 20L [ Sounding(voiceBegunAt 20L 1 (Array.zeroCreate 10) ahead) ]
    let result, left, right = attempt one block (workspaceOf (started 2) 10)
    same (Error(WorkspaceSlotsDiffer(1, 2))) result
    same (Array.create 100 7.0f) left
    same (Array.create 100 7.0f) right

    let result, left, _ = attempt one block (workspaceOf one 9)
    same (Error(BlockLongerThanWorkspace(10, 9))) result
    same (Array.create 100 7.0f) left

    let widerHead =
        match HeadModel.create 0.2 (HeadModel.defaultSpeedOfSound ()) 48000.0 with
        | Ok found -> found
        | Error fault -> failwith $"refused: %A{fault}"

    match HeadRenderer.start { setting () with SettingHead = widerHead } 1 with
    | Ok wider ->
        let result, left, _ = attempt one block (workspaceOf wider 10)
        same (Error(WorkspaceCapacityDiffers(HeadRenderer.capacity one, HeadRenderer.capacity wider))) result
        same true (HeadRenderer.capacity one <> HeadRenderer.capacity wider)
        same (Array.create 100 7.0f) left
    | Error fault -> failwith $"refused: %A{fault}"

    for began in [ 19L; 30L; 0L ] do
        let early = blockOf 10 20L [ Sounding(voiceBegunAt began 1 (Array.zeroCreate 10) ahead) ]
        let result, left, right = attempt one early (workspaceOf one 10)
        same (Error(VoiceBeginsOutsideBlock(0, began, 20L, 10))) result
        same (Array.create 100 7.0f) left
        same (Array.create 100 7.0f) right

    let first = rendered one block (stillHead 0.0 0.0 0.0 identity 20L 10L)
    let continued = blockOf 10 30L [ Sounding(voiceBegunAt 0L 1 (Array.zeroCreate 10) ahead) ]
    let result, _, _ = attempt first.RenderedState continued (workspaceOf one 10)
    same (Ok()) result

    let another = blockOf 10 30L [ Sounding(voiceBegunAt 0L 2 (Array.zeroCreate 10) ahead) ]
    let result, _, _ = attempt first.RenderedState another (workspaceOf one 10)
    same (Error(VoiceBeginsOutsideBlock(0, 0L, 30L, 10))) result
