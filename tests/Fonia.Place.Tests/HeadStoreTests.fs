module Fonia.Place.Tests.HeadStoreTests

open System
open System.Security.Cryptography
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.HeadScenario
open Fonia.Place.Tests.HeadStoreSupport

/// <summary>
/// The stored hash of a render's two channels, left then right, as float32 little-endian bytes.
/// </summary>
/// <param name="left">The left channel.</param>
/// <param name="right">The right channel.</param>
/// <returns>The 64 lower-case hexadecimal digits of the SHA-256.</returns>
let private hashOf left right =
    Array.append left right |> Array.map patternOf |> Array.collect BitConverter.GetBytes |> SHA256.HashData |> Convert.ToHexString |> _.ToLowerInvariant()

/// <summary>
/// The scenario's bed: a generated sound of the 600 frames, the seed the independent evaluation uses.
/// </summary>
/// <returns>The bed.</returns>
let private scenarioBed () = generated 6L 600

/// <summary>
/// Renders the scenario through the block entry, cut at some frames, with a bed of the 600 frames or none.
/// </summary>
/// <param name="cuts">The first frames of the blocks after the first.</param>
/// <param name="bed">The bed of the 600 frames, or empty for none.</param>
/// <returns>Both channels in full.</returns>
let private renderCutWithBed cuts bed =
    let starts = 0 :: cuts
    let ends = cuts @ [ 600 ]

    let _, lefts, rights =
        List.zip starts ends
        |> List.fold
            (fun (state, lefts, rights) (first, stop) ->
                let count = stop - first
                let slice = if Array.length bed = 0 then [||] else Array.sub bed first count
                let left = Array.zeroCreate<float32> count
                let right = Array.zeroCreate<float32> count

                match
                    HeadRenderer.render
                        state
                        (blockOfScenario false first count)
                        (trajectoryOfScenario first count)
                        (ReadOnlySpan<float32>(slice))
                        (workspaceOf state count)
                        (Span<float32>(left))
                        (Span<float32>(right))
                with
                | Ok next -> next, lefts @ [ left ], rights @ [ right ]
                | Error fault -> failwith $"refused: %A{fault}")
            (started 3, [], [])

    Array.concat lefts, Array.concat rights

/// <summary>
/// Over generated streams of three slots whose voices begin anywhere, are removed or reused at a boundary, with or without a bed, cut at any frames and often at a single frame, the store entry gives the same two channels, bit for bit, and the same memory of every slot after every block as the block entry.
/// </summary>
[<Property(MaxTest = 80)>]
let ``the store entry gives the bits and the memory of the block entry over any stream`` () =
    Prop.forAll (Arb.fromGen (streams ())) (fun stream ->
        match firstDifference stream with
        | Some what -> Assert.Fail $"{stream}: {what}"
        | None -> ()

        true)

/// <summary>
/// The generator reaches what the property claims: slots that stay, are removed and are reused, streams with and without a bed, and blocks of one frame.
/// </summary>
[<Fact>]
let ``the generator of streams reaches removals reuse a bed and blocks of one frame`` () =
    let drawn = Gen.sample 300 (streams ())
    let fates = drawn |> Array.collect (fun stream -> stream.StreamPlans |> List.map _.PlanFate |> Array.ofList)
    same true (fates |> Array.exists (fun fate -> fate = Stays))
    same true (fates |> Array.exists (fun fate -> fate = Removed))
    same true (fates |> Array.exists (fun fate -> match fate with Reused _ -> true | Stays | Removed -> false))
    same true (drawn |> Array.exists (fun stream -> stream.StreamBed.IsSome))
    same true (drawn |> Array.exists (fun stream -> stream.StreamBed.IsNone))

    let oneFrame stream =
        stream.StreamCuts |> List.pairwise |> List.exists (fun (earlier, later) -> later - earlier = 1)

    same true (drawn |> Array.exists oneFrame)

/// <summary>
/// A hand-made stream: a slot that stays, one that is removed at the boundary 150 and one that is reused there, with a bed, cut at the boundary, in every frame of a few stretches, and at one frame.
/// </summary>
[<Fact>]
let ``the store entry agrees with the block entry on fixed streams cut at one frame`` () =
    let instancing frame seed =
        { InstancingFrame = frame
          InstancingSeed = seed
          InstancingFrom = (10, 0, -10)
          InstancingTo = (-20, 5, -5)
          InstancingRampStart = 20
          InstancingRampLength = 200 }

    let plans =
        [ { PlanVoice = instancing 0 1L
            PlanFate = Stays
            PlanSecond = instancing 0 2L }
          { PlanVoice = instancing 40 3L
            PlanFate = Removed
            PlanSecond = instancing 150 4L }
          { PlanVoice = instancing 20 5L
            PlanFate = Reused 151
            PlanSecond = instancing 151 6L } ]

    let cutsets =
        [ [ 150 ]
          150 :: [ 1..30 ] |> List.sort
          150 :: [ 140..160 ] @ [ 440..449 ] |> List.distinct |> List.sort
          [ 1..449 ] ]

    let failures =
        [ for bed in [ Some 9L; None ] do
              for cuts in cutsets do
                  match firstDifference { StreamBoundary = 150; StreamPlans = plans; StreamBed = bed; StreamCuts = cuts } with
                  | Some what -> $"bed {bed} cuts {List.length cuts}: {what}"
                  | None -> () ]

    same [] failures

/// <summary>
/// The scenario cut at 128, 240 and 300 gives the stored hash of the independent evaluation through the store entry, with a bed of zeros and with the bed given as the store's own zero bed: a bed of nothing adds nothing.
/// </summary>
[<Fact>]
let ``the stored render comes out unchanged through the store entry with a bed of nothing`` () =
    let left, right, _ = renderCutThroughStore [ 128; 240; 300 ] (Array.zeroCreate<float32> 600)
    same (storedHash "place-head-render") (hashOf left right)
    let noneLeft, noneRight, _ = renderCutThroughStore [ 128; 240; 300 ] [||]
    same (storedHash "place-head-render") (hashOf noneLeft noneRight)

/// <summary>
/// The stored render of the scenario comes out unchanged through the block entry with no bed and with a bed of zeros, cut anywhere.
/// </summary>
[<Fact>]
let ``the stored render comes out unchanged through the block entry with a bed of nothing`` () =
    let left, right = renderCutWithBed [ 128; 240; 300 ] [||]
    same (storedHash "place-head-render") (hashOf left right)
    let zeroLeft, zeroRight = renderCutWithBed [ 128; 240; 300 ] (Array.zeroCreate<float32> 600)
    same (storedHash "place-head-render") (hashOf zeroLeft zeroRight)
    let cutLeft, cutRight = renderCutWithBed [ 1..599 ] (Array.zeroCreate<float32> 600)
    same (storedHash "place-head-render") (hashOf cutLeft cutRight)

/// <summary>
/// The scenario with a bed added, cut at 128, 240 and 300, gives the stored hash of the independent evaluation of the bed through the block entry and through the store entry.
/// </summary>
[<Fact>]
let ``the scenario with a bed renders to the hash of the independent evaluation through both entries`` () =
    let left, right = renderCutWithBed [ 128; 240; 300 ] (scenarioBed ())
    same (storedHash "place-head-render-bed") (hashOf left right)
    let storedLeft, storedRight, _ = renderCutThroughStore [ 128; 240; 300 ] (scenarioBed ())
    same (storedHash "place-head-render-bed") (hashOf storedLeft storedRight)

/// <summary>
/// Sounds with no place go to both ears equally, with no delay and no head shadow, at a gain of one: with every slot silent the two channels are the bed itself, bit for bit, however the head is turned.
/// </summary>
[<Fact>]
let ``a bed alone is heard in both ears at a gain of one with no delay`` () =
    let bed = [| 0.25f; -0.5f; 0.125f; 1.0f; -0.0625f; 0.75f; 0.0f; -1.0f |]

    for degrees in [ 0; 30; 90 ] do
        let state = started 2
        let left = Array.zeroCreate<float32> 8
        let right = Array.zeroCreate<float32> 8
        let trajectory = stillHead 0.0 0.0 0.0 (yawOf (halfOf degrees)) 0L 8L

        match HeadRenderer.render state (blockOf 8 0L [ Silent; Silent ]) trajectory (ReadOnlySpan<float32>(bed)) (workspaceOf state 8) (Span<float32>(left)) (Span<float32>(right)) with
        | Ok next -> same [ None; None ] (memoriesAsNumbers next)
        | Error fault -> Assert.Fail $"refused: %A{fault}"

        same (bitsOf bed) (bitsOf left)
        same (bitsOf bed) (bitsOf right)

/// <summary>
/// The bed is added after the voices, in each ear: the scenario with a bed is the scenario without it plus the bed, sample by sample, in float32, which no other order of the additions gives bit for bit for three voices.
/// </summary>
[<Fact>]
let ``the bed is added after the voices in each ear`` () =
    let bed = generated 7L 600
    let withoutLeft, withoutRight = renderCutWithBed [ 300 ] [||]
    let withLeft, withRight = renderCutWithBed [ 300 ] bed
    same (bitsOf (Array.map2 (+) withoutLeft bed)) (bitsOf withLeft)
    same (bitsOf (Array.map2 (+) withoutRight bed)) (bitsOf withRight)
    same true (bitsOf withLeft <> bitsOf withoutLeft)

/// <summary>
/// The bed does not enter the state: the memories after a block are those of the same block without it.
/// </summary>
[<Fact>]
let ``the bed leaves the state as it was`` () =
    let state = started 3
    let block = blockOfScenario false 0 300
    let trajectory = trajectoryOfScenario 0 300
    let bed = generated 7L 300
    let left = Array.zeroCreate<float32> 300
    let right = Array.zeroCreate<float32> 300

    match HeadRenderer.render state block trajectory (ReadOnlySpan<float32>(bed)) (workspaceOf state 300) (Span<float32>(left)) (Span<float32>(right)) with
    | Ok next -> same (memoriesAsNumbers (rendered state block trajectory).RenderedState) (memoriesAsNumbers next)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// A bed shorter than the block is refused, writing nothing; a bed longer than the block is read for the block's frames only; an empty bed is none.
/// </summary>
[<Fact>]
let ``a bed shorter than the block is refused and a longer one is read for the block only`` () =
    let state = started 1
    let block = blockOf 10 0L [ Silent ]
    let trajectory = stillHead 0.0 0.0 0.0 (orientation 1.0 0.0 0.0 0.0) 0L 10L

    let attempt (bed: float32[]) =
        let left = Array.create 10 7.0f
        let right = Array.create 10 7.0f
        let result = HeadRenderer.render state block trajectory (ReadOnlySpan<float32>(bed)) (workspaceOf state 10) (Span<float32>(left)) (Span<float32>(right))
        Result.map ignore result, left, right

    let result, left, right = attempt (Array.create 9 0.5f)
    same (Error(BedShorterThanBlock(10, 9))) result
    same (Array.create 10 7.0f) left
    same (Array.create 10 7.0f) right

    let result, left, _ = attempt (Array.append (Array.create 10 0.5f) (Array.create 5 9.0f))
    same (Ok()) result
    same (Array.create 10 0.5f) left

    let result, left, _ = attempt [||]
    same (Ok()) result
    same (Array.create 10 0.0f) left

/// <summary>
/// A store made from a state holds it: the state read back has the same memories, and the next block rendered from the store gives the bits of the block rendered from the value, whatever the state: here the state after the first block of the scenario, with three slots remembered and a tail playing out.
/// </summary>
[<Fact>]
let ``a store made from a state gives back the state and continues the stream as it does`` () =
    let first = rendered (started 3) (blockOfScenario false 0 200) (trajectoryOfScenario 0 200)
    same true (first.RenderedState |> memoriesAsNumbers |> List.forall Option.isSome)
    let held = HeadStateStore.ofState first.RenderedState
    same (memoriesAsNumbers first.RenderedState) (memoriesAsNumbers (HeadStateStore.toState held))
    same 3 (HeadStateStore.slotCount held)
    same (HeadRenderer.capacity first.RenderedState) (HeadStateStore.capacity held)

    let second = rendered first.RenderedState (blockOfScenario false 200 100) (trajectoryOfScenario 200 100)

    match renderedThroughStore held (HeadStateStore.spare held) (blockOfScenario false 200 100) [||] (trajectoryOfScenario 200 100) with
    | Ok(left, right) ->
        same (bitsOf second.RenderedLeft) (bitsOf left)
        same (bitsOf second.RenderedRight) (bitsOf right)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// A spare store holds nothing, whatever the store it is made from holds: every slot Vacant, no next frame, the same size.
/// </summary>
[<Fact>]
let ``a spare store is empty and of the shape of the store it is made from`` () =
    let held = HeadStateStore.ofState (rendered (started 3) (blockOfScenario false 0 200) (trajectoryOfScenario 0 200)).RenderedState
    let spare = HeadStateStore.spare held
    same [ None; None; None ] (memoriesAsNumbers (HeadStateStore.toState spare))
    same (HeadStateStore.slotCount held) (HeadStateStore.slotCount spare)
    same (HeadStateStore.capacity held) (HeadStateStore.capacity spare)
    same false (HeadStateStore.identical held spare)
    same true (HeadStateStore.identical held (HeadStateStore.clone held))
    same true (HeadStateStore.identical spare (HeadStateStore.clone spare))

/// <summary>
/// The store a render reads is never written: over a stream of blocks of the scenario, the store read is, after each call, the same bit for bit as the copy made before it, tails of slots that are not remembered included; the store written is not (the check is not empty).
/// </summary>
[<Fact>]
let ``the store a render reads is the same bit for bit after the call`` () =
    let step (before, after, written) (first, stop) =
        let count = stop - first
        let copy = HeadStateStore.clone before
        let emptied = HeadStateStore.clone after

        match renderedThroughStore before after (blockOfScenario false first count) (generated 3L count) (trajectoryOfScenario first count) with
        | Ok _ ->
            same true (HeadStateStore.identical before copy)
            after, before, written || not (HeadStateStore.identical after emptied)
        | Error fault -> failwith $"refused: %A{fault}"

    let _, _, written =
        [ 0, 100; 100, 128; 128, 300; 300, 301; 301, 600 ]
        |> List.fold step (storeStarted 3, HeadStateStore.spare (storeStarted 3), false)

    same true written

/// <summary>
/// The next state is a function of the state read and the block: the same call into a store that another stream has soiled gives the same channels and the same memory as into a fresh one, and the same call twice gives the same.
/// </summary>
[<Fact>]
let ``what the store written held before the call means nothing`` () =
    let held = HeadStateStore.ofState (rendered (started 3) (blockOfScenario false 0 200) (trajectoryOfScenario 0 200)).RenderedState
    let soiled = HeadStateStore.spare held

    let loud =
        blockOf 200 0L [ for slot in 1..3 -> Sounding(voiceOf slot (Array.create 200 0.9f) (staysAt 5.0 -4.0 2.0)) ]

    match renderedThroughStore (HeadStateStore.spare held) soiled loud [||] (trajectoryOfScenario 0 200) with
    | Ok _ -> ()
    | Error fault -> failwith $"refused: %A{fault}"

    let block = blockOfScenario false 200 100
    let trajectory = trajectoryOfScenario 200 100
    let fresh = HeadStateStore.spare held
    let again = HeadStateStore.spare held

    match renderedThroughStore held fresh block [||] trajectory, renderedThroughStore held soiled block [||] trajectory, renderedThroughStore held again block [||] trajectory with
    | Ok(freshLeft, freshRight), Ok(soiledLeft, soiledRight), Ok(againLeft, againRight) ->
        same (bitsOf freshLeft) (bitsOf soiledLeft)
        same (bitsOf freshRight) (bitsOf soiledRight)
        same (bitsOf freshLeft) (bitsOf againLeft)
        same (bitsOf freshRight) (bitsOf againRight)
        same (memoriesAsNumbers (HeadStateStore.toState fresh)) (memoriesAsNumbers (HeadStateStore.toState soiled))
        same (memoriesAsNumbers (HeadStateStore.toState fresh)) (memoriesAsNumbers (HeadStateStore.toState again))
    | _ -> Assert.Fail "a render was refused"

/// <summary>
/// The same stream rendered from the same state into the next store by the store entry and rendered by the block entry agree on what the next render continues from: the stream cut at 300 and rendered in two blocks gives, in the second, the bits of the block entry.
/// </summary>
[<Fact>]
let ``the scenario cut anywhere through the store entry gives the bits of the block entry`` () =
    for cuts in [ [ 300 ]; [ 150; 300 ]; [ 299; 300; 301 ]; [ 1..599 ] ] do
        let left, right, state = renderCutThroughStore cuts [||]
        let expected = renderCut false cuts
        same (bitsOf expected.RenderedLeft) (bitsOf left)
        same (bitsOf expected.RenderedRight) (bitsOf right)
        same (memoriesAsNumbers expected.RenderedState) (memoriesAsNumbers state)

/// <summary>
/// A store entry that is refused writes nothing: not the channels, not the store written, and the store read is as it was. The refusals: the one store given twice; stores of other sizes; a dry store of other slots or of no frames; a block out of sequence; a trajectory that does not cover it; an output that is too short; a workspace made for fewer frames or for a store of other slots; a new voice that begins outside the block.
/// </summary>
[<Fact>]
let ``a refused store entry writes nothing`` () =
    let identity = orientation 1.0 0.0 0.0 0.0
    let held = HeadStateStore.ofState (rendered (started 2) (blockOf 10 0L [ Sounding(voiceOf 1 (Array.create 10 0.5f) (staysAt 1.0 0.0 -1.0)); Silent ]) (stillHead 0.0 0.0 0.0 identity 0L 10L)).RenderedState

    let dryOf block =
        let store = dryStoreOf 2 (DryBlock.frames block)
        fillStore block [||] store
        store

    let attempt before after dry trajectory workspace leftLength =
        let beforeCopy = HeadStateStore.clone before
        let afterCopy = HeadStateStore.clone after
        let left = Array.create 100 7.0f
        let right = Array.create 100 7.0f

        let result =
            HeadRenderer.renderStore before after dry trajectory workspace (Span<float32>(left, 0, leftLength)) (Span<float32>(right, 0, 100))

        same true (HeadStateStore.identical before beforeCopy)
        same true (HeadStateStore.identical after afterCopy)
        same (Array.create 100 7.0f) left
        same (Array.create 100 7.0f) right
        result

    let good = blockOf 10 10L [ Silent; Silent ]
    let goodStore = dryOf good
    let goodTrajectory = stillHead 0.0 0.0 0.0 identity 10L 10L
    let goodWorkspace = workspaceOfStore held 100
    let after () = HeadStateStore.spare held

    same (Error StatesAreOneStore) (attempt held held goodStore goodTrajectory goodWorkspace 100)

    let wide = HeadStateStore.spare (storeStarted 3)
    same (Error(StateStoreDiffers(2, HeadStateStore.capacity held, 3, HeadStateStore.capacity wide))) (attempt held wide goodStore goodTrajectory goodWorkspace 100)

    let alone = dryStoreOf 3 10
    fillStore (blockOf 10 10L [ Silent; Silent; Silent ]) [||] alone
    same (Error(SlotCountDiffers(2, 3))) (attempt held (after ()) alone goodTrajectory goodWorkspace 100)

    same (Error StoreHoldsNoFrames) (attempt held (after ()) (dryStoreOf 2 10) goodTrajectory goodWorkspace 100)

    let late = dryOf (blockOf 10 11L [ Silent; Silent ])
    same (Error(OutOfSequence(10L, 11L))) (attempt held (after ()) late (stillHead 0.0 0.0 0.0 identity 11L 10L) goodWorkspace 100)

    same (Error(TrajectoryDoesNotCover(10, 4))) (attempt held (after ()) goodStore (stillHead 0.0 0.0 0.0 identity 10L 4L) goodWorkspace 100)
    same (Error(OutputShorter(10, 9, 100))) (attempt held (after ()) goodStore goodTrajectory goodWorkspace 9)
    same (Error(BlockLongerThanWorkspace(10, 5))) (attempt held (after ()) goodStore goodTrajectory (workspaceOfStore held 5) 100)
    same (Error(WorkspaceSlotsDiffer(2, 3))) (attempt held (after ()) goodStore goodTrajectory (workspaceOfStore (storeStarted 3) 100) 100)

    let outside = dryOf (blockOf 10 10L [ Sounding(voiceBegunAt 3L 2 (Array.create 10 0.5f) (staysAt 1.0 0.0 -1.0)); Silent ])
    same (Error(VoiceBeginsOutsideBlock(0, 3L, 10L, 10))) (attempt held (after ()) outside goodTrajectory goodWorkspace 100)

/// <summary>
/// A workspace made for a store is the workspace of the state the store holds: a render through either refuses the same workspace and the largest block below one is refused.
/// </summary>
[<Fact>]
let ``a workspace for a store is refused for a block of no frames`` () =
    same (Error(LargestBlockBelowOne 0)) (HeadRenderer.workspaceFor (storeStarted 2) 0 |> Result.map ignore)
    same true (Result.isOk (HeadRenderer.workspaceFor (storeStarted 2) 1))

/// <summary>
/// The store a render writes expects the block after the one rendered: the next block at another first frame is refused, and at the right one is rendered.
/// </summary>
[<Fact>]
let ``the store written expects the next frame`` () =
    let identity = orientation 1.0 0.0 0.0 0.0
    let before = storeStarted 2
    let after = HeadStateStore.spare before
    let afterThat = HeadStateStore.spare before

    let block first = blockOf 10 first [ Sounding(voiceBegunAt 0L 1 (Array.create 10 0.5f) (staysAt 1.0 0.0 -1.0)); Silent ]

    let dryAt first =
        let store = dryStoreOf 2 10
        fillStore (block first) [||] store
        store

    same true (Result.isOk (renderedThroughStore before after (block 0L) [||] (stillHead 0.0 0.0 0.0 identity 0L 10L)))

    let attempt first =
        HeadRenderer.renderStore after afterThat (dryAt first) (stillHead 0.0 0.0 0.0 identity first 10L) (workspaceOfStore after 10) (Span<float32>(Array.zeroCreate 10)) (Span<float32>(Array.zeroCreate 10))

    same (Error(OutOfSequence(10L, 11L))) (attempt 11L)
    same (Error(OutOfSequence(10L, 9L))) (attempt 9L)
    same (Ok()) (attempt 10L)

/// <summary>
/// The store a render writes takes the setting of the store it read, whatever setting the store lent held: the stream goes on with the setting it began with.
/// </summary>
[<Fact>]
let ``the store written takes the setting of the store read`` () =
    let quick = { setting () with SettingSlew = 1.0f }

    let started slewed =
        match HeadRenderer.start slewed 3 with
        | Ok state -> HeadStateStore.ofState state
        | Error fault -> failwith $"refused: %A{fault}"

    let slow = started (setting ())
    let lent = started quick
    let steps first count (before, after) =
        match renderedThroughStore before after (blockOfScenario false first count) [||] (trajectoryOfScenario first count) with
        | Ok(left, right) -> (after, before), (left, right)
        | Error fault -> failwith $"refused: %A{fault}"

    let pair, firstHeard = steps 0 300 (slow, lent)
    let _, secondHeard = steps 300 300 pair
    let expected = renderCut false [ 300 ]
    same (bitsOf expected.RenderedLeft) (bitsOf (Array.append (fst firstHeard) (fst secondHeard)))
    same (bitsOf expected.RenderedRight) (bitsOf (Array.append (snd firstHeard) (snd secondHeard)))
