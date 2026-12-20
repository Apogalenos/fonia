[<Xunit.Collection("allocation")>]
module Fonia.Place.Tests.HeadStoreAllocationTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.HeadScenario
open Fonia.Place.Tests.HeadStoreSupport
open Fonia.Tests.Allocation

/// <summary>
/// A dry store of a block whose first slots sound: each with its generation, a begin frame, a ramp of its own and dry samples of its own.
/// </summary>
/// <param name="slots">The slots of the store.</param>
/// <param name="sounding">How many slots, from the first, sound.</param>
/// <param name="generation">The generation of every voice.</param>
/// <param name="startFrame">The first frame of every voice.</param>
/// <param name="first">The first frame of the block.</param>
/// <param name="frames">The frames of the block.</param>
/// <param name="withBed">Whether the bed is a sound or zeros.</param>
/// <returns>The store.</returns>
let private voicedStore slots sounding generation startFrame first frames withBed =
    let store = dryStoreOf slots frames

    match DryStore.start first frames store with
    | Ok() -> ()
    | Error refused -> failwith $"refused: %A{refused}"

    let bed = DryStore.bedToWrite store

    if withBed then
        bed.Fill 0.125f
    else
        bed.Clear()

    for slot in 0 .. sounding - 1 do
        match DryStore.voice slot generation startFrame (staysAt (float (slot % 7) - 3.0) (float (slot % 5) - 2.0) -1.0) store with
        | Ok() -> (DryStore.dryToWrite slot store).Fill(0.25f + float32 slot / 100.0f)
        | Error refused -> failwith $"refused: %A{refused}"

    store

/// <summary>
/// The bytes the thread allocates in a render through the store entry, as the least of three readings after the same render ran once on the same inputs.
/// </summary>
/// <param name="before">The state store read.</param>
/// <param name="dry">The dry store.</param>
/// <param name="trajectory">The trajectory.</param>
/// <returns>The bytes.</returns>
let private bytesOfStoreRender before dry trajectory =
    let after = HeadStateStore.spare before
    let frames = DryStore.frames dry
    let workspace = workspaceOfStore before frames
    let left = Array.zeroCreate<float32> frames
    let right = Array.zeroCreate<float32> frames

    let once () =
        match HeadRenderer.renderStore before after dry trajectory workspace (Span<float32>(left)) (Span<float32>(right)) with
        | Ok() -> ()
        | Error fault -> failwith $"refused: %A{fault}"

    bytesOf once

/// <summary>
/// A state store that remembers every slot of a block in which the first slots sounded, made by rendering that block.
/// </summary>
/// <param name="slots">The slots.</param>
/// <param name="sounding">How many sounded.</param>
/// <param name="generation">The generation.</param>
/// <param name="frames">The frames of the block, which starts at zero.</param>
/// <returns>The store after the block.</returns>
let private rememberedAfter slots sounding generation frames =
    let before = storeStarted slots
    let after = HeadStateStore.spare before
    let dry = voicedStore slots sounding generation 0L 0L frames true
    let left = Array.zeroCreate<float32> frames
    let right = Array.zeroCreate<float32> frames

    match HeadRenderer.renderStore before after dry (stillHead 0.0 0.0 0.0 (orientation 1.0 0.0 0.0 0.0) 0L (int64 frames)) (workspaceOfStore before frames) (Span<float32>(left)) (Span<float32>(right)) with
    | Ok() -> after
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// A render through the store entry, the state read from one store and written into another and the dry voices and the bed read from a dry store, allocates no byte, for one to sixty-four slots, with a bed or none, whatever the block's length: the source has no list, option, closure, array, record or box on the path of a sample or of a block.
/// </summary>
/// <remarks>
/// The figure is exact with tiered compilation off, which this project sets in its project file (PITFALLS T-022); under the default tiering it is an upper bound. The test runs in the collection that runs alone.
/// </remarks>
[<Fact>]
let ``a render through the store entry allocates no byte for one to sixty-four slots`` () =
    let identity = orientation 1.0 0.0 0.0 0.0

    let measured =
        [ for slots in [ 1; 2; 3; 8; 33; 64 ] do
              for sounding in [ 0; 1; slots / 2; slots ] |> List.distinct do
                  for frames in [ 1; 2; 128 ] do
                      for withBed in [ true; false ] do
                          let before = storeStarted slots
                          let dry = voicedStore slots sounding 1 0L 0L frames withBed
                          slots, sounding, frames, withBed, bytesOfStoreRender before dry (stillHead 0.0 0.0 0.0 identity 0L (int64 frames)) ]

    same [] (measured |> List.filter (fun (_, _, _, _, bytes) -> bytes <> 0L))

/// <summary>
/// A render in which the slots' tails play out (every slot Silent after a block in which they sounded, a remembered tail and a delay slewing towards the geometry of a head that moves) allocates no byte, for one to sixty-four slots.
/// </summary>
[<Fact>]
let ``a render that plays tails out through the store entry allocates no byte`` () =
    let measured =
        [ for slots in [ 1; 3; 64 ] do
              let before = rememberedAfter slots slots 1 64
              let dry = voicedStore slots 0 1 0L 64L 40 true
              slots, bytesOfStoreRender before dry (trajectoryOfScenario 64 40) ]

    same [] (measured |> List.filter (fun (_, bytes) -> bytes <> 0L))

/// <summary>
/// A render across a slot's reuse (a new generation whose first frame is inside the block, over the memory of the generation before it, that sounded and whose tail is still held) allocates no byte, and so does the one after it, in the same generation.
/// </summary>
[<Fact>]
let ``a render across a slot's reuse through the store entry allocates no byte`` () =
    let measured =
        [ for slots in [ 1; 3; 64 ] do
              let before = rememberedAfter slots slots 1 64
              let reused = voicedStore slots slots 2 80L 64L 40 true
              let after = HeadStateStore.spare before
              let continued = voicedStore slots slots 2 80L 104L 40 false
              let left = Array.zeroCreate<float32> 40
              let right = Array.zeroCreate<float32> 40

              match HeadRenderer.renderStore before after reused (trajectoryOfScenario 64 40) (workspaceOfStore before 40) (Span<float32>(left)) (Span<float32>(right)) with
              | Ok() -> ()
              | Error fault -> failwith $"refused: %A{fault}"

              slots, bytesOfStoreRender before reused (trajectoryOfScenario 64 40), bytesOfStoreRender after continued (trajectoryOfScenario 104 40) ]

    same [] (measured |> List.filter (fun (_, reuse, after) -> reuse <> 0L || after <> 0L))

/// <summary>
/// A refused call may allocate (it makes its fault), but a call that is not refused allocates nothing even when the call before it was refused.
/// </summary>
[<Fact>]
let ``a render after a refused one allocates no byte`` () =
    let before = storeStarted 4
    let after = HeadStateStore.spare before
    let dry = voicedStore 4 4 1 0L 0L 32 true
    let workspace = workspaceOfStore before 32
    let left = Array.zeroCreate<float32> 32
    let right = Array.zeroCreate<float32> 32
    let trajectory = stillHead 0.0 0.0 0.0 (orientation 1.0 0.0 0.0 0.0) 0L 32L

    let attempt output =
        match HeadRenderer.renderStore before after dry trajectory workspace (Span<float32>(left, 0, output)) (Span<float32>(right)) with
        | Ok() -> true
        | Error _ -> false

    let refused = ref false
    let warmed = ref false
    let measuredCall = ref false

    let prepare () =
        refused.Value <- attempt 5
        warmed.Value <- attempt 32
        fun () -> measuredCall.Value <- attempt 32

    let bytes = leastBytesOf prepare
    same false refused.Value
    same true warmed.Value
    same true measuredCall.Value
    same 0L bytes
