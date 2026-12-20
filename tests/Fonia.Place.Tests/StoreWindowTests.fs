module Fonia.Place.Tests.StoreWindowTests

open System
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.HeadScenario
open Fonia.Place.Tests.SpeakerSupport
open Fonia.Place.Tests.StoreSupport
open Fonia.Place.Tests.HeadStoreSupport

/// <summary>
/// The windows a list of cut frames makes of a store of some frames, as pairs of an offset and a count.
/// </summary>
/// <param name="frames">The frames of the store.</param>
/// <param name="cuts">The cut frames, any numbers: those outside one to frames less one are dropped, the rest sorted and made distinct.</param>
/// <returns>Consecutive windows that together are the whole store.</returns>
let private windowsOf frames cuts =
    let inside = cuts |> List.filter (fun cut -> cut > 0 && cut < frames) |> List.distinct |> List.sort
    List.zip (0 :: inside) (inside @ [ frames ]) |> List.map (fun (first, stop) -> first, stop - first)

/// <summary>
/// The thirty frames of the scenario's voices as one store, filled and ready.
/// </summary>
/// <returns>The store.</returns>
let private speakerStore () =
    let store = madeStore 5 64
    StoreSupport.fillStore 0L 30 (singleRampSlots 0 30) (bedCut 0 30) store
    store

/// <summary>
/// Renders the speaker store in the given windows, the state passed on from one window to the next.
/// </summary>
/// <param name="layout">The name of the standard layout.</param>
/// <param name="windows">Consecutive windows of the thirty frames.</param>
/// <returns>The output of all the windows, joined, and the state after the last.</returns>
let private speakerInWindows layout windows =
    let store = speakerStore ()
    let channels = SpeakerRenderer.channels (speakerStarted (standard layout))
    let trajectory = stillHead 0.25 0.0 -0.5 (facingForward ()) 0L 30L

    let state, outputs =
        windows
        |> List.fold
            (fun (state, outputs) (offset, count) ->
                let output = Array.zeroCreate<float32> (count * channels)

                match SpeakerRenderer.renderWindow state store offset count trajectory (Span<float32>(output)) with
                | Rendered next -> next, outputs @ [ output ]
                | Refused fault -> failwith $"refused: %A{fault}")
            (speakerStarted (standard layout), [])

    Array.concat outputs |> Array.map patternOf, state

/// <summary>
/// Over generated cuts, rendering a store in consecutive windows gives the loudspeakers the same bits and the same next frame as rendering it whole.
/// </summary>
[<Property(MaxTest = 60)>]
let ``loudspeakers render a store in any windows to the bits of the whole store`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (Gen.elements (fiveLayouts ())) (Gen.listOf (Gen.choose (0, 31))))) (fun (layout, cuts) ->
        let whole, wholeState = speakerInWindows layout [ 0, 30 ]
        let cut, cutState = speakerInWindows layout (windowsOf 30 cuts)
        same whole cut
        same (SpeakerRenderer.next wholeState) (SpeakerRenderer.next cutState)
        true)

/// <summary>
/// Windows of one frame, one frame then the rest, the rest then one frame and a window of no frames are the whole store's bits.
/// </summary>
[<Fact>]
let ``loudspeakers render a store in windows of one frame and at its two ends to the bits of the whole store`` () =
    let whole, _ = speakerInWindows "five-one" [ 0, 30 ]
    same whole (fst (speakerInWindows "five-one" (List.init 30 (fun frame -> frame, 1))))
    same whole (fst (speakerInWindows "five-one" [ 0, 1; 1, 29 ]))
    same whole (fst (speakerInWindows "five-one" [ 0, 29; 29, 1 ]))
    same whole (fst (speakerInWindows "five-one" [ 0, 0; 0, 30 ]))

/// <summary>
/// A window that leaves the store is refused with its numbers and writes nothing.
/// </summary>
[<Fact>]
let ``a window outside the store is refused for loudspeakers`` () =
    let store = speakerStore ()
    let output = Array.create 64 7.0f
    let trajectory = stillHead 0.25 0.0 -0.5 (facingForward ()) 0L 30L

    for offset, count in [ -1, 3; 29, 2; 31, 1; 0, 31; 5, -1 ] do
        match SpeakerRenderer.renderWindow (speakerStarted (standard "stereo")) store offset count trajectory (Span<float32>(output)) with
        | Refused(SpeakerFault.WindowOutsideStore(found, counted, frames)) ->
            same (offset, count, 30) (found, counted, frames)
            same true (output |> Array.forall (fun sample -> sample = 7.0f))
        | Refused fault -> failwith $"another fault: %A{fault}"
        | Rendered _ -> failwith "rendered a window outside the store"

/// <summary>
/// The scenario's 300 frames as one store with the bed, rendered by the head renderer in the given windows, the two state stores used in turn.
/// </summary>
/// <param name="windows">Consecutive windows of the 300 frames.</param>
/// <returns>The left and the right channel joined, and what the slots remember after the last window.</returns>
let private headInWindows windows =
    let block = blockOfScenario false 0 300
    let bed = generated 6L 300
    let store = dryStoreOf 3 300
    fillStore block bed store
    let trajectory = trajectoryOfScenario 0 300

    let last, _, lefts, rights =
        windows
        |> List.fold
            (fun (before, after, lefts, rights) (offset, count) ->
                let left = Array.zeroCreate<float32> count
                let right = Array.zeroCreate<float32> count

                match HeadRenderer.renderWindow before after store offset count trajectory (workspaceOfStore before 300) (Span<float32>(left)) (Span<float32>(right)) with
                | Ok() -> after, before, lefts @ [ left ], rights @ [ right ]
                | Error fault -> failwith $"refused: %A{fault}")
            (storeStarted 3, HeadStateStore.spare (storeStarted 3), [], [])

    bitsOf (Array.concat lefts), bitsOf (Array.concat rights), memoriesAsNumbers (HeadStateStore.toState last)

/// <summary>
/// Over generated cuts, rendering a store in consecutive windows gives the headphones the same bits and the same memory of every slot as rendering it whole, voices beginning in any window.
/// </summary>
[<Property(MaxTest = 40)>]
let ``headphones render a store in any windows to the bits of the whole store`` () =
    let whole = headInWindows [ 0, 300 ]

    Prop.forAll (Arb.fromGen (Gen.listOf (Gen.choose (0, 301)))) (fun cuts ->
        same whole (headInWindows (windowsOf 300 cuts))
        true)

/// <summary>
/// Windows of one frame over the first stretch, one frame then the rest and the rest then one frame are the whole store's bits.
/// </summary>
[<Fact>]
let ``headphones render a store in windows of one frame and at its two ends to the bits of the whole store`` () =
    let whole = headInWindows [ 0, 300 ]
    same whole (headInWindows (List.init 60 (fun frame -> frame, 1) @ [ 60, 240 ]))
    same whole (headInWindows [ 0, 1; 1, 299 ])
    same whole (headInWindows [ 0, 299; 299, 1 ])

/// <summary>
/// A window that leaves the store, or has no frames, is refused with its numbers and writes neither the channels nor the state store.
/// </summary>
[<Fact>]
let ``a window outside the store is refused for headphones`` () =
    let store = dryStoreOf 3 300
    fillStore (blockOfScenario false 0 300) [||] store
    let before = storeStarted 3
    let after = HeadStateStore.spare before
    let left = Array.create 300 7.0f
    let right = Array.create 300 7.0f

    for offset, count in [ -1, 3; 299, 2; 301, 1; 0, 301; 5, 0 ] do
        match HeadRenderer.renderWindow before after store offset count (trajectoryOfScenario 0 300) (workspaceOfStore before 300) (Span<float32>(left)) (Span<float32>(right)) with
        | Error(RenderFault.WindowOutsideStore(found, counted, frames)) -> same (offset, count, 300) (found, counted, frames)
        | Error fault -> failwith $"another fault: %A{fault}"
        | Ok() -> failwith "rendered a window outside the store"

    same true (Array.forall (fun sample -> sample = 7.0f) left)
    same 0 (HeadStateStore.toState after |> HeadRenderer.memories |> List.filter (fun memory -> memory <> Vacant) |> List.length)
