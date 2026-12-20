module Fonia.Place.Tests.StoreSupport

open System
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.SpeakerSupport

/// <summary>
/// A store of a size that must be accepted.
/// </summary>
/// <param name="slots">The slots.</param>
/// <param name="capacity">The capacity.</param>
/// <returns>The store.</returns>
let madeStore slots capacity =
    match DryStore.make slots capacity with
    | Ok made -> made
    | Error refused -> failwith $"the store of the test was refused: %A{refused}"

/// <summary>
/// Fills a store with the content of a list of slots whose voices have one segment each, and a bed.
/// </summary>
/// <param name="first">The first frame on the sample clock.</param>
/// <param name="count">The frames of the block.</param>
/// <param name="slots">The slots, as many as the store has or fewer.</param>
/// <param name="bed">The bed, one sample a frame, or an empty array for a bed of silence.</param>
/// <param name="store">The store, written.</param>
let fillStore first count slots bed store =
    match DryStore.start first count store with
    | Ok() -> ()
    | Error refused -> failwith $"the block of the test was refused: %A{refused}"

    let bedSpan = DryStore.bedToWrite store

    for frame in 0 .. count - 1 do
        bedSpan[frame] <- if Array.isEmpty bed then 0.0f else Array.item frame bed

    slots
    |> List.iteri (fun slot content ->
        match content with
        | Silent -> ()
        | Sounding voice ->
            match voice.VoiceMotion with
            | [ segment ] ->
                match DryStore.voice slot voice.VoiceGeneration first segment.SegmentRamp store with
                | Ok() -> voice.VoiceDry.AsSpan().CopyTo(DryStore.dryToWrite slot store)
                | Error refused -> failwith $"the voice of the test was refused: %A{refused}"
            | _ -> failwith "a store holds one ramp for each voice")

/// <summary>
/// Renders one block through a store and the entry a device calls.
/// </summary>
/// <param name="state">The state before.</param>
/// <param name="store">The store, filled here.</param>
/// <param name="first">The first frame.</param>
/// <param name="slots">The slots, one segment each.</param>
/// <param name="bed">The bed, or none.</param>
/// <param name="listener">The listener's place.</param>
/// <param name="turned">The listener's orientation.</param>
/// <param name="count">The number of frames.</param>
/// <returns>The next state and the block's output.</returns>
let renderStoreBlock state store first slots bed listener turned count =
    fillStore (int64 first) count slots bed store
    let output = Array.zeroCreate<float32> (count * SpeakerRenderer.channels state)
    let x, y, z = listener
    let trajectory = stillHead x y z turned (int64 first) (int64 count)

    match SpeakerRenderer.renderStore state store trajectory (Span<float32>(output)) with
    | Rendered next -> next, output
    | Refused fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The scenario's slots with the circling voice's motion as one ramp, which a store can hold.
/// </summary>
/// <param name="first">The first frame.</param>
/// <param name="count">The frames.</param>
/// <returns>The five slots.</returns>
let singleRampSlots first count =
    scenarioSlots first count
    |> List.mapi (fun slot content ->
        match content with
        | Silent -> Silent
        | Sounding voice when slot = 0 -> Sounding(voiceOf 1 voice.VoiceDry (diamondRamp 1))
        | Sounding voice -> Sounding voice)

/// <summary>
/// Renders the scenario's 120 frames through one store, in blocks cut where asked and at 30, 60 and 90 where the circling voice changes ramp.
/// </summary>
/// <param name="start">The state before the first block.</param>
/// <param name="turned">The listener's orientation.</param>
/// <param name="withBed">Whether the bed sounds.</param>
/// <param name="changes">Changes asked before the block that starts at a frame: the frame, the new arrangement, the fade's frames.</param>
/// <param name="cuts">The frames at which a new block starts, inside 1 to 119.</param>
/// <returns>The output and the final state.</returns>
let renderScenarioThroughStore start turned withBed changes cuts =
    let store = madeStore 5 128
    let allCuts = (cuts @ [ 30; 60; 90 ]) |> List.distinct |> List.sort
    let starts = 0 :: allCuts
    let ends = allCuts @ [ 120 ]

    let state, outputs =
        List.zip starts ends
        |> List.fold
            (fun (state, outputs) (first, stop) ->
                let count = stop - first

                let asked =
                    changes
                    |> List.fold
                        (fun held (at, layout, frames) ->
                            if at = first then
                                match SpeakerRenderer.change held layout frames with
                                | Ok changed -> changed
                                | Error fault -> failwith $"change refused: %A{fault}"
                            else
                                held)
                        state

                let next, output =
                    renderStoreBlock asked store first (scenarioSlots first count) (if withBed then bedCut first count else [||]) (scenarioListener ()) turned count

                next, outputs @ [ output ])
            (start, [])

    { StreamOutput = Array.concat outputs
      StreamState = state }

/// <summary>
/// The parts of a change of layout that tests compare.
/// </summary>
/// <param name="fade">The fade of a state.</param>
/// <returns>A number for the case, the start frame and the frames.</returns>
let fadeShape fade =
    match fade with
    | Settled -> 0, 0L, 0
    | PendingCrossing(_, frames) -> 1, 0L, frames
    | PendingEntry frames -> 2, 0L, frames
    | Crossing(_, start, frames) -> 3, start, frames
    | Entering(start, frames) -> 4, start, frames
