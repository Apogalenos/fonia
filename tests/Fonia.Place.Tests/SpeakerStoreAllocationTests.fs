[<Xunit.Collection("allocation")>]
module Fonia.Place.Tests.SpeakerStoreAllocationTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.SpeakerSupport
open Fonia.Place.Tests.StoreSupport
open Fonia.Tests.Allocation

/// <summary>
/// The bytes the thread allocates in one render of the scenario's block of some frames from a store larger than the block, as the least of three readings after the same render ran once.
/// </summary>
/// <param name="name">The layout.</param>
/// <param name="frames">The block's frames, at most 120.</param>
/// <param name="crossing">Whether a change of layout is in progress during the block.</param>
/// <returns>The bytes.</returns>
let private bytesOfStoreRender name frames crossing =
    let waiting = speakerStarted (standard name)

    let state =
        if crossing then
            match SpeakerRenderer.change waiting (standard "seven-one-windows") 50 with
            | Ok changed -> changed
            | Error fault -> failwith $"refused: %A{fault}"
        else
            waiting

    let store = madeStore 5 128
    fillStore 0L frames (singleRampSlots 0 frames) (bedCut 0 frames) store
    let trajectory = stillHead 0.25 0.0 -0.5 (facingForward ()) 0L (int64 frames)
    let output = Array.zeroCreate<float32> (frames * 8)

    let once () =
        match SpeakerRenderer.renderStore state store trajectory (Span<float32>(output)) with
        | Rendered _ -> ()
        | Refused fault -> failwith $"refused: %A{fault}"

    bytesOf once

/// <summary>
/// A render from a store allocates no byte, counted from the source: the reader is a struct holding the store, every read is a span-free point read or a struct option, the state and result are structs. Zero needs no tiering setting.
/// </summary>
[<Fact>]
let ``a render from a store allocates nothing whatever the layout, the block, the bed and a change in progress`` () =
    let measured =
        [ for name in [ "mono"; "stereo"; "quadraphonic"; "five-one"; "seven-one-windows" ] do
              for frames in [ 1; 2; 30; 64; 120 ] do
                  name, frames, false, bytesOfStoreRender name frames false
          for frames in [ 1; 64; 120 ] do
              "seven-one", frames, true, bytesOfStoreRender "seven-one" frames true ]

    same [] (measured |> List.filter (fun (_, _, _, bytes) -> bytes <> 0L))

/// <summary>
/// A render from a store against a listener who moves and turns allocates nothing either.
/// </summary>
[<Fact>]
let ``a render from a store against a moving, turning listener allocates nothing`` () =
    let state = speakerStarted (standard "five-one")
    let store = madeStore 5 128
    fillStore 0L 120 (singleRampSlots 0 120) (bedCut 0 120) store
    let trajectory = Fonia.Place.Tests.HeadScenario.trajectoryOfScenario 0 120
    let output = Array.zeroCreate<float32> (120 * 6)

    let once () =
        match SpeakerRenderer.renderStore state store trajectory (Span<float32>(output)) with
        | Rendered _ -> ()
        | Refused fault -> failwith $"refused: %A{fault}"

    same 0L (bytesOf once)
