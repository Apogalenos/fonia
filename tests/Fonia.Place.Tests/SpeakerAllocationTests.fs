[<Xunit.Collection("allocation")>]
module Fonia.Place.Tests.SpeakerAllocationTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.SpeakerSupport
open Fonia.Tests.Allocation

/// <summary>
/// The bytes the thread allocates in one render of the scenario's block of some frames, as the least of three readings after the same render ran once.
/// </summary>
/// <param name="name">The layout, among them stereo whose gap behind it the scenario's circling voice crosses.</param>
/// <param name="frames">The block's frames, at most 120.</param>
/// <param name="crossing">Whether a change of layout is in progress during the block.</param>
/// <returns>The bytes.</returns>
let private bytesOfRender name frames crossing =
    let arrangement = standard name
    let waiting = speakerStarted arrangement

    let state =
        if crossing then
            match SpeakerRenderer.change waiting (standard "seven-one-windows") 50 with
            | Ok changed -> changed
            | Error fault -> failwith $"refused: %A{fault}"
        else
            waiting

    let block = blockOf frames 0L (scenarioSlots 0 frames)
    let trajectory = stillHead 0.25 0.0 -0.5 (facingForward ()) 0L (int64 frames)
    let bed = bedCut 0 frames
    let output = Array.zeroCreate<float32> (frames * 8)

    let once () =
        match SpeakerRenderer.render state block trajectory bed (Span<float32>(output)) with
        | Rendered _ -> ()
        | Refused fault -> failwith $"refused: %A{fault}"

    bytesOf once

/// <summary>
/// A render allocates no byte: the source has no list, closure, tuple, array, record or box on the path of a sample or of a block (the state is a struct, the result a struct union, the gains a struct), counted by reading the source before the run.
/// </summary>
[<Fact>]
let ``a render allocates nothing whatever the layout, the block and a change in progress`` () =
    let measured =
        [ for name in [ "mono"; "stereo"; "quadraphonic"; "five-one"; "seven-one-windows" ] do
              for frames in [ 1; 2; 30; 64; 120 ] do
                  name, frames, false, bytesOfRender name frames false
          for frames in [ 1; 64; 120 ] do
              "seven-one", frames, true, bytesOfRender "seven-one" frames true ]

    same [] (measured |> List.filter (fun (_, _, _, bytes) -> bytes <> 0L))

/// <summary>
/// A render against a listener who moves and turns (the head scenario's trajectory of three poses) allocates nothing either.
/// </summary>
[<Fact>]
let ``a render against a moving, turning listener allocates nothing`` () =
    let state = speakerStarted (standard "five-one")
    let block = blockOf 120 0L (scenarioSlots 0 120)
    let trajectory = Fonia.Place.Tests.HeadScenario.trajectoryOfScenario 0 120
    let bed = bedCut 0 120
    let output = Array.zeroCreate<float32> (120 * 6)

    let once () =
        match SpeakerRenderer.render state block trajectory bed (Span<float32>(output)) with
        | Rendered _ -> ()
        | Refused fault -> failwith $"refused: %A{fault}"

    same 0L (bytesOf once)
