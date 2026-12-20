module Fonia.Device.Tests.LevelLoopTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Device
open Fonia.Device.Tests.AdmissionSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport

let private total = 32000

/// <summary>
/// The level events of the piece: a held level on the first instance, a ramp on the fourth that runs through its release.
/// </summary>
/// <param name="preroll">The shift of the piece.</param>
/// <returns>The events, with sequence numbers above those of the piece.</returns>
let private levelsAfter preroll =
    [ ev (preroll + 6500L) 100L (SetLevel(TargetInstance(InstanceId 1L), 0.5f))
      ev (preroll + 9500L) 101L (RampLevel(TargetInstance(InstanceId 4L), 0.25f, 6000L<sample>)) ]

/// <summary>
/// A run of turns over an engine of every definition of the piece.
/// </summary>
/// <param name="block">The block size.</param>
/// <param name="events">The events entered at the start.</param>
/// <param name="arrivals">What arrives at the start of each turn.</param>
/// <returns>The run.</returns>
let private run block events arrivals =
    let engine = Engine.enter events (engineHolding (compiled ()))

    match Lent.make block 24 engine with
    | Error refused -> failwith $"%A{refused}"
    | Ok lent -> drive block total arrivals lent engine

/// <summary>
/// Level events entered at the start, or arriving at the turn that renders their sample or before it, give the same bits through the render loop, at two block sizes; and they change the sound.
/// </summary>
/// <param name="block">The block size.</param>
[<Theory>]
[<InlineData(7)>]
[<InlineData(128)>]
let ``level events arriving while the loop runs give the bits of the same events entered at the start`` block =
    let reference = run block (levelsAfter 0L @ pieceAfter 0L) (fun _ -> [])
    let first = int ((List.head (levelsAfter 0L)).At / 1L<sample>) / block

    for turn in [ 0; max 0 (first - 1); first ] do
        let made = run block (pieceAfter 0L) (fun number -> if number = turn then [ Events(levelsAfter 0L) ] else [])
        sameSamples reference.RunSamples made.RunSamples
        same reference.RunEntries made.RunEntries

    same false ((run block (pieceAfter 0L) (fun _ -> [])).RunSamples = reference.RunSamples)

/// <summary>
/// A player sent level events while it runs gives the device the samples of the piece with those events.
/// </summary>
[<Fact>]
let ``a player that is sent level events gives the samples of the piece with them`` () =
    let preroll = 4000L
    let engine = Engine.enter (pieceAfter preroll) (engineHolding (compiled ()))
    let device, held = drivenDevice ()

    match Player.start (Player.settings monoLayout 1024 128) (LateStage.identity ()) engine device with
    | Error fault -> failwith $"the player was refused: %A{fault}"
    | Ok player ->
        let source = (held ()).Value
        Player.send (levelsAfter preroll) player |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
        let heard = pull source [ 100 ] 30000 [] |> Array.ofList
        Player.stop player |> Result.defaultWith (fun fault -> failwith $"%A{fault}") |> ignore
        let reference = run 128 (levelsAfter preroll @ pieceAfter preroll) (fun _ -> [])
        sameSamples (Array.sub reference.RunSamples 0 30000) (Array.sub heard 0 30000)
