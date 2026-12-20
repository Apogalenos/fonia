module Fonia.Device.Tests.WithdrawLoopTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Device
open Fonia.Device.Tests.AdmissionSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport

let private total = 32000

let private fourth = TargetInstance(InstanceId 4L)

/// <summary>
/// The withdrawal of the fourth instance, placed after its start and before its release.
/// </summary>
/// <param name="preroll">The shift of the piece.</param>
/// <returns>The event.</returns>
let private withdrawalAfter preroll =
    ev (preroll + 10000L) 100L (WithdrawPending(Set.ofList [ fourth ]))

/// <summary>
/// The piece without the release of the fourth instance, which the withdrawal drops.
/// </summary>
/// <param name="preroll">The shift of the piece.</param>
/// <returns>The events.</returns>
let private withoutRelease preroll =
    pieceAfter preroll |> List.filter (fun scheduled -> scheduled.Sequence <> 12L)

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
/// The entries without those of the withdrawal.
/// </summary>
/// <param name="made">The run.</param>
/// <returns>The entries.</returns>
let private withoutWithdrawal made =
    made.RunEntries
    |> List.filter (fun entry ->
        match entry with
        | Applied landed -> not landed.Effective.Event.IsWithdrawPending
        | Withdrew(_, _) -> false
        | Refused(_, _) -> true
        | Stole(_, _) -> true
        | Admitted _ -> true
        | AdmissionRefused _ -> true)

/// <summary>
/// A withdrawal entered at the start, or arriving at the turn before, at or after the one that renders its sample, leaves the events before it: the samples are those of the piece written without the later release of its target, bit for bit, at two block sizes.
/// </summary>
/// <param name="block">The block size.</param>
[<Theory>]
[<InlineData(7)>]
[<InlineData(128)>]
let ``a withdrawal through the render loop leaves exactly the events before it`` block =
    let reference = run block (withoutRelease 0L) (fun _ -> [])
    let latest = int ((withdrawalAfter 0L).At / 1L<sample>) / block

    for arrival in [ None; Some 0; Some(max 0 (latest - 1)); Some latest ] do
        let entered, arrivals =
            match arrival with
            | None -> withdrawalAfter 0L :: pieceAfter 0L, (fun _ -> [])
            | Some turn -> pieceAfter 0L, (fun number -> if number = turn then [ Events [ withdrawalAfter 0L ] ] else [])

        let made = run block entered arrivals
        sameSamples reference.RunSamples made.RunSamples
        same (withoutWithdrawal reference) (withoutWithdrawal made)
        same [ 100L ] (made.RunEntries |> List.choose (function Withdrew(sequence, _) -> Some sequence | _ -> None))

    let kept = run block (pieceAfter 0L) (fun _ -> [])
    same false (reference.RunSamples = kept.RunSamples)

/// <summary>
/// A player given the piece and, while it runs, a withdrawal of one instance, gives the device exactly the samples of the piece without that instance's later release.
/// </summary>
[<Fact>]
let ``a player that is sent a withdrawal gives the samples of the piece without the dropped events`` () =
    let preroll = 4000L
    let engine = Engine.enter (pieceAfter preroll) (engineHolding (compiled ()))
    let device, held = drivenDevice ()

    match Player.start (Player.settings monoLayout 1024 128) (LateStage.identity ()) engine device with
    | Error fault -> failwith $"the player was refused: %A{fault}"
    | Ok player ->
        let source = (held ()).Value
        Player.send [ withdrawalAfter preroll ] player |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
        let heard = pull source [ 100 ] 30000 [] |> Array.ofList

        let ended, journal = Player.stop player |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
        ignore ended
        let reference = run 128 (withoutRelease preroll) (fun _ -> [])
        sameSamples (Array.sub reference.RunSamples 0 30000) (Array.sub heard 0 30000)
        same [ 100L ] (Journal.withdrawals journal |> List.map fst)
