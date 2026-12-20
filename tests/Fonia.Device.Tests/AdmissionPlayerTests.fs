module Fonia.Device.Tests.AdmissionPlayerTests

open System
open System.Threading
open System.Threading.Tasks
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Device
open Fonia.Device.Tests.AdmissionSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Device.Tests
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport

let private preroll = 4000L

let private frames = 30000

/// <summary>
/// Starts a player over an engine on a device the test drives.
/// </summary>
/// <param name="settings">The player's settings.</param>
/// <param name="engine">The engine.</param>
/// <returns>The player and the source the device pulls from.</returns>
let private started settings engine =
    let device, held = drivenDevice ()

    match Player.start settings (LateStage.identity ()) engine device with
    | Ok player -> player, (held ()).Value
    | Error fault -> failwith $"the player was refused: %A{fault}"

/// <summary>
/// Stops a player.
/// </summary>
/// <param name="player">The player.</param>
/// <returns>The engine it ended with and the journal not yet taken.</returns>
let private halted player =
    match Player.stop player with
    | Ok ended -> ended
    | Error fault -> failwith $"the player could not stop: %A{fault}"

/// <summary>
/// The piece shifted by the pre-roll, given whole to an engine that holds every definition, rendered offline.
/// </summary>
/// <returns>The samples.</returns>
let private reference () =
    let engine = Engine.enter (pieceAfter preroll) (engineHolding (compiled ()))

    match Lent.make 128 24 engine with
    | Error refused -> failwith $"%A{refused}"
    | Ok lent -> (drive 128 frames (fun _ -> []) lent engine).RunSamples

/// <summary>
/// A player started with the first events of the shifted piece and the definitions they need, to which the rest of the events and the other definitions are admitted while it runs, gives the device exactly the samples of the piece given whole, for the cuts at the first event, between two events at one sample, in the middle, at the last event and beyond it, and device blocks of two patterns.
/// </summary>
/// <param name="cut">How many events are in the first half.</param>
/// <param name="sizes">The sizes of the blocks the device asks for.</param>
[<Theory>]
[<InlineData(0, 64)>]
[<InlineData(1, 64)>]
[<InlineData(5, 64)>]
[<InlineData(9, 100)>]
[<InlineData(12, 100)>]
[<InlineData(13, 64)>]
let ``a player given the second half of a piece while it runs gives the samples of the piece whole`` cut size =
    let first, second = pieceAfter preroll |> List.splitAt cut
    let needed = neededBy first
    let engine = Engine.enter first (engineHolding (definitionsOfKeys needed))
    let player, source = started (Player.settings monoLayout 1024 128) engine

    match definitionsBesides needed with
    | [] -> ()
    | rest -> Player.admit rest player |> Result.defaultWith (fun fault -> failwith $"the admission was refused: %A{fault}")

    Player.send second player |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    let heard = pull source [ size ] frames [] |> Array.ofList
    let ended, journal = halted player

    sameSamples (reference ()) (Array.sub heard 0 frames)

    let admitted = Journal.admissions journal
    same (if List.isEmpty (definitionsBesides needed) then 0 else 1) (List.length admitted)
    same [] (Journal.refusals journal)
    ignore ended

/// <summary>
/// An admission that cannot be made, or that the reserve cannot hold, is a typed refusal on the caller's side and changes nothing; a stopped player refuses too.
/// </summary>
[<Fact>]
let ``a player refuses an admission it cannot take with a typed fault`` () =
    let engine = engineHolding (definitionsOfKeys [ keyOf 1L 1 ])
    let player, _ = started { Player.settings monoLayout 1024 128 with Admissible = 2 } engine
    let admit keys = Player.admit (definitionsOfKeys keys) player

    same true (match Player.admit [] player with Error(AdmissionNotMade AdmitsNothing) -> true | _ -> false)
    same true (match admit [ keyOf 1L 1 ] with Error(ReserveNotTaken(KeyAlreadyReserved key)) -> key = keyOf 1L 1 | _ -> false)
    same true (match admit [ keyOf 2L 1; keyOf 3L 1; keyOf 4L 1 ] with Error(ReserveNotTaken(ReserveExceeded(3, 2))) -> true | _ -> false)
    same true (admit [ keyOf 2L 1 ] = Ok())
    same true (match admit [ keyOf 2L 1 ] with Error(ReserveNotTaken(KeyAlreadyReserved key)) -> key = keyOf 2L 1 | _ -> false)
    same true (admit [ keyOf 3L 1 ] = Ok())
    same true (match admit [ keyOf 4L 1 ] with Error(ReserveNotTaken(ReserveExceeded(1, 0))) -> true | _ -> false)

    let _, journal = halted player
    same [ [ keyOf 2L 1 ]; [ keyOf 3L 1 ] ] (Journal.admissions journal)
    same true (match admit [ keyOf 4L 1 ] with Error AlreadyStopped -> true | Error(ReserveNotTaken _) -> true | _ -> false)

/// <summary>
/// A plan compiled for another rate is refused where the admission is made.
/// </summary>
[<Fact>]
let ``a player refuses a plan compiled for another rate`` () =
    let engine = engineHolding (definitionsOfKeys [ keyOf 1L 1 ])
    let player, _ = started (Player.settings monoLayout 1024 128) engine

    let other =
        match Score.definitions 44100 [ Score.definition 9 1 0.01 (Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 220.0)) ] with
        | Ok made -> Definitions.toList made
        | Error faults -> failwith $"%A{faults}"

    same true (match Player.admit other player with Error(AdmissionNotMade(NotAdmitted(AdmitRateDiffers key))) -> key = keyOf 9L 1 | _ -> false)
    halted player |> ignore

/// <summary>
/// Several threads admit the same definition at once, for fifty players: exactly one of them is taken each time and the others are refused as the key already reserved.
/// </summary>
[<Fact>]
let ``of several threads admitting one key exactly one is taken`` () =
    let race () =
        let engine = engineHolding (definitionsOfKeys [ keyOf 1L 1 ])
        let player, _ = started (Player.settings monoLayout 256 64) engine
        let gate = new Barrier 6

        let results =
            [ for _ in 1..6 ->
                  Task.Run(fun () ->
                      gate.SignalAndWait() |> ignore
                      Player.admit (definitionsOfKeys [ keyOf 2L 1 ]) player) ]
            |> List.map _.Result

        let _, journal = halted player
        gate.Dispose()
        List.filter (fun result -> result = Ok()) results |> List.length, List.length (Journal.admissions journal)

    for _ in 1..50 do
        same (1, 1) (race ())

/// <summary>
/// A player of placed sound takes an admission as a player of one channel does: the definitions are added while it plays, a refused one is refused on the caller's side, and the journal holds the admission.
/// </summary>
[<Fact>]
let ``a player of placed sound takes an admission`` () =
    let engine = Engine.enter [] (engineHolding (definitionsOfKeys [ keyOf 1L 1 ]))
    let device, held = PlacedSupport.drivenStereoDevice ()

    match Player.startPlaced (PlacedSupport.placedHeadphones ()) engine device with
    | Error fault -> failwith $"the placed player was refused: %A{fault}"
    | Ok player ->
        let source = (held ()).Value

        same true (Player.admit (definitionsOfKeys [ keyOf 2L 1 ]) player = Ok())
        same true (match Player.admit (definitionsOfKeys [ keyOf 2L 1 ]) player with Error(ReserveNotTaken(KeyAlreadyReserved _)) -> true | _ -> false)
        Player.send [ ev 500L 1L (Score.start 2 1 []) ] player |> Result.defaultWith (fun fault -> failwith $"%A{fault}")

        let heard =
            [ 1..40 ]
            |> List.sumBy (fun _ ->
                let block = Array.create 128 99.0f
                System.Threading.Thread.Sleep 1
                source.Fill(Span<float32>(block)))

        Assert.True(heard > 0)
        let ended, journal = halted player
        same [ [ keyOf 2L 1 ] ] (Journal.admissions journal)
        same [ keyOf 1L 1; keyOf 2L 1 ] (Engine.definitionKeys ended)
