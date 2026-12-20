module Fonia.Device.Tests.PlayerTests

open System
open System.Threading
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
open Fonia.Output
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// A player started, or a failed test when it is refused.
/// </summary>
/// <param name="settings">The settings.</param>
/// <param name="engine">The engine.</param>
/// <param name="device">The device.</param>
/// <returns>The player.</returns>
let private started settings engine device =
    match Player.start settings (LateStage.identity ()) engine device with
    | Ok player -> player
    | Error fault -> failwith $"the player was refused: %A{fault}"

/// <summary>
/// A player stopped, or a failed test when it is refused.
/// </summary>
/// <param name="player">The player.</param>
/// <returns>The final engine and the journal not yet taken.</returns>
let private stopped player =
    match Player.stop player with
    | Ok ended -> ended
    | Error fault -> failwith $"the player could not stop: %A{fault}"

/// <summary>
/// A script of blocks, the sizes repeated until a number of frames is reached.
/// </summary>
/// <param name="sizes">The sizes in turn.</param>
/// <param name="frames">The frames asked for at least.</param>
/// <returns>The blocks.</returns>
let private blocksOf sizes frames =
    let rec go asked blocks index =
        match asked >= frames with
        | true -> List.rev blocks
        | false ->
            let size = List.item (index % List.length sizes) sizes
            go (asked + size) (size :: blocks) (index + 1)

    go 0 [] 0

/// <summary>
/// With every event entered before the start, what the device received through the thread, the ring and the late stage is the stored score's samples from the first frame, bit for bit, whatever the device's block sizes, whatever lengths the ring and the largest block have, and the journal the player records is the stored one.
/// </summary>
/// <param name="name">The score.</param>
/// <param name="ring">The ring's length.</param>
/// <param name="largest">The largest block.</param>
/// <param name="sizes">The device's block sizes in turn.</param>
[<Theory>]
[<InlineData("chord", 1000, 128, "1")>]
[<InlineData("chord", 64, 64, "100;1000")>]
[<InlineData("ramps", 4096, 512, "7;13;1;999")>]
[<InlineData("steals", 333, 100, "480")>]
[<InlineData("replace", 8, 3, "5;2;11")>]
[<InlineData("echo-release", 1, 1, "1;2")>]
[<InlineData("echo-release", 5000, 4096, "4000;3;4001")>]
let ``a stored score played through the thread gives the stored samples and journal`` name ring largest (sizes: string) =
    let _, engine, _, total = storedScore name
    let blocks = blocksOf (sizes.Split ';' |> List.ofArray |> List.map int) (min total 6000)
    let simulation = deviceAsking blocks
    let settings = Player.settings monoLayout ring largest
    let player = started settings engine simulation.Device
    let _, journal = stopped player
    let heard = received (simulation.Heard())
    Assert.True(heard.Length > 0, "the device heard nothing")
    sameSamples (Array.sub (storedSamplesOf name) 0 heard.Length) heard
    same (storedJournalOf name |> List.map byName |> List.truncate (List.length journal.Entries)) (linesOf journal)

/// <summary>
/// Events sent while the player runs, some late and some ahead, give a run whose journal replayed offline gives, bit for bit, the samples the device received, whatever the device's blocks; every event is journalled once, with the sample asked for never after the one it took.
/// </summary>
/// <param name="sizes">The device's block sizes in turn.</param>
[<Theory>]
[<InlineData("1")>]
[<InlineData("7;13;1;999")>]
[<InlineData("3000")>]
let ``the journal of a live run replayed offline gives what the device received`` (sizes: string) =
    let engine, lent = emptyEngine ()
    let device, held = drivenDevice ()
    let player = started (Player.settings monoLayout 512 128) engine device
    let source = (held ()).Value
    let sizes = sizes.Split ';' |> List.ofArray |> List.map int

    let send event =
        Player.send [ event ] player |> Result.defaultWith (fun fault -> failwith $"%A{fault}")

    send (ev 0L 1L (Score.start 1 1 [ "pitch", 440.0 ]))
    send (ev 700L 2L (Score.start 1 2 [ "pitch", 660.0 ]))
    let first = pull source sizes 1500 []
    send (ev 100L 3L (Score.set 1 "pitch" 550.0))
    send (ev 2000L 4L (Score.release 2))
    send (ev 100000L 5L (Score.release 1))
    let all = pull source sizes 4000 first |> Array.ofList |> Array.truncate 4000

    let entries = ResizeArray()
    eventually "four events journalled" (fun () ->
        entries.AddRange (Player.takeJournal player).Entries
        entries.Count >= 4)

    let _, remainder = stopped player
    let journal = { Entries = List.ofSeq entries @ remainder.Entries }
    same 4 (List.length journal.Entries)

    for entry in journal.Entries do
        match entry with
        | Applied landed -> Assert.True(landed.Requested <= landed.Effective.At)
        | Refused(landed, _) -> Assert.True(landed.Requested <= landed.Effective.At)
        | Stole(_, _) -> ()
        | Admitted _ -> ()
        | AdmissionRefused _ -> ()
        | Withdrew(_, _) -> ()

    same 4000 all.Length
    let replay, _ = replayed lent engine journal all.Length
    sameSamples replay all
