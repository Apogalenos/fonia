module Fonia.Device.Tests.PlayerConcurrencyTests

open System
open System.Threading
open System.Threading.Tasks
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Primitives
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
/// The sequence number an entry of a journal is for.
/// </summary>
/// <param name="entry">The entry.</param>
/// <returns>The sequence number, or none for a steal.</returns>
let private sequenceOf entry =
    match entry with
    | Applied landed -> Some landed.Effective.Sequence
    | Refused(landed, _) -> Some landed.Effective.Sequence
    | Stole(_, _) -> None
    | Admitted _ -> None
    | AdmissionRefused _ -> None
    | Withdrew(_, _) -> None

/// <summary>
/// Several threads send events while the player runs and the device pulls: every event is journalled exactly once, none is lost or applied twice, and the sample asked for is never after the one it took.
/// </summary>
/// <param name="senders">How many sending threads.</param>
/// <param name="each">How many events each sends.</param>
[<Theory>]
[<InlineData(2, 400)>]
[<InlineData(4, 300)>]
[<InlineData(8, 100)>]
let ``events sent from several threads while it runs are each applied exactly once`` senders each =
    let engine, _ = emptyEngine ()
    let device, held = drivenDevice ()
    let player = started (Player.settings monoLayout 256 64) engine device
    let source = (held ()).Value
    let gate = new ManualResetEventSlim(false)

    let work =
        [ for sender in 0 .. senders - 1 ->
              Task.Factory.StartNew(
                  Func<unit>(fun () ->
                      gate.Wait(TimeSpan.FromSeconds 60.0) |> ignore

                      for number in 0 .. each - 1 do
                          let sequence = int64 (sender * 100000 + number)

                          Player.send [ ev (int64 (number * 3)) sequence (Score.set 99 "pitch" 440.0) ] player
                          |> Result.defaultWith (fun fault -> failwith $"%A{fault}")),
                  TaskCreationOptions.LongRunning
              ) ]

    gate.Set()
    let entries = ResizeArray()
    let have = ref []
    let total = senders * each

    eventually "every event is journalled" (fun () ->
        have.Value <- pull source [ 37 ] (List.length have.Value + 500) have.Value
        entries.AddRange (Player.takeJournal player).Entries
        entries.Count >= total)

    work |> List.iter (fun task -> Assert.True(task.Wait(TimeSpan.FromSeconds 60.0), "a sending task did not end within a minute"))
    let _, remainder = (Player.stop player |> Result.defaultWith (fun fault -> failwith $"%A{fault}"))
    entries.AddRange remainder.Entries
    same total entries.Count

    let sequences = entries |> Seq.choose sequenceOf |> Seq.sort |> List.ofSeq

    same
        [ for sender in 0 .. senders - 1 do
              for number in 0 .. each - 1 -> int64 (sender * 100000 + number) ]
        sequences

    for entry in entries do
        match entry with
        | Refused(landed, reason) ->
            same Reason.UnknownInstance reason
            Assert.True(landed.Requested <= landed.Effective.At)
        | Applied landed -> Assert.True(landed.Requested <= landed.Effective.At)
        | Stole(_, _) -> ()
        | Admitted _ -> ()
        | AdmissionRefused _ -> ()
        | Withdrew(_, _) -> ()

/// <summary>
/// Two senders racing with events for the same sample and their own sequence numbers: with the render thread given no room until both have finished and it has taken two further turns (a turn takes the inbox before it asks for the room, so the second of them took every event; an event that arrives after a turn's take is late and belongs to a later turn, which a first version of this test forgot), the journal is in the engine's order of sample and sequence number, whichever sender won, in every one of fifty runs.
/// </summary>
[<Fact>]
let ``the journal does not depend on which sender won`` () =
    for _ in 1..50 do
        let engine, _ = emptyEngine ()
        let device, held = drivenDevice ()
        let open' = ref false
        let looks = ref 0

        let settings =
            { Player.settings monoLayout 256 64 with
                PrimeFrames = 0
                RoomSeen =
                    fun room ->
                        Interlocked.Increment(&looks.contents) |> ignore
                        if Volatile.Read(&open'.contents) then room else 0 }

        let player = started settings engine device
        let source = (held ()).Value
        let gate = new ManualResetEventSlim(false)

        let sender parity =
            Task.Factory.StartNew(
                Func<unit>(fun () ->
                    gate.Wait(TimeSpan.FromSeconds 60.0) |> ignore

                    for number in 0..19 do
                        Player.send [ ev 0L (int64 (number * 2 + parity)) (Score.set 99 "pitch" 440.0) ] player
                        |> Result.defaultWith (fun fault -> failwith $"%A{fault}")),
                TaskCreationOptions.LongRunning
            )

        let work = [ sender 0; sender 1 ]
        gate.Set()
        work |> List.iter (fun task -> Assert.True(task.Wait(TimeSpan.FromSeconds 60.0), "a sending task did not end within a minute"))
        let before = Volatile.Read(&looks.contents)
        eventually "two more turns after the senders finished" (fun () -> Volatile.Read(&looks.contents) >= before + 2)
        Volatile.Write(&open'.contents, true)
        let entries = ResizeArray()

        eventually "forty entries" (fun () ->
            pull source [ 16 ] 64 [] |> ignore
            entries.AddRange (Player.takeJournal player).Entries
            entries.Count >= 40)

        Player.stop player |> Result.defaultWith (fun fault -> failwith $"%A{fault}") |> ignore
        same [ for number in 0..39 -> Some(int64 number) ] (entries |> Seq.map sequenceOf |> List.ofSeq)

/// <summary>
/// A device that asks while the render thread is given no room gets silence, each block is counted, and no rendered sample is lost: once the thread has room the stream is the stored score's samples from its first frame.
/// </summary>
[<Fact>]
let ``an underrun is silence, is counted, and the stream continues where it was`` () =
    let _, engine, _, _ = storedScore "chord"
    let device, held = drivenDevice ()
    let open' = ref false

    let settings =
        { Player.settings monoLayout 512 128 with
            PrimeFrames = 0
            RoomSeen = fun room -> if Volatile.Read(&open'.contents) then room else 0 }

    let player = started settings engine device
    let source = (held ()).Value

    for _ in 1..3 do
        let given, block = askedFor source 100
        same 0 given.Length
        same (Array.zeroCreate<float32> 100) block

    same 3 (Player.underruns player)
    Volatile.Write(&open'.contents, true)
    let got = pull source [ 100; 7; 333 ] 5000 [] |> Array.ofList
    Assert.True(Player.underruns player >= 3)
    sameSamples (Array.sub (storedSamplesOf "chord") 0 got.Length) got
    Player.stop player |> Result.defaultWith (fun fault -> failwith $"%A{fault}") |> ignore
