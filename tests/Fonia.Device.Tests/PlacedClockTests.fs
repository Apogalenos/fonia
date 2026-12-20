module Fonia.Device.Tests.PlacedClockTests

open System
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Place
open Fonia.Output
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Device.Tests.PlacedSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

let private queueBlocks = placedQueueBlocks

let private largest = placedLargestBlock

/// <summary>
/// The clock of a player of placed sound counts the frames the device took exactly, for blocks of several sizes: Taken is the frames handed, never after Rendered, Rendered is never more than the queue's frames ahead of it and never goes back, and the rate is the engine's.
/// </summary>
/// <param name="size">The size of the blocks the device asks for, in frames, between blocks of 13, 1 and one more.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(7)>]
[<InlineData(256)>]
[<InlineData(999)>]
let ``the clock of a placed player counts the frames the device took exactly`` size =
    let script = read keyOfLabel "placed-chord"
    let engine = Engine.enter (delivered script) (engineForScript script)
    let device, held = drivenStereoDevice ()

    match Player.startPlaced (placedHeadphones ()) engine device with
    | Error fault -> failwith $"the placed player was refused: %A{fault}"
    | Ok player ->
        let source = (held ()).Value
        let counts = [| size; 13; 1; size + 1 |]
        let first = Player.clock player
        same 0L<sample> first.ClockTaken
        same (queueBlocks * largest) first.ClockRing
        same 48000 first.ClockHertz

        let pulls =
            [ 0..199 ]
            |> List.scan
                (fun (handed, _) index ->
                    let wanted = counts[index % counts.Length]
                    let block = Array.create (2 * wanted) 99.0f
                    let given = source.Fill(Span<float32>(block))
                    let clock = Player.clock player
                    handed + given, clock)
                (0, first)
            |> List.tail

        let readings = pulls |> List.map snd
        same true (pulls |> List.forall (fun (handed, clock) -> clock.ClockTaken = int64 handed * 1L<sample>))
        same true (readings |> List.forall (fun clock -> clock.ClockTaken <= clock.ClockRendered))
        same true (readings |> List.forall (fun clock -> PlayerClock.lead clock <= int64 clock.ClockRing * 1L<sample>))
        same true (readings |> List.pairwise |> List.forall (fun (a, b) -> a.ClockRendered <= b.ClockRendered && a.ClockTaken <= b.ClockTaken))
        Assert.True((fst (List.last pulls)) > 0, "the device took no frame")
        same (int64 (fst (List.last pulls)) * 1L<sample>) (Player.clock player).ClockTaken
        same (int64 (fst (List.last pulls))) (Player.playedFrames player)
        Player.stop player |> Result.defaultWith (fun fault -> failwith $"%A{fault}") |> ignore
