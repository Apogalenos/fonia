module Fonia.Device.CoreAudio.Tests.RingTests

open System
open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// The ring of the core played through the backend: every sample numbered, blocks of every size, none lost, repeated or out of order; and when the ring runs dry the callback gives silence and the starved blocks are counted.
/// </summary>
[<Fact>]
let ``the ring through the backend gives every numbered sample once in order and silence when it runs dry`` () =
    let fake = make [] builtIn
    let device = opened fake automatic

    match Ring.make 2 5000 with
    | Error fault -> Assert.Fail $"ring refused %A{fault}"
    | Ok(writer, reader) ->
        let source = RingSource.make (LateStage.identity ()) reader
        let numbers = Array.init 8000 float32
        same 2500 (Ring.write writer (ReadOnlySpan<float32>(numbers, 0, 5000)))
        same (Ok()) (device.Port.Start source.Source)

        let heard =
            [ 1; 3; 127; 128; 129; 512; 558; 1000; 4096 ]
            |> List.collect (fun frames ->
                let _, samples, _ = ask fake 2 frames
                List.ofArray samples)

        let given = 2500
        same (List.ofArray numbers[0 .. 2 * given - 1]) (heard |> List.take (2 * given))
        same (List.replicate (List.length heard - 2 * given) 0.0f) (heard |> List.skip (2 * given))
        same true (source.Starved() > 0)
        same (source.Starved()) (device.Counts()).ShortBlocks
        same (Ok()) (device.Port.Stop())
