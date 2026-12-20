[<Xunit.Collection("allocation")>]
module Fonia.Device.Tests.AdmissionAllocationTests

open System
open Xunit
open Fonia.Engine
open Fonia.Device
open Fonia.Device.Tests.AdmissionSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Tests.Allocation

let private clocks = Array.zeroCreate<int64> 1

/// <summary>
/// An engine that holds two definitions with three instances sounding, and the buffers made for it.
/// </summary>
/// <returns>The engine, the buffers and the block.</returns>
let private sounding () =
    let engine = engineHolding (definitionsOfKeys [ keyOf 1L 1; keyOf 2L 1 ])

    let lent =
        match Lent.make 128 4 engine with
        | Ok made -> made
        | Error refused -> failwith $"%A{refused}"

    let block = Memory<float32>(Array.zeroCreate<float32> 128)
    let starts = [ ev 0L 1L (Score.start 1 1 []); ev 0L 2L (Score.start 2 2 []); ev 0L 3L (Score.start 1 3 []) ]

    match RenderLoop.turn lent 128 block 64 starts engine with
    | Ok made -> made.Next, lent, block
    | Error fault -> failwith $"%A{fault}"

/// <summary>
/// Taking nothing that arrived allocates nothing, whatever the engine holds.
/// </summary>
[<Fact>]
let ``taking an empty arrival allocates nothing`` () =
    let engine, lent, _ = sounding ()

    let pass () =
        for _ in 1..10000 do
            let struct (held, _, entries) = RenderLoop.arrive [] engine lent
            clocks[0] <- int64 (List.length entries) + int64 (Engine.clock held)

    same 0L (bytesOf pass)

/// <summary>
/// A turn after an admission allocates exactly what the same turn allocated before it: the definitions added change nothing a steady turn does.
/// </summary>
[<Fact>]
let ``a turn after an admission allocates what a turn before it did`` () =
    let engine, lent, block = sounding ()
    let struct (admitted, richer, _) = RenderLoop.arrive [ Admit(admissionOf 128 (definitionsBesides [ keyOf 1L 1; keyOf 2L 1 ])) ] engine lent

    let turned buffers held =
        bytesOf (fun () ->
            match RenderLoop.turn buffers 128 block 64 [] held with
            | Ok made -> clocks[0] <- int64 (Engine.clock made.Next)
            | Error _ -> clocks[0] <- -1L)

    let before = turned lent engine
    let after = turned richer admitted
    same true (clocks[0] > 0L)
    same 0L (after - before)

/// <summary>
/// Applying an admission allocates a few map nodes for each definition, once, and no more: measured at 1120 bytes for one definition added to two held and 2888 for three (about 900 for each further one), and bounded here at 1500 and 3500.
/// </summary>
[<Fact>]
let ``applying an admission allocates a bounded number of bytes for each definition`` () =
    let engine, lent, _ = sounding ()
    let rest = definitionsBesides [ keyOf 1L 1; keyOf 2L 1 ]

    let bytesFor count =
        let admission = admissionOf 128 (List.truncate count rest)

        bytesOf (fun () ->
            let struct (held, _, entries) = RenderLoop.arrive [ Admit admission ] engine lent
            clocks[0] <- int64 (List.length entries) + int64 (Engine.clock held))

    let one, three = bytesFor 1, bytesFor 3
    Assert.True(one > 0L && one <= 1500L, $"one definition: {one} bytes")
    Assert.True(three <= 3500L, $"three definitions: {three} bytes")
