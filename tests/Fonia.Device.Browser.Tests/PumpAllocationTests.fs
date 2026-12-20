module Fonia.Device.Browser.Tests.PumpAllocationTests

open System
open Xunit
open Fonia.Device.Browser
open Fonia.Tests.Allocation
open Fonia.Device.Browser.Tests.FakePage
open Fonia.Device.Browser.Tests.ProtocolTests

/// <summary>
/// A turn of the pump allocates nothing over many turns in many positions of the ring.
/// </summary>
[<Fact; Trait("Category", "allocation")>]
let ``a turn of the pump allocates nothing over many turns in many positions of the ring`` () =
    let ring = shapeOf 1000 2
    let model = worklet ring
    let sink = sinkOver SharedRing model ignore
    let fill = fun _ frames -> frames
    let block = Array.zeroCreate 600
    let write = ref 0

    let turn () =
        let struct (next, _) = Pump.tick fill block ring sink write.Value
        write.Value <- next
        model.Read.Value <- Protocol.advance ring model.Read.Value (Protocol.fill ring model.Write.Value model.Read.Value)

    for _ in 1..50 do
        turn ()

    let least = bytesOverRuns 5000 turn

    same true (least <= 8192L)

/// <summary>
/// A tick of the opened device, with the handler at the source's edge in place, allocates nothing on the path where the source does not throw.
/// </summary>
[<Fact; Trait("Category", "allocation")>]
let ``a tick of the device allocates nothing over many ticks when the source does not throw`` () =
    let opened, calls = BrowserDeviceTests.openedOn running (Fonia.Output.Request.automatic 1UL)
    let model = calls.Made.Value.Value
    same (Ok()) (opened.Device.Start BrowserDeviceTests.silent)

    let turn () =
        opened.Tick() |> ignore
        model.Read.Value <- Protocol.advance model.Ring model.Read.Value (Protocol.fill model.Ring model.Write.Value model.Read.Value)

    for _ in 1..50 do
        turn ()

    let least = bytesOverRuns 5000 turn

    same 0L least
