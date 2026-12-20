[<Xunit.Collection("allocation")>]
module Fonia.Device.Tests.BlockQueueAllocationTests

open System
open Xunit
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.BlockQueueSupport
open Fonia.Tests.Allocation

/// <summary>
/// Ten thousand rounds of every function of the queue, over a queue that is sometimes full and sometimes empty, allocate no byte on the calling thread after the making: the figure written before the run is zero, since a call makes no value that outlives its frame (integers, struct options, the blocks made at the start).
/// </summary>
[<Fact>]
let ``no function of the queue allocates after it is made`` () =
    let writer, reader = queueOf 3 4 16
    let own = storeOf 4 16
    fillNumbered 5 own

    let published = ref 0
    let fronts = ref 0

    let pass () =
        for round in 0..9999 do
            if BlockQueue.tryPublish writer own then
                published.Value <- published.Value + 1

            BlockQueue.free writer |> ignore
            BlockQueue.available reader |> ignore
            BlockQueue.lengthOf writer |> ignore

            match BlockQueue.front reader with
            | ValueSome block -> fronts.Value <- fronts.Value + DryStore.frames block
            | ValueNone -> ()

            match round % 4 with
            | 0 -> ()
            | _ -> BlockQueue.release reader

    same 0L (bytesOf pass)
    Assert.True(published.Value > 10000 && fronts.Value > 10000, "the passes did not publish and read blocks")
