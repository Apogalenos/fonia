[<Xunit.Collection("allocation")>]
module Fonia.Device.Tests.RingAllocationTests

open System
open Xunit
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.RingSupport
open Fonia.Tests.Allocation

/// <summary>
/// Writes and reads of every size and offset, over a ring of a length that is no power of two, allocate no byte on the calling thread: the figure is zero because a call makes no value that outlives its frame (spans and integers) and the storage was made before. The count of one call equals that of ten thousand.
/// </summary>
[<Fact>]
let ``writes and reads allocate nothing after the ring is made`` () =
    let writer, reader = ringOf 2 1000
    let source = Array.zeroCreate<float32> 6000
    let target = Array.zeroCreate<float32> 6000
    let sizes = Array.init 10000 (fun index -> (index * 7919) % 2400)

    let pass () =
        for size in sizes do
            Ring.write writer (ReadOnlySpan<float32>(source, 0, size)) |> ignore
            Ring.read reader (Span<float32>(target, 0, (size * 3) % 2400)) |> ignore
            Ring.available reader |> ignore
            Ring.free writer |> ignore

    same 0L (bytesOf pass)
