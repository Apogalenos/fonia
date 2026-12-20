[<Xunit.Collection("allocation")>]
module Fonia.Device.Ios.Tests.CallbackAllocationTests

open System
open Xunit
open Fonia.Device
open Fonia.Tests.Allocation
open Fonia.Device.Ios.Tests.FakeSystem

/// <summary>
/// The callback's body allocates no byte on the calling thread, in every branch it has, for the device the iOS backend opens: a running device whose source gives all, gives part and gives nothing, and a device not started.
/// </summary>
[<Fact>]
let ``the render callback of the iOS device allocates nothing in any of its branches`` () =
    let fake = make [] simulator hardware44100
    let device = opened fake automatic
    let callback = fake.Callback()
    let source, _ = counting Int32.MaxValue 2
    let short, _ = counting 100 2

    withList 2 600 (fun list _ flags ->
        let pass () =
            for index in 0 .. 3 do
                callback.Invoke(0n, flags, 0n, 0u, uint32 (1 + index * 150), list) |> ignore

        pass ()
        same (Ok()) (device.Device.Start source)
        pass ()
        same 0L (bytesOverRuns 2000 pass)
        same (Ok()) (device.Device.Stop())
        same (Ok()) (device.Device.Start short)
        pass ()
        same 0L (bytesOverRuns 2000 pass)
        same (Ok()) (device.Device.Stop())
        same 0L (bytesOverRuns 2000 pass))
