[<Xunit.Collection("allocation")>]
module Fonia.Device.CoreAudio.Tests.CallbackAllocationTests

open System
open System.Runtime.InteropServices
open Xunit
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem
open Fonia.Tests.Allocation

/// <summary>
/// The callback's body allocates no byte on the calling thread, in every branch it has: a running device whose source gives all, gives part and gives nothing; a device not started; no buffer. The figure is zero because a call makes no value that outlives its frame (spans, integers, the cells made with the device), and a delegate's call through a closure made once allocates nothing. The count of one pass equals that of the next.
/// </summary>
[<Fact>]
let ``the refilling allocates nothing in any of its branches`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let callback = fake.Callback()
    let source, _ = counting Int32.MaxValue 2
    let short, _ = counting 100 2

    withBuffer 2 600 (fun buffer _ ->
        let pass () =
            for index in 0 .. 3 do
                Marshal.WriteInt32(buffer, 0, 8 * (1 + index * 150))
                callback.Invoke(0n, 7n, buffer)

        let clamped = { new IFrameSource with
                            /// <summary>Answers too many.</summary>
                            /// <param name="target">The span lent.</param>
                            /// <returns>A number larger than any block.</returns>
                            member _.Fill _ = 100000 }

        pass ()
        same (Ok()) (device.Port.Start source)
        pass ()
        same 0L (bytesOverRuns 2000 pass)
        same (Ok()) (device.Port.Stop())
        same (Ok()) (device.Port.Start short)
        pass ()
        same 0L (bytesOverRuns 2000 pass)
        same (Ok()) (device.Port.Stop())
        same (Ok()) (device.Port.Start clamped)
        pass ()
        same 0L (bytesOverRuns 2000 pass)
        same (Ok()) (device.Port.Stop())

        same 0L
            (bytesOf (fun () ->
                for _ in 1..2000 do
                    pass ()

                callback.Invoke(0n, 7n, 0n))))
