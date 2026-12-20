module Fonia.Device.Android.Tests.TuningTests

open System
open Fonia.Device
open Xunit
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

let facts = { emulator with FramesPerBurst = 100; BufferSize = 200; BufferCapacity = 450 }

/// <summary>
/// The buffer does not change while the underrun count does not grow.
/// </summary>
[<Fact>]
let ``no growth of the count leaves the size`` () =
    same 200 (Tuning.next facts 200 0 0)
    same 200 (Tuning.next facts 200 5 5)
    same 200 (Tuning.next facts 200 5 3)

/// <summary>
/// A growth of the count asks for one more whole burst, and never beyond the capacity in whole bursts.
/// </summary>
[<Fact>]
let ``growth of the count adds a burst up to the capacity in whole bursts`` () =
    same 300 (Tuning.next facts 200 0 1)
    same 400 (Tuning.next facts 300 1 9)
    same 400 (Tuning.next facts 400 9 20)
    same 400 (Tuning.next { facts with BufferCapacity = 400 } 400 0 3)

/// <summary>
/// A size that is not a whole number of bursts goes to the next whole number, and a size above the capacity stays.
/// </summary>
[<Fact>]
let ``a size between bursts goes to the next burst and a size above the capacity is left`` () =
    same 300 (Tuning.next facts 250 0 1)
    same 500 (Tuning.next facts 500 0 1)

/// <summary>
/// A stream that reports no burst is left alone, whatever the counts.
/// </summary>
[<Fact>]
let ``a stream without a burst is not resized`` () =
    same 200 (Tuning.next { facts with FramesPerBurst = 0 } 200 0 10)

/// <summary>
/// The loop looks at the count every sixteenth block and, when it has grown, resizes the buffer by one burst, posts it, and does not do it again for the same count.
/// </summary>
[<Fact>]
let ``the loop grows the buffer once for a growth of the underruns`` () =
    let stream = { emulator with FramesPerBurst = 8; BufferSize = 16; BufferCapacity = 64 }
    let fake = takingAll stream 100000
    let device = opened fake automatic
    let inner, calls = ramp 1024.0f 2 Int32.MaxValue

    let source =
        { new IFrameSource with
            /// <summary>Gives the ramp, and makes the system report three underruns from the twentieth call on.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames given.</returns>
            member _.Fill target =
                match calls () = 20 with
                | true -> fake.Underrun 3
                | false -> ()

                inner.Fill target }

    same (Ok()) (device.Device.Start source)
    Assert.True(eventually (fun () -> List.contains "resize 24" (fake.Log())))
    same (Ok()) (device.Device.Stop())
    same 1 (fake.Log() |> List.filter (fun entry -> entry.StartsWith "resize") |> List.length)
    same [ BufferGrown 24 ] (device.TakeEvents())
