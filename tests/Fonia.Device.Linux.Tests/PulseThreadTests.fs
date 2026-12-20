module Fonia.Device.Linux.Tests.PulseThreadTests

open System
open System.Threading
open System.Threading.Tasks
open Xunit
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakePulse
open Fonia.Device.Linux.Tests.PulsePlayingTests

/// <summary>
/// The source is not called after stop has returned, with the library pulling from another thread all the time.
/// </summary>
[<Fact>]
let ``the source is not called after stop has returned, with the library pulling from another thread all the time`` () =
    let fake, device = opened working (TargetMilliseconds 20)
    let source, calls = sequenceSource Int32.MaxValue
    device.Port.Start source |> ignore
    let running = ref true

    let library =
        Task.Run(fun () ->
            let buffer = Array.zeroCreate<float32> 960

            while Volatile.Read(&running.contents) do
                fake.Serve.Fill(Span<float32>(buffer)) |> ignore)

    SpinWait.SpinUntil((fun () -> calls () > 100), 5000) |> ignore
    same (Ok()) (device.Port.Stop())
    let atStop = calls ()
    Thread.Sleep 100
    same atStop (calls ())
    Volatile.Write(&running.contents, false)
    library.Wait()

/// <summary>
/// Events raised from another thread while the device is read are all kept in order and the device is gone.
/// </summary>
[<Fact>]
let ``events raised from another thread while the device is read are all kept in order and the device is gone`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    device.Port.Start source |> ignore

    let raiser =
        Task.Run(fun () ->
            for index in 1..200 do
                fake.Raise(StreamMoved(string index))

            fake.Raise StreamKilled)

    while not raiser.IsCompleted do
        device.Events() |> ignore
        device.Port.State() |> ignore

    raiser.Wait()
    let expected = [ for index in 1..200 -> StreamMoved(string index) ] @ [ StreamKilled ]
    same expected (device.Events())
    same Gone (device.Port.State())

/// <summary>
/// Two threads that start at once make one stream and one of them is told already started.
/// </summary>
[<Fact>]
let ``two threads that start at once make one stream and one of them is told already started`` () =
    let fake, device = opened working ServerDefault
    let source, _ = sequenceSource 100
    use barrier = new Barrier(2)

    let attempt () =
        Task.Run(fun () ->
            barrier.SignalAndWait()
            device.Port.Start source)

    let first = attempt ()
    let second = attempt ()
    let answers = [ first.Result; second.Result ] |> List.sortBy (function | Ok() -> 0 | Error _ -> 1)

    same [ Ok(); Error AlreadyStarted ] answers
    same 1 (fake.Asked() |> List.length)
