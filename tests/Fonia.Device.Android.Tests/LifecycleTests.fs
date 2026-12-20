module Fonia.Device.Android.Tests.LifecycleTests

open System
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// A stream that is started is started once; stopped, it is stopped once; the states follow, and a stopped stream starts again.
/// </summary>
[<Fact>]
let ``start and stop follow the port's rules`` () =
    let fake = takingAll { emulator with FramesPerBurst = 32 } 100000
    let stream = opened fake automatic
    let source, _ = ramp 1024.0f 2 Int32.MaxValue

    same (Error NotStarted) (stream.Device.Stop())
    same (Ok()) (stream.Device.Start source)
    same Started (stream.Device.State())
    same (Error AlreadyStarted) (stream.Device.Start source)
    same (Ok()) (stream.Device.Stop())
    same Stopped (stream.Device.State())
    same (Error NotStarted) (stream.Device.Stop())
    same (Ok()) (stream.Device.Start source)
    same (Ok()) (stream.Device.Stop())
    same [ "open"; "read"; "start"; "prioritise"; "stop"; "start"; "prioritise"; "stop" ] (fake.Log() |> List.filter (fun entry -> not (entry.StartsWith "resize")))

/// <summary>
/// The source is not called after a stop has returned, and no write is made after it either.
/// </summary>
[<Fact>]
let ``the source is not called after stop has returned`` () =
    let fake = takingAll { emulator with FramesPerBurst = 16 } 100000
    let stream = opened fake automatic
    let source, calls = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> calls () > 5))
    same (Ok()) (stream.Device.Stop())
    let called = calls ()
    let written = fake.Writes()
    Thread.Sleep 100
    same called (calls ())
    same written (fake.Writes())

/// <summary>
/// A stop returns promptly even when the system has stopped taking frames and every write waits for room.
/// </summary>
[<Fact>]
let ``stop returns while the system takes nothing`` () =
    let fake = takingAll { emulator with FramesPerBurst = 16 } 100000
    let stream = opened fake automatic
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> fake.Writes() > 3))
    fake.Park()
    let stopwatch = Diagnostics.Stopwatch.StartNew()
    same (Ok()) (stream.Device.Stop())
    Assert.True(stopwatch.ElapsedMilliseconds < 2000L)

/// <summary>
/// The writing thread is one the backend made, not the caller's, and it raises its own priority once per run.
/// </summary>
[<Fact>]
let ``the thread that raises its priority and writes is not the caller's`` () =
    let fake = takingAll { emulator with FramesPerBurst = 16 } 100000
    let stream = opened fake automatic
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> fake.Writes() > 3))
    same (Ok()) (stream.Device.Stop())
    let threads = fake.Threads()
    same 1 (List.length threads)
    Assert.NotEqual(Environment.CurrentManagedThreadId, List.head threads)
    same 1 (fake.Log() |> List.filter (fun entry -> entry = "prioritise") |> List.length)

/// <summary>
/// Closing stops a running stream, closes it once, and a second close does nothing; a closed stream is gone.
/// </summary>
[<Fact>]
let ``close stops, closes once and is idempotent`` () =
    let fake = takingAll { emulator with FramesPerBurst = 16 } 100000
    let stream = opened fake automatic
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> fake.Writes() > 3))
    same [] (stream.Close())
    same [] (stream.Close())
    same Gone (stream.Device.State())
    same (Error DeviceGone) (stream.Device.Start source)
    same (Error DeviceGone) (stream.Device.Stop())
    same 1 (fake.Log() |> List.filter (fun entry -> entry = "close") |> List.length)
    same 1 (fake.Log() |> List.filter (fun entry -> entry = "stop") |> List.length)

/// <summary>
/// A stream that was never started is closed without a stop.
/// </summary>
[<Fact>]
let ``closing an idle stream closes it and does not stop it`` () =
    let fake = takingAll emulator 100
    let stream = opened fake automatic
    same [] (stream.Close())
    same [ "open"; "read"; "close" ] (fake.Log())

/// <summary>
/// A failure of the system's close is returned as a value, not thrown.
/// </summary>
[<Fact>]
let ``a refusal to close is a value`` () =
    let refusal = Returned InvalidHandle
    let fake = make emulator [ "close", refusal ] (fun _ frames -> frames) 100
    let stream = opened fake automatic
    same [ { FailedCall = CloseStream; Outcome = refusal } ] (stream.Close())
