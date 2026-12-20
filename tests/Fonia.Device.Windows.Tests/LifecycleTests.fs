module Fonia.Device.Windows.Tests.LifecycleTests

open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// A device stops before it starts, starts once, and stops once; the faults of the port are the cases the port names.
/// </summary>
[<Fact>]
let ``the port's faults are answered in every state`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, _, _ = counting 100000 2
    same (Error NotStarted) (device.Device.Stop())
    same Stopped (device.Device.State())
    same (Ok()) (device.Device.Start source)
    same Started (device.Device.State())
    same (Error AlreadyStarted) (device.Device.Start source)
    same (Ok()) (device.Device.Stop())
    same Stopped (device.Device.State())
    same (Error NotStarted) (device.Device.Stop())
    fake.Free()

/// <summary>
/// A stopped device can be started again: the client is started and stopped and reset each time, and a thread is made at each start.
/// </summary>
[<Fact>]
let ``a device starts again after a stop`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, _, _ = counting 100000000 2
    same (Ok()) (device.Device.Start source)
    same (Ok()) (device.Device.Stop())
    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(fake.AwaitGiven 1)
    same (Ok()) (device.Device.Stop())

    same
        (openingLog
         @ [ "Start"; "Spawn"; "Enter"; "Leave"; "Stop"; "Reset"; "Start"; "Spawn"; "Enter"; "Leave"; "Stop"; "Reset" ])
        (fake.Log())

    fake.Free()

/// <summary>
/// A start the system refuses leaves the device stopped, tells the host, and starts no thread; an unsupported format is the refusal of the format, a code that says the device is lost is the device gone, a library that is absent is `SystemAbsent` with its name, and every other code is `SystemRefused` with the call's name and the number.
/// </summary>
[<Fact>]
let ``a start the system refuses leaves the device stopped and is an event`` () =
    let refused code = SystemRefused { Call = "IAudioClient::Start"; Code = code }

    for outcome, fault in
        [ Returned UnsupportedFormat, FormatRefused (Fonia.Output.Request.grant automatic (Offer.destination builtIn))
          Returned DeviceInvalidated, DeviceGone
          Returned DeviceInUse, refused -2004287478
          Returned AccessDenied, refused -2147024891
          LibraryAbsent, SystemAbsent "ole32.dll"
          Win32Error 6, refused 6 ] do
        let fake = make [ "Start", outcome ] 480 builtIn
        let device = opened fake automatic
        let source, calls, _ = counting 100 2
        same (Error fault) (device.Device.Start source)
        same Stopped (device.Device.State())
        same [ StartRefused { FailedCall = StartClient; Outcome = outcome } ] (device.TakeEvents())
        same false (List.contains "Spawn" (fake.Log()))
        same 0 (calls ())
        fake.Free()

/// <summary>
/// A stop the system refuses, at the stop or at the reset, is an event and a typed fault, and the device is stopped all the same: the loop has ended and no source is called.
/// </summary>
[<Fact>]
let ``a stop the system refuses is an event and the device is stopped`` () =
    for name, call in [ "Stop", StopClient; "Reset", ResetClient ] do
        let fake = make [ name, Returned DeviceInvalidated ] 480 builtIn
        let device = opened fake automatic
        let source, _, _ = counting 100000 2
        same (Ok()) (device.Device.Start source)
        same (Error DeviceGone) (device.Device.Stop())
        same Stopped (device.Device.State())
        same [ StopRefused { FailedCall = call; Outcome = Returned DeviceInvalidated } ] (device.TakeEvents())
        same true (List.contains "Leave" (fake.Log()))
        fake.Free()

/// <summary>
/// Closing a device that never ran releases the render client, the audio client and the event, in that order, and returns nothing; closing again does nothing.
/// </summary>
[<Fact>]
let ``close releases in order and is total and idempotent`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    same [] (device.Close())
    same (openingLog @ [ "ReleaseStream"; "ReleaseClient"; "CloseEvent" ]) (fake.Log())
    same [] (device.Close())
    same [] (device.Close())
    same (List.length openingLog + 3) (List.length (fake.Log()))
    same Gone (device.Device.State())
    let source, _, _ = counting 100 2
    same (Error DeviceGone) (device.Device.Start source)
    same (Error DeviceGone) (device.Device.Stop())
    fake.Free()

/// <summary>
/// Closing a device that runs stops it first: the loop has ended before the client is stopped, reset and released.
/// </summary>
[<Fact>]
let ``close stops a running device first`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, calls, _ = counting 100000000 2
    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(fake.AwaitGiven 1)
    same [] (device.Close())
    let atClose = calls ()
    let log = fake.Log() |> List.skipWhile ((<>) "Start")
    same [ "Start"; "Spawn"; "Enter"; "Leave"; "Stop"; "Reset"; "ReleaseStream"; "ReleaseClient"; "CloseEvent" ] log
    fake.Tick()
    Thread.Sleep 30
    same atClose (calls ())
    same Gone (device.Device.State())
    fake.Free()

/// <summary>
/// An event that will not close is reported by close, with the failure, and the rest was released all the same.
/// </summary>
[<Fact>]
let ``close reports an event that would not close`` () =
    let fake = make [ "CloseEvent", Win32Error 6 ] 480 builtIn
    let device = opened fake automatic
    same [ { FailedCall = CloseEvent; Outcome = Win32Error 6 } ] (device.Close())
    same true (List.contains "ReleaseClient" (fake.Log()))
    same [] (device.Close())
    fake.Free()

/// <summary>
/// Closing a device that was lost while running stops its client and releases everything, and reports nothing the stop already told.
/// </summary>
[<Fact>]
let ``close after the device was lost while running stops and releases`` () =
    let fake = make [] 480 builtIn
    fake.OnGive(fun () -> Hresult.code DeviceInvalidated)
    let device = opened fake automatic
    let source, _, _ = counting 100000 2
    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(eventually (fun () -> device.Device.State() = Gone))
    same [] (device.Close())
    let log = fake.Log()
    same true (List.contains "Stop" log)
    same true (List.contains "ReleaseStream" log)
    fake.Free()

/// <summary>
/// Two threads that start at once: exactly one wins and the other is told the device is already started.
/// </summary>
[<Fact>]
let ``of two starts at once exactly one wins`` () =
    for _ in 1..20 do
        let fake = make [] 480 builtIn
        let device = opened fake automatic
        let source, _, _ = counting 100000000 2
        let answers = Array.create 2 (Ok())
        let gate = new ManualResetEventSlim(false)

        let threads =
            [| for index in 0..1 ->
                   Thread(fun () ->
                       gate.Wait()
                       answers[index] <- device.Device.Start source) |]

        threads |> Array.iter _.Start()
        gate.Set()
        threads |> Array.iter _.Join()
        same 1 (answers |> Array.filter ((=) (Ok())) |> Array.length)
        same true (answers |> Array.contains (Error AlreadyStarted))
        same 1 (fake.Log() |> List.filter ((=) "Spawn") |> List.length)
        device.Close() |> ignore
        fake.Free()
