module Fonia.Device.Android.Tests.LossTests

open System.Threading
open System
open Xunit
open Fonia.Device
open Fonia.Device.Android
open Fonia.Device.Android.Tests.FakeSystem

/// <summary>
/// A disconnect, which is what a change of route comes to for a stream written to, loses the device: the state is gone, the event is posted once, the source is not asked again and the port answers gone.
/// </summary>
[<Fact>]
let ``a disconnect during a write loses the device and posts it once`` () =
    let fake = make { emulator with FramesPerBurst = 16 } [] (fun index frames -> if index = 5 then -899 else frames) 100000
    let stream = opened fake automatic
    let source, calls = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> stream.Device.State() = Gone))
    let called = calls ()
    Thread.Sleep 50
    same called (calls ())
    same [ StreamLost Disconnected ] (stream.TakeEvents())
    same [] (stream.TakeEvents())
    same (Error DeviceGone) (stream.Device.Stop())
    same (Error DeviceGone) (stream.Device.Start source)
    same [] (stream.Close())
    same 1 (fake.Log() |> List.filter (fun entry -> entry = "close") |> List.length)

/// <summary>
/// A result code the table does not name still loses the device and keeps its number in the event.
/// </summary>
[<Fact>]
let ``any refusal of a write loses the device with its code`` () =
    let fake = make { emulator with FramesPerBurst = 16 } [] (fun index frames -> if index = 2 then -770 else frames) 100000
    let stream = opened fake automatic
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> stream.Device.State() = Gone))
    same [ StreamLost(Unlisted -770) ] (stream.TakeEvents())

/// <summary>
/// A refusal to start leaves the stream idle, posts the event and answers with the port's fault.
/// </summary>
[<Fact>]
let ``a refused start leaves the stream idle and says why`` () =
    let refusal = { FailedCall = StartStream; Outcome = Returned InvalidFormat }
    let fake = make emulator [ "start", refusal.Outcome ] (fun _ frames -> frames) 100
    let stream = opened fake automatic
    let source, calls = ramp 1024.0f 2 Int32.MaxValue
    same (Error(FormatRefused stream.Device.Granted)) (stream.Device.Start source)
    same Stopped (stream.Device.State())
    same [ StartRefused refusal ] (stream.TakeEvents())
    same 0 (calls ())
    same 0 (List.length (fake.Threads()))

/// <summary>
/// A refusal to stop is returned as the port's fault and posted, and the writing thread has ended all the same.
/// </summary>
[<Fact>]
let ``a refused stop is posted and the thread has ended`` () =
    let refusal = { FailedCall = StopStream; Outcome = Returned Unavailable }
    let fake = make { emulator with FramesPerBurst = 16 } [ "stop", refusal.Outcome ] (fun _ frames -> frames) 100000
    let stream = opened fake automatic
    let source, calls = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> calls () > 3))
    same (Error(SystemRefused { Call = "AAudioStream_requestStop"; Code = -889 })) (stream.Device.Stop())
    same [ StopRefused refusal ] (stream.TakeEvents())
    let called = calls ()
    Thread.Sleep 50
    same called (calls ())

/// <summary>
/// A source that breaks its contract with an exception of the kinds a block's arithmetic raises is stopped at the edge of the run: the device is lost and the event names the type.
/// </summary>
[<Fact>]
let ``a source that throws one of the named exceptions loses the device and is posted`` () =
    [ (fun () -> raise (System.InvalidOperationException "a source's defect")), "InvalidOperationException"
      (fun () -> raise (System.ArgumentOutOfRangeException "target")), "ArgumentOutOfRangeException"
      (fun () -> raise (System.IndexOutOfRangeException())), "IndexOutOfRangeException"
      (fun () -> raise (System.OverflowException())), "OverflowException" ]
    |> List.iter (fun (raiser, name) ->
        let fake = takingAll { emulator with FramesPerBurst = 16 } 1000
        let stream = opened fake automatic

        let breaking =
            { new IFrameSource with
                /// <summary>Breaks the contract of the port.</summary>
                /// <param name="target">The span lent.</param>
                /// <returns>Never.</returns>
                member _.Fill _ = raiser () }

        same (Ok()) (stream.Device.Start breaking)
        Assert.True(eventually (fun () -> match stream.Device.State() with Faulted(faulted, _) -> faulted = name | _ -> false))

        match stream.TakeEvents() with
        | [ SourceFailed(failed, _) ] -> same name failed
        | other -> Assert.Fail $"%A{other}"

        same [] (stream.Close()))

/// <summary>
/// The port's own events carry what the port has a word for: a lost stream is the device removed, and a source that raised is a faulted callback of that type; each is delivered once.
/// </summary>
[<Fact>]
let ``the port's events name the loss and the source's failure`` () =
    let fake = make { emulator with FramesPerBurst = 16 } [] (fun index frames -> if index = 3 then -899 else frames) 100000
    let stream = opened fake automatic
    let source, _ = ramp 1024.0f 2 Int32.MaxValue
    same (Ok()) (stream.Device.Start source)
    Assert.True(eventually (fun () -> stream.Device.State() = Gone))
    same [ DeviceRemoved ] (stream.Device.TakeEvents())
    same [] (stream.Device.TakeEvents())
    same LatencyNotReported (stream.Device.Latency())

    let breaking =
        { new IFrameSource with
            /// <summary>Breaks the contract of the port.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Never.</returns>
            member _.Fill _ = raise (InvalidOperationException "a source's defect") }

    let second = opened (takingAll { emulator with FramesPerBurst = 16 } 1000) automatic
    same (Ok()) (second.Device.Start breaking)
    Assert.True(eventually (fun () -> match second.Device.State() with Faulted _ -> true | _ -> false))

    match second.Device.TakeEvents() with
    | [ CallbackFaulted("InvalidOperationException", _) ] -> ()
    | other -> Assert.Fail $"%A{other}"
