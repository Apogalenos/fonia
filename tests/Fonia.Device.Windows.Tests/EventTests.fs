module Fonia.Device.Windows.Tests.EventTests

open System.Threading
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// A poll that finds another default endpoint posts DefaultOutputChanged once, says nothing more on a second poll, and makes the device gone, whether it was running or not.
/// </summary>
[<Fact>]
let ``a poll that finds another endpoint posts DefaultOutputChanged once and the device is gone`` () =
    for running in [ false; true ] do
        let fake = make [] 480 builtIn
        let device = opened fake automatic
        let source, _, _ = counting 100000000 2

        match running with
        | true -> same (Ok()) (device.Device.Start source)
        | false -> ()

        fake.Report(Ok { builtIn with EndpointId = "{0.0.0.00000000}.{other}" })
        device.Poll()
        same [ DefaultOutputChanged ] (device.Device.TakeEvents())
        same [] (device.Device.TakeEvents())
        same Gone (device.Device.State())
        device.Poll()
        same [] (device.Device.TakeEvents())
        device.Close() |> ignore
        fake.Free()

/// <summary>
/// A poll that finds another mix format posts FormatChanged with the destination that format offers, built by hand for 44100 hertz.
/// </summary>
[<Fact>]
let ``a poll that finds another mix format posts FormatChanged with that format's destination`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let expected =
        { RatesOffered = OnlyRate 44100
          NaturalRate = 44100
          ChannelsOffered = 2
          NaturalChannels = 2
          EncodingsOffered = [ FloatingPoint32 ]
          NaturalEncoding = FloatingPoint32 }

    fake.Report(Ok { builtIn with Mix = { stereoMix with Rate = 44100 } })
    device.Poll()
    same [ FormatChanged expected ] (device.Device.TakeEvents())
    same Gone (device.Device.State())
    device.Close() |> ignore
    fake.Free()

/// <summary>
/// A poll that finds the endpoint unreadable posts DeviceRemoved and makes the device gone.
/// </summary>
[<Fact>]
let ``a poll that finds the endpoint unreadable posts DeviceRemoved`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    fake.Report(Error { FailedCall = ReadEndpoint; Outcome = Returned ElementNotFound })
    device.Poll()
    same [ DeviceRemoved ] (device.Device.TakeEvents())
    same Gone (device.Device.State())
    device.Close() |> ignore
    fake.Free()

/// <summary>
/// A poll that finds the same endpoint and format posts nothing and leaves the device stopped.
/// </summary>
[<Fact>]
let ``a poll that finds nothing changed posts nothing and the device is not gone`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    device.Poll()
    same [] (device.Device.TakeEvents())
    Assert.NotEqual(Gone, device.Device.State())
    same Stopped (device.Device.State())
    device.Close() |> ignore
    fake.Free()

/// <summary>
/// A device invalidated in the loop posts DeviceRemoved once, records the invalidation in the backend's account, answers Stop with the device gone, and ends as gone.
/// </summary>
[<Fact>]
let ``an invalidation in the loop posts DeviceRemoved once and the device is gone`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, _, _ = counting 100000000 2
    same (Ok()) (device.Device.Start source)
    fake.OnPadding(fun () -> struct (Hresult.code DeviceInvalidated, 0))
    fake.Tick()
    Assert.True(eventually (fun () -> device.Device.State() = Gone))
    same [ DeviceRemoved ] (device.Device.TakeEvents())
    same [] (device.Device.TakeEvents())
    same [ Invalidated { FailedCall = ReadPadding; Outcome = Returned DeviceInvalidated } ] (device.TakeEvents())
    same (Error DeviceGone) (device.Device.Stop())
    device.Close() |> ignore
    fake.Free()

/// <summary>
/// A call of a turn that fails with a code that does not say the device is lost ends the device with the failure only in the backend's account and posts no port event.
/// </summary>
[<Fact>]
let ``a failing call that is not a lost device posts no port event and keeps the failure in the account`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, _, _ = counting 100000000 2
    same (Ok()) (device.Device.Start source)
    fake.OnPadding(fun () -> struct (Hresult.code DeviceInUse, 0))
    fake.Tick()
    Assert.True(eventually (fun () -> device.Device.State() = Gone))
    same [] (device.Device.TakeEvents())
    same [ CallFailed { FailedCall = ReadPadding; Outcome = Returned DeviceInUse } ] (device.TakeEvents())
    device.Close() |> ignore
    fake.Free()

/// <summary>
/// An exception from the source stops at the thread's edge: the device is faulted, the port is told CallbackFaulted once, the source is asked once only, Start and Stop answer that the device is faulted, a poll with another endpoint keeps it faulted and posts nothing, and closing makes it gone.
/// </summary>
[<Fact>]
let ``an exception from the source faults the device and is told once`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let asked = ref 0

    let source =
        { new IFrameSource with
            /// <summary>Throws.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Never.</returns>
            member _.Fill _ =
                Interlocked.Increment(&asked.contents) |> ignore
                raise (System.InvalidOperationException "defect in the source") }

    let fault = "InvalidOperationException", "defect in the source"
    let another, _, _ = counting 100 2
    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(eventually (fun () -> device.Device.State() = Faulted fault))
    same [ CallbackFaulted fault ] (device.Device.TakeEvents())
    same [] (device.Device.TakeEvents())
    same [ LoopFaulted fault ] (device.TakeEvents())
    fake.Tick()
    Thread.Sleep 30
    same 1 asked.Value
    same (Error(DeviceFaulted fault)) (device.Device.Start another)
    same (Error(DeviceFaulted fault)) (device.Device.Stop())
    same (Faulted fault) (device.Device.State())
    same (Error(DeviceFaulted fault)) (device.Device.Stop())
    same (Faulted fault) (device.Device.State())
    fake.Report(Ok { builtIn with EndpointId = "{0.0.0.00000000}.{other}" })
    device.Poll()
    same (Faulted fault) (device.Device.State())
    same [] (device.Device.TakeEvents())
    same [] (device.Close())
    same Gone (device.Device.State())
    same true (List.contains "Leave" (fake.Log()))
    fake.Free()

/// <summary>
/// An argument exception from the source is named by its type in the fault and in the port's event.
/// </summary>
[<Fact>]
let ``an argument exception from the source is named by its type in the fault`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic

    let source =
        { new IFrameSource with
            /// <summary>Throws.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Never.</returns>
            member _.Fill _ = raise (System.ArgumentException "x") }

    let fault = "ArgumentException", "x"
    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(eventually (fun () -> device.Device.State() = Faulted fault))
    same [ CallbackFaulted fault ] (device.Device.TakeEvents())
    same [ LoopFaulted fault ] (device.TakeEvents())
    same (Error(DeviceFaulted fault)) (device.Device.Stop())
    same (Faulted fault) (device.Device.State())
    same [] (device.Close())
    same Gone (device.Device.State())
    fake.Free()

/// <summary>
/// The latency the port reports is the figures read at opening, before the start, while started and after the device is gone, the whole in frames is worked by hand, a stream latency of zero leaves the buffer and the device figures only, and another buffer size and period give their figures.
/// </summary>
[<Fact>]
let ``the latency is the figures read at opening and the same through the device's life`` () =
    let check expected answer =
        match answer with
        | LatencyReported latency -> same expected latency
        | LatencyNotReported -> Assert.Fail "the latency was not reported"
        | LatencyNotYetKnown -> Assert.Fail "the latency was not yet known"

    let plain =
        match
            Latency.create
                [ { Covers = Covers.Buffer; Amount = InFrames 480 }
                  { Covers = Covers.Device; Amount = InSeconds 0.01 }
                  { Covers = Covers.Stream; Amount = InSeconds 0.0123456 } ]
        with
        | Ok latency -> latency
        | Error refusal -> failwith $"the hand-made latency was refused: %A{refusal}"

    let fake = make [] 480 builtIn
    let device = opened fake automatic
    check plain (device.Device.Latency())
    same 1553 (Latency.frames 48000 plain)
    let source, _, _ = counting 100000000 2
    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(fake.AwaitGiven 1)
    check plain (device.Device.Latency())
    fake.Report(Ok { builtIn with EndpointId = "{0.0.0.00000000}.{other}" })
    device.Poll()
    same Gone (device.Device.State())
    check plain (device.Device.Latency())
    device.Close() |> ignore
    fake.Free()

    let withoutStream =
        match
            Latency.create
                [ { Covers = Covers.Buffer; Amount = InFrames 480 }
                  { Covers = Covers.Device; Amount = InSeconds 0.01 } ]
        with
        | Ok latency -> latency
        | Error refusal -> failwith $"the hand-made latency was refused: %A{refusal}"

    let fake = make [] 480 builtIn
    let device = opened { fake with Calls = { fake.Calls with StreamLatency = fun _ -> Ok 0L } } automatic
    check withoutStream (device.Device.Latency())
    same 960 (Latency.frames 48000 withoutStream)
    device.Close() |> ignore
    fake.Free()

    let wider =
        match
            Latency.create
                [ { Covers = Covers.Buffer; Amount = InFrames 1024 }
                  { Covers = Covers.Device; Amount = InSeconds 0.02 }
                  { Covers = Covers.Stream; Amount = InSeconds 0.0123456 } ]
        with
        | Ok latency -> latency
        | Error refusal -> failwith $"the hand-made latency was refused: %A{refusal}"

    let fake = make [] 1024 { builtIn with DefaultPeriod = 200000L }
    let device = opened fake automatic
    check wider (device.Device.Latency())
    same 2577 (Latency.frames 48000 wider)
    device.Close() |> ignore
    fake.Free()

/// <summary>
/// A place where a thread stops, announcing that it has arrived, until the test lets it go.
/// </summary>
[<NoEquality; NoComparison>]
type private Pause =
    {
        /// Set by the thread that arrives.
        Arrived: ManualResetEventSlim
        /// Set by the test to let the thread go on.
        Released: ManualResetEventSlim
    }

/// <summary>
/// Makes a pause that no thread has reached and that is not released.
/// </summary>
/// <returns>The pause.</returns>
let private pause () =
    { Arrived = new ManualResetEventSlim(false); Released = new ManualResetEventSlim(false) }

/// <summary>
/// Stops the calling thread at a pause until the test releases it.
/// </summary>
/// <param name="place">The pause.</param>
let private holdAt place =
    place.Arrived.Set()
    place.Released.Wait 10000 |> ignore

let private unreadable = { FailedCall = ReadEndpoint; Outcome = Returned ElementNotFound }

let private invalidated = { FailedCall = ReadPadding; Outcome = Returned DeviceInvalidated }

/// <summary>
/// A poll that has looked at the device while it still ran and is inside its read of the endpoint when the loop finds the device invalidated and ends it: the host is told DeviceRemoved once, by the loop, and the account holds the loop's invalidation only; the poll that comes back finds the device already gone and says nothing.
/// </summary>
[<Fact>]
let ``a poll inside its read while the loop ends the device posts nothing more than the loop`` () =
    let fake = make [] 480 builtIn
    let reading = pause ()
    let armed = ref false

    let calls =
        { fake.Calls with
            Read =
                fun () ->
                    match Volatile.Read(&armed.contents) with
                    | true -> holdAt reading
                    | false -> ()

                    fake.Calls.Read() }

    let device = opened { fake with Calls = calls } automatic
    let source, _, _ = counting 100000000 2
    same (Ok()) (device.Device.Start source)
    fake.Report(Error unreadable)
    Volatile.Write(&armed.contents, true)
    let poller = Thread(ThreadStart(fun () -> device.Poll()), IsBackground = true)
    poller.Start()
    Assert.True(reading.Arrived.Wait 10000)
    fake.OnPadding(fun () -> struct (Hresult.code DeviceInvalidated, 0))
    fake.Tick()
    Assert.True(eventually (fun () -> device.Device.State() = Gone))
    reading.Released.Set()
    Assert.True(poller.Join 10000)
    same [ DeviceRemoved ] (device.Device.TakeEvents())
    same [] (device.Device.TakeEvents())
    same [ Invalidated invalidated ] (device.TakeEvents())
    same (Error DeviceGone) (device.Device.Stop())
    device.Close() |> ignore
    fake.Free()

/// <summary>
/// A loop inside its read of the padding when a poll finds the endpoint unreadable and ends the device: the host is told DeviceRemoved once, by the poll, and the account holds the poll's finding only; the loop that comes back with an invalidation finds the device already gone and says nothing.
/// </summary>
[<Fact>]
let ``a loop inside its call while a poll ends the device posts nothing more than the poll`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, _, _ = counting 100000000 2
    let padding = pause ()

    fake.OnPadding(fun () ->
        holdAt padding
        struct (Hresult.code DeviceInvalidated, 0))

    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(padding.Arrived.Wait 10000)
    fake.Report(Error unreadable)
    device.Poll()
    same Gone (device.Device.State())
    padding.Released.Set()
    same (Error DeviceGone) (device.Device.Stop())
    same [ DeviceRemoved ] (device.Device.TakeEvents())
    same [] (device.Device.TakeEvents())
    same [ EndpointUnreadable unreadable ] (device.TakeEvents())
    device.Close() |> ignore
    fake.Free()
