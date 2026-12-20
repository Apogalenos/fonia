module Fonia.Device.Windows.Tests.LoopTests

open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// Starts a device on a fake with a source and lets the loop take one turn.
/// </summary>
/// <param name="fake">The fake.</param>
/// <param name="device">The opened device.</param>
/// <param name="source">The source.</param>
let playOneTurn fake device source =
    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(fake.AwaitGiven 1, "the loop gave no buffer back")

/// <summary>
/// For every room the system's buffer can leave, from one frame to more than a period, the source is asked for exactly that many frames, what it gave is in the buffer, and the whole room is given back.
/// </summary>
[<Fact>]
let ``the source is asked for the room the buffer has and the bytes handed are what it gave`` () =
    let cases = [ 1, 0; 7, 0; 479, 0; 480, 0; 481, 0; 4096, 0; 4097, 0; 480, 1; 480, 473; 480, 479; 480, 240 ]

    for bufferFrames, padding in cases do
        let fake = make [] bufferFrames builtIn
        fake.OnPadding(fun () -> struct (0, padding))
        let device = opened fake automatic
        let source, _, asked = counting 1000000 2
        let room = bufferFrames - padding
        playOneTurn fake device source
        let first = (List.head (fake.Given()))
        same room first.Frames
        same 0 first.Flags
        same (numbers 2 0 room) first.Samples
        same [ room ] (asked () |> List.truncate 1)
        device.Device.Stop() |> ignore
        device.Close() |> ignore
        fake.Free()

/// <summary>
/// A source with fewer frames than the room is padded with silence, the whole room is given back, and the short block is counted.
/// </summary>
[<Fact>]
let ``a source that gives fewer frames than the room is padded with silence`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, _, _ = counting 3 2
    playOneTurn fake device source
    let first = (List.head (fake.Given()))
    same 480 first.Frames
    same 0 first.Flags
    same (Array.append (numbers 2 0 3) (Array.zeroCreate (477 * 2))) first.Samples
    same 1 (device.Counts().ShortBlocks)
    same 3L (device.Counts().FramesGiven)
    device.Device.Stop() |> ignore
    fake.Free()

/// <summary>
/// A source with nothing to give leaves silence and says so in the flags, so the system may skip the buffer.
/// </summary>
[<Fact>]
let ``a source with nothing to give is flagged silent`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, _, _ = counting 0 2
    playOneTurn fake device source
    let first = (List.head (fake.Given()))
    same 2 first.Flags
    same (Array.zeroCreate 960) first.Samples
    device.Device.Stop() |> ignore
    fake.Free()

/// <summary>
/// A source that claims more frames than it was lent, or fewer than none, is held to what the buffer has room for.
/// </summary>
[<Fact>]
let ``a source that claims more than it was lent or less than nothing is clamped`` () =
    for claim in [ 100000; System.Int32.MaxValue; -1; System.Int32.MinValue ] do
        let fake = make [] 100 builtIn

        let source =
            { new IFrameSource with
                /// <summary>Claims a count.</summary>
                /// <param name="target">The span lent.</param>
                /// <returns>The claim.</returns>
                member _.Fill target =
                    target.Fill 0.5f
                    claim }

        let device = opened fake automatic
        playOneTurn fake device source
        let first = (List.head (fake.Given()))
        same 100 first.Frames
        let expectedFrames = max 0 (min claim 100)
        same (Array.init 200 (fun index -> if index < expectedFrames * 2 then 0.5f else 0.0f)) first.Samples
        same (if expectedFrames = 0 then 2 else 0) first.Flags
        device.Device.Stop() |> ignore
        fake.Free()

/// <summary>
/// A buffer with no room is not taken, the source is not asked, and the turn is counted as a full one.
/// </summary>
[<Fact>]
let ``a buffer with no room is left alone`` () =
    let fake = make [] 480 builtIn
    fake.OnPadding(fun () -> struct (0, 480))
    let device = opened fake automatic
    let source, calls, _ = counting 1000 2
    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(eventually (fun () -> device.Counts().FullTurns = 1))
    same 0 (calls ())
    same [] (fake.Given())
    device.Device.Stop() |> ignore
    fake.Free()

/// <summary>
/// The source is not called once Stop has returned, and Stop returns only when the loop's thread has ended.
/// </summary>
[<Fact>]
let ``the source is not called after stop has returned and the loop has ended before it`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, calls, _ = counting 100000000 2
    same (Ok()) (device.Device.Start source)

    for _ in 1..5 do
        fake.Tick()

    Assert.True(fake.AwaitGiven 5)
    same (Ok()) (device.Device.Stop())
    let callsAtStop = calls ()
    let log = fake.Log()
    Assert.True(List.findIndex ((=) "Leave") log < List.findIndex ((=) "Stop") log)

    for _ in 1..5 do
        fake.Tick()

    Thread.Sleep 50
    same callsAtStop (calls ())
    same Stopped (device.Device.State())
    fake.Free()

/// <summary>
/// A stop that comes while the source is inside a fill waits for the fill to finish.
/// </summary>
[<Fact>]
let ``a stop waits for a fill that is in progress`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let entered = new ManualResetEventSlim(false)
    let finished = ref false

    let source =
        { new IFrameSource with
            /// <summary>Takes thirty milliseconds.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>Zero.</returns>
            member _.Fill _ =
                entered.Set()
                Thread.Sleep 30
                Volatile.Write(&finished.contents, true)
                0 }

    same (Ok()) (device.Device.Start source)
    fake.Tick()
    Assert.True(entered.Wait 5000)
    same (Ok()) (device.Device.Stop())
    Assert.True(Volatile.Read(&finished.contents))
    fake.Free()

/// <summary>
/// A padding that is negative or larger than the buffer is a damaged answer: an event, and the device is gone.
/// </summary>
[<Fact>]
let ``a padding beyond the buffer or below nothing gives the device up with an event`` () =
    for padding in [ 481; 100000; -1; System.Int32.MinValue ] do
        let fake = make [] 480 builtIn
        fake.OnPadding(fun () -> struct (0, padding))
        let device = opened fake automatic
        let source, calls, _ = counting 1000 2
        same (Ok()) (device.Device.Start source)
        fake.Tick()
        Assert.True(eventually (fun () -> device.Device.State() = Gone))
        same [ PaddingBeyondBuffer(padding, 480) ] (device.TakeEvents())
        same 0 (calls ())
        same (Error DeviceGone) (device.Device.Stop())
        fake.Free()

/// <summary>
/// Each call of the turn that fails ends the device with the event that names the call and the code; the codes that mean the device is lost are `Invalidated`, the others `CallFailed`.
/// </summary>
[<Fact>]
let ``a failing call of the loop gives the device up with the event naming the call and the code`` () =
    let calls =
        [ ReadPadding, (fun fake code -> fake.OnPadding(fun () -> struct (Hresult.code code, 0)))
          TakeBuffer, (fun fake code -> fake.OnTake(fun () -> Hresult.code code))
          GiveBuffer, (fun fake code -> fake.OnGive(fun () -> Hresult.code code)) ]

    for call, script in calls do
        for named in [ DeviceInvalidated; ServiceNotRunning; ResourcesInvalidated; BufferTooLarge; BufferOperationPending; OutOfOrder; Unrecognised(int 0x88891234) ] do
            let fake = make [] 480 builtIn
            script fake named
            let device = opened fake automatic
            let source, _, _ = counting 1000000 2
            same (Ok()) (device.Device.Start source)
            fake.Tick()
            Assert.True(eventually (fun () -> device.Device.State() = Gone))
            let failure = { FailedCall = call; Outcome = Returned named }

            let expected =
                match Hresult.meansDeviceLost named with
                | true -> Invalidated failure
                | false -> CallFailed failure

            same [ expected ] (device.TakeEvents())
            same (Error DeviceGone) (device.Device.Stop())
            same true (List.contains "Stop" (fake.Log()))
            same true (List.contains "Reset" (fake.Log()))
            device.Close() |> ignore
            fake.Free()

/// <summary>
/// An invalidation in the middle of a block, when the buffer is given back, still follows a call of the source: the source was asked once and the device is gone.
/// </summary>
[<Fact>]
let ``an invalidation when the buffer is given back follows the fill`` () =
    let fake = make [] 480 builtIn
    fake.OnGive(fun () -> Hresult.code DeviceInvalidated)
    let device = opened fake automatic
    let source, calls, _ = counting 1000000 2
    playOneTurn fake device source
    Assert.True(eventually (fun () -> device.Device.State() = Gone))
    same 1 (calls ())
    same [ Invalidated { FailedCall = GiveBuffer; Outcome = Returned DeviceInvalidated } ] (device.TakeEvents())
    fake.Free()

/// <summary>
/// A take that succeeds and gives no address is a damaged answer: a failed call naming a null pointer, the source never asked.
/// </summary>
[<Fact>]
let ``a take that gives no address is a failed call and the source is not asked`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, calls, _ = counting 1000 2

    let broken =
        { fake.Calls with
            OpenStream =
                fun client signal ->
                    fake.Calls.OpenStream client signal
                    |> Result.map (fun stream -> { stream with Take = fun _ -> struct (0, 0n) }) }

    match WindowsDevice.openTimed fast broken automatic with
    | Error fault -> failwith $"%A{fault}"
    | Ok replaced ->
        same (Ok()) (replaced.Device.Start source)
        fake.Tick()
        Assert.True(eventually (fun () -> replaced.Device.State() = Gone))
        same [ CallFailed { FailedCall = TakeBuffer; Outcome = Returned NullPointer } ] (replaced.TakeEvents())
        same 0 (calls ())

    device.Close() |> ignore
    fake.Free()

/// <summary>
/// An event that never fires is not waited for for ever: each wait is bounded, a few in a row end the device, and the host is told how many.
/// </summary>
[<Fact>]
let ``an event that never fires gives the device up after a bounded number of waits`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let source, calls, _ = counting 1000 2
    same (Ok()) (device.Device.Start source)
    Assert.True(eventually (fun () -> device.Device.State() = Gone))
    same [ EventNeverFired 3 ] (device.TakeEvents())
    same 3 (device.Counts().Timeouts)
    same 0 (calls ())
    same (Error DeviceGone) (device.Device.Stop())
    fake.Free()

/// <summary>
/// A wait that times out now and then, between events that do fire, does not end the device: the silent waits are counted one after another.
/// </summary>
[<Fact>]
let ``timeouts between signalled waits do not end the device`` () =
    let fake = make [] 480 builtIn
    let turns = ref 0

    fake.OnWait(fun _ ->
        match Interlocked.Increment(&turns.contents) % 3 with
        | 0 -> 0
        | _ -> 258)

    let device = opened fake automatic
    let source, _, _ = counting 100000000 2
    same (Ok()) (device.Device.Start source)
    Assert.True(fake.AwaitGiven 20)
    same Started (device.Device.State())
    same [] (device.TakeEvents())
    same (Ok()) (device.Device.Stop())
    fake.Free()

/// <summary>
/// A wait the system reports as failed or abandoned ends the device with the code in an event.
/// </summary>
[<Fact>]
let ``a wait that failed or was abandoned gives the device up with its code`` () =
    for code in [ -1; 128; 77 ] do
        let fake = make [] 480 builtIn
        fake.OnWait(fun _ -> code)
        let device = opened fake automatic
        let source, calls, _ = counting 1000 2
        same (Ok()) (device.Device.Start source)
        Assert.True(eventually (fun () -> device.Device.State() = Gone))
        same [ WaitFailed code ] (device.TakeEvents())
        same 0 (calls ())
        fake.Free()

/// <summary>
/// When the thread cannot be entered the device is given up with the failure; when only the scheduler's characteristics are refused, the loop plays and the host is told.
/// </summary>
[<Fact>]
let ``entering the thread is either fatal or an event`` () =
    let failure = { FailedCall = EnterThread; Outcome = Returned NotInitialisedCom }
    let fake = make [] 480 builtIn
    fake.OnEnter(Error failure)
    let device = opened fake automatic
    let source, calls, _ = counting 1000 2
    same (Ok()) (device.Device.Start source)
    Assert.True(eventually (fun () -> device.Device.State() = Gone))
    same [ CallFailed failure ] (device.TakeEvents())
    same 0 (calls ())
    fake.Free()

    let fake = make [] 480 builtIn
    fake.OnEnter(Ok { Leave = ignore; Refused = Some 1552 })
    let device = opened fake automatic
    let source, _, _ = counting 100000 2
    playOneTurn fake device source
    same [ NotPrioritised 1552 ] (device.TakeEvents())
    same Started (device.Device.State())
    device.Device.Stop() |> ignore
    fake.Free()

/// <summary>
/// The backend's channel map: one channel is copied to every channel of the buffer, several fill the buffer's first channels and the rest are silent, and what the source did not give is silence.
/// </summary>
[<Fact>]
let ``fewer granted channels than the buffer has are mapped by the backend`` () =
    let cases = [ 1, 2; 1, 6; 2, 6; 3, 6; 2, 2 ]

    for granted, wide in cases do
        let fake = make [] 100 { builtIn with Mix = { stereoMix with Channels = wide; ChannelMask = 0u } }
        let device = opened fake { automatic with AskedChannels = Fonia.Output.ChannelsOf granted }
        same granted device.Device.Granted.GrantedChannels
        let source, _, asked = counting 60 granted
        playOneTurn fake device source
        same [ 100 ] (asked () |> List.truncate 1)

        let expected =
            Array.init (100 * wide) (fun index ->
                let frame = index / wide
                let channel = index % wide

                match frame < 60 with
                | false -> 0.0f
                | true ->
                    match granted with
                    | 1 -> float32 (frame + 1)
                    | _ when channel < granted -> float32 (frame * granted + channel + 1)
                    | _ -> 0.0f)

        same expected (List.head (fake.Given())).Samples
        device.Device.Stop() |> ignore
        fake.Free()

/// <summary>
/// A source that throws is stopped at the thread's edge: the process lives, the event carries the exception's type and message, the device is faulted with them, the source is not asked again, and a stop answers that the device is faulted.
/// </summary>
[<Fact>]
let ``an exception from the source is stopped at the edge and the device is faulted`` () =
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

    same (Ok()) (device.Device.Start source)
    fake.Tick()
    let fault = "InvalidOperationException", "defect in the source"
    Assert.True(eventually (fun () -> device.Device.State() = Faulted fault))
    same [ LoopFaulted("InvalidOperationException", "defect in the source") ] (device.TakeEvents())
    fake.Tick()
    System.Threading.Thread.Sleep 30
    same 1 asked.Value
    same (Error(DeviceFaulted fault)) (device.Device.Stop())
    same (Faulted fault) (device.Device.State())
    same true (List.contains "Leave" (fake.Log()))
    same [] (device.Close())
    fake.Free()
