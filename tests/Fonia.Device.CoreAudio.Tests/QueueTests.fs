module Fonia.Device.CoreAudio.Tests.QueueTests

open System
open System.Runtime.InteropServices
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.CoreAudio
open Fonia.Device.CoreAudio.Tests.FakeSystem

/// <summary>
/// Opens a device whose queue has four buffers of 256 frames, and starts it.
/// </summary>
/// <param name="fake">The fake.</param>
/// <param name="source">The source.</param>
/// <returns>The device.</returns>
let private started fake source =
    fake.Hear Double.NaN

    match CoreAudioDevice.openShaped (fun _ _ -> { FramesEach = 256; Buffers = 4 }) fake.Calls automatic with
    | Error fault -> failwith $"the device was refused: %A{fault}"
    | Ok device ->
        same (Ok()) (device.Port.Start source)
        device

/// <summary>
/// Gives back the buffer that the queue took at a place in its order, with a time heard.
/// </summary>
/// <param name="fake">The fake.</param>
/// <param name="index">The place, from zero.</param>
/// <param name="time">The sample time heard.</param>
let private giveBack fake index time =
    fake.Hear time
    fake.Callback().Invoke(0n, 7n, fst (fake.Taken()[index]))

/// <summary>
/// Checks a number that falls with the real clock: at most the one worked by hand, and less by no more than half a second of frames.
/// </summary>
/// <param name="expected">The number worked by hand.</param>
/// <param name="actual">The number read.</param>
let private justUnder expected actual =
    match actual <= expected && actual > expected - 22050 with
    | true -> ()
    | false -> Assert.Fail $"expected just under {expected} but got {actual}"

/// <summary>
/// The queue holds at least the length asked, in buffers of a power of two of about five milliseconds, and never less than three of the device's own buffers.
/// </summary>
[<Fact>]
let ``the queue holds the length asked and at least three buffers of the device`` () =
    same { FramesEach = 256; Buffers = 35 } (QueueShape.holding 44100 512 AheadAutomatic)
    same { FramesEach = 256; Buffers = 11 } (QueueShape.holding 44100 512 (AheadOf 0.06))
    same { FramesEach = 256; Buffers = 6 } (QueueShape.holding 44100 512 (AheadOf 0.0))
    same { FramesEach = 256; Buffers = 47 } (QueueShape.holding 48000 4000 (AheadOf 0.02))
    same { FramesEach = 512; Buffers = 38 } (QueueShape.holding 96000 512 (AheadOf 0.2))
    same { FramesEach = 128; Buffers = 4 } (QueueShape.holding 8000 128 (AheadOf 0.06))
    same { FramesEach = 256; Buffers = 87 } (QueueShape.holding 44100 512 (AheadOf 9.0))

/// <summary>
/// The buffers are made at the opening and filled and handed over, in order, before the queue is started.
/// </summary>
[<Fact>]
let ``the buffers are filled before the queue starts`` () =
    let fake = make [] builtIn
    let source, calls = counting 100000 2
    let device = started fake source
    same ([ "Read"; "New 44100 2" ] @ List.replicate 4 "Allocate 2048" @ List.skip 2 openingLog @ [ "Start" ]) (fake.Log())
    same 4 (calls ())

    let heard =
        fake.Taken()
        |> List.collect (fun (buffer, _) -> List.ofArray (samplesAt (Marshal.ReadIntPtr(buffer, 8)) 512))

    same (List.init 2048 (fun index -> float32 (index + 1))) heard
    same (PlaysAhead(0L, 1024, Int32.MaxValue, 0)) (device.Port.Ahead())
    same (Ok()) (device.Port.Stop())
    same (PlaysAhead(0L, 0, 0, 0)) (device.Port.Ahead())

/// <summary>
/// A buffer that cannot be made leaves nothing behind but a disposed queue.
/// </summary>
[<Fact>]
let ``a buffer the system does not make fails the opening and disposes the queue`` () =
    let fake = make [ "Allocate 2048", Returned MemoryFull ] builtIn

    match CoreAudioDevice.openWith fake.Calls automatic with
    | Error(SystemFailed failure) -> same { FailedCall = AllocateBuffer; Outcome = Returned MemoryFull } failure
    | other -> Assert.Fail $"expected a system failure but got %A{other.IsOk}"

    same [ "Read"; "New 44100 2"; "Allocate 2048!"; "Dispose" ] (fake.Log())

/// <summary>
/// A start whose first buffer the system refuses is the refusal of that call, and the device can be started again.
/// </summary>
[<Fact>]
let ``a buffer refused before the start is a refused start`` () =
    let fake = make [] builtIn
    let source, _ = counting 100000 2

    match CoreAudioDevice.openShaped (fun _ _ -> { FramesEach = 256; Buffers = 4 }) fake.Calls automatic with
    | Error fault -> Assert.Fail $"%A{fault}"
    | Ok device ->
        fake.Answer -66671
        same (Error DeviceGone) (device.Port.Start source)
        same Stopped (device.Port.State())
        fake.Answer -50
        same (Error(SystemRefused { Call = "AudioQueueEnqueueBufferWithParameters"; Code = -50 })) (device.Port.Start source)
        fake.Answer 0
        same (Ok()) (device.Port.Start source)

/// <summary>
/// What waits, what is spare and what has been heard follow the queue's clock. Worked by hand: four buffers end at 1024; the first, which ended at 256, comes back when -800 is heard; the system takes sound 2 * 512 + 93 = 1117 frames ahead; the refilled buffer ends at 1280, 2080 frames after what is heard, and the device adds 16.
/// </summary>
[<Fact>]
let ``what is queued follows the clock of the queue`` () =
    let fake = make [] builtIn
    let source, _ = counting 100000 2
    let device = started fake source
    giveBack fake 0 -800.0

    match device.Port.Ahead() with
    | PlaysAhead(heard, queued, spare, 0) ->
        same 0L (min 0L heard)
        justUnder 2096 queued
        justUnder 963 spare
    | other -> Assert.Fail $"%A{other}"

    match device.Port.Latency() with
    | LatencyReported latency -> justUnder 2096 (Latency.frames 44100 latency)
    | other -> Assert.Fail $"%A{other}"

/// <summary>
/// A hold-up that outlasts the queue is counted once, and the next buffer begins where the system has not yet taken anything, so that none of its sound is dropped. Worked by hand: the system takes 1117 frames ahead; when 900 is heard the queue ends at 1280, only 380 frames on and less than 1117 - 512, so the buffer begins at 900 + 1117 + 512.
/// </summary>
[<Fact>]
let ``a queue that ran out is counted and goes on without losing sound`` () =
    let fake = make [] builtIn
    let source, _ = counting 100000 2
    let device = started fake source
    giveBack fake 0 -800.0
    giveBack fake 1 900.0
    giveBack fake 2 900.0

    match device.Port.Ahead() with
    | PlaysAhead(_, _, _, dry) -> same 1 dry
    | PlaysAsAsked -> Assert.Fail "the queue plays ahead"

    let starts = fake.Taken() |> List.map snd
    same 7 (List.length starts)
    same (List.replicate 5 true @ [ false; true ]) (starts |> List.map Double.IsNaN)
    same 2529.0 starts[5]
    same (int64 (7 * 256)) (device.Counts()).FramesGiven

/// <summary>
/// A hold-up that begins with the start and outlasts the queue is known at the first buffer that comes back.
/// </summary>
[<Fact>]
let ``a queue that ran out before its first buffer came back is counted`` () =
    let fake = make [] builtIn
    let source, _ = counting 100000 2
    let device = started fake source
    giveBack fake 0 5000.0
    giveBack fake 1 5000.0

    match device.Port.Ahead() with
    | PlaysAhead(_, _, _, dry) -> same 1 dry
    | PlaysAsAsked -> Assert.Fail "the queue plays ahead"

    same (5000.0 + 1117.0 + 512.0) (snd (fake.Taken()[4]))

/// <summary>
/// A buffer that comes back further ahead of the ear than the device's figures say teaches how far ahead the system takes sound. Worked by hand: the first ended at 256 and comes back when -1244 is heard, 1500 frames before; when 400 is heard 880 frames are left, less than 1500 - 512.
/// </summary>
[<Fact>]
let ``how far ahead the system takes sound is learnt from the buffers it gives back`` () =
    let fake = make [] builtIn
    let source, _ = counting 100000 2
    started fake source |> ignore
    giveBack fake 0 -1244.0
    giveBack fake 1 400.0
    same (400.0 + 1500.0 + 512.0) (snd (fake.Taken()[5]))

/// <summary>
/// A buffer refused while the queue is being stopped is no failure; one refused while it runs is told, and the device is gone.
/// </summary>
[<Fact>]
let ``a buffer refused while the device runs is told and the device is gone`` () =
    let fake = make [] builtIn
    let source, _ = counting 100000 2
    let device = started fake source
    fake.Answer -66632
    giveBack fake 0 -800.0
    same Started (device.Port.State())
    fake.Answer -66671
    giveBack fake 1 -500.0
    same Gone (device.Port.State())
    same [ HandingRefused { FailedCall = EnqueueBuffer; Outcome = Returned QueueInvalidated } ] (device.TakeEvents())
    same [ Fonia.Device.DeviceEvent.DeviceRemoved ] (device.Port.TakeEvents())

/// <summary>
/// The means to run a render thread ahead of others is asked for by the length of the sound it makes in a turn.
/// </summary>
[<Fact>]
let ``the urgency is asked for by the length of a turn`` () =
    let fake = make [] builtIn
    let device = opened fake automatic
    let urgency = device.Port.Urgency 441
    same true (urgency.Raise())
    urgency.Lower()
    same (openingLog @ [ "Raise 10"; "Lower" ]) (fake.Log())
