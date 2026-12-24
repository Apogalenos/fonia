module Fonia.Device.Linux.Tests.AheadTests

open System
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Linux
open Fonia.Device.Linux.Tests.LinuxSupport
open Fonia.Device.Linux.Tests.FakePulse
open Fonia.Device.Linux.Tests.FakeAlsa

/// <summary>
/// What a request asks to be held ahead, in milliseconds.
/// </summary>
[<Fact>]
let ``a request that asks for a length asks the system for it`` () =
    same ServerDefault (Buffering.ofRequest AheadAutomatic)
    same (TargetMilliseconds 60) (Buffering.ofRequest (AheadOf 0.06))
    same (TargetMilliseconds 500) (Buffering.ofRequest (AheadOf 3.0))

/// <summary>
/// The parts of a reading of a device that plays ahead.
/// </summary>
/// <param name="reading">The reading.</param>
/// <returns>What was heard, what waits, what is spare and the times it ran out.</returns>
let private partsOf reading =
    match reading with
    | PlaysAhead(heard, queued, spare, dry) -> heard, queued, spare, dry
    | PlaysAsAsked -> failwith "the device plays ahead"

/// <summary>
/// A stream left to the server plays as it asks; one asked for a length says what waits, and counts an underflow only while it plays. Worked by hand: 1920 frames are kept; the server asks for all of them, then for 480.
/// </summary>
[<Fact>]
let ``a stream says what waits in the server and counts its underflows`` () =
    let _, plain = PulsePlayingTests.opened working ServerDefault
    same PlaysAsAsked (plain.Port.Ahead())
    let fake, device = PulsePlayingTests.opened working (TargetMilliseconds 40)
    let source, _ = sequenceSource 100000
    fake.Raise StreamUnderflow
    same (0L, 0, 0, 0) (partsOf (device.Port.Ahead()))
    same (Ok()) (device.Port.Start source)
    same (0L, 0, Int32.MaxValue, 0) (partsOf (device.Port.Ahead()))
    PulsePlayingTests.served fake 1920 |> ignore
    PulsePlayingTests.served fake 480 |> ignore
    let heard, queued, spare, dry = partsOf (device.Port.Ahead())
    same true (heard >= 480L && heard <= 2400L)
    same true (queued <= 1920 && spare = queued)
    same 0 dry
    fake.Raise StreamUnderflow
    let _, _, _, counted = partsOf (device.Port.Ahead())
    same 1 counted
    same (Ok()) (device.Port.Stop())
    let _, waiting, _, _ = partsOf (device.Port.Ahead())
    same 0 waiting

/// <summary>
/// The loop of an ALSA device runs ahead of others while it plays and no longer, and an underrun of the device is counted; a suspension is not.
/// </summary>
[<Fact>]
let ``an ALSA device counts its underruns and its loop runs ahead of others`` () =
    let steps = [ TakeAll; TakeAll; TakeAll; TakeAll; Fail -32; TakeAll; Fail -86; TakeAll ]
    let fake, device = AlsaTests.alsaOpened { alsaWorking with Steps = steps; DelayAnswer = 1500 }
    let source, _ = sequenceSource 100000
    same (Ok()) (device.AlsaPort.Start source)

    AlsaTests.until (fun () ->
        let _, queued, _, dry = partsOf (device.AlsaPort.Ahead())
        dry = 1 && queued > 0 && List.length (device.AlsaEvents()) = 2)

    let _, queued, _, dry = partsOf (device.AlsaPort.Ahead())
    same 1 dry
    same true (queued > 0 && queued <= 1500)
    same 1 (fake.Raised())
    same (Ok()) (device.AlsaPort.Stop())
    same 0 (fake.Raised())
    same 0 (let _, queued, _, _ = partsOf (device.AlsaPort.Ahead()) in queued)

/// <summary>
/// A suspended stream is not a gap of ours: after a suspension alone the count is still zero.
/// </summary>
[<Fact>]
let ``a suspension is not counted as a gap`` () =
    let _, device = AlsaTests.alsaOpened { alsaWorking with Steps = [ TakeAll; Fail -86; TakeAll ]; DelayAnswer = 1500 }
    let source, _ = sequenceSource 100000
    same (Ok()) (device.AlsaPort.Start source)
    AlsaTests.until (fun () -> not (List.isEmpty (device.AlsaEvents())))
    let _, _, _, dry = partsOf (device.AlsaPort.Ahead())
    same 0 dry
    same (Ok()) (device.AlsaPort.Stop())
