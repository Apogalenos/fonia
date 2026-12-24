module Fonia.Device.Windows.Tests.AheadTests

open System.Threading
open Xunit
open Fonia.Output
open Fonia.Device
open Fonia.Device.Windows
open Fonia.Device.Windows.Tests.Support
open Fonia.Device.Windows.Tests.FakeSystem

/// <summary>
/// The buffer asked of the system is the endpoint's own when nothing is asked, and otherwise the length asked and at least three periods.
/// </summary>
[<Fact>]
let ``the buffer asked is as long as the sound to be held ahead`` () =
    same 100000L (WindowsDevice.bufferDuration 100000L AheadAutomatic)
    same 600000L (WindowsDevice.bufferDuration 100000L (AheadOf 0.06))
    same 300000L (WindowsDevice.bufferDuration 100000L (AheadOf 0.0))
    same 2000000L (WindowsDevice.bufferDuration 100000L (AheadOf 0.2))

    for asked, expected in [ AheadAutomatic, 100000L; AheadOf 0.06, 600000L ] do
        let fake = make [] 480 builtIn
        opened fake { automatic with AskedAhead = asked } |> ignore
        same [ expected ] (fake.Durations())
        fake.Free()

/// <summary>
/// A device that was asked for nothing says that it plays as it asks.
/// </summary>
[<Fact>]
let ``a device asked for nothing plays as it asks`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    same PlaysAsAsked (device.Device.Ahead())
    fake.Free()

/// <summary>
/// The first turn finds an empty buffer and is no gap; a later one that finds it empty is counted, and one that finds sound in it is not. What was given is heard no sooner than the buffer allows.
/// </summary>
[<Fact>]
let ``a buffer found empty after the first turn is counted`` () =
    let fake = make [] 4800 builtIn
    let device = opened fake { automatic with AskedAhead = AheadOf 0.1 }
    let source, _, _ = counting 1000000 2
    let left = ref 0
    fake.OnPadding(fun () -> struct (0, Volatile.Read(&left.contents)))
    same (PlaysAhead(0L, 0, 0, 0)) (device.Device.Ahead())
    same (Ok()) (device.Device.Start source)

    let turn count padding expected =
        Volatile.Write(&left.contents, padding)
        fake.Tick()
        same true (fake.AwaitGiven count)

        let counted () =
            match device.Device.Ahead() with
            | PlaysAhead(_, _, _, dry) -> dry = expected
            | PlaysAsAsked -> false

        same true (eventually counted)

    turn 1 0 0
    turn 2 2400 0
    turn 3 0 1
    turn 4 10 1

    match device.Device.Ahead() with
    | PlaysAhead(heard, queued, _, _) -> same true (heard >= 0L && queued <= 4800 + 592)
    | PlaysAsAsked -> Assert.Fail "the device plays ahead"

    same (Ok()) (device.Device.Stop())

    match device.Device.Ahead() with
    | PlaysAhead(_, queued, spare, _) -> same (0, 0) (queued, spare)
    | PlaysAsAsked -> Assert.Fail "the device plays ahead"

    fake.Free()

/// <summary>
/// A thread that makes sound is given the multimedia scheduler's characteristics as the loop is, gives them back once, and goes on without when it is refused.
/// </summary>
[<Fact>]
let ``the urgency enters the scheduler and leaves it once`` () =
    let fake = make [] 480 builtIn
    let device = opened fake automatic
    let urgency = device.Device.Urgency 256
    same true (urgency.Raise())
    urgency.Lower()
    urgency.Lower()
    same (openingLog @ [ "Enter"; "Leave" ]) (fake.Log())
    let left = ref 0
    fake.OnEnter(Ok { Leave = (fun () -> left.Value <- left.Value + 1); Refused = Some 1552 })
    same false ((device.Device.Urgency 256).Raise())
    same 1 left.Value
    fake.OnEnter(Error { FailedCall = EnterThread; Outcome = LibraryAbsent })
    same false ((device.Device.Urgency 256).Raise())
    fake.Free()
