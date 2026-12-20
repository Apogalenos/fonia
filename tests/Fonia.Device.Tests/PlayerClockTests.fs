[<Xunit.Collection("allocation")>]
module Fonia.Device.Tests.PlayerClockTests

open System
open System.Threading
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Device
open Fonia.Device.Tests.PlayerSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Tests.Allocation

/// <summary>
/// A clock of a test, from plain numbers.
/// </summary>
/// <param name="rendered">The first sample not yet rendered.</param>
/// <param name="taken">The first sample the device has not yet taken.</param>
/// <param name="ring">The ring's frames.</param>
/// <returns>The clock, at 48000 hertz.</returns>
let private clockOf rendered taken ring =
    { ClockRendered = rendered * 1L<sample>
      ClockTaken = taken * 1L<sample>
      ClockRing = ring
      ClockHertz = 48000 }

/// <summary>
/// A player started on a device the test drives, or a failed test when it is refused.
/// </summary>
/// <param name="ring">The ring's length.</param>
/// <param name="largest">The largest block.</param>
/// <returns>The player and the source the device was started with.</returns>
let private drivenPlayer ring largest =
    let engine, _ = emptyEngine ()
    let device, held = drivenDevice ()

    match Player.start (Player.settings monoLayout ring largest) (LateStage.identity ()) engine device with
    | Ok player -> player, (held ()).Value
    | Error fault -> failwith $"the player was refused: %A{fault}"

/// <summary>
/// A player stopped, or a failed test when it is refused.
/// </summary>
/// <param name="player">The player.</param>
let private halted player =
    match Player.stop player with
    | Ok _ -> ()
    | Error fault -> failwith $"the player could not stop: %A{fault}"

/// <summary>
/// The sound waiting in the ring is the frames rendered less the frames taken, and is zero when they are equal.
/// </summary>
[<Fact>]
let ``the lead is the frames rendered and not yet taken`` () =
    same 0L<sample> (PlayerClock.lead (clockOf 0L 0L 100))
    same 100L<sample> (PlayerClock.lead (clockOf 100L 0L 100))
    same 1L<sample> (PlayerClock.lead (clockOf 10001L 10000L 100))
    same 0L<sample> (PlayerClock.lead (clockOf 5000L 5000L 100))

/// <summary>
/// An event for the first sample not yet rendered is on time and one for the sample before it is late: the edge is exact.
/// </summary>
[<Fact>]
let ``an event for the first sample not yet rendered is on time and the one before it is late`` () =
    let clock = clockOf 1000L 400L 1024
    same true (PlayerClock.isLate 999L<sample> clock)
    same false (PlayerClock.isLate 1000L<sample> clock)
    same false (PlayerClock.isLate 1001L<sample> clock)
    same true (PlayerClock.isLate 0L<sample> clock)
    same true (PlayerClock.isLate -1L<sample> clock)
    same false (PlayerClock.isLate (Int64.MaxValue * 1L<sample>) clock)
    same false (PlayerClock.isLate 0L<sample> (clockOf 0L 0L 1))

/// <summary>
/// The sample from which an event is certain to be on time is what the device has taken, plus the ring, plus the frames the device may take before the send.
/// </summary>
[<Fact>]
let ``the sample from which an event is certain to be on time adds the ring and the frames to wait`` () =
    let clock = clockOf 1400L 400L 1000
    same 1400L<sample> (PlayerClock.onTimeFrom 0 clock)
    same 1401L<sample> (PlayerClock.onTimeFrom 1 clock)
    same 49400L<sample> (PlayerClock.onTimeFrom 48000 clock)
    same 1L<sample> (PlayerClock.onTimeFrom 0 (clockOf 0L 0L 1))

/// <summary>
/// A frame count that one thread raises and another reads is read whole: a reader never sees a value the writer did not write, nor a count lower than an earlier read.
/// </summary>
[<Fact>]
let ``a frame count read from another thread is whole and never goes back`` () =
    let cell = FrameCell.make 0L
    let last = 3_000_000_000_000L
    let stop = ref false

    let writer =
        Thread(fun () ->
            for value in 1L .. 200000L do
                FrameCell.write cell (value * 15_000_000L)

            stop.Value <- true)

    writer.Start()
    let mutable previous = 0L
    let mutable torn = 0

    while not stop.Value do
        let seen = FrameCell.read cell
        torn <- torn + (if seen % 15_000_000L <> 0L || seen < previous || seen > last then 1 else 0)
        previous <- seen

    writer.Join()
    same 0 torn
    same last (FrameCell.read cell)
    FrameCell.write cell Int64.MaxValue
    same Int64.MaxValue (FrameCell.read cell)

/// <summary>
/// A player that has been started has rendered its ring full and the device has taken nothing: the rate and the ring are as the settings and the device say.
/// </summary>
[<Fact>]
let ``a started player has rendered its ring and the device has taken nothing`` () =
    let player, _ = drivenPlayer 1000 128
    let clock = Player.clock player
    same 0L<sample> clock.ClockTaken
    same 1000L<sample> clock.ClockRendered
    same 1000 clock.ClockRing
    same 48000 clock.ClockHertz
    halted player

/// <summary>
/// The frames the device takes are exactly the frames the clock says it took, whatever the block sizes, and the clock obeys its two inequalities at every reading (the test is the only taker, so the lead cannot pass the ring).
/// </summary>
[<Fact>]
let ``the position reported is the frames the device was handed`` () =
    for sizes in [ [ 1 ]; [ 7; 13; 1; 999 ]; [ 128 ]; [ 1000; 1001; 999 ] ] do
        let player, source = drivenPlayer 1000 128
        let mutable handed = 0L
        let mutable previousRendered = 0L<sample>

        for turn in 0..199 do
            let given, _ = askedFor source (List.item (turn % List.length sizes) sizes)
            handed <- handed + int64 given.Length
            let clock = Player.clock player
            same (handed * 1L<sample>) clock.ClockTaken
            Assert.True(clock.ClockTaken <= clock.ClockRendered, $"taken {clock.ClockTaken} beyond rendered {clock.ClockRendered}")
            Assert.True(clock.ClockRendered >= previousRendered, "rendered went back")
            Assert.True(clock.ClockRendered - clock.ClockTaken <= int64 clock.ClockRing * 1L<sample>, "the lead passed the ring")
            previousRendered <- clock.ClockRendered

        eventually "the ring is full again" (fun () -> (Player.clock player).ClockRendered - (Player.clock player).ClockTaken = 1000L<sample>)
        same (handed * 1L<sample>) (Player.clock player).ClockTaken
        halted player

/// <summary>
/// An event sent for the sample before the first one not yet rendered is applied at that first sample and journalled with both; an event sent for the sample the clock says is on time is applied at the sample asked for.
/// </summary>
[<Fact>]
let ``an event the clock calls late is applied late and one it calls on time is applied on time`` () =
    let player, source = drivenPlayer 1000 128
    let clock = Player.clock player
    let lateAt = clock.ClockRendered - 1L<sample>
    let onTimeAt = PlayerClock.onTimeFrom 0 clock
    same true (PlayerClock.isLate lateAt clock)
    same false (PlayerClock.isLate onTimeAt clock)
    let send event = Player.send [ event ] player |> Result.defaultWith (fun fault -> failwith $"%A{fault}")
    send { At = lateAt; Sequence = 1L; Event = Score.release 7 }
    send { At = onTimeAt; Sequence = 2L; Event = Score.release 8 }
    let entries = ResizeArray()

    let rec drain turns =
        entries.AddRange (Player.takeJournal player).Entries

        match entries.Count >= 2, turns with
        | true, _ -> ()
        | false, 0 -> Assert.Fail "the two events were never journalled"
        | false, _ ->
            askedFor source 128 |> ignore
            Thread.Sleep 1
            drain (turns - 1)

    drain 20000
    let landed = entries |> Seq.map (function Applied landed | Refused(landed, _) -> landed | Stole(_, _) -> failwith "a steal" | Admitted _ | AdmissionRefused _ | Withdrew _ -> failwith "an admission") |> List.ofSeq
    let late = landed |> List.find (fun each -> each.Requested = lateAt)
    let onTime = landed |> List.find (fun each -> each.Requested = onTimeAt)
    Assert.True(late.Effective.At > lateAt && late.Effective.At >= clock.ClockRendered, $"the late event took effect at {late.Effective.At}")
    same onTimeAt onTime.Effective.At
    halted player

/// <summary>
/// Reading the clock allocates nothing, while the render thread and the device run.
/// </summary>
[<Fact>]
let ``reading the clock allocates nothing`` () =
    let player, _ = drivenPlayer 1000 128

    let pass () =
        for _ in 1..10000 do
            Player.clock player |> ignore

    same 0L (bytesOf pass)
    halted player
