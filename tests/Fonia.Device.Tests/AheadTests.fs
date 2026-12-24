module Fonia.Device.Tests.AheadTests

open System
open System.Diagnostics
open System.Threading
open Xunit
open Fonia.Primitives
open Fonia
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Engine.Tests.EventSupport

/// <summary>
/// The timestamp a number of milliseconds after zero.
/// </summary>
/// <param name="milliseconds">The milliseconds.</param>
/// <returns>The timestamp.</returns>
let private at milliseconds =
    int64 milliseconds * Stopwatch.Frequency / 1000L

/// <summary>
/// A device at a thousand frames a second, worked by hand from its opening to its stop: what is heard is what was given less what still waits, the silence at the end left out, and a stop keeps what was heard and drops the rest.
/// </summary>
[<Fact>]
let ``what has been heard is what was given less what waits`` () =
    let cells = AheadCells.make 1000
    Assert.Equal(PlaysAhead(0L, 0, 0, 0), AheadCells.read cells (at 0))
    AheadCells.starting cells
    AheadCells.handed cells 100 100
    AheadCells.handed cells 60 100
    Assert.Equal(PlaysAhead(0L, 200, Int32.MaxValue, 0), AheadCells.read cells (at 5))
    AheadCells.taking cells 30
    AheadCells.lasts cells (at 10) 200
    Assert.Equal(PlaysAhead(0L, 200, 170, 0), AheadCells.read cells (at 10))
    Assert.Equal(PlaysAhead(50L, 150, 120, 0), AheadCells.read cells (at 60))
    Assert.Equal(PlaysAhead(160L, 30, 0, 0), AheadCells.read cells (at 180))
    AheadCells.handed cells 0 100
    AheadCells.lasts cells (at 180) 130
    Assert.Equal(PlaysAhead(160L, 130, 100, 0), AheadCells.read cells (at 180))
    AheadCells.handed cells 50 100
    AheadCells.lasts cells (at 180) 230
    Assert.Equal(PlaysAhead(160L, 230, 200, 0), AheadCells.read cells (at 180))
    Assert.Equal(PlaysAhead(180L, 80, 50, 0), AheadCells.read cells (at 330))
    AheadCells.ranOut cells
    AheadCells.stopped cells (at 340)
    Assert.Equal(PlaysAhead(190L, 0, 0, 1), AheadCells.read cells (at 900))
    AheadCells.lasts cells (at 900) 500
    Assert.Equal(PlaysAhead(190L, 0, 0, 1), AheadCells.read cells (at 900))

/// <summary>
/// A reading never goes back, even when a block is longer in the queue than the clock had said.
/// </summary>
[<Fact>]
let ``what has been heard never goes back`` () =
    let cells = AheadCells.make 1000
    AheadCells.starting cells
    AheadCells.handed cells 100 100
    AheadCells.lasts cells (at 0) 100
    Assert.Equal(PlaysAhead(80L, 20, 20, 0), AheadCells.read cells (at 80))
    AheadCells.lasts cells (at 80) 40
    Assert.Equal(PlaysAhead(80L, 40, 40, 0), AheadCells.read cells (at 80))

/// <summary>
/// The patient source over a device that holds what the test says, with four frames made in each pause until none are left to make.
/// </summary>
/// <param name="holds">What the device holds.</param>
/// <param name="toMake">The frames still to be made.</param>
/// <param name="length">The frames asked.</param>
/// <returns>The frames given, the pauses, and the lengths the source behind was asked, oldest first.</returns>
let private filled holds toMake length =
    let ready = ref 4
    let left = ref toMake
    let pauses = ref 0
    let asked = ref []

    let source =
        { new IFrameSource with
            /// <summary>Gives what is ready.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames given.</returns>
            member _.Fill target =
                asked.Value <- target.Length :: asked.Value
                let given = min target.Length ready.Value
                target.Slice(0, given).Fill 1.0f
                ready.Value <- ready.Value - given
                given }

    let pause () =
        pauses.Value <- pauses.Value + 1
        let made = min 4 left.Value
        ready.Value <- ready.Value + made
        left.Value <- left.Value - made

    let waiting =
        { Ready = fun () -> ready.Value
          Ended = fun () -> left.Value = 0
          Holds = fun () -> holds pauses.Value
          Reserve = 10
          Portion = 8
          Behind = source
          WaitingChannels = 1 }

    let given = (PatientSource.over pause waiting).Fill(Span<float32>(Array.zeroCreate length))
    given, pauses.Value, List.rev asked.Value

/// <summary>
/// The cases of the wait, each worked by hand.
/// </summary>
[<Fact>]
let ``the source waits only for a device that has sound to spare`` () =
    let ample _ = PlaysAhead(0L, 500, 500, 0)
    let low _ = PlaysAhead(0L, 500, 10, 0)
    let falling pauses = PlaysAhead(0L, 500, 12 - pauses, 0)
    Assert.Equal((4, 0, [ 20 ]), filled (fun _ -> PlaysAsAsked) 100 20)
    Assert.Equal((20, 4, [ 8; 8; 4 ]), filled ample 100 20)
    Assert.Equal((4, 0, [ 8 ]), filled low 100 20)
    Assert.Equal((12, 2, [ 8; 8 ]), filled falling 100 20)
    Assert.Equal((10, 2, [ 8; 8 ]), filled ample 6 20)
    Assert.Equal((0, 0, []), filled ample 6 0)

/// <summary>
/// Means of urgency that write down what they are asked, by a clock the test moves.
/// </summary>
/// <param name="agrees">Whether the system agrees.</param>
/// <returns>The means, the clock and the notes, oldest first.</returns>
let private noted agrees =
    let clock = ref 0L
    let notes = ref []

    { Raise =
        fun () ->
            notes.Value <- "raise" :: notes.Value
            agrees
      Lower = fun () -> notes.Value <- "lower" :: notes.Value
      Milliseconds = fun () -> clock.Value },
    clock,
    (fun () -> List.rev notes.Value)

/// <summary>
/// A thread that works without a rest for more than a tenth of a second gives its priority back, and takes it again when it next rests.
/// </summary>
[<Fact>]
let ``a thread that cannot rest gives its urgency back until it does`` () =
    let urgency, clock, notes = noted true
    let first = Urgency.enter urgency
    clock.Value <- 100L
    let second = Urgency.turned urgency false first
    Assert.Equal<string list>([ "raise" ], notes ())
    clock.Value <- 101L
    let third = Urgency.turned urgency false second
    Assert.Equal<string list>([ "raise"; "lower" ], notes ())
    let fourth = Urgency.turned urgency false third
    Urgency.leave urgency fourth
    Assert.Equal<string list>([ "raise"; "lower" ], notes ())
    let fifth = Urgency.turned urgency true fourth
    clock.Value <- 190L
    let sixth = Urgency.turned urgency true fifth
    clock.Value <- 290L
    let seventh = Urgency.turned urgency false sixth
    Assert.Equal<string list>([ "raise"; "lower"; "raise" ], notes ())
    Urgency.leave urgency seventh
    Assert.Equal<string list>([ "raise"; "lower"; "raise"; "lower" ], notes ())

/// <summary>
/// A system that refuses is asked once and never again, and nothing is given back.
/// </summary>
[<Fact>]
let ``a refused urgency is not asked for again`` () =
    let urgency, clock, notes = noted false
    let hurry = Urgency.turned urgency true (Urgency.enter urgency)
    clock.Value <- 1000L
    Urgency.leave urgency (Urgency.turned urgency false hurry)
    Assert.Equal<string list>([ "raise" ], notes ())

/// <summary>
/// A driven device that says of itself what the test tells it.
/// </summary>
/// <param name="holds">What the device holds, read at every call.</param>
/// <param name="latency">What the device reports of its latency.</param>
/// <returns>The device and the source it was started with.</returns>
let private saying holds latency =
    let device, held = drivenDevice ()

    { new IDevice with
        /// <summary>The device's offer.</summary>
        member _.Offered = device.Offered
        /// <summary>The device's grant.</summary>
        member _.Granted = device.Granted
        /// <summary>The device's state.</summary>
        /// <returns>The state.</returns>
        member _.State() = device.State()
        /// <summary>Keeps the source.</summary>
        /// <param name="source">The source.</param>
        /// <returns>The answer.</returns>
        member _.Start source = device.Start source
        /// <summary>Lets the source go.</summary>
        /// <returns>The answer.</returns>
        member _.Stop() = device.Stop()
        /// <summary>The device's events.</summary>
        /// <returns>None.</returns>
        member _.TakeEvents() = device.TakeEvents()
        /// <summary>What the test says the device holds.</summary>
        /// <returns>The reading.</returns>
        member _.Ahead() = holds ()
        /// <summary>No means.</summary>
        /// <param name="frames">The frames of a turn.</param>
        /// <returns>The means that do nothing.</returns>
        member _.Urgency _ = Urgency.none
        /// <summary>What the test says of the latency.</summary>
        /// <returns>The answer.</returns>
        member _.Latency() = latency },
    held

/// <summary>
/// What is heard is behind what the device has taken by what waits in the system, and the gaps of the system are counted with those of the ring. Worked by hand: the device takes 500 frames and says that 300 of them were heard.
/// </summary>
[<Fact>]
let ``what is heard and the gaps are read from a device that plays ahead`` () =
    let holds = ref (PlaysAhead(0L, 0, Int32.MaxValue, 0))
    let device, held = saying (fun () -> holds.Value) LatencyNotReported
    let engine, _ = emptyEngine ()

    match Player.start (Player.settings monoLayout 1024 256) (LateStage.identity ()) engine device with
    | Error fault -> Assert.Fail $"%A{fault}"
    | Ok player ->
        let given, _ = askedFor (held ()).Value 500
        same 500 given.Length
        holds.Value <- PlaysAhead(300L, 200, 0, 2)
        same 500L<sample> (Player.clock player).ClockTaken
        same 300L<sample> (Player.heard player)
        same 2 (Player.underruns player)
        holds.Value <- PlaysAhead(9000L, 0, 0, Int32.MaxValue)
        same 500L<sample> (Player.heard player)
        same Int32.MaxValue (Player.underruns player)
        same true (Player.stop player).IsOk

/// <summary>
/// On a device that asks for sound as it plays it, what is heard is what it has taken less its latency, and never less than nothing.
/// </summary>
[<Fact>]
let ``what is heard on a device that plays as it asks is what it took less its latency`` () =
    let latency =
        match Latency.create [ { Covers = Covers.Buffer; Amount = InFrames 120 } ] with
        | Ok latency -> LatencyReported latency
        | Error refusal -> failwith $"%A{refusal}"

    let device, held = saying (fun () -> PlaysAsAsked) latency
    let engine, _ = emptyEngine ()

    match Player.start (Player.settings monoLayout 1024 256) (LateStage.identity ()) engine device with
    | Error fault -> Assert.Fail $"%A{fault}"
    | Ok player ->
        same 0L<sample> (Player.heard player)
        askedFor (held ()).Value 100 |> ignore
        same 0L<sample> (Player.heard player)
        askedFor (held ()).Value 300 |> ignore
        same 280L<sample> (Player.heard player)
        same true (Player.stop player).IsOk

/// <summary>
/// The levels of a device that plays ahead are those of what is heard: with a loud half second handed over after a silent one and all of the loud part still waiting, the meter reads the silence, and once it is heard the loud part.
/// </summary>
[<Fact>]
let ``the levels keep step with what is heard`` () =
    let queued = ref 0
    let device, held = saying (fun () -> PlaysAhead(0L, queued.Value, 0, 0)) LatencyNotReported
    let observed, levels = Metering.observed device
    let loud = ref 0.0f

    let source =
        { new IFrameSource with
            /// <summary>Fills with the value of the moment.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames.</returns>
            member _.Fill target =
                target.Fill loud.Value
                target.Length }

    same true (observed.Start source).IsOk
    let hand frames = askedFor (held ()).Value frames |> ignore
    hand 9600
    loud.Value <- 1.0f
    hand 9600
    queued.Value <- 9600
    let waiting = levels ()
    same OutputLevels.floorLevel waiting.ChannelLevels[0].PeakLevel
    same 9600L<sample> waiting.EndFrame
    queued.Value <- 9120
    same 0.0<dB> (levels ()).ChannelLevels[0].PeakLevel
    queued.Value <- 0
    same 19200L<sample> (levels ()).EndFrame
