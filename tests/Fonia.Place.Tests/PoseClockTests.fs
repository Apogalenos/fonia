module Fonia.Place.Tests.PoseClockTests

open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// The tracker clock of a name and a count of ticks in a second that the test knows are valid.
/// </summary>
/// <param name="name">The identity.</param>
/// <param name="perSecond">The ticks in a second.</param>
/// <returns>The clock.</returns>
let clockOf name perSecond =
    match TrackerClock.create name perSecond with
    | Ok clock -> clock
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The anchor of a pair of counts that the test knows are valid.
/// </summary>
/// <param name="ticks">The tracker's ticks.</param>
/// <param name="sample">The engine's sample.</param>
/// <returns>The anchor.</returns>
let anchorOf ticks sample =
    match ClockAnchor.create ticks sample with
    | Ok anchor -> anchor
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The span of seconds that the test knows is valid.
/// </summary>
/// <param name="seconds">The span.</param>
/// <returns>The span.</returns>
let spanOf seconds =
    match MapSpan.create seconds with
    | Ok span -> span
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The map of a clock through anchors, with the standard span of one second.
/// </summary>
/// <param name="clock">The clock.</param>
/// <param name="anchors">The pairs of ticks and samples, oldest first.</param>
/// <returns>The map or its fault.</returns>
let mapThrough clock anchors =
    ClockMap.fromAnchors clock MapSpan.standard (anchors |> List.map (fun (ticks, sample) -> anchorOf ticks sample))

/// <summary>
/// The map the test knows is valid.
/// </summary>
/// <param name="clock">The clock.</param>
/// <param name="anchors">The pairs of ticks and samples, oldest first.</param>
/// <returns>The map.</returns>
let validMap clock anchors =
    match mapThrough clock anchors with
    | Ok map -> map
    | Error fault -> failwith $"refused: %A{fault}"

let milliseconds = clockOf "test-milliseconds" 1000L
let nanoseconds = clockOf "test-nanoseconds" 1_000_000_000L

/// <summary>
/// A clock needs a name and a positive count of ticks in a second.
/// </summary>
[<Fact>]
let ``a clock needs a name and a positive count of ticks in a second`` () =
    same (Error ClockNameEmpty) (TrackerClock.create "" 1000L)
    same (Error(TicksPerSecondNotPositive 0L)) (TrackerClock.create "a" 0L)
    same (Error(TicksPerSecondNotPositive -5L)) (TrackerClock.create "a" -5L)
    same 1_000_000_000L (TrackerClock.ticksPerSecond nanoseconds)
    same false (milliseconds = nanoseconds)

/// <summary>
/// A velocity is refused when a part is not finite or the magnitude is beyond its limit.
/// </summary>
[<Fact>]
let ``a velocity is refused when a part is not finite or the magnitude is beyond its limit`` () =
    same true (Result.isOk (Velocity.linear 0.0 0.0 1000.0))
    same (Error(VelocityBeyondLimit(sqrt 1000001.0))) (Velocity.linear 0.0 1000.0 1.0)
    same (Error(VelocityNotFinite infinity)) (Velocity.linear 0.0 infinity 1.0)
    same true (Result.isOk (Velocity.angular 20.0 0.0 0.0))
    same true (Result.isError (Velocity.angular 21.0 0.0 0.0))
    same true (Result.isError (Velocity.angular 15.0 15.0 0.0))
    same true (match Velocity.angular nan 0.0 0.0 with Error(VelocityNotFinite value) -> value <> value | _ -> false)
    same true (match Velocity.angular 3.0 -4.0 0.0 with Ok(Velocity.Parts(x, y, z)) -> x = 3.0 && y = -4.0 && z = 0.0 | _ -> false)

/// <summary>
/// An anchor is refused below zero and a span outside zero to an hour.
/// </summary>
[<Fact>]
let ``an anchor is refused below zero and a span outside zero to an hour`` () =
    same (Error(AnchorBelowZero(-1L, 5L))) (ClockAnchor.create -1L 5L)
    same (Error(AnchorBelowZero(5L, -1L))) (ClockAnchor.create 5L -1L)
    same true (Result.isOk (ClockAnchor.create 0L 0L))
    same (Error(SpanOutsideRange 0.0)) (MapSpan.create 0.0)
    same (Error(SpanOutsideRange 3601.0)) (MapSpan.create 3601.0)
    same true (Result.isOk (MapSpan.create 3600.0))
    same true (match MapSpan.create nan with Error(SpanOutsideRange value) -> value <> value | _ -> false)

/// <summary>
/// No anchor and one anchor give a refusal and not a rate.
/// </summary>
[<Fact>]
let ``no anchor and one anchor give a refusal and not a rate`` () =
    same (Error NoAnchors) (mapThrough milliseconds [])
    same (Error OneAnchor) (mapThrough milliseconds [ 500L, 24000L ])

/// <summary>
/// Anchors that go backwards or stand still in either clock are refused at the first that does.
/// </summary>
[<Fact>]
let ``anchors that go backwards or stand still in either clock are refused at the first that does`` () =
    same (Error(AnchorsNotAscending 1)) (mapThrough milliseconds [ 1000L, 48000L; 500L, 72000L ])
    same (Error(AnchorsNotAscending 1)) (mapThrough milliseconds [ 1000L, 48000L; 1000L, 72000L ])
    same (Error(AnchorsNotAscending 1)) (mapThrough milliseconds [ 0L, 48000L; 2000L, 48000L ])
    same (Error(AnchorsNotAscending 1)) (mapThrough milliseconds [ 0L, 48000L; 2000L, 40000L ])
    same (Error(AnchorsNotAscending 2)) (mapThrough milliseconds [ 0L, 0L; 2000L, 96000L; 3000L, 95000L ])
    same (Error(AnchorsNotAscending 2)) (mapThrough milliseconds [ 0L, 0L; 1000L, 48000L; 1000L, 52000L ])

/// <summary>
/// The map through two anchors a second apart is the line through them.
/// </summary>
[<Fact>]
let ``the map through two anchors a second apart is the line through them`` () =
    let map = validMap milliseconds [ 0L, 0L; 1000L, 48000L ]
    same 0.0 (ClockMap.samplePosition map 0L)
    same 24000.0 (ClockMap.samplePosition map 500L)
    same 48000.0 (ClockMap.samplePosition map 1000L)
    same 96000.0 (ClockMap.samplePosition map 2000L)
    same -48.0 (ClockMap.samplePosition map -1L)
    same 48000.0 (ClockMap.samplesPerSecond map)
    same milliseconds (ClockMap.clockOf map)

/// <summary>
/// A clock in nanoseconds and one in milliseconds give the same positions for the same moments.
/// </summary>
[<Fact>]
let ``a clock in nanoseconds and one in milliseconds give the same positions for the same moments`` () =
    let slow = validMap milliseconds [ 0L, 0L; 1000L, 48000L ]
    let fast = validMap nanoseconds [ 0L, 0L; 1_000_000_000L, 48000L ]
    same 48000.0 (ClockMap.samplePosition fast 1_000_000_000L)
    same true (abs (ClockMap.samplePosition fast 500_000_000L - 24000.0) < 1e-9)
    same true (abs (ClockMap.samplePosition fast 123_456_789L - ClockMap.samplePosition slow 123L - 48.0 * 0.456789) < 1e-9)
    same true (abs (ClockMap.samplesPerSecond fast - 48000.0) < 1e-9)

/// <summary>
/// The map uses the latest anchor and the newest earlier one at least the span before it.
/// </summary>
[<Fact>]
let ``the map uses the latest anchor and the newest earlier one at least the span before it`` () =
    let map = validMap milliseconds [ 0L, 0L; 500L, 24000L; 1200L, 60000L ]
    same 30000.0 (ClockMap.samplePosition map 600L)
    same 60000.0 (ClockMap.samplePosition map 1200L)
    let latestTwo = validMap milliseconds [ 0L, 0L; 1000L, 48000L; 2000L, 100000L ]
    same 74000.0 (ClockMap.samplePosition latestTwo 1500L)
    same 152000.0 (ClockMap.samplePosition latestTwo 3000L)
    same 100000.0 (ClockMap.samplePosition latestTwo 2000L)

/// <summary>
/// Anchors all closer than the span to the latest are refused with the widest they have.
/// </summary>
[<Fact>]
let ``anchors all closer than the span to the latest are refused with the widest they have`` () =
    same (Error(AnchorsTooClose 0.5)) (mapThrough milliseconds [ 0L, 0L; 500L, 24000L ])
    same (Error(AnchorsTooClose 0.9)) (mapThrough milliseconds [ 0L, 0L; 600L, 28800L; 900L, 43200L ])

/// <summary>
/// A shorter span lets nearer anchors make the map.
/// </summary>
[<Fact>]
let ``a shorter span lets nearer anchors make the map`` () =
    let anchors = [ anchorOf 0L 0L; anchorOf 100L 4000L; anchorOf 500L 24000L ]
    same (Error(AnchorsTooClose 0.5)) (ClockMap.fromAnchors milliseconds MapSpan.standard anchors)

    match ClockMap.fromAnchors milliseconds (spanOf 0.25) anchors with
    | Ok found ->
        same 24000.0 (ClockMap.samplePosition found 500L)
        same 14000.0 (ClockMap.samplePosition found 300L)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// The latest anchor and the one it was made with are on the map within a rounding.
/// </summary>
[<Fact>]
let ``the latest anchor and the one it was made with are on the map within a rounding`` () =
    let random = System.Random 3
    for _ in 1..500 do
        let first = int64 (random.Next(0, 1_000_000))
        let ticks = [ first; first + 1_000_000_000L + int64 (random.Next(0, 1000)); first + 3_000_000_000L + int64 (random.Next(0, 1000)) ]
        let samples = [ 0L; 48000L + int64 (random.Next(0, 5)); 144000L + int64 (random.Next(0, 9)) ]
        let anchors = List.zip ticks samples
        let map = validMap nanoseconds anchors
        same (float (List.last samples)) (ClockMap.samplePosition map (List.last ticks))
        same true (abs (ClockMap.samplePosition map (List.item 1 ticks) - float (List.item 1 samples)) < 1e-6)
        same true (ClockMap.samplePosition map (List.last ticks + 1L) > ClockMap.samplePosition map (List.last ticks))
