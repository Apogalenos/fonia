module Fonia.Surface.Tests.FlowTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Surface.Tests.Support

/// <summary>
/// The tempo map of a first tempo and its changes, or a failure of the test when the oracle's own input is refused.
/// </summary>
/// <param name="first">The beats a minute from the start.</param>
/// <param name="changes">Each beat at which a tempo takes over, and the beats a minute.</param>
/// <returns>The map.</returns>
let private mapOf first changes =
    match TempoMap.make first changes with
    | Ok map -> map
    | Error faults -> failwithf "the oracle's own tempo map was refused: %A" faults

/// <summary>
/// The position of a number of beats, or a failure of the test when it is refused.
/// </summary>
/// <param name="beats">The beats from the start.</param>
/// <returns>The position.</returns>
let private positionOf beats =
    match Beats.position beats with
    | Ok position -> position
    | Error fault -> failwithf "the oracle's own position was refused: %A" fault

/// <summary>
/// Checks that a move from now with a length in seconds is the older move from now of the same target, length and ease, as a flow.
/// </summary>
[<Fact>]
let ``towards lasting is the older fromNow with a linear ease`` () =
    let made = Flow.towards 4000.0<Hz> |> Flow.lasting 2.0<s> |> Flow.complete
    same (Ok(Fonia.Flow.Flow.fromNow 4000.0<Hz> 2.0<s> Fonia.Flow.Ease.linear)) made

/// <summary>
/// Checks that the ease step replaces the ease of the move and nothing else.
/// </summary>
[<Fact>]
let ``towards lasting ease is the older fromNow with that ease`` () =
    let made = Flow.towards 4000.0<Hz> |> Flow.lasting 0.3<s> |> Flow.ease Ease.smooth |> Flow.complete
    same (Ok(Fonia.Flow.Flow.fromNow 4000.0<Hz> 0.3<s> Fonia.Flow.Ease.smooth)) made

/// <summary>
/// Checks that the order of the steps does not matter: each step sets one property.
/// </summary>
[<Fact>]
let ``the steps of a move may come in any order`` () =
    let first = Flow.towards 1.0 |> Flow.lasting 2.0<s> |> Flow.ease Ease.cubicIn
    let second = Flow.towards 1.0 |> Flow.ease Ease.cubicIn |> Flow.lasting 2.0<s>
    same first second

/// <summary>
/// Checks that between is the older move between two values with its own start, for a frequency and for a number with no unit.
/// </summary>
[<Fact>]
let ``between lasting ease is the older between`` () =
    let hertz = Flow.between 200.0<Hz> 4000.0<Hz> |> Flow.lasting 1.5<s> |> Flow.ease Ease.exponentialOut |> Flow.complete
    same (Ok(Fonia.Flow.Flow.between 200.0<Hz> 4000.0<Hz> 1.5<s> Fonia.Flow.Ease.exponentialOut)) hertz
    let plain = Flow.between 0.0 1.0 |> Flow.lasting 0.25<s> |> Flow.complete
    same (Ok(Fonia.Flow.Flow.between 0.0 1.0 0.25<s> Fonia.Flow.Ease.linear)) plain

/// <summary>
/// Checks that a length given twice keeps the last one, whichever unit it was in, and an ease given twice keeps the last one.
/// </summary>
[<Fact>]
let ``a step given twice replaces the first`` () =
    let seconds = Flow.towards 1.0 |> Flow.lastingBeats 4.0<beat> |> Flow.lasting 2.0<s>
    same (Some(Interval.Seconds 2.0<s>)) seconds.Lasting
    let beats = Flow.towards 1.0 |> Flow.lasting 2.0<s> |> Flow.lastingBeats 4.0<beat>
    same (Some(Interval.Beats 4.0<beat>)) beats.Lasting
    let eased = Flow.towards 1.0 |> Flow.ease Ease.cubicIn |> Flow.ease Ease.quinticOut
    same Ease.quinticOut eased.Easing

/// <summary>
/// Checks the defaults of a move that has only a target: from now, no length, linear.
/// </summary>
[<Fact>]
let ``a move that has only a target starts from now, has no length and is linear`` () =
    let move = Flow.towards 4000.0<Hz>
    same (Beginning.Now, None, Fonia.Flow.Ease.linear) (move.Beginning, move.Lasting, move.Easing)
    same 4000.0<Hz> move.Aim
    same (Beginning.From 200.0<Hz>) (Flow.between 200.0<Hz> 4000.0<Hz>).Beginning

/// <summary>
/// Checks that a move with no length is refused with one fault that names it, with a tempo and without one.
/// </summary>
[<Fact>]
let ``a move with no length is refused`` () =
    same (Error [ FlowFault.DurationMissing ]) (Flow.towards 1.0 |> Flow.complete)
    same (Error [ FlowFault.DurationMissing ]) (Flow.towards 1.0 |> Flow.completeAt (mapOf 120.0<bpm> []) Beats.zero)

/// <summary>
/// Checks that a length that is not above nothing in seconds, or not a number, is refused with the length as written.
/// </summary>
[<Fact>]
let ``a length in seconds that is not above nothing is refused`` () =
    for length in [ 0.0<s>; -0.0<s>; -1.0<s>; nan * 1.0<s>; infinity * 1.0<s> ] do
        match Flow.towards 1.0 |> Flow.lasting length |> Flow.complete with
        | Error [ FlowFault.DurationNotPositive(Interval.Seconds written) ] ->
            same (System.BitConverter.DoubleToInt64Bits(float length)) (System.BitConverter.DoubleToInt64Bits(float written))
        | other -> Assert.Fail $"expected the one fault for {length} but found %A{other}"

/// <summary>
/// Checks that a length in beats with no tempo is the one fault TempoMissing, as a sound's length in beats is.
/// </summary>
[<Fact>]
let ``a length in beats with no tempo is a missing tempo`` () =
    same (Error [ FlowFault.TempoMissing ]) (Flow.towards 1.0 |> Flow.lastingBeats 8.0<beat> |> Flow.complete)

/// <summary>
/// Checks that a length in beats at a steady tempo is the seconds of the tempo, exactly: eight beats at 120 a minute are four seconds.
/// </summary>
[<Fact>]
let ``eight beats at a hundred and twenty are four seconds`` () =
    let made = Flow.towards 4000.0<Hz> |> Flow.lastingBeats 8.0<beat> |> Flow.completeAt (mapOf 120.0<bpm> []) Beats.zero
    same (Ok(Fonia.Flow.Flow.fromNow 4000.0<Hz> 4.0<s> Fonia.Flow.Ease.linear)) made

/// <summary>
/// Checks that a length in beats that crosses a change of tempo is the exact sum of its stretches: from beat 4, four beats at 120 until beat 6 then at 60 are 2 times half a second plus 2 seconds.
/// </summary>
[<Fact>]
let ``a length that crosses a change of tempo adds its stretches`` () =
    let map = mapOf 120.0<bpm> [ 6.0<beat>, 60.0<bpm> ]
    let made = Flow.towards 1.0 |> Flow.lastingBeats 4.0<beat> |> Flow.completeAt map (positionOf 4.0<beat>)
    same (Ok(Fonia.Flow.Flow.fromNow 1.0 3.0<s> Fonia.Flow.Ease.linear)) made

/// <summary>
/// Checks that a length in beats that is a third is exact and rounded once: a third of a beat at 124 a minute is the older division of two exact numbers.
/// </summary>
[<Fact>]
let ``a length in beats is the exact seconds rounded once`` () =
    let made = Flow.towards 1.0 |> Flow.lastingBeats 3.0<beat> |> Flow.completeAt (mapOf 124.0<bpm> []) Beats.zero
    same (Ok(Fonia.Flow.Flow.fromNow 1.0 (180.0 / 124.0 * 1.0<s>) Fonia.Flow.Ease.linear)) made

/// <summary>
/// Checks that a length in seconds is not changed by a tempo: the same flow with and without one.
/// </summary>
[<Fact>]
let ``a length in seconds is the same with a tempo and without one`` () =
    let move = Flow.between 1.0 3.0 |> Flow.lasting 0.75<s>
    same (Flow.complete move) (Flow.completeAt (mapOf 97.0<bpm> [ 3.0<beat>, 50.0<bpm> ]) (positionOf 2.0<beat>) move)

/// <summary>
/// Checks that a length in beats that is not above nothing, or not a number, is refused with a tempo given.
/// </summary>
[<Fact>]
let ``a length in beats that is not above nothing is refused with a tempo`` () =
    let map = mapOf 120.0<bpm> []

    for length in [ 0.0<beat>; -2.0<beat>; nan * 1.0<beat>; infinity * 1.0<beat> ] do
        same true (Flow.towards 1.0 |> Flow.lastingBeats length |> Flow.completeAt map Beats.zero |> Result.isError)

    same (Error [ FlowFault.DurationNotPositive(Interval.Beats 0.0<beat>) ]) (Flow.towards 1.0 |> Flow.lastingBeats 0.0<beat> |> Flow.completeAt map Beats.zero)

/// <summary>
/// Checks that every fault of a move is reported together, in the order aim, start, length.
/// </summary>
[<Fact>]
let ``every fault of a move is reported together`` () =
    let made = Flow.between nan infinity |> Flow.lasting 0.0<s> |> Flow.complete

    match made with
    | Error [ FlowFault.AimNotFinite aim; FlowFault.StartNotFinite start; FlowFault.DurationNotPositive _ ] ->
        same (true, true) (System.Double.IsPositiveInfinity aim, System.Double.IsNaN start)
    | other -> Assert.Fail $"expected the three faults in order but found %A{other}"

/// <summary>
/// Checks that the sine of the surface is the older sine of the same frequency, as a flow.
/// </summary>
[<Fact>]
let ``sine is the older sine`` () =
    same (Fonia.Flow.Flow.sine 5.0<Hz>) (Flow.sine 5.0<Hz>)

/// <summary>
/// Checks that scale is the older scale, with the unit of the amount, and that a scaled sine in cents is a flow in cents.
/// </summary>
[<Fact>]
let ``scale is the older scale and gives the unit of the amount`` () =
    same (Fonia.Flow.Flow.scale 12.0<cent> (Fonia.Flow.Flow.sine 5.0<Hz>)) (Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>)
    same (Fonia.Flow.Flow.scale 2.0<Hz> (Fonia.Flow.Flow.sine 1.0<Hz>)) (Flow.sine 1.0<Hz> |> Flow.scale 2.0<Hz>)

/// <summary>
/// Checks the approved flow lines, as written and laid out, and what they make.
/// </summary>
[<Fact>]
let ``the approved swell and wobble compile and make the older flows`` () =
    let swell =
        Flow.towards 4000.0<Hz>
        |> Flow.lastingBeats 8.0<beat>
        |> Flow.ease Ease.smooth

    let wobble =
        Flow.sine 5.0<Hz>
        |> Flow.scale 12.0<cent>

    same (Ok(Fonia.Flow.Flow.fromNow 4000.0<Hz> 4.0<s> Fonia.Flow.Ease.smooth)) (swell |> Flow.completeAt (mapOf 120.0<bpm> []) Beats.zero)
    same (Error [ FlowFault.TempoMissing ]) (Flow.complete swell)
    same (Fonia.Flow.Flow.scale 12.0<cent> (Fonia.Flow.Flow.sine 5.0<Hz>)) wobble
