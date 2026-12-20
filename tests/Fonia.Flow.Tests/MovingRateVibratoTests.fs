module Fonia.Flow.Tests.MovingRateVibratoTests

open System
open Xunit
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport
open Fonia.Flow.Tests.Meaning

let private rate = 48000

/// <summary>
/// The turns of a sine whose rate follows a function of the seconds, by the composite Simpson rule over each sample interval cut in eight, summed from the start: nothing of the engine's closed form is in it.
/// </summary>
/// <param name="rateAt">The rate in hertz at a time in seconds.</param>
/// <param name="count">The number of samples.</param>
/// <returns>The turns at each sample from zero to the count.</returns>
let private turnsByQuadrature rateAt count =
    let step = 1.0 / float rate
    let panel = step / 8.0

    let interval index =
        let start = float index * step
        let at k = rateAt (start + float k * panel)

        panel / 3.0
        * (at 0 + 4.0 * at 1 + 2.0 * at 2 + 4.0 * at 3 + 2.0 * at 4 + 4.0 * at 5 + 2.0 * at 6 + 4.0 * at 7 + at 8)

    Array.scan (+) 0.0 (Array.init count interval)

/// <summary>
/// The sine of a number of turns, in float64.
/// </summary>
/// <param name="turns">The turns.</param>
/// <returns>The sine.</returns>
let private sineOfTurns turns = Math.Sin(2.0 * Math.PI * (turns - floor turns))

/// <summary>
/// The largest distance between the samples the plan gives for an expression and an oracle's values.
/// </summary>
/// <param name="expression">The expression.</param>
/// <param name="oracle">The value at each sample, from the first.</param>
/// <param name="first">The first sample.</param>
/// <returns>The largest absolute difference.</returns>
let private farthest expression oracle first =
    let plan = planOf rate expression
    let found = evaluated true 256 plan 0L (int64 first) (Array.length oracle)
    Array.mapi (fun index each -> abs (float each - Array.item index oracle)) found |> Array.max

/// <summary>
/// A vibrato whose rate rises in a straight line from 5 hertz to 7.5 hertz over two seconds, and then stays at 7.5, is the sine of the integral of that rate, at every sample of three seconds, to two millionths, against the Simpson integral of the rate.
/// </summary>
[<Fact>]
let ``a vibrato whose rate sweeps in a straight line is the sine of the integral of the rate`` () =
    let count = 3 * rate
    let rateAt time = 5.0 + 2.5 * Math.Min(time / 2.0, 1.0)
    let turns = turnsByQuadrature rateAt count
    let oracle = Array.init count (fun index -> sineOfTurns turns[index])
    let expression = Sine(Move(n 5.0, n 7.5, n 2.0, Ease.linear), n 1.0)
    Assert.True(farthest expression oracle 0 < 2.0e-6, "the linear sweep is not the integral of its rate")

/// <summary>
/// A vibrato whose rate rises exponentially (the slow start of the exponential ease) from 4 hertz to 9 is the sine of the integral of that rate, to four millionths.
/// </summary>
[<Fact>]
let ``a vibrato whose rate sweeps exponentially is the sine of the integral of the rate`` () =
    let count = 3 * rate
    let rateAt time = 4.0 + 5.0 * (Math.Pow(2.0, 10.0 * Math.Min(time / 2.0, 1.0)) - 1.0) / 1023.0
    let turns = turnsByQuadrature rateAt count
    let oracle = Array.init count (fun index -> sineOfTurns turns[index])
    let expression = Sine(Move(n 4.0, n 9.0, n 2.0, Ease.exponentialIn), n 1.0)
    Assert.True(farthest expression oracle 0 < 4.0e-6, "the exponential sweep is not the integral of its rate")

/// <summary>
/// A vibrato that holds 5 hertz for a second and then rises to 7.5 hertz over two seconds, written as a sine of a sequence of rates, carries its phase over the join: it is the sine of the integral of the rate, and no two neighbouring samples are further apart than a sample's worth of its own highest rate allows.
/// </summary>
[<Fact>]
let ``a vibrato that holds a rate and then sweeps keeps its phase across the join`` () =
    let count = 4 * rate
    let rateAt time = if time <= 1.0 then 5.0 else 5.0 + 2.5 * Math.Min((time - 1.0) / 2.0, 1.0)
    let turns = turnsByQuadrature rateAt count
    let oracle = Array.init count (fun index -> sineOfTurns turns[index])
    let rates = Sequence([ legOf (level 5.0) 1.0 ], Move(n 5.0, n 7.5, n 2.0, Ease.linear))
    let expression = Sine(rates, n 1.0)
    Assert.True(farthest expression oracle 0 < 3.0e-6, "the phase is not carried over the join")

    let found = evaluated true 256 (planOf rate expression) 0L 0L count
    let widest = found |> Array.pairwise |> Array.map (fun (before, after) -> abs (after - before)) |> Array.max
    Assert.True(float widest <= 2.0 * Math.PI * 7.5 / float rate * 1.0001, $"a step of {widest}")

/// <summary>
/// The same vibrato far into a long note (at five minutes, the rate long since at 7.5 hertz and the phase at 2200 turns) is still the sine of the integral of the rate to two millionths: no phase is accumulated, so none drifts.
/// </summary>
[<Fact>]
let ``a vibrato of moving rate is exact five minutes into the note`` () =
    let expression = Sine(Move(n 5.0, n 7.5, n 2.0, Ease.linear), n 1.0)
    let atTwo = 5.0 * 2.0 + 2.5 * 2.0 / 2.0
    let first = 300 * rate
    let count = 4800
    let oracle = Array.init count (fun index -> sineOfTurns (atTwo + 7.5 * (float (first + index) / float rate - 2.0)))
    Assert.True(farthest expression oracle first < 2.0e-6, "the phase drifted")

/// <summary>
/// A vibrato of moving rate on a pitch, in cents, as a ratio: two to the power of fifty cents times the sine over twelve hundred, equal to the oracle's to two parts in a million, over the length of the sweep.
/// </summary>
[<Fact>]
let ``a vibrato of moving rate on a pitch is the ratio of its cents`` () =
    let count = 3 * rate
    let rateAt time = 5.0 + 2.5 * Math.Min(time / 2.0, 1.0)
    let turns = turnsByQuadrature rateAt count
    let oracle = Array.init count (fun index -> Math.Pow(2.0, 50.0 * sineOfTurns turns[index] / 1200.0))
    let cents = Scaled(Sine(Move(n 5.0, n 7.5, n 2.0, Ease.linear), n 1.0), n 50.0)
    let expression = TwoToThe(cents, n 1200.0)
    let plan = planOf rate expression
    let found = evaluated true 256 plan 0L 0L count
    let off = Array.mapi (fun index each -> abs (float each / oracle[index] - 1.0)) found |> Array.max
    Assert.True(off < 2.0e-6, $"the ratio is off by {off}")

/// <summary>
/// The render cut into blocks of any start and length gives the samples of the render in one piece, bit for bit, in the vector form and the scalar one, and the plan equals the meaning written out plainly: a function of the sample number and nothing else.
/// </summary>
[<Fact>]
let ``a vibrato of moving rate gives the same samples in any cut`` () =
    let expression = Sine(Sequence([ legOf (level 5.0) 0.5 ], Move(n 5.0, n 7.5, n 1.0, Ease.linear)), n 0.8)
    let count = 3 * rate / 2
    let plan = planOf rate expression
    let whole = evaluated true 256 plan 0L 0L count

    same (patternsOf whole) (patternsOf (evaluated false 256 plan 0L 0L count))
    same (patternsOf whole) (patternsOf (block (rateOf rate) expression 0L 0L count))

    for length in [ 1; 3; 4; 5; 7; 8; 9; 127; 128; 129; 1001 ] do
        let pieces =
            [ 0..length .. count - 1 ]
            |> List.map (fun first -> evaluated true 256 plan 0L (int64 first) (min length (count - first)))
            |> Array.concat

        same (patternsOf whole) (patternsOf pieces)

/// <summary>
/// The sweeps that have an exact phase are the linear one and the exponential one that starts slowly; a rate that eases smoothly, or any other ease, has none, and the plan says so as a typed refusal that names the ease, not a throw and not a drifting approximation.
/// </summary>
[<Fact>]
let ``a rate that eases smoothly is refused as having no exact phase`` () =
    for ease in [ Ease.smooth; Ease.quadraticIn; Ease.exponentialOut; Ease.sinusoidalInOut ] do
        let expression = Sine(Move(n 5.0, n 7.5, n 2.0, ease), n 1.0)

        match Plan.compile (rateOf rate) expression with
        | Error(FrequencyRefused(FrequencyEaseNotClosed found)) -> same ease found
        | other -> Assert.Fail $"expected a refusal naming the ease, got %A{other}"
