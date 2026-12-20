module Fonia.Primitives.Tests.RampTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Primitives.Tests.ExactSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let private unit = Math.Pow(2.0, -53.0)

/// <summary>
/// A ramp that must be valid.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The ramp.</returns>
let private rampOf startSample startValue endSample endValue =
    match Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue with
    | Ok ramp -> ramp
    | Error error -> failwith $"a ramp of the test is refused: %A{error}"

/// <summary>
/// The value of a ramp at a clock.
/// </summary>
/// <param name="ramp">The ramp.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private at ramp clock = Ramp.valueAt ramp (clock * 1L<sample>)

/// <summary>
/// The exact value of the straight line by hand: the start value plus the difference times the distance over the length,
/// from the exact values of the doubles.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end, above the start.</param>
/// <param name="endValue">The value at the end.</param>
/// <param name="clock">The clock between the two.</param>
/// <returns>The numerator and the positive denominator.</returns>
let private exactLine startSample startValue endSample endValue clock =
    let first = fractionOf startValue
    let difference = minus (fractionOf endValue) first
    plus first (times difference (over (wholeOf (clock - startSample)) (wholeOf (endSample - startSample))))

/// <summary>
/// The bound on the error of the evaluation in double, analysed before any run: the difference of the ends has one
/// rounding, its product with the exact distance one more, the quotient by the length one more, the sum one more, so
/// four roundings of at most half a unit in the last place each, 2 to the power -53 of the magnitude, and no magnitude
/// reached is above the sum of the magnitudes of the two ends.
/// </summary>
/// <param name="startValue">The value at the start.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The bound.</returns>
let private boundOf startValue endValue = 4.0 * unit * (abs startValue + abs endValue)

let private cases =
    [ 100L, 220.0, 900L, 1760.0
      0L, 1.0, 1L, 0.0
      7L, -0.3, 8L, 0.3
      50L, 3000.5, 1000L, 40.0
      0L, 200.0, 800L, -200.0
      0L, 0.1, 4800L, 0.001
      1000L, 1e-9, 1000000L, 1e9
      5L, 0.25, 48005L, 0.25
      10_000_000_000L, 440.0, 10_000_192_000L, 880.0
      0L, -1e300, 3L, 1e300 ]

/// <summary>
/// The clocks tried on a ramp: round its ends, on both sides, and between.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <returns>The clocks.</returns>
let private clocksAround startSample endSample =
    let middle = startSample + (endSample - startSample) / 2L
    let third = startSample + (endSample - startSample) / 3L
    [ startSample - 1L; startSample; startSample + 1L; third; middle; endSample - 1L; endSample; endSample + 1L; endSample + 100000L ]
    |> List.filter (fun clock -> clock >= 0L)

/// <summary>
/// The clocks and the findings of a function that claims to give the value of a ramp, against the exact line: at a
/// clock before the start and at the start it must give the start value exactly, at the end and after it the end value
/// exactly, between them the exact line within the analysed bound.
/// </summary>
/// <param name="candidate">The function under test: start sample, start value, end sample, end value, clock, value.</param>
/// <returns>The clocks where it is wrong.</returns>
let private findings candidate =
    [ for startSample, startValue, endSample, endValue in cases do
          for clock in clocksAround startSample endSample do
              let actual = candidate startSample startValue endSample endValue clock

              let right =
                  match clock <= startSample, clock >= endSample with
                  | _, true -> actual = endValue
                  | true, false -> actual = startValue
                  | false, false -> within (exactLine startSample startValue endSample endValue clock) (boundOf startValue endValue) actual

              if not right then
                  yield startSample, endSample, clock ]

/// <summary>
/// The evaluation of the code, in the shape the findings take.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private ofCode startSample startValue endSample endValue clock = at (rampOf startSample startValue endSample endValue) clock

/// <summary>
/// A planted wrong answer: the line goes on past its ends.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private extrapolating startSample startValue endSample endValue clock =
    startValue + (endValue - startValue) * float (clock - startSample) / float (endSample - startSample)

/// <summary>
/// A planted wrong answer: the whole evaluation in single precision.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private inSingle startSample startValue endSample endValue clock =
    match clock <= startSample, clock >= endSample with
    | _, true -> endValue
    | true, false -> startValue
    | false, false ->
        let first, last = float32 startValue, float32 endValue
        float (first + (last - first) * float32 (clock - startSample) / float32 (endSample - startSample))

/// <summary>
/// A planted wrong answer: the fraction of the way taken in whole numbers.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private wholeFraction startSample startValue endSample endValue clock =
    match clock <= startSample, clock >= endSample with
    | _, true -> endValue
    | true, false -> startValue
    | false, false -> startValue + (endValue - startValue) * float ((clock - startSample) / (endSample - startSample))

/// <summary>
/// A planted wrong answer: the length counted one sample too long.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private oneTooLong startSample startValue endSample endValue clock =
    match clock <= startSample, clock >= endSample with
    | _, true -> endValue
    | true, false -> startValue
    | false, false -> startValue + (endValue - startValue) * float (clock - startSample) / float (endSample - startSample + 1L)

/// <summary>
/// A planted wrong answer: the ends are not held, the start value is given only at the start itself.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <param name="clock">The clock.</param>
/// <returns>The value.</returns>
let private startsAtZeroBefore startSample startValue endSample endValue clock =
    match clock < startSample, clock >= endSample with
    | _, true -> endValue
    | true, false -> 0.0
    | false, false -> startValue + (endValue - startValue) * float (clock - startSample) / float (endSample - startSample)

/// <summary>
/// The value of a ramp is the exact straight line within the analysed bound between the ends, and exactly the end values
/// before the start and from the end on, in every case, at clocks around each end and in the middle.
/// </summary>
[<Fact>]
let ``a ramp is the exact line between its ends and holds them outside`` () =
    same [] (findings ofCode)

/// <summary>
/// Planted wrong answers: a line that goes on past its ends, a single-precision evaluation, a fraction taken in whole
/// numbers, a length one too long and a start that is not held are each refused by the same check.
/// </summary>
[<Fact>]
let ``the check refuses an extrapolation, a single, a whole fraction, a long length and an unheld start`` () =
    for name, wrong in [ "extrapolating", extrapolating; "single", inSingle; "whole fraction", wholeFraction; "one too long", oneTooLong; "unheld start", startsAtZeroBefore ] do
        if (findings wrong).IsEmpty then
            Assert.Fail $"the planted {name} answer passes the check"

/// <summary>
/// A ramp of no length is a step: the start value before its sample and the end value from it on; a ramp of equal ends is
/// that value everywhere, exactly.
/// </summary>
[<Fact>]
let ``a ramp of no length is a step and a ramp of equal ends is constant`` () =
    let step = rampOf 100L 3.0 100L 7.0
    same [ 3.0; 3.0; 7.0; 7.0 ] [ at step 0L; at step 99L; at step 100L; at step 101L ]
    let flat = rampOf 10L 0.3 5000L 0.3
    same true ([ 0L; 9L; 10L; 11L; 2500L; 4999L; 5000L; 9999999L ] |> List.forall (fun clock -> at flat clock = 0.3))

/// <summary>
/// The maker refuses a start before the clock begins, an end before the start and a value that is not finite, naming
/// what it found; the first fault in that order is the one given.
/// </summary>
[<Fact>]
let ``a ramp that cannot be is refused with what was found`` () =
    let attempt startSample startValue endSample endValue = Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue |> Result.map ignore
    same (Error(SampleBeforeClock -1L)) (attempt -1L 0.0 10L 1.0)
    same (Error(EndBeforeStart(10L, 9L))) (attempt 10L 0.0 9L 1.0)
    same (Error(SampleBeforeClock -5L)) (attempt -5L 0.0 -9L 1.0)
    same true (match attempt 0L Double.NaN 10L 1.0 with | Error(ValueNotFinite value) -> Double.IsNaN value | _ -> false)
    same (Error(ValueNotFinite Double.PositiveInfinity)) (attempt 0L 0.0 10L Double.PositiveInfinity)
    same (Error(ValueNotFinite Double.NegativeInfinity)) (attempt 0L Double.NegativeInfinity 10L 1.0)
    same (Ok()) (attempt 0L 0.0 0L 0.0)

/// <summary>
/// A new ramp that starts inside a running one begins at the running one's value at that sample, bit for bit (ADR-0001
/// rule 14a), and at that sample before, inside and after the running ramp; and it ends where it was told to.
/// </summary>
[<Fact>]
let ``a ramp started inside a running one begins at the running value`` () =
    let running = rampOf 100L 220.0 900L 1760.0

    for started in [ 100L; 101L; 500L; 899L; 900L; 5000L; 0L; 50L ] do
        match Ramp.retarget running (started * 1L<sample>) ((started + 480L) * 1L<sample>) 55.0 with
        | Ok next ->
            same (at running started) (at next started)
            same 55.0 (at next (started + 480L))
            same 55.0 (at next (started + 100000L))
        | Error error -> Assert.Fail $"a retargeting of the test is refused: %A{error}"

/// <summary>
/// The planted answer of a new ramp that starts from the old ramp's target in place of its value is not continuous, and
/// the check of continuity refuses it.
/// </summary>
[<Fact>]
let ``a new ramp that starts from the old target breaks the continuity the check demands`` () =
    let running = rampOf 100L 220.0 900L 1760.0
    let fromTheTarget = rampOf 500L 1760.0 980L 55.0
    same false (at running 500L = at fromTheTarget 500L)

/// <summary>
/// A retargeting that ends before it starts, or starts before the clock, is refused.
/// </summary>
[<Fact>]
let ``a retargeting that cannot be is refused`` () =
    let running = rampOf 100L 220.0 900L 1760.0
    same (Error(EndBeforeStart(500L, 499L))) (Ramp.retarget running 500L<sample> 499L<sample> 1.0 |> Result.map ignore)
    same (Error(SampleBeforeClock -3L)) (Ramp.retarget running -3L<sample> 10L<sample> 1.0 |> Result.map ignore)
    same (Error(ValueNotFinite Double.NaN) |> Result.mapError string) (Ramp.retarget running 5L<sample> 10L<sample> Double.NaN |> Result.map ignore |> Result.mapError string)

/// <summary>
/// For a rising ramp the value never falls from one clock to the next, and for a falling one it never rises, bit for bit.
/// </summary>
[<Fact>]
let ``a ramp is monotone between its ends`` () =
    for startSample, startValue, endSample, endValue in cases |> List.filter (fun (_, _, endSample, _) -> endSample < 1_000_000L) do
        let ramp = rampOf startSample startValue endSample endValue
        let values = [ for clock in max 0L (startSample - 3L) .. endSample + 3L -> at ramp clock ]
        let ordered = if endValue >= startValue then List.pairwise values |> List.forall (fun (before, after) -> before <= after) else List.pairwise values |> List.forall (fun (before, after) -> before >= after)
        same true ordered

/// <summary>
/// The two forms of filling a block.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// A block of a ramp by one of the two forms.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="ramp">The ramp.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockOf form ramp clock length =
    let target = Array.create length -99.0f

    match form with
    | ByNumbers -> Ramp.fillNumbers ramp (clock * 1L<sample>) (Span<float32> target)
    | ByLanes -> Ramp.fillLanes ramp (clock * 1L<sample>) (Span<float32> target)

    target

/// <summary>
/// A block holds the value of the ramp at each clock, rounded once to single precision, in both forms and on every
/// length, from a start before, inside and after the ramp.
/// </summary>
[<Fact>]
let ``a block holds the value at each clock in both forms`` () =
    let ramp = rampOf 20L 220.0 60L 1760.0

    for clock in [ 0L; 18L; 19L; 40L; 59L; 61L; 1_000_000_000_000L ] do
        for length in lengths do
            let expected = Array.init length (fun index -> float32 (at ramp (clock + int64 index)))
            same (patternsOf expected) (patternsOf (blockOf ByNumbers ramp clock length))
            same (patternsOf expected) (patternsOf (blockOf ByLanes ramp clock length))

/// <summary>
/// Any cut of a span of clock into blocks gives the same bits as the whole, in both forms.
/// </summary>
[<Property>]
let ``a ramp cut into blocks anywhere gives the same bits as the whole`` () =
    let ramp = rampOf 20L 220.0 60L 1760.0
    let cuts = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.choose (0, length) |> Gen.map (fun cut -> length, cut))

    Prop.forAll (Arb.fromGen (Gen.zip cuts (Gen.choose (0, 100)))) (fun ((length, cut), clock) ->
        let clock = int64 clock

        [ ByNumbers; ByLanes ]
        |> List.forall (fun form ->
            let whole = blockOf form ramp clock length
            let parts = Array.append (blockOf form ramp clock cut) (blockOf form ramp (clock + int64 cut) (length - cut))
            patternsOf whole = patternsOf parts))

/// <summary>
/// The rounding of a value to single precision is the one rounding of a block's element: a value of the double ramp whose
/// float32 is not the float32 of its neighbours' average is kept apart, so a block is never computed in single precision.
/// </summary>
[<Fact>]
let ``a block is the double evaluation rounded once, not an evaluation in single precision`` () =
    let ramp = rampOf 0L 0.1 4800L 0.001
    let block = blockOf ByLanes ramp 0L 4800
    let single = Array.init 4800 (fun index -> let first, last = 0.1f, 0.001f in first + (last - first) * float32 index / 4800.0f)
    same true (block |> Array.zip single |> Array.exists (fun (wrong, right) -> BitConverter.SingleToUInt32Bits wrong <> BitConverter.SingleToUInt32Bits right))
