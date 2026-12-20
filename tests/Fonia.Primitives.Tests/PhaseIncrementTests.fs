module Fonia.Primitives.Tests.PhaseIncrementTests

open System
open System.Numerics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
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

let private rates = [ 44100; 48000; 96000; 22050; 11025; 44101; 7 ]

/// <summary>
/// The rate of a number of hertz.
/// </summary>
/// <param name="hertz">The hertz, positive.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error error -> failwith $"a rate of the test is refused: %A{error}"

/// <summary>
/// The increment of the code, as steps.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The steps.</returns>
let private incrementOf hertz frequency =
    let (Phase.Phase steps) = PhaseIncrement.ofFrequency (rateOf hertz) (frequency * 1.0<hertz>)
    steps

/// <summary>
/// The exact value of a frequency times 2 to the power 32 over a rate, as a fraction by hand.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The numerator and the positive denominator.</returns>
let private exactQuotient hertz frequency =
    let numerator, denominator = exactFraction frequency
    numerator * period, denominator * bigint (int hertz)

/// <summary>
/// Where the exact quotient lies against the limit of 2 to the power 50 that the rule gives a meaning up to.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>1 when it is clearly beyond the limit, -1 when clearly within it, 0 within one unit of it (the double's own rounding is far smaller).</returns>
let private againstLimit hertz frequency =
    let numerator, denominator = exactQuotient hertz frequency
    let magnitude = BigInteger.Abs numerator
    let limit = BigInteger.Pow(2I, 50)

    match magnitude > denominator * (limit + 1I), magnitude < denominator * (limit - 1I) with
    | true, _ -> 1
    | _, true -> -1
    | _ -> 0

/// <summary>
/// The increment by the rule on exact rationals: the nearest whole number to the exact quotient, ties to even, modulo 2
/// to the power 32; zero beyond the limit.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The steps.</returns>
let private exactIncrement hertz frequency =
    let numerator, denominator = exactQuotient hertz frequency

    match againstLimit hertz frequency with
    | 1 -> 0u
    | _ -> modulo32 (nearestEven numerator denominator)

/// <summary>
/// Whether the exact quotient lies so near a half-integer that the double quotient may sit on the other side of it:
/// within the relative error of one double rounding.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>True when the code may differ from the exact rounding by one step.</returns>
let private nearAHalf hertz frequency =
    let numerator, denominator = exactQuotient hertz frequency
    let magnitude = BigInteger.Abs numerator
    let whole = BigInteger.Divide(magnitude, denominator)
    let distance = BigInteger.Abs(magnitude * 2I - (whole * 2I + 1I) * denominator)
    distance * BigInteger.Pow(2I, 52) <= magnitude

/// <summary>
/// The distance of two steps on the circle of the period.
/// </summary>
/// <param name="first">One phase.</param>
/// <param name="second">The other.</param>
/// <returns>The least number of steps from one to the other.</returns>
let private distance first second =
    let forward = first - second
    min forward (0u - forward)

/// <summary>
/// The findings of a function that claims to give the increment, against the rule on exact rationals: the steps it gave,
/// where they are not what the rule allows.
/// </summary>
/// <param name="candidate">The function under test: rate in hertz, frequency, steps.</param>
/// <param name="cases">The rates and frequencies.</param>
/// <returns>The cases where it is wrong.</returns>
let private findings candidate cases =
    cases
    |> List.filter (fun (hertz, frequency) ->
        let steps = candidate hertz frequency
        let expected = exactIncrement hertz frequency

        match againstLimit hertz frequency, nearAHalf hertz frequency with
        | 0, _ -> false
        | _, true -> distance steps expected > 1u
        | _, false -> steps <> expected)

/// <summary>
/// The frequencies tried at a rate: the edges and ordinary ones, both signs, either side of half the rate and beyond.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <returns>The frequencies.</returns>
let private frequenciesAt hertz =
    let rate = float hertz
    let half = rate / 2.0

    [ 0.0; 0.001; 1e-9; 1.0; 20.0; 440.0; 1000.0; 12345.678; rate / 4.0; rate * 0.3; half - 1.0
      Math.BitDecrement half; half; Math.BitIncrement half; half + 1.0; rate * 0.75; rate - 1.0; rate; rate + 440.0; rate * 3.2; rate * 1000.0 ]
    |> List.collect (fun value -> [ value; -value ])

let private grid = [ for hertz in rates do for frequency in frequenciesAt hertz -> hertz, frequency ]

/// <summary>
/// The increment of the code, under the name the planted answers share.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The steps.</returns>
let private actual hertz frequency = incrementOf hertz frequency

/// <summary>
/// A planted wrong answer: the exact quotient truncated in place of rounded.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The steps.</returns>
let private truncating hertz frequency =
    let numerator, denominator = exactQuotient hertz frequency
    modulo32 (BigInteger.Divide(numerator, denominator))

/// <summary>
/// A planted wrong answer: a tie rounded up in place of to even.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The steps.</returns>
let private halfUp hertz frequency =
    let numerator, denominator = exactQuotient hertz frequency
    modulo32 (BigInteger.Divide(numerator * 2I + denominator, denominator * 2I))

/// <summary>
/// A planted wrong answer: the frequency held in single precision.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The steps.</returns>
let private inSingle hertz frequency = exactIncrement hertz (float (float32 frequency))

/// <summary>
/// A planted wrong answer: the magnitude of the frequency, the sign lost.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The steps.</returns>
let private magnitudeOnly hertz frequency = exactIncrement hertz (abs frequency)

/// <summary>
/// A planted wrong answer: the whole number clamped to the period in place of wrapped.
/// </summary>
/// <param name="hertz">The sample rate in hertz.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <returns>The steps.</returns>
let private saturating hertz frequency =
    let numerator, denominator = exactQuotient hertz frequency
    let value = nearestEven numerator denominator
    uint32 (BigInteger.Min(BigInteger.Max(value, 0I), bigint 0xFFFFFFFFu))

/// <summary>
/// The increment is the rounded quotient of the frequency times 2 to the power 32 by the rate, on every rate and every
/// edge, equal to the exact rational's rounding wherever the double quotient cannot be on the other side of a half.
/// </summary>
[<Fact>]
let ``the increment is the rounded exact quotient at every rate and edge`` () =
    same true (grid.Length > 250)
    same [] (findings actual grid)

/// <summary>
/// Planted wrong answers: truncation, rounding the ties up, a frequency held in single precision, the magnitude only, and
/// a saturation in place of the wrap are each refused by the same check.
/// </summary>
[<Fact>]
let ``the check refuses a truncation, a tie rounded up, a single, a magnitude and a saturation`` () =
    for name, wrong in [ "truncating", truncating; "tie up", halfUp; "single", inSingle; "magnitude", magnitudeOnly; "saturating", saturating ] do
        if (findings wrong grid).IsEmpty then
            Assert.Fail $"the planted {name} answer passes the check"

/// <summary>
/// The ties are rounded to even: a quotient of exactly one half, one and a half, two and a half and a half below zero.
/// </summary>
[<Fact>]
let ``a quotient exactly between two whole numbers goes to the even one`` () =
    let tie k = float (2 * k + 1) * 375.0 / 67108864.0
    same [ 0u; 2u; 2u; 4u; 4u ] [ for k in 0..4 -> incrementOf 48000 (tie k) ]
    same [ 0u; 0xFFFFFFFEu; 0xFFFFFFFEu ] [ for k in 0..2 -> incrementOf 48000 (-(tie k)) ]

/// <summary>
/// The anchors by hand: zero gives zero, half the rate gives half a period, a quarter of the rate a quarter, and the
/// rate itself a whole number of periods.
/// </summary>
[<Fact>]
let ``zero, a quarter, a half and the whole rate give their increments`` () =
    for hertz in rates do
        let rate = float hertz
        same 0u (incrementOf hertz 0.0)
        same 0x80000000u (incrementOf hertz (rate / 2.0))
        same 0u (incrementOf hertz rate)
        same 0u (incrementOf hertz (rate * 2.0))

    same 0x40000000u (incrementOf 48000 12000.0)
    same 0xC0000000u (incrementOf 48000 -12000.0)
    same 42852281u (incrementOf 44100 440.0)

/// <summary>
/// Half the rate gives half a period; one step either side of it in frequency moves the increment by at most the step
/// the rounding allows, and above half the rate the increment equals that of the frequency it aliases to.
/// </summary>
[<Fact>]
let ``above half the rate the increment wraps to that of the frequency it aliases to`` () =
    for hertz in rates do
        let rate = float hertz
        let below = Math.BitDecrement(rate / 2.0)
        let above = Math.BitIncrement(rate / 2.0)
        same true (incrementOf hertz below <= 0x80000000u)
        same true (incrementOf hertz above >= 0x80000000u)

        for frequency in [ 1.0; 440.0; rate / 4.0; 1000.5 ] do
            same (incrementOf hertz (frequency - rate)) (incrementOf hertz frequency)
            same (incrementOf hertz (frequency + rate)) (incrementOf hertz frequency)

/// <summary>
/// A negative frequency runs the phase backwards: its increment is the complement of the increment of its magnitude.
/// </summary>
[<Fact>]
let ``a negative frequency gives the complement of the increment of its magnitude`` () =
    for hertz, frequency in grid do
        let negative = incrementOf hertz (-(abs frequency))
        same (0u - incrementOf hertz (abs frequency)) negative

/// <summary>
/// A frequency that is not a number, is infinite, or has a quotient of 2 to the power 50 or more gives no movement; the
/// one just below that limit does move.
/// </summary>
[<Fact>]
let ``a frequency beyond meaning gives a stationary phase`` () =
    let limit hertz = float hertz * 262144.0
    same [ 0u; 0u; 0u ] [ incrementOf 48000 Double.NaN; incrementOf 48000 Double.PositiveInfinity; incrementOf 48000 Double.NegativeInfinity ]
    same 0u (incrementOf 48000 (limit 48000))
    same 0u (incrementOf 48000 (-(limit 48000)))
    same 0u (incrementOf 48000 Double.MaxValue)
    same (exactIncrement 48000 (Math.BitDecrement(limit 48000))) (incrementOf 48000 (Math.BitDecrement(limit 48000)))

/// <summary>
/// The sample rate has one maker: a rate of zero or less is refused with the rate, and a positive one is kept.
/// </summary>
[<Fact>]
let ``a sample rate that is not positive is refused`` () =
    same (Error(RateNotPositive 0)) (SampleRate.create 0)
    same (Error(RateNotPositive -44100)) (SampleRate.create -44100)
    same (Error(RateNotPositive Int32.MinValue)) (SampleRate.create Int32.MinValue)

    match SampleRate.create 1, SampleRate.create Int32.MaxValue with
    | Ok(SampleRate.Hertz one), Ok(SampleRate.Hertz most) -> same (1, Int32.MaxValue) (one, most)
    | _ -> Assert.Fail "a positive rate is refused"

let private frequencies =
    let anywhere =
        Gen.map3
            (fun exponent high low -> BitConverter.Int64BitsToDouble((int64 exponent <<< 52) ||| (int64 high <<< 21) ||| int64 low))
            (Gen.choose (0x3D0, 0x41E))
            (Gen.choose (0, Int32.MaxValue))
            (Gen.choose (0, 0x1FFFFF))

    Gen.frequency
        [ 1, Gen.elements [ 0.0; 440.0; 0.5; 1e-300; 24000.0 ]
          6, Gen.map (fun unit -> float unit / 1000.0 * 60000.0) (Gen.choose (-2000, 2000))
          6, Gen.map2 (fun negative value -> if negative then -value else value) (Gen.elements [ true; false ]) anywhere
          6, Gen.map2 (fun whole part -> float whole + float part / 4294967296.0) (Gen.choose (-100000, 100000)) (Gen.choose (0, Int32.MaxValue)) ]

/// <summary>
/// For any frequency of the generator and any of the rates, the increment is the exact rational's rounding or one step
/// from it where the quotient is near a half.
/// </summary>
[<Property(MaxTest = 3000)>]
let ``generated frequencies give the rounded exact quotient`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (Gen.elements rates) frequencies)) (fun (hertz, frequency) ->
        findings actual [ hertz, frequency ] = [])
