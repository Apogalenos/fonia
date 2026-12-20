module Fonia.Flow.Tests.Meaning

open System
open System.Numerics
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Flow

/// <summary>
/// A sample rate that is known to be valid.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <returns>The rate.</returns>
let rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error error -> failwith $"%A{error}"

/// <summary>
/// The plan of an expression that is known to have one.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <param name="expression">The expression.</param>
/// <returns>The plan.</returns>
let planOf hertz expression =
    match Plan.compile (rateOf hertz) expression with
    | Ok plan -> plan
    | Error error -> failwith $"%A{error}"

/// <summary>
/// The number of a float64 as the expression holds it, written out by hand.
/// </summary>
/// <param name="value">The float64.</param>
/// <returns>The number.</returns>
let n value = Number.ofFloat value

/// <summary>
/// A leg of a flow and a number of seconds.
/// </summary>
/// <param name="flow">The flow.</param>
/// <param name="duration">The seconds.</param>
/// <returns>The leg.</returns>
let legOf flow duration = { StretchFlow = flow; StretchDuration = n duration }

/// <summary>
/// A constant flow.
/// </summary>
/// <param name="value">The value.</param>
/// <returns>The expression.</returns>
let level value = Constant(n value)

/// <summary>
/// A move between two values, in seconds, with an ease.
/// </summary>
/// <param name="start">The first value.</param>
/// <param name="finish">The last value.</param>
/// <param name="duration">The seconds.</param>
/// <param name="ease">The ease.</param>
/// <returns>The expression.</returns>
let move start finish duration ease = Move(n start, n finish, n duration, ease)

let canonicalNan = BitConverter.UInt32BitsToSingle 0x7FC00000u

/// <summary>
/// A float32 with every not-a-number replaced by the canonical one.
/// </summary>
/// <param name="value">The value.</param>
/// <returns>The value, or the canonical not-a-number.</returns>
let canonical value = if Single.IsNaN value then canonicalNan else value

/// <summary>
/// The samples of a duration by R5, or none when it is refused.
/// </summary>
/// <param name="rate">The rate.</param>
/// <param name="seconds">The duration in seconds.</param>
/// <returns>The count of samples.</returns>
let private samplesOf rate (Number.Number seconds) =
    match Duration.samples rate seconds with
    | Ok count -> int64 count
    | Error _ -> 0L

/// <summary>
/// The expression with every duration given as the seconds of its whole number of samples.
/// </summary>
/// <param name="rate">The rate.</param>
/// <param name="expression">The expression.</param>
/// <returns>The expression that a phase is made from.</returns>
let rec private snapped rate expression =
    let (SampleRate.Hertz hertz) = rate
    let inSamples duration = Number.ofFloat (float (samplesOf rate duration) / float hertz)

    match expression with
    | Constant _ -> expression
    | Move(start, finish, duration, ease) -> Move(start, finish, inSamples duration, ease)
    | FromNow(target, duration, ease) -> FromNow(target, inSamples duration, ease)
    | Sine(frequency, amplitude) -> Sine(snapped rate frequency, amplitude)
    | Add(first, second) -> Add(snapped rate first, snapped rate second)
    | Modulated(flow, gain) -> Modulated(snapped rate flow, snapped rate gain)
    | Scaled(shape, amount) -> Scaled(snapped rate shape, amount)
    | Clamp(low, high, flow) -> Clamp(low, high, snapped rate flow)
    | TwoToThe(exponent, octave) -> TwoToThe(snapped rate exponent, octave)
    | Morph(weight, first, second) -> Morph(snapped rate weight, snapped rate first, snapped rate second)
    | Sequence(legs, last) ->
        Sequence(legs |> List.map (fun leg -> { StretchFlow = snapped rate leg.StretchFlow; StretchDuration = inSamples leg.StretchDuration }), snapped rate last)

/// <summary>
/// The end in samples of each leg: the sum of the durations so far, each an exact fraction of a power of two, times the
/// rate, rounded once to the nearest sample, halves to even. Written with one common denominator of 2^1074.
/// </summary>
/// <param name="hertz">The rate in hertz.</param>
/// <param name="durations">The durations.</param>
/// <returns>The ends.</returns>
let legEnds (SampleRate.Hertz hertz) durations =
    let denominator = BigInteger.Pow(2I, 1074)

    let exact (Number.Number seconds) =
        let bits = BitConverter.DoubleToInt64Bits seconds
        let field = int ((bits >>> 52) &&& 0x7FFL)
        let fraction = bits &&& 0xFFFFFFFFFFFFFL

        match field with
        | 0 -> BigInteger fraction
        | _ -> BigInteger(fraction ||| (1L <<< 52)) * BigInteger.Pow(2I, field - 1)

    let rounded total =
        let scaled = total * BigInteger hertz
        let shifted = scaled * 2I + denominator
        let up = BigInteger.Divide(shifted, denominator * 2I)
        let tie = BigInteger.Remainder(shifted, denominator * 2I) = 0I

        match tie, BigInteger.Remainder(up, 2I) = 1I with
        | true, true -> int64 (up - 1I)
        | _ -> int64 up

    durations |> List.map exact |> List.scan (+) 0I |> List.tail |> List.map rounded

/// <summary>
/// The value of a sine of a frequency at a local sample, by the definition in CONTRACTS: the turns in float64, the
/// fraction of their magnitude cut to 32-bit steps, the steps negated when the turns are below zero, the kernel's sine,
/// the amplitude as a float32 product; not a number when the turns are not finite.
/// </summary>
/// <param name="rate">The rate.</param>
/// <param name="frequency">The frequency expression.</param>
/// <param name="amplitude">The amplitude.</param>
/// <param name="local">The local sample.</param>
/// <returns>The value.</returns>
let private sineAt rate frequency (Number.Number amplitude) local =
    let (SampleRate.Hertz hertz) = rate

    match Phase.ofFrequency (snapped rate frequency) with
    | Error _ -> canonicalNan
    | Ok phase ->
        let turns = Phase.turnsAt phase (float local / float hertz)
        let magnitude = abs turns
        let fraction = if magnitude >= 4503599627370496.0 then 0.0 else magnitude - float (int64 magnitude)
        let steps = uint32 (fraction * 4294967296.0)
        let signed = if turns < 0.0 then 0u - steps else steps

        if Double.IsFinite turns then PhaseSine.number PhaseSine.sine (Fonia.Kernels.Phase.ofSteps signed) * float32 amplitude
        else canonicalNan

/// <summary>
/// The value of an expression at a local sample: the flow's own meaning written out plainly, one sample at a time,
/// with no plan, no sharing, no folding and no block.
/// </summary>
/// <param name="rate">The rate.</param>
/// <param name="expression">The expression.</param>
/// <param name="local">The samples since the expression's own start, not below zero.</param>
/// <returns>The value, before any not-a-number is made canonical.</returns>
let rec meaning rate expression local =
    match expression with
    | Constant(Number.Number value) -> float32 value
    | Move(Number.Number start, Number.Number finish, duration, ease) ->
        let length = samplesOf rate duration
        let low = float32 start
        let high = float32 finish

        if length = 0L || local >= length then high
        else low + (high - low) * Ease.number ease (float32 local / float32 length)
    | Sine(frequency, amplitude) -> sineAt rate frequency amplitude local
    | Add(first, second) -> meaning rate first local + meaning rate second local
    | Modulated(flow, gain) -> meaning rate flow local * meaning rate gain local
    | Scaled(shape, Number.Number amount) -> meaning rate shape local * float32 amount
    | Clamp(Number.Number low, Number.Number high, flow) ->
        let value = meaning rate flow local

        match value < float32 low, value > float32 high with
        | true, _ -> float32 low
        | false, true -> float32 high
        | false, false -> value
    | Morph(weight, first, second) ->
        let w = meaning rate weight local
        let a = meaning rate first local
        let b = meaning rate second local

        match w <= 0.0f, w >= 1.0f with
        | true, _ -> a
        | false, true -> b
        | false, false -> a + (b - a) * w
    | Sequence(legs, last) -> inLegs rate legs last local
    | TwoToThe(exponent, Number.Number octave) -> PowerOfTwo.number (meaning rate exponent local / float32 octave)
    | FromNow _ -> canonicalNan

/// <summary>
/// The value inside the legs of a sequence at a local sample: the flow of the leg whose stretch holds the sample, read
/// from the leg's own start, or the last flow after the last end. A leg whose two ends are one sample holds no sample.
/// </summary>
/// <param name="rate">The rate.</param>
/// <param name="legs">The legs.</param>
/// <param name="last">The flow after the legs.</param>
/// <param name="local">The samples since the start of the sequence.</param>
/// <returns>The value.</returns>
and private inLegs rate legs last local =
    let ends = legEnds rate (legs |> List.map (fun leg -> leg.StretchDuration))
    let starts = 0L :: ends

    let stretch =
        List.zip3 legs (List.truncate (List.length legs) starts) ends
        |> List.tryFind (fun (_, first, finish) -> local >= first && local < finish)

    match stretch with
    | Some(leg, first, _) -> meaning rate leg.StretchFlow (local - first)
    | None -> meaning rate last (local - List.last starts)

/// <summary>
/// The block the flow's meaning gives: a sample before the start holds the value at the start, a not-a-number is the
/// canonical one.
/// </summary>
/// <remarks>
/// The meaning of a flow is the meaning of its normal form (CONTRACTS, the law of P8.S02: a sequence that is not in
/// normal form means what its normal form means), so the flow is normalised first. The difference shows at a halfway
/// case: a nested sequence as the last flow rounds the ends of its own legs from its own start, while the joined
/// sequence rounds each end once from the exact sum of all the durations (P8.S03a).
/// </remarks>
/// <param name="rate">The rate.</param>
/// <param name="expression">The expression.</param>
/// <param name="start">The sample at which the flow starts.</param>
/// <param name="first">The sample of the first element.</param>
/// <param name="length">The count of elements.</param>
/// <returns>The values.</returns>
let block rate expression start first length =
    let normal = Sequences.normalise expression

    Array.init length (fun index -> canonical (meaning rate normal (max 0L (first + int64 index - start))))

/// <summary>
/// The block a plan's evaluation gives, with a scratch of a stated capacity, by the vector form or the scalar one.
/// </summary>
/// <param name="vector">True for the vector form, false for the scalar one.</param>
/// <param name="capacity">The scratch's capacity.</param>
/// <param name="plan">The plan.</param>
/// <param name="start">The sample at which the flow starts.</param>
/// <param name="first">The sample of the first element.</param>
/// <param name="length">The count of elements.</param>
/// <returns>The values.</returns>
let evaluated vector capacity plan start first length =
    let target = Array.create (length + 2) 7.0f
    let scratch = Evaluation.scratch plan capacity

    if vector then Evaluation.fill plan scratch start first 1 length target
    else Evaluation.fillScalar plan scratch start first 1 length target

    if target[0] <> 7.0f || target[length + 1] <> 7.0f then failwith "a write outside the stated stretch"
    target[1 .. length]
