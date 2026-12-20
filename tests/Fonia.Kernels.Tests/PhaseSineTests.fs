module Fonia.Kernels.Tests.PhaseSineTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Kernels.Tests.StoredData
open Fonia.Vectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

let private stepsPerTurn = 4294967296.0

let private quarter = 0x40000000u

/// <summary>
/// The sine of the phase of some steps, by the scalar form.
/// </summary>
/// <param name="steps">The steps of the phase.</param>
/// <returns>The sine.</returns>
let private sineOf steps = PhaseSine.number PhaseSine.sine (Phase.ofSteps steps)

/// <summary>
/// The cosine of the phase of some steps, by the scalar form.
/// </summary>
/// <param name="steps">The steps of the phase.</param>
/// <returns>The cosine.</returns>
let private cosineOf steps = PhaseSine.number PhaseSine.cosine (Phase.ofSteps steps)

/// <summary>
/// The true sine and cosine of a phase, in double, by reduction to the nearest quarter turn in unbounded integers, so
/// that the angle given to the library's functions is small and exact to within one rounding.
/// </summary>
/// <param name="steps">The steps of the phase.</param>
/// <returns>The sine and the cosine of two pi times the phase.</returns>
let private trueValues steps =
    let wide = int64 steps
    let nearest = (wide + (1L <<< 29)) / (1L <<< 30)
    let angle = float (wide - nearest * (1L <<< 30)) * (2.0 * Math.PI / stepsPerTurn)
    let s, c = Math.Sin angle, Math.Cos angle

    match nearest % 4L with
    | 0L -> s, c
    | 1L -> c, -s
    | 2L -> -s, -c
    | _ -> -c, s

/// <summary>
/// The largest error, in units in the last place, of the sine and of the cosine of a set of phases against the true
/// values, and the steps where each occurs.
/// </summary>
/// <param name="phases">The steps of the phases.</param>
/// <returns>The largest error of the sine and of the cosine, each with its steps.</returns>
let private largestAgainstTrueValues phases =
    let errors =
        phases
        |> Array.map (fun steps ->
            let s, c = trueValues steps
            (unitsOfError s (float (sineOf steps)), steps), (unitsOfError c (float (cosineOf steps)), steps))

    errors |> Array.map fst |> Array.maxBy fst, errors |> Array.map snd |> Array.maxBy fst

/// <summary>
/// Fails the test when an error is above a limit.
/// </summary>
/// <param name="description">What is measured, for the message.</param>
/// <param name="limit">The limit in units in the last place.</param>
/// <param name="outcome">The largest error and its steps.</param>
let private notAbove description limit outcome =
    let units, steps = outcome

    if not (units <= limit) then
        Assert.Fail $"{description}: {units} units in the last place at steps {steps}, above {limit}"

let private limitOfSine = 2.4

/// <summary>
/// The stored sines and cosines of an eighth of a turn, carried through the exact symmetries of the period into every
/// quadrant, are the sine and the cosine of the phase of the matching steps, within the limit.
/// </summary>
[<Fact>]
let ``the stored tables carried into every quadrant give the sine and the cosine of the phase`` () =
    let cosines = table "numerics/cos-eighth-turn" |> dict
    let sines = table "numerics/sin-eighth-turn"
    let turn = 2.0 * Math.PI

    let rows =
        sines
        |> Array.filter (fun (q, _) -> cosines.ContainsKey q)
        |> Array.collect (fun (q, s) ->
            let c = cosines[q]
            let rounded = Math.Round(q * stepsPerTurn)
            let delta = rounded / stepsPerTurn - q

            [| 0u, s, c; quarter, c, -s; 2u * quarter, -s, -c; 3u * quarter, -c, s |]
            |> Array.map (fun (start, sineValue, cosineValue) ->
                let steps = start + uint32 (int64 rounded &&& 0xFFFFFFFFL)
                let sineSlope = turn * cosineValue
                let cosineSlope = -turn * sineValue
                steps, sineValue + sineSlope * delta, cosineValue + cosineSlope * delta))

    same true (rows.Length >= 8000)

    let errorsOfSine = rows |> Array.map (fun (steps, expected, _) -> unitsOfError expected (float (sineOf steps)), steps)
    let errorsOfCosine = rows |> Array.map (fun (steps, _, expected) -> unitsOfError expected (float (cosineOf steps)), steps)
    notAbove "sine of phase against the stored tables" limitOfSine (Array.maxBy fst errorsOfSine)
    notAbove "cosine of phase against the stored tables" limitOfSine (Array.maxBy fst errorsOfCosine)

/// <summary>
/// Both sides of every quarter, every eighth and a few offsets between are within the limit of the true values, and a
/// rotation from the start by a few steps gives the small angle.
/// </summary>
[<Fact>]
let ``both sides of each quarter and each eighth are within the limit of the true values`` () =
    let offsets = [ -1000; -3; -2; -1; 0; 1; 2; 3; 1000; 0x1FFFFFFF; 0x1FFFFFFE; 0x20000001; 0x1FFFFFFD; 0x3FFFFFFF; 0x20000000 ]

    let phases =
        [| for k in 0u .. 3u do
               for offset in offsets do
                   yield k * quarter + uint32 offset |]

    let sineWorst, cosineWorst = largestAgainstTrueValues phases
    notAbove "sine at the edges" limitOfSine sineWorst
    notAbove "cosine at the edges" limitOfSine cosineWorst

/// <summary>
/// Ten thousand seeded random phases are within the limit of the true values.
/// </summary>
[<Fact>]
let ``seeded random phases are within the limit of the true values`` () =
    let random = Random 20261216
    let phases = Array.init 10000 (fun _ -> uint32 (random.NextInt64(0L, 4294967296L)))
    let sineWorst, cosineWorst = largestAgainstTrueValues phases
    notAbove "sine of random phases" limitOfSine sineWorst
    notAbove "cosine of random phases" limitOfSine cosineWorst

/// <summary>
/// Zero, a quarter, a half and three quarters give the sine and the cosine of the closed forms exactly, the sign of a
/// zero following the symmetry.
/// </summary>
[<Fact>]
let ``the quarters give one, zero and minus one exactly`` () =
    let patternsOf values = values |> List.map BitConverter.SingleToUInt32Bits

    same (patternsOf [ 0.0f; 1.0f; -0.0f; -1.0f ]) (patternsOf [ for k in 0u .. 3u -> sineOf (k * quarter) ])
    same (patternsOf [ 1.0f; -0.0f; -1.0f; 0.0f ]) (patternsOf [ for k in 0u .. 3u -> cosineOf (k * quarter) ])

let private phases =
    Gen.frequency
        [ 1, Gen.elements [ 0u; 1u; 0x1FFFFFFFu; 0x20000000u; 0x20000001u; 0x3FFFFFFFu; 0x40000000u; 0x7FFFFFFFu; 0x80000000u; 0xFFFFFFFFu ]
          9, Gen.map (fun low -> uint32 low) (Gen.choose (0, Int32.MaxValue))
          9, Gen.map (fun low -> uint32 low ||| 0x80000000u) (Gen.choose (0, Int32.MaxValue)) ]

/// <summary>
/// Half a period on, the sine and the cosine change sign, bit for bit, for every phase.
/// </summary>
[<Property>]
let ``half a period on negates the sine and the cosine bit for bit`` () =
    Prop.forAll (Arb.fromGen phases) (fun steps ->
        let negated value = BitConverter.SingleToUInt32Bits value ^^^ 0x80000000u
        BitConverter.SingleToUInt32Bits(sineOf (steps + 0x80000000u)) = negated (sineOf steps)
        && BitConverter.SingleToUInt32Bits(cosineOf (steps + 0x80000000u)) = negated (cosineOf steps))

/// <summary>
/// The cosine is the sine a quarter on, and its own steps agree with the table-free closed form at the quarters.
/// </summary>
[<Property>]
let ``the cosine is the sine a quarter of a period on`` () =
    Prop.forAll (Arb.fromGen phases) (fun steps ->
        BitConverter.SingleToUInt32Bits(cosineOf steps) = BitConverter.SingleToUInt32Bits(sineOf (steps + quarter)))

/// <summary>
/// Reversing the phase negates the sine and keeps the cosine, bit for bit, except at the four phases exactly an eighth
/// beyond a quarter, which the reduction places in the next quarter on one side and the previous on the other, and at
/// the quarters, where a zero of the sine or of the cosine takes its sign from the symmetry that reached it.
/// </summary>
[<Property>]
let ``reversing the phase mirrors the sine and the cosine bit for bit away from the eighths`` () =
    Prop.forAll (Arb.fromGen phases) (fun steps ->
        (steps &&& 0x3FFFFFFFu = 0x20000000u)
        || (steps &&& 0x3FFFFFFFu = 0u)
        || (let reversed = 0u - steps
            BitConverter.SingleToUInt32Bits(sineOf reversed) = (BitConverter.SingleToUInt32Bits(sineOf steps) ^^^ 0x80000000u)
            && BitConverter.SingleToUInt32Bits(cosineOf reversed) = BitConverter.SingleToUInt32Bits(cosineOf steps)))

/// <summary>
/// At the eighths, where the symmetry is not bit for bit, the two sides are the same value to within two units.
/// </summary>
[<Fact>]
let ``at the eighths the two sides agree within two units in the last place`` () =
    for k in 0u .. 3u do
        let upper = sineOf (k * quarter + 0x20000000u)
        let lower = sineOf (0u - (k * quarter + 0x20000000u))
        let difference = abs (float upper + float lower)
        same true (difference <= 2.0 * unitInTheLastPlace (float upper))

/// <summary>
/// A ramp of phases of every kind: small, large, near every quarter, from a multiplicative sequence.
/// </summary>
/// <param name="length">The number of elements.</param>
/// <returns>The steps.</returns>
let private ramp length = Array.init length (fun index -> uint32 index * 2654435761u + (if index % 5 = 0 then 0x3FFFFFFFu else 0u))

/// <summary>
/// Applies a body to a block of phases with the scalar form.
/// </summary>
/// <param name="body">The body.</param>
/// <param name="source">The steps.</param>
/// <returns>The block written.</returns>
let private byNumbers body source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapNumbers body (ReadOnlySpan<uint32> source) (Span<float32> target)
    target

/// <summary>
/// Applies a body to a block of phases with the vector form.
/// </summary>
/// <param name="body">The body.</param>
/// <param name="source">The steps.</param>
/// <returns>The block written.</returns>
let private byLanes body source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapLanes body (ReadOnlySpan<uint32> source) (Span<float32> target)
    target

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The vector form of the sine and the cosine of a phase equals the scalar form bit for bit on every length.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form on every length`` () =
    for length in lengths do
        let source = ramp length
        same (patternsOf (Array.map sineOf source)) (patternsOf (byNumbers PhaseSine.sine source))
        same (patternsOf (Array.map sineOf source)) (patternsOf (byLanes PhaseSine.sine source))
        same (patternsOf (Array.map cosineOf source)) (patternsOf (byNumbers PhaseSine.cosine source))
        same (patternsOf (Array.map cosineOf source)) (patternsOf (byLanes PhaseSine.cosine source))

/// <summary>
/// The vector form equals the scalar form on random blocks of up to 71 phases.
/// </summary>
[<Property>]
let ``the vector form equals the scalar form on random blocks`` () =
    let blocks = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.arrayOfLength length phases)

    Prop.forAll (Arb.fromGen blocks) (fun source ->
        patternsOf (byNumbers PhaseSine.sine source) = patternsOf (byLanes PhaseSine.sine source)
        && patternsOf (byNumbers PhaseSine.cosine source) = patternsOf (byLanes PhaseSine.cosine source))

/// <summary>
/// The SHA-256 of the output patterns of the sine and of the cosine over the stored phases equals the stored hash, by
/// both forms.
/// </summary>
[<Fact>]
let ``the sine and the cosine of a phase give their stored hashes`` () =
    let check name body =
        let input = storedInput name
        same true (input.Length > 5000)
        StoredHash.expectHash (storedHash name) (byNumbers body input)
        StoredHash.expectHash (storedHash name) (byLanes body input)

    check "phase-sine" PhaseSine.sine
    check "phase-cosine" PhaseSine.cosine
