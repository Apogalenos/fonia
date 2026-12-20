module Fonia.Kernels.Tests.SineTests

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

let private quarterPi = Math.PI / 4.0

let private turn = 2.0 * Math.PI

/// <summary>
/// The sine of the reduced interval, for one number.
/// </summary>
/// <param name="x">The angle in radians, within a quarter of pi either side of zero.</param>
/// <returns>The sine.</returns>
let private sineOf x = Horner.odd Sine.radians.OddNumbers x

/// <summary>
/// The cosine of the reduced interval, for one number.
/// </summary>
/// <param name="x">The angle in radians, within a quarter of pi either side of zero.</param>
/// <returns>The cosine.</returns>
let private cosineOf x = Horner.even Cosine.radians.EvenNumbers x

/// <summary>
/// The sine of a number of turns, for one number.
/// </summary>
/// <param name="q">The angle in turns, within an eighth either side of zero.</param>
/// <returns>The sine.</returns>
let private sineOfTurns q = Horner.odd Sine.turns.OddNumbers q

/// <summary>
/// The cosine of a number of turns, for one number.
/// </summary>
/// <param name="q">The angle in turns, within an eighth either side of zero.</param>
/// <returns>The cosine.</returns>
let private cosineOfTurns q = Horner.even Cosine.turns.EvenNumbers q

/// <summary>
/// The rows of a table whose input lies within a limit either side of zero.
/// </summary>
/// <param name="limit">The limit, in the table's unit.</param>
/// <param name="rows">The rows.</param>
/// <returns>The rows inside.</returns>
let private inside limit rows = rows |> Array.filter (fun (input, _) -> abs input <= limit)

/// <summary>
/// Fails the test when the largest error of a kernel against a table is above a limit.
/// </summary>
/// <param name="description">What is measured, for the message.</param>
/// <param name="limit">The limit in units in the last place.</param>
/// <param name="outcome">The largest error and its input.</param>
let private notAbove description limit outcome =
    let units, input = outcome

    if not (units <= limit) then
        Assert.Fail $"{description}: {units} units in the last place at %A{input}, above {limit}"

/// <summary>
/// The sine kernel is within 1.11 units in the last place of the stored sines on the reduced interval; the plain
/// Maclaurin series of degree 13 of the spike was 2.28 away.
/// </summary>
[<Fact>]
let ``the sine on the reduced interval is within 1.11 units of the stored table`` () =
    notAbove "sin-quarter-pi" 1.11 (largestError (inside quarterPi (table "numerics/sin-quarter-pi")) Math.Cos sineOf)
    notAbove "sin-half-pi" 1.11 (largestError (inside quarterPi (table "numerics/sin-half-pi")) Math.Cos sineOf)

/// <summary>
/// The cosine kernel is within 1.11 units in the last place of the stored cosines on the reduced interval.
/// </summary>
[<Fact>]
let ``the cosine on the reduced interval is within 1.11 units of the stored table`` () =
    notAbove "cos-quarter-pi" 1.11 (largestError (table "numerics/cos-quarter-pi") ((fun x -> -Math.Sin x)) cosineOf)

/// <summary>
/// The sine of a number of turns is within 1.6 units of the stored table: the constant 2 pi in the leading
/// coefficient is rounded once, which costs about half a unit more than in radians.
/// </summary>
[<Fact>]
let ``the sine of turns on the reduced interval is within 1.6 units of the stored table`` () =
    let slope q = turn * Math.Cos(turn * q)
    notAbove "sin-eighth-turn" 1.6 (largestError (inside 0.125 (table "numerics/sin-eighth-turn")) slope sineOfTurns)
    notAbove "sin-quarter-turn" 1.6 (largestError (inside 0.125 (table "numerics/sin-quarter-turn")) slope sineOfTurns)

/// <summary>
/// The cosine of a number of turns is within 1.11 units of the stored table.
/// </summary>
[<Fact>]
let ``the cosine of turns on the reduced interval is within 1.11 units of the stored table`` () =
    let slope q = -turn * Math.Sin(turn * q)
    notAbove "cos-eighth-turn" 1.11 (largestError (table "numerics/cos-eighth-turn") slope cosineOfTurns)

/// <summary>
/// The sine of an argument by the Maclaurin series to degree 19 in double, built by hand.
/// </summary>
/// <param name="x">The argument in radians.</param>
/// <returns>The sum of the series.</returns>
let private maclaurinSine x =
    let step (term, sum) index =
        let next = -term * x * x / (float (2 * index) * float (2 * index + 1))
        next, sum + next

    List.fold step (x, x) [ 1..9 ] |> snd

/// <summary>
/// The cosine of an argument by the Maclaurin series to degree 20 in double, built by hand.
/// </summary>
/// <param name="x">The argument in radians.</param>
/// <returns>The sum of the series.</returns>
let private maclaurinCosine x =
    let step (term, sum) index =
        let next = -term * x * x / (float (2 * index - 1) * float (2 * index))
        next, sum + next

    List.fold step (1.0, 1.0) [ 1..10 ] |> snd

/// <summary>
/// Float32 inputs spread evenly over an interval, ends included.
/// </summary>
/// <param name="limit">The half-width of the interval.</param>
/// <returns>An array of 8001 inputs.</returns>
let private grid limit = Array.init 8001 (fun index -> float32 (limit * float (index - 4000) / 4000.0))

/// <summary>
/// The kernels agree with the series of the same function, summed in double with no tables, on a grid of inputs.
/// </summary>
[<Fact>]
let ``the kernels are within 1.11 units of the Maclaurin series summed by hand`` () =
    let against series kernel limit =
        grid limit
        |> Array.filter (fun x -> x <> 0.0f)
        |> Array.map (fun x -> unitsOfError (series (float x)) (float (kernel x)), x)
        |> Array.maxBy fst

    notAbove "sine" 1.11 (against maclaurinSine sineOf quarterPi)
    notAbove "cosine" 1.11 (against maclaurinCosine cosineOf quarterPi)
    notAbove "sine of turns" 1.6 (against (fun q -> maclaurinSine (turn * q)) sineOfTurns 0.125)
    notAbove "cosine of turns" 1.11 (against (fun q -> maclaurinCosine (turn * q)) cosineOfTurns 0.125)

/// <summary>
/// At zero the sine is zero and the cosine is exactly one, and the sine keeps the sign of a negative zero.
/// </summary>
[<Fact>]
let ``at zero the sine is zero and the cosine is one`` () =
    same 0x00000000u (BitConverter.SingleToUInt32Bits(sineOf 0.0f))
    same 0x80000000u (BitConverter.SingleToUInt32Bits(sineOf -0.0f))
    same 0x00000000u (BitConverter.SingleToUInt32Bits(sineOfTurns 0.0f))
    same 1.0f (cosineOf 0.0f)
    same 1.0f (cosineOfTurns 0.0f)

/// <summary>
/// The stated figures of the generated file are what the kernel's tests measured against: the sine is the baseline
/// of the spike beaten by more than a unit.
/// </summary>
[<Fact>]
let ``the generated measured figures are about one unit and below the spike baseline`` () =
    for figure in [ SineCoefficients.sineMeasuredUnitsInTheLastPlace; SineCoefficients.cosineMeasuredUnitsInTheLastPlace; SineCoefficients.cosineTurnsMeasuredUnitsInTheLastPlace ] do
        same true (figure < 1.05)

    same true (SineCoefficients.sineTurnsMeasuredUnitsInTheLastPlace < 1.5)

let private angles = Gen.choose (-1000000, 1000000) |> Gen.map (fun count -> float32 count * 7.853982e-7f)

/// <summary>
/// The sine is odd and the cosine is even, bit for bit, by the structure of the evaluation.
/// </summary>
[<Property>]
let ``the sine is odd and the cosine is even bit for bit`` () =
    Prop.forAll (Arb.fromGen angles) (fun x ->
        BitConverter.SingleToUInt32Bits(sineOf -x) = BitConverter.SingleToUInt32Bits(-(sineOf x))
        && BitConverter.SingleToUInt32Bits(cosineOf -x) = BitConverter.SingleToUInt32Bits(cosineOf x)
        && BitConverter.SingleToUInt32Bits(sineOfTurns -x) = BitConverter.SingleToUInt32Bits(-(sineOfTurns x))
        && BitConverter.SingleToUInt32Bits(cosineOfTurns -x) = BitConverter.SingleToUInt32Bits(cosineOfTurns x))

/// <summary>
/// A ramp of arguments across the reduced interval, both signs and zero among them.
/// </summary>
/// <param name="length">The number of elements.</param>
/// <returns>The ramp.</returns>
let private ramp length = Array.init length (fun index -> float32 (index - length / 2) * 0.7853982f / float32 (max 1 (length / 2)))

/// <summary>
/// Applies a body to a block with the scalar form.
/// </summary>
/// <param name="body">The body.</param>
/// <param name="source">The numbers.</param>
/// <returns>The block written.</returns>
let private byNumbers body source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapNumbers body (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// Applies a body to a block with the vector form.
/// </summary>
/// <param name="body">The body.</param>
/// <param name="source">The numbers.</param>
/// <returns>The block written.</returns>
let private byLanes body source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapLanes body (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The vector form of each of the four bodies equals its scalar form, and the scalar form of the kernel, bit for bit
/// on every length.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form on every length`` () =
    for length in lengths do
        let source = ramp length
        same (patternsOf (Array.map sineOf source)) (patternsOf (byNumbers Sine.radians source))
        same (patternsOf (Array.map sineOf source)) (patternsOf (byLanes Sine.radians source))
        same (patternsOf (Array.map cosineOf source)) (patternsOf (byNumbers Cosine.radians source))
        same (patternsOf (Array.map cosineOf source)) (patternsOf (byLanes Cosine.radians source))
        same (patternsOf (Array.map sineOfTurns source)) (patternsOf (byLanes Sine.turns source))
        same (patternsOf (Array.map cosineOfTurns source)) (patternsOf (byLanes Cosine.turns source))

/// <summary>
/// The vector form equals the scalar form on random blocks of up to 71 arguments.
/// </summary>
[<Property>]
let ``the vector form equals the scalar form on random blocks`` () =
    let blocks = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.arrayOfLength length angles)

    Prop.forAll (Arb.fromGen blocks) (fun source ->
        patternsOf (byNumbers Sine.radians source) = patternsOf (byLanes Sine.radians source)
        && patternsOf (byNumbers Cosine.turns source) = patternsOf (byLanes Cosine.turns source))

/// <summary>
/// Fails the test when the SHA-256 of a kernel's output bit patterns over its stored input differs from the stored hash.
/// </summary>
/// <param name="name">The name of the stored input and hash.</param>
/// <param name="byNumbersForm">The kernel applied to a block by the scalar form.</param>
/// <param name="byLanesForm">The kernel applied to a block by the vector form.</param>
let private hashMatches name byNumbersForm byLanesForm =
    let input = storedInput name |> Array.map BitConverter.UInt32BitsToSingle
    let expected = storedHash name
    StoredHash.expectHash expected (byNumbersForm input)
    StoredHash.expectHash expected (byLanesForm input)

/// <summary>
/// The SHA-256 of each kernel's output bit patterns over its stored input equals the stored hash, by both forms.
/// </summary>
[<Fact>]
let ``each kernel gives its stored hash over its stored input`` () =
    hashMatches "sine-radians" (byNumbers Sine.radians) (byLanes Sine.radians)
    hashMatches "cosine-radians" (byNumbers Cosine.radians) (byLanes Cosine.radians)
    hashMatches "sine-turns" (byNumbers Sine.turns) (byLanes Sine.turns)
    hashMatches "cosine-turns" (byNumbers Cosine.turns) (byLanes Cosine.turns)
