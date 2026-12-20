module Fonia.Kernels.Tests.PowerOfTwoTests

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

let private naturalLogarithmOfTwo = Math.Log 2.0

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit and tells zeros of different signs apart.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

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
/// The derivative of two to the power x.
/// </summary>
/// <param name="x">The exponent.</param>
/// <returns>The slope.</returns>
let private slope x = naturalLogarithmOfTwo * Math.Pow(2.0, x)

/// <summary>
/// Two to the power of one number, by the scalar form.
/// </summary>
/// <param name="x">The exponent.</param>
/// <returns>The power.</returns>
let private powerOf x = PowerOfTwo.number x

/// <summary>
/// The kernel is within 1.11 units in the last place of the stored values on the reduced interval of half a unit; the
/// measure of the same polynomial over 800 000 float32 inputs was 1.06.
/// </summary>
[<Fact>]
let ``two to a power is within 1.11 units of the stored table on the reduced interval`` () =
    notAbove "pow2-reduced" 1.11 (largestError (table "numerics/pow2-reduced") slope powerOf)

/// <summary>
/// Every stored row of the wide table whose exponent lies in the domain is within 1.11 units; the scale adds no error.
/// </summary>
[<Fact>]
let ``two to a power is within 1.11 units of the stored table over the whole domain`` () =
    let rows = table "numerics/pow2-wide" |> Array.filter (fun (x, _) -> x >= -126.0 && x < 128.0)
    same true (rows.Length > 2000)
    notAbove "pow2-wide" 1.11 (largestError rows slope powerOf)

/// <summary>
/// Every stored row of the wide table below the domain is positive zero, and the ones from 128 on are positive infinity.
/// </summary>
[<Fact>]
let ``outside the domain the stored rows give zero below and infinity above`` () =
    let rows = table "numerics/pow2-wide"
    let below = rows |> Array.filter (fun (x, _) -> x < -126.0)
    let beyond = rows |> Array.filter (fun (x, _) -> x >= 128.0)
    same true (below.Length > 100 && beyond.Length > 100)
    same true (below |> Array.forall (fun (x, _) -> BitConverter.SingleToUInt32Bits(powerOf (float32 x)) = 0u))
    same true (beyond |> Array.forall (fun (x, _) -> powerOf (float32 x) = Single.PositiveInfinity))

/// <summary>
/// The Maclaurin series of two to the power x, summed to degree 24 in double by hand, agrees within 1.11 units on a
/// grid of float32 inputs of the reduced interval.
/// </summary>
[<Fact>]
let ``two to a power is within 1.11 units of the Maclaurin series summed by hand`` () =
    let series x =
        List.fold (fun (term, sum) index -> let next = term * x * naturalLogarithmOfTwo / float index in next, sum + next) (1.0, 1.0) [ 1..24 ]
        |> snd

    let grid = Array.init 8001 (fun index -> float32 (float (index - 4000) / 8000.0))

    let worst =
        grid
        |> Array.map (fun x -> unitsOfError (series (float x)) (float (powerOf x)), x)
        |> Array.maxBy fst

    notAbove "series" 1.11 worst

/// <summary>
/// Whole powers from 2 to the -126 up to 2 to the 127 are exact: the float32 with that exponent and a zero fraction.
/// </summary>
[<Fact>]
let ``whole powers of two are exact`` () =
    let exponents = [| -126.0f .. 127.0f |]
    let expected = exponents |> Array.map (fun exponent -> BitConverter.Int32BitsToSingle((int exponent + 127) <<< 23))
    let byLanes = Array.zeroCreate (Array.length exponents)
    BlockApplication.mapLanes PowerOfTwo.body (ReadOnlySpan<float32> exponents) (Span<float32> byLanes)
    same (patternsOf expected) (patternsOf (Array.map powerOf exponents))
    same (patternsOf expected) (patternsOf byLanes)

/// <summary>
/// The result on overflow of the exponent is positive infinity and on underflow positive zero; a not-a-number stays
/// one, and the largest float32 below 128 gives a finite number.
/// </summary>
[<Fact>]
let ``the edges of the domain give infinity, zero or the number itself`` () =
    let below128 = BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits 128.0f - 1)
    let below126 = BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits -126.0f + 1)
    same true (Single.IsFinite(powerOf below128) && powerOf below128 > 2.0e38f)
    same Single.PositiveInfinity (powerOf 128.0f)
    same Single.PositiveInfinity (powerOf Single.PositiveInfinity)
    same Single.PositiveInfinity (powerOf 1.0e30f)
    same 0x00800000u (BitConverter.SingleToUInt32Bits(powerOf -126.0f))
    same 0u (BitConverter.SingleToUInt32Bits(powerOf below126))
    same 0u (BitConverter.SingleToUInt32Bits(powerOf Single.NegativeInfinity))
    same 0u (BitConverter.SingleToUInt32Bits(powerOf -1.0e30f))
    same true (Single.IsNaN(powerOf Single.NaN))
    same 1.0f (powerOf -0.0f)
    same 1.0f (powerOf 0.0f)

let private exponents =
    Gen.frequency
        [ 1, Gen.elements [ 0.0f; -0.0f; 0.5f; -0.5f; 127.9f; 128.0f; -126.0f; -126.5f; 1.0e30f; -1.0e30f; Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN ]
          9, Gen.map (fun count -> float32 count / 5000.0f) (Gen.choose (-1000000, 1000000)) ]

/// <summary>
/// The vector form equals the scalar form on random blocks of up to 71 exponents, the edges among them.
/// </summary>
[<Property>]
let ``the vector form equals the scalar form on random blocks`` () =
    let blocks = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.arrayOfLength length exponents)

    Prop.forAll (Arb.fromGen blocks) (fun source ->
        let byNumbers = Array.zeroCreate (Array.length source)
        let byLanes = Array.zeroCreate (Array.length source)
        BlockApplication.mapNumbers PowerOfTwo.body (ReadOnlySpan<float32> source) (Span<float32> byNumbers)
        BlockApplication.mapLanes PowerOfTwo.body (ReadOnlySpan<float32> source) (Span<float32> byLanes)
        patternsOf byNumbers = patternsOf byLanes && patternsOf byNumbers = patternsOf (Array.map powerOf source))

/// <summary>
/// The vector form equals the scalar form on every length around the vector widths, on a ramp that crosses the whole
/// domain and both edges.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form on every length`` () =
    for length in lengths do
        let source = Array.init length (fun index -> float32 (index - 5) * 9.37f)
        let byNumbers = Array.zeroCreate length
        let byLanes = Array.zeroCreate length
        BlockApplication.mapNumbers PowerOfTwo.body (ReadOnlySpan<float32> source) (Span<float32> byNumbers)
        BlockApplication.mapLanes PowerOfTwo.body (ReadOnlySpan<float32> source) (Span<float32> byLanes)
        same (patternsOf (Array.map powerOf source)) (patternsOf byNumbers)
        same (patternsOf (Array.map powerOf source)) (patternsOf byLanes)

/// <summary>
/// The SHA-256 of the output patterns over the stored exponents, the edges of the domain among them, equals the stored
/// hash, by both forms.
/// </summary>
[<Fact>]
let ``two to a power gives its stored hash over its stored input`` () =
    let input = storedInput "power-of-two" |> Array.map BitConverter.UInt32BitsToSingle
    let byNumbers = Array.zeroCreate (Array.length input)
    let byLanes = Array.zeroCreate (Array.length input)
    BlockApplication.mapNumbers PowerOfTwo.body (ReadOnlySpan<float32> input) (Span<float32> byNumbers)
    BlockApplication.mapLanes PowerOfTwo.body (ReadOnlySpan<float32> input) (Span<float32> byLanes)
    StoredHash.expectHash (storedHash "power-of-two") byNumbers
    StoredHash.expectHash (storedHash "power-of-two") byLanes
