module Fonia.Kernels.Tests.BinaryLogarithmTests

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

let private wholeBound = 2.2

let private nearOneBound = 1.5

let private nearOneDistance = 1.0 / 64.0

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit and tells zeros and not-a-numbers apart.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The binary logarithm of one number, by the scalar form.
/// </summary>
/// <param name="x">The number.</param>
/// <returns>Its binary logarithm.</returns>
let private logarithmOf x = BinaryLogarithm.number x

/// <summary>
/// The binary logarithm of a block by the vector form.
/// </summary>
/// <param name="source">The numbers.</param>
/// <returns>The results.</returns>
let private byLanes source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapLanes BinaryLogarithm.Body (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The binary logarithm of a block by the scalar form applied through the block application.
/// </summary>
/// <param name="source">The numbers.</param>
/// <returns>The results.</returns>
let private byNumbers source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapNumbers BinaryLogarithm.Body (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// Fails the test when the largest error of a kernel is above a limit.
/// </summary>
/// <param name="description">What is measured, for the message.</param>
/// <param name="limit">The limit in units in the last place.</param>
/// <param name="outcome">The largest error and its input.</param>
let private notAbove description limit outcome =
    let units, input = outcome

    if not (units <= limit) then
        Assert.Fail $"{description}: {units} units in the last place at %A{input}, above {limit}"

/// <summary>
/// The derivative of the binary logarithm.
/// </summary>
/// <param name="x">The argument.</param>
/// <returns>The slope.</returns>
let private slope x = 1.0 / (x * Math.Log 2.0)

/// <summary>
/// The stored rows whose input is within a sixty-fourth of one.
/// </summary>
/// <returns>The rows near one, one included.</returns>
let private rowsNearOne () =
    table "logarithm/log2-wide" |> Array.filter (fun (x, _) -> abs (x - 1.0) <= nearOneDistance)

/// <summary>
/// The kernel is within 2.2 units in the last place of the stored table over every positive finite float32 it holds.
/// </summary>
/// <remarks>
/// The bound is analysed before any run. The input is cut into 2^e times m, with e the exponent from the bits and m from
/// 1/sqrt 2 to sqrt 2, so f = m - 1 is exact (Sterbenz) and lies in [-0.2929, 0.4143]. The result is e + f * g(f), with
/// g(f) = log2(1 + f) / f, which is 1.2071 to 1.7071, in the degree-nine polynomial of the generated file, evaluated in
/// Horner's order with every operation rounded. The polynomial's own error is the stated bound of its file, 2.28e-8.
/// Rounding in g: the last addition gives a number in [1, 2), at most 5.96e-8; the product f * A1, below 0.27 in
/// magnitude, at most 1.49e-8; A1 is in [0.5, 1) with its own error at most 6.0e-8 (its last addition 2.98e-8, its
/// product 7.5e-9, 0.4143 times the error of A2, which is at most 5.5e-8 by the same steps), times f at most 2.5e-8. The
/// error of g is at most 2.28e-8 + 5.96e-8 + 1.49e-8 + 2.5e-8 = 1.22e-7. With e = 0 the result is the product
/// f * g, whose error is at most |f| * 1.22e-7 plus half a unit in its last place; relative to |f| * g, with g at least
/// 1.2071, that is 1.01e-7, or 1.70 units at the least favourable position of the result in its binade (2^24 times a
/// relative error of 5.96e-8 is one unit), and the rounding of the product adds 0.5: 2.2 units. With e = -1 the product
/// has an error of at most 0.4143 * 1.22e-7 + 2.98e-8 = 8.0e-8, the sum adds half a unit of a result in [0.5, 1), 2.98e-8:
/// 1.84 units. With e = 1 it is smaller (|f| is at most 0.2929) and with |e| of 2 or more the result is at least 1.5, its
/// unit is 1.19e-7 and the bound is 1.17. The analysed bound is the largest: 2.2.
/// </remarks>
[<Fact>]
let ``the binary logarithm is within 2.2 units of the stored table over the whole domain`` () =
    let rows = table "logarithm/log2-wide"
    same true (rows.Length > 4000)
    notAbove "log2-wide" wholeBound (largestError rows slope logarithmOf)

/// <summary>
/// Near one the kernel is within 1.5 units in the last place, and one gives exactly positive zero.
/// </summary>
/// <remarks>
/// Analysed before any run. For |f| up to a sixty-fourth the product f * A1 is below 0.0126, its rounding is at most
/// 4.7e-10, the error of A1 times f at most 7.8e-10, the last addition (g near 1.4427, in [1, 2)) 5.96e-8, and the
/// polynomial's own error 2.28e-8, so g is wrong by at most 8.4e-8, relative 5.9e-8 as g is at least 1.4314, which is
/// 0.99 of a unit of a result at the top of its binade; the one rounding of the product adds 0.5: 1.49, stated as 1.5.
/// The constant term alone, the float32 nearest 1 / ln 2, is 1.93e-8 low, a relative 1.3e-8: where f is so small that the
/// product f * A1 changes nothing in the sum, the error is that and the one rounding, 0.72 units. The logarithm is
/// relative here because the polynomial is multiplied by f: f - 1 and the product are exact in their own right.
/// </remarks>
[<Fact>]
let ``near one the binary logarithm is within 1.5 units and one gives positive zero`` () =
    let rows = rowsNearOne ()
    same true (rows.Length > 190)
    notAbove "near one" nearOneBound (largestError rows slope logarithmOf)
    same 0u (BitConverter.SingleToUInt32Bits(logarithmOf 1.0f))
    same 0u (BitConverter.SingleToUInt32Bits((byLanes [| 1.0f; 1.0f; 1.0f; 1.0f |])[2]))

/// <summary>
/// Over every 997th positive finite float32, the kernel is within the analysed 2.2 units of the double precision
/// logarithm of the platform, taken as the independent reference (it is accurate to about 2^-52 relative).
/// </summary>
[<Fact>]
let ``the binary logarithm is within 2.2 units of the platform's over every 997th pattern`` () =
    let patterns = [| 1u .. 997u .. 0x7F7FFFFFu |]
    same true (patterns.Length > 2000000)

    let worst =
        patterns
        |> Array.map (fun pattern ->
            let x = BitConverter.UInt32BitsToSingle pattern
            unitsOfError (Math.Log2(float x)) (float (logarithmOf x)), x)
        |> Array.maxBy fst

    notAbove "sweep" wholeBound worst

/// <summary>
/// Every power of two from the smallest subnormal to the largest normal gives its exponent as a whole number, exactly,
/// by both forms.
/// </summary>
[<Fact>]
let ``whole powers of two give whole numbers exactly`` () =
    let exponents = [| -149 .. 127 |]
    let powers = exponents |> Array.map (fun exponent -> BitConverter.Int32BitsToSingle(match exponent < -126 with
                                                                                       | true -> 1 <<< (exponent + 149)
                                                                                       | false -> (exponent + 127) <<< 23))
    let expected = exponents |> Array.map float32
    same (patternsOf expected) (patternsOf (Array.map logarithmOf powers))
    same (patternsOf expected) (patternsOf (byLanes powers))
    same (patternsOf expected) (patternsOf (byNumbers powers))

/// <summary>
/// A subnormal number is normalised exactly: for every position of its leading bit, the first, the last and a pattern of
/// all ones, the result is within the analysed bound of the platform's logarithm and no subnormal gives a not-a-number
/// or an infinity.
/// </summary>
[<Fact>]
let ``subnormal numbers are normalised exactly`` () =
    let patterns = [| for shift in 0..22 do
                        yield 1u <<< shift
                        yield (1u <<< shift) ||| 1u
                        yield (2u <<< shift) - 1u |] |> Array.distinct
    same true (patterns.Length > 60)

    for pattern in patterns do
        let x = BitConverter.UInt32BitsToSingle pattern
        let result = logarithmOf x
        same true (Single.IsFinite result)
        notAbove "subnormal" wholeBound (unitsOfError (Math.Log2(float x)) (float result), x)
        same (BitConverter.SingleToUInt32Bits result) (BitConverter.SingleToUInt32Bits((byLanes [| x; x; x; x |])[3]))

/// <summary>
/// The edges: zero of either sign gives negative infinity, a negative number or negative infinity gives the not-a-number
/// Single.NaN, positive infinity gives itself, a not-a-number comes back with its own bits, the smallest subnormal gives
/// -149, the smallest normal -126, and the largest finite number gives 128 or the float32 just below it (its logarithm is 127.99999991, which rounds to 128).
/// </summary>
[<Fact>]
let ``the edges of the domain give infinity, a not-a-number or the number itself`` () =
    let pattern value = BitConverter.SingleToUInt32Bits(logarithmOf value)
    same (BitConverter.SingleToUInt32Bits Single.NegativeInfinity) (pattern 0.0f)
    same (BitConverter.SingleToUInt32Bits Single.NegativeInfinity) (pattern -0.0f)
    same (BitConverter.SingleToUInt32Bits Single.NaN) (pattern -1.0f)
    same (BitConverter.SingleToUInt32Bits Single.NaN) (pattern Single.NegativeInfinity)
    same (BitConverter.SingleToUInt32Bits Single.NaN) (pattern -1.0e-45f)
    same (BitConverter.SingleToUInt32Bits Single.NaN) (pattern -3.0e38f)
    same (BitConverter.SingleToUInt32Bits Single.PositiveInfinity) (pattern Single.PositiveInfinity)

    for payload in [ 0x7FC00000u; 0x7FA00001u; 0xFFC00001u; 0x7F800001u; 0xFFFFFFFFu ] do
        same payload (pattern (BitConverter.UInt32BitsToSingle payload))

    same (BitConverter.SingleToUInt32Bits -149.0f) (pattern (BitConverter.UInt32BitsToSingle 1u))
    same (BitConverter.SingleToUInt32Bits -126.0f) (pattern (BitConverter.UInt32BitsToSingle 0x00800000u))
    let largest = logarithmOf (BitConverter.UInt32BitsToSingle 0x7F7FFFFFu)
    same true (largest <= 128.0f && largest >= 127.99999f)

let private classes =
    [| 0x00000000u; 0x80000000u; 0x00000001u; 0x007FFFFFu; 0x00800000u; 0x3F800000u; 0x3F7FFFFFu; 0x3F800001u; 0x3FB504F2u; 0x3FB504F3u
       0x3FB504F4u; 0x3F3504F2u; 0x3F3504F3u; 0x7F7FFFFFu; 0x7F800000u; 0xFF800000u; 0x7FC00000u; 0x7F800001u; 0xFFC00001u; 0xBF800000u
       0x80000001u; 0xFF7FFFFFu |]

let private patterns =
    Gen.frequency
        [ 1, Gen.elements (classes |> Array.toList)
          6, Gen.map2 (fun high low -> (uint32 high <<< 16) ||| uint32 low) (Gen.choose (0, 65535)) (Gen.choose (0, 65535))
          3, Gen.map (fun count -> uint32 count) (Gen.choose (0, 0x00FFFFFF)) ]

/// <summary>
/// The vector form equals the scalar form, bit for bit, on random blocks of up to 71 numbers of every class.
/// </summary>
[<Property>]
let ``the vector form equals the scalar form on random blocks`` () =
    let blocks =
        Gen.choose (0, 71)
        |> Gen.bind (fun length -> Gen.arrayOfLength length (Gen.map BitConverter.UInt32BitsToSingle patterns))

    Prop.forAll (Arb.fromGen blocks) (fun source ->
        patternsOf (byNumbers source) = patternsOf (byLanes source) && patternsOf (byNumbers source) = patternsOf (Array.map logarithmOf source))

/// <summary>
/// The vector form equals the scalar form on every length around the vector widths, over a block of the classes and a
/// geometric ramp that crosses the whole range.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form on every length`` () =
    for length in lengths do
        let source =
            Array.init length (fun index ->
                match index % 3 with
                | 0 -> BitConverter.UInt32BitsToSingle classes[index % classes.Length]
                | _ -> BitConverter.UInt32BitsToSingle(uint32 index * 0x01B3A5F7u))

        same (patternsOf (Array.map logarithmOf source)) (patternsOf (byNumbers source))
        same (patternsOf (Array.map logarithmOf source)) (patternsOf (byLanes source))

/// <summary>
/// The SHA-256 of the output patterns over the stored inputs, the edges among them, equals the stored hash, by both forms.
/// </summary>
[<Fact>]
let ``the binary logarithm gives its stored hash over its stored input`` () =
    let input = storedInput "binary-logarithm" |> Array.map BitConverter.UInt32BitsToSingle
    same true (input.Length > 4000)
    StoredHash.expectHash (storedHash "binary-logarithm") (byNumbers input)
    StoredHash.expectHash (storedHash "binary-logarithm") (byLanes input)
