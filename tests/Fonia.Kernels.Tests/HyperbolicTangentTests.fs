module Fonia.Kernels.Tests.HyperbolicTangentTests

open System
open System.Runtime.Intrinsics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Kernels.Tests.TableSupport
open Fonia.Kernels.Tests.NumericsSupport
open Fonia.Kernels.Tests.StoredData
open Fonia.Vectors

let private statedUnits = HyperbolicTangentCoefficients.hyperbolicTangentMeasuredUnitsInTheLastPlace

/// <summary>
/// The stored table with each row's argument rounded to float32 and its value corrected for that rounding: the float32
/// argument, the value the function has there and the stored argument.
/// </summary>
/// <returns>One triple per row of numerics/tanh.</returns>
let private corrected () =
    rowsOf "numerics/tanh" 2
    |> Array.map (fun row ->
        let nearest, value = atNearestSingle (1.0 - row[1] * row[1]) (-2.0 * row[1] * (1.0 - row[1] * row[1])) row[0] row[1]
        nearest, value, row[0])

/// <summary>
/// A ramp of both signs that runs through the saturation limit, with the special values at its end.
/// </summary>
/// <param name="length">The number of elements.</param>
/// <returns>The numbers.</returns>
let private sweep length =
    let special = [| 0.0f; -0.0f; Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN; 1.0e-30f; -1.0e-40f; 9.0109f; -9.011f; 9.0110006f |]
    Array.init length (fun index -> if index % 7 = 6 then special[index / 7 % special.Length] else float32 (index - 20) * 0.61f)

/// <summary>
/// The limit is the float32 nearest 9.011, where the hyperbolic tangent of a float32 argument is the float32 nearest one
/// (it is within half a unit of one from 13 times the natural logarithm of two, 9.0109, upward).
/// </summary>
[<Fact>]
let ``the limit of the argument is the float32 nearest 9.011`` () =
    same (bitsOf 9.011f) (bitsOf HyperbolicTangent.limit)
    same 0x41102D0Eu (bitsOf HyperbolicTangent.limit)

/// <summary>
/// Every stored row, at its float32 argument, is within the stated number of units in the last place of the value corrected
/// for the rounding of the argument.
/// </summary>
/// <remarks>
/// The stated number, 4.43, is the coefficient tool's measurement on its own inputs and the test pins it; it is not the
/// analysed bound, which is looser and was computed (pinned Python, mpmath at 50 digits) from the evaluation order before the
/// measured figure was looked at. First order, with u = 2^-24, a relative error eps of a result is at most eps / u units.
/// All coefficients are positive and the argument of every Horner step is x2 = x * x at least zero, so nothing cancels and the
/// term c(2k) x2^k of a chain carries 2k roundings (k multiplications by x2, k additions) and k more through the rounding of
/// x2, and the result is the average of those weights over the chain's terms, largest at the limit, where x2 = 81.198.
/// (1) The real form of the generated float32 coefficients against the hyperbolic tangent, taken relatively on a grid of 20000
/// points up to the limit: 4.5306e-8, which is 0.760 u (the stated absolute bound is 4.53e-8; 0.759 units against the unit of
/// each true value). (2) The numerator chain, its 2k weights averaged at the limit: 3.972 u, plus 1 u for the final
/// multiplication by x. (3) The denominator chain: 4.972 u. (4) The division: 1 u. The rounding of x2 is the same one in both
/// chains and divides out of the quotient to first order: its weights are the chains' average k, 1.986 in the numerator and
/// 2.486 in the denominator, and they enter as their difference, 0.500 u (counted as independent they would add to 4.472 u).
/// The total of the two chains, the shared x2, the final multiplication and the division is 11.444 u at the limit, the worst
/// over the grid, and with 0.760 the analysed bound is
/// 12.204, written 12.21; counting every rounding as independent it is 16.18. Neglected: the products of two roundings (about 2^-24 of
/// a unit) and the clamp to one, which only brings a result nearer the true value. The measured 4.43 is below it; the
/// tests of this file pin the measured figure and, just below the limit, six units, both tighter than the analysed bound: they
/// are pins of what the kernel does, the analysed figure is what its evaluation order promises.
/// </remarks>
[<Fact>]
let ``every stored row is within the stated units in the last place`` () =
    let rows = corrected ()
    let errors = rows |> Array.map (fun (argument, value, _) -> unitsInTheLastPlace value (HyperbolicTangent.number argument), argument)
    let largest, where = Array.max errors
    Assert.True(Array.length rows > 2500, "the table has fewer rows than expected")
    Assert.True(largest <= statedUnits, $"the largest error is {largest} units at {where}, the stated bound is {statedUnits}")

/// <summary>
/// The vector form gives the same bits as the scalar form on every stored argument.
/// </summary>
[<Fact>]
let ``every stored argument gives the same bits in the vector form`` () =
    let arguments = corrected () |> Array.map (fun (argument, _, _) -> argument)
    same (patternsOf (byNumbers (HyperbolicTangent.Body) arguments)) (patternsOf (byLanes (HyperbolicTangent.Body) arguments))

/// <summary>
/// Where the table's value is exactly one or minus one (from about 19.06) the kernel's result is exactly that.
/// </summary>
[<Fact>]
let ``arguments where the table saturates give exactly one`` () =
    let saturated = rowsOf "numerics/tanh" 2 |> Array.filter (fun row -> abs row[1] = 1.0)
    Assert.True(Array.length saturated >= 80, "the table has fewer saturated rows than expected")

    for row in saturated do
        same (float32 row[1]) (HyperbolicTangent.number (float32 row[0]))

/// <summary>
/// From the limit upward and from minus the limit downward the result is exactly one and minus one, for every float32
/// argument in the binade of the limit and for a sample of larger ones up to the largest float32 and the infinities.
/// </summary>
[<Fact>]
let ``from the limit upward the result is exactly one`` () =
    let above = Array.init 200001 (fun offset -> numberOf (bitsOf HyperbolicTangent.limit + uint32 offset))
    let larger = [| 10.0f; 16.0f; 19.0615f; 20.0f; 100.0f; 1.0e10f; Single.MaxValue; Single.PositiveInfinity |]

    for argument in Array.append above larger do
        same 1.0f (HyperbolicTangent.number argument)
        same -1.0f (HyperbolicTangent.number -argument)

/// <summary>
/// One float32 step below the limit the result is still within the stated units, and is not above one in magnitude.
/// </summary>
[<Fact>]
let ``just below the limit the result is close to one and never above it`` () =
    let below = Array.init 100001 (fun offset -> numberOf (bitsOf HyperbolicTangent.limit - 1u - uint32 offset))

    for argument in below do
        let result = HyperbolicTangent.number argument
        Assert.True(result <= 1.0f && result >= 1.0f - 6.0f * 5.96046448e-8f, $"{argument} gave {result}")

/// <summary>
/// The last binade before the limit, argument by argument, never gives a magnitude above one.
/// </summary>
[<Fact>]
let ``no argument below the limit gives a magnitude above one`` () =
    let first = bitsOf 8.0f
    let last = bitsOf HyperbolicTangent.limit

    for pattern in first .. last do
        let result = HyperbolicTangent.number (numberOf pattern)
        Assert.True(result <= 1.0f, $"{numberOf pattern} gave {result}")

/// <summary>
/// For an argument of magnitude up to 2 to the power -13 the series x - x cubed over three is x to well within half a unit,
/// so the result is the argument itself, bit for bit, whatever its sign.
/// </summary>
[<Fact>]
let ``a tiny argument gives itself`` () =
    for argument in [ 0.0f; -0.0f; 1.0e-30f; -1.0e-30f; 1.0e-40f; 1.17549435e-38f; 0.000001f; 0.00012207031f; -0.00012207031f; 0.0001220703f ] do
        same (bitsOf argument) (bitsOf (HyperbolicTangent.number argument))
        same (bitsOf argument) (bitsOf (HyperbolicTangent.lanes (Vector128.Create argument)).[0])

/// <summary>
/// The result for an argument is the result for its negative with the sign changed, bit for bit, for every argument that
/// is not a not-a-number.
/// </summary>
[<Property>]
let ``the hyperbolic tangent is odd bit for bit`` () =
    let near = Gen.map (fun offset -> numberOf (bitsOf HyperbolicTangent.limit + uint32 (offset + 1000))) (Gen.choose (-2000, 2000))
    let small = Gen.map (fun offset -> float32 offset / 17.0f) (Gen.choose (-400, 400))
    let anywhere = Gen.map numberOf (Gen.choose (0, Int32.MaxValue) |> Gen.map uint32)

    Prop.forAll (Arb.fromGen (Gen.oneof [ near; small; anywhere ])) (fun argument ->
        Single.IsNaN argument
        || (bitsOf (HyperbolicTangent.number -argument) = bitsOf (-(HyperbolicTangent.number argument))
            && bitsOf (HyperbolicTangent.lanes (Vector128.Create -argument)).[1] = bitsOf (-(HyperbolicTangent.lanes (Vector128.Create argument)).[1])))

/// <summary>
/// Not-a-number goes in and not-a-number comes out, and the infinities give one and minus one.
/// </summary>
[<Fact>]
let ``a not-a-number stays a not-a-number and the infinities saturate`` () =
    Assert.True(Single.IsNaN(HyperbolicTangent.number Single.NaN))
    Assert.True(Single.IsNaN((HyperbolicTangent.lanes (Vector128.Create Single.NaN)).[2]))
    same 1.0f (HyperbolicTangent.number Single.PositiveInfinity)
    same -1.0f (HyperbolicTangent.number Single.NegativeInfinity)
    same 1.0f (HyperbolicTangent.lanes (Vector128.Create Single.PositiveInfinity)).[3]

/// <summary>
/// The vector application equals the scalar application, bit for bit, on every block length, with arguments both sides of
/// the limit and the special values.
/// </summary>
[<Fact>]
let ``the vector application equals the scalar application on every length`` () =
    for length in blockLengths do
        let source = sweep length
        same (patternsOf (byNumbers (HyperbolicTangent.Body) source)) (patternsOf (byLanes (HyperbolicTangent.Body) source))

/// <summary>
/// The vector application equals the scalar application on any block of up to 71 arguments drawn from all the float32
/// patterns and from near the limit.
/// </summary>
[<Property>]
let ``the vector application equals the scalar application on any block`` () =
    let argument =
        Gen.oneof
            [ Gen.map numberOf (Gen.choose (0, Int32.MaxValue) |> Gen.map uint32)
              Gen.map (fun offset -> numberOf (bitsOf HyperbolicTangent.limit + uint32 (offset + 40))) (Gen.choose (-40, 40))
              Gen.map (fun offset -> float32 offset / 11.0f) (Gen.choose (-120, 120)) ]

    let blocks = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.arrayOfLength length argument)
    Prop.forAll (Arb.fromGen blocks) (fun source ->
        patternsOf (byNumbers (HyperbolicTangent.Body) source) = patternsOf (byLanes (HyperbolicTangent.Body) source))

/// <summary>
/// The stored hash: the SHA-256 of the bit patterns of the result for every stored argument (those of numerics/tanh,
/// rounded to float32) equals the one the independent NumPy evaluation stored, in both forms.
/// </summary>
[<Fact>]
let ``the hash of the results for the stored arguments is the stored hash`` () =
    let arguments = storedInput "hyperbolic-tangent" |> Array.map BitConverter.UInt32BitsToSingle
    let expected = storedHash "hyperbolic-tangent"
    same 3607 (Array.length arguments)
    StoredHash.expectHash expected (byNumbers HyperbolicTangent.Body arguments)
    StoredHash.expectHash expected (byLanes HyperbolicTangent.Body arguments)
