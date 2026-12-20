module Fonia.Kernels.Tests.TangentTests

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

let private directUnits = 3.84

let private complementUnits = 4.84

let private pointUnits = 2.0

/// <summary>
/// The stored table of the tangent of the filter's gain with each argument rounded to float32 and the value corrected for
/// that rounding: the float32 argument, the value there, the stored argument and its distance from one half.
/// </summary>
/// <returns>One row per stored row that can be corrected to well within a unit; the others are not float32 arguments of
/// interest (a distance from the pole below 2 to the power -14 that float32 cannot represent).</returns>
/// <remarks>
/// Up to a quarter the value is corrected through the tangent's slope pi (1 + t^2) and curvature 2 pi^2 t (1 + t^2). Above
/// a quarter it is corrected through the cotangent g = 1 / t of the distance from the pole, which is small there and whose
/// slope is -pi (1 + g^2) and curvature 2 pi^2 g (1 + g^2) with respect to the argument: the series in g converges where
/// the series in t does not.
/// </remarks>
let private corrected () =
    rowsOf "numerics/tan-half-turns" 2
    |> Array.choose (fun row ->
        let argument, value = row[0], row[1]
        let nearest = float32 argument
        let offset = float nearest - argument
        let distance = 0.5 - argument

        match argument > 0.25 with
        | false -> Some(atNearestSingle (Math.PI * (1.0 + value * value)) (2.0 * Math.PI * Math.PI * value * (1.0 + value * value)) argument value |> fun (near, v) -> near, v, argument, distance)
        | true when offset = 0.0 -> Some(nearest, value, argument, distance)
        | true when distance >= Math.ScaleB(1.0, -14) ->
            let g = 1.0 / value
            let corrected = g - Math.PI * (1.0 + g * g) * offset + Math.PI * Math.PI * g * (1.0 + g * g) * offset * offset
            Some(nearest, 1.0 / corrected, argument, distance)
        | true -> None)

/// <summary>
/// A ramp over the whole range of the kernel and a little beyond it, with the special values among it.
/// </summary>
/// <param name="length">The number of elements.</param>
/// <returns>The numbers.</returns>
let private sweep length =
    let special = [| 0.0f; -0.0f; 0.5f; 0.25f; 0.75f; 0.49999997f; Single.NaN; Single.PositiveInfinity; 1.0e-30f; 0.25000003f |]
    Array.init length (fun index -> if index % 5 = 4 then special[index / 5 % special.Length] else float32 (index - 10) * 0.037f)

/// <summary>
/// The rows of the stored table, rounded to float32 and corrected, are within the analysed bound up to a quarter and
/// within the analysed bound above it, where the complement and the division are used.
/// </summary>
/// <remarks>
/// The two bounds were written from a rounding analysis of the kernel's evaluation order before this test was run against
/// them; they replace 1.38 (the tool's measurement on its own 8193 inputs) and 2.0 (a guess), which had no ground. First
/// order, with u = 2^-24: a rounding of a value v costs at most u |v|, which is at most |v| / |r| units in the last place of
/// a result r (the unit of r is above u |r|), so a relative error eps of the result is at most eps / u units, the factor of
/// up to two between the binades included. Up to a quarter, y2 = y * y is at most Z = 1/16 and the polynomial P(y2) =
/// c1 + y2 (c3 + ... y2 c15) is at least c1 and equals 4 at Z. (1) The real polynomial against the tangent: the file's
/// absolute bound 1.66e-9 is 0.223 units where the result is at least 1/16 (unit 2^-27), but near zero the error is the
/// pinned constant, (c1 - pi) / pi = 2.78275e-8 relative, which is 0.4669 units and, on a grid of 4096 points in 60 digits,
/// is the largest relative error of the real polynomial (it falls from there); 0.467 is taken. (2) The Horner chain, with
/// the actual coefficients and Z, each step weighing its multiplication (Z t, with t the value of the step above) and its
/// addition (the value of the step) and carrying the error above multiplied by Z: 6.283 u in all, so later terms weigh
/// less; plus the rounding of y2, which moves P by Z P'(Z) u = 1.142 u; the sum 7.424 u is divided by c1 = 3.1416 to be
/// relative to every P, 2.363 units. (3) The final multiplication by y: 1 unit. The bound up to a quarter is
/// 0.467 + 2.363 + 1 = 3.830, written 3.84. Above a quarter the polynomial of the exact distance 1/2 - q (Sterbenz) carries
/// the same relative error, a reciprocal preserves a relative error to first order, and the division rounds once more: 1
/// unit, so 4.830, written 4.84. Neglected, and each far below a hundredth of a unit: the products of two roundings (about
/// 2^-24 of a unit), the error of the correction for the rounding of the argument beyond its second order, and the
/// difference between the computed and the true values inside the rounding terms. Measured against the stored rows (not
/// the bound): 1.412 units at q = 0.0198 up to a quarter and 2.18 at q = 0.4893 above it. The stored hash pins the bits;
/// this bound is what the kernel promises.
/// </remarks>
[<Fact>]
let ``every stored row is within the stated units in the last place`` () =
    let rows = corrected ()
    let low = rows |> Array.filter (fun (argument, _, _, _) -> argument <= 0.25f)
    let high = rows |> Array.filter (fun (argument, _, _, _) -> argument > 0.25f)
    let errors rows = rows |> Array.map (fun (argument, value, _, _) -> unitsInTheLastPlace value (Tangent.number argument), argument) |> Array.max
    let lowest, lowAt = errors low
    let highest, highAt = errors high
    Assert.True(Array.length low > 800 && Array.length high > 800, $"too few rows were usable: {Array.length low} and {Array.length high}")
    Assert.True(lowest <= directUnits, $"up to a quarter the largest error is {lowest} units at {lowAt}, the analysed bound is {directUnits}")
    Assert.True(highest <= complementUnits, $"above a quarter the largest error is {highest} units at {highAt}, the analysed bound is {complementUnits}")

/// <summary>
/// The vector form gives the same bits as the scalar form on every stored argument, the poles' neighbours included.
/// </summary>
[<Fact>]
let ``every stored argument gives the same bits in the vector form`` () =
    let arguments = rowsOf "numerics/tan-half-turns" 2 |> Array.map (fun row -> float32 row[0])
    same (patternsOf (byNumbers (Tangent.Body) arguments)) (patternsOf (byLanes (Tangent.Body) arguments))

/// <summary>
/// The closed forms of the tangent at an eighth, a quarter and three eighths of a half turn: the square root of two
/// minus one, one, and the square root of two plus one.
/// </summary>
/// <remarks>
/// The two units are a pin tighter than the analysed bound of the stored-row test (3.84 up to a quarter, 4.84 above), not a
/// derived figure: the kernel is held to what it does at this point.
/// </remarks>
[<Fact>]
let ``the closed forms at an eighth, a quarter and three eighths hold`` () =
    for argument, expected in [ 0.125f, Math.Sqrt 2.0 - 1.0; 0.25f, 1.0; 0.375f, Math.Sqrt 2.0 + 1.0 ] do
        let units = unitsInTheLastPlace expected (Tangent.number argument)
        Assert.True(units <= pointUnits, $"{argument} gave {Tangent.number argument}, {units} units from {expected}")

/// <summary>
/// For a magnitude up to 2 to the power -15 the series is the first term, so the result is the argument times the
/// float32 nearest pi, rounded once, whatever the sign.
/// </summary>
[<Fact>]
let ``a tiny cut-off gives the argument times pi`` () =
    let pi = 3.14159274f

    for argument in [ 0.0f; -0.0f; 1.0e-30f; -1.0e-30f; 1.0e-40f; 0.000001f; 0.00003051758f; -0.00003051758f; 0.00002f ] do
        same (bitsOf (argument * pi)) (bitsOf (Tangent.number argument))
        same (bitsOf (argument * pi)) (bitsOf (Tangent.lanes (Vector128.Create argument)).[3])

/// <summary>
/// The range and the edge, stated: zero gives zero, one half gives positive infinity, the float32 below one half gives the
/// large finite value the cotangent of its distance gives (the stored row at a distance of 2 to the power -25), and a
/// not-a-number stays one.
/// </summary>
/// <remarks>
/// The two units are a pin tighter than the analysed bound of the stored-row test (3.84 up to a quarter, 4.84 above), not a
/// derived figure: the kernel is held to what it does at this point.
/// </remarks>
[<Fact>]
let ``at one half the result is infinite and just below it is large and finite`` () =
    let below = 0.49999997f
    same 0x7F800000u (bitsOf (Tangent.number 0.5f))
    same 0x7F800000u (bitsOf (Tangent.lanes (Vector128.Create 0.5f)).[0])
    same 0x00000000u (bitsOf (Tangent.number 0.0f))
    same 0x80000000u (bitsOf (Tangent.number -0.0f))
    Assert.True(Single.IsNaN(Tangent.number Single.NaN))
    Assert.True(Single.IsNaN((Tangent.lanes (Vector128.Create Single.NaN)).[1]))
    let row = rowsOf "numerics/tan-half-turns" 2 |> Array.find (fun row -> row[0] = 0.5 - Math.ScaleB(1.0, -25))
    same (float below) row[0]
    let units = unitsInTheLastPlace row[1] (Tangent.number below)
    Assert.True(units <= pointUnits, $"{units} units from the stored value {row[1]}")
    Assert.True(Tangent.number below > 1.0e7f && Tangent.number below < 1.1e7f)

/// <summary>
/// Beyond one half and up to three quarters the kernel goes on as the tangent does: the value is minus the kernel's value at
/// the mirror one minus the argument, bit for bit, and so it is negative and large just above one half: at one float32 above it, minus the cotangent of pi times 2 to the power -24.
/// </summary>
/// <remarks>
/// The two units are a pin tighter than the analysed bound of the stored-row test (3.84 up to a quarter, 4.84 above), not a
/// derived figure: the kernel is held to what it does at this point.
/// </remarks>
[<Fact>]
let ``beyond one half the value is minus the value at the mirror`` () =
    for pattern in bitsOf 0.5f + 1u .. 4096u .. bitsOf 0.75f do
        let argument = numberOf pattern
        same (bitsOf (-(Tangent.number (1.0f - argument)))) (bitsOf (Tangent.number argument))

    let above = numberOf (bitsOf 0.5f + 1u)
    same -1.0f (float32 (sign (Tangent.number above)))
    let closedForm = -1.0 / Math.Tan(Math.PI * Math.ScaleB(1.0, -24))
    let units = unitsInTheLastPlace closedForm (Tangent.number above)
    Assert.True(units <= pointUnits, $"{units} units from the closed form {closedForm}")
    same -1.0f (Tangent.number 0.75f)

/// <summary>
/// The result is odd bit for bit on the reduced interval of a quarter either side of zero.
/// </summary>
[<Property>]
let ``the tangent is odd bit for bit up to a quarter`` () =
    let argument = Gen.map (fun offset -> float32 offset / 4194304.0f) (Gen.choose (-1048576, 1048576))

    Prop.forAll (Arb.fromGen argument) (fun each ->
        bitsOf (Tangent.number -each) = bitsOf (-(Tangent.number each))
        && bitsOf (Tangent.lanes (Vector128.Create -each)).[2] = bitsOf (-(Tangent.lanes (Vector128.Create each)).[2]))

/// <summary>
/// Over the cut-offs a filter uses, from zero to one half, the result grows with the argument: no step down.
/// </summary>
[<Fact>]
let ``the result never falls as the argument rises towards one half`` () =
    let step = 997u
    let first = 0u
    let last = bitsOf 0.5f
    let results = [| for pattern in first .. step .. last -> Tangent.number (numberOf pattern) |]
    let falls = results |> Array.pairwise |> Array.filter (fun (before, after) -> after < before)
    Assert.True(Array.length results > 100000, "too few arguments were tried")
    Assert.True(Array.length falls = 0, $"{Array.length falls} steps fall")

/// <summary>
/// The vector application equals the scalar application, bit for bit, on every block length, with arguments in and beyond
/// the range and the special values.
/// </summary>
[<Fact>]
let ``the vector application equals the scalar application on every length`` () =
    for length in blockLengths do
        let source = sweep length
        same (patternsOf (byNumbers (Tangent.Body) source)) (patternsOf (byLanes (Tangent.Body) source))

/// <summary>
/// The vector application equals the scalar application on any block of up to 71 arguments, from all the float32 patterns,
/// from near a quarter and from near one half.
/// </summary>
[<Property>]
let ``the vector application equals the scalar application on any block`` () =
    let argument =
        Gen.oneof
            [ Gen.map numberOf (Gen.choose (0, Int32.MaxValue) |> Gen.map uint32)
              Gen.map (fun offset -> numberOf (bitsOf 0.25f + uint32 (offset + 40))) (Gen.choose (-40, 40))
              Gen.map (fun offset -> numberOf (bitsOf 0.5f + uint32 (offset + 40))) (Gen.choose (-40, 40))
              Gen.map (fun offset -> float32 offset / 97.0f) (Gen.choose (-80, 80)) ]

    let blocks = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.arrayOfLength length argument)
    Prop.forAll (Arb.fromGen blocks) (fun source ->
        patternsOf (byNumbers (Tangent.Body) source) = patternsOf (byLanes (Tangent.Body) source))

/// <summary>
/// The stored hash: the SHA-256 of the bit patterns of the result for every stored argument (those of
/// numerics/tan-half-turns, rounded to float32) equals the one the independent NumPy evaluation stored, in both forms.
/// </summary>
[<Fact>]
let ``the hash of the results for the stored arguments is the stored hash`` () =
    let arguments = storedInput "tangent" |> Array.map BitConverter.UInt32BitsToSingle
    let expected = storedHash "tangent"
    same 1995 (Array.length arguments)
    StoredHash.expectHash expected (byNumbers Tangent.Body arguments)
    StoredHash.expectHash expected (byLanes Tangent.Body arguments)
