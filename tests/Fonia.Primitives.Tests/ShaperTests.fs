module Fonia.Primitives.Tests.ShaperTests

open System
open System.Runtime.Intrinsics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Primitives.Tests.EffectSupport
open Fonia.Vectors

let private curves =
    [ HyperbolicTangentCurve, "hyperbolic"
      RationalCurve, "rational"
      CubicCurve, "cubic"
      HardClipCurve, "hard-clip" ]

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

let private edges =
    let positive =
        [ 0.0f; 1.0f; 0.99999994f; 1.0000001f; 0.5f; 0.25f; 3.0f; 1.0e-30f; 1.0e-40f; 1.4e-45f; 8.9f; 9.0107f; 9.0108f; 9.5f
          16777216.0f; 1.0e30f; 3.0e38f; Single.MaxValue; Single.PositiveInfinity ]

    positive @ (positive |> List.map (fun value -> -value))

/// <summary>
/// The shaper of a curve applied to a block by the vector form.
/// </summary>
/// <param name="curve">The curve.</param>
/// <param name="source">The numbers.</param>
/// <returns>The results.</returns>
let private byLanes curve source =
    let target = Array.zeroCreate (Array.length source)
    Shaper.apply curve (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The shaper of a curve applied to a block by the scalar form.
/// </summary>
/// <param name="curve">The curve.</param>
/// <param name="source">The numbers.</param>
/// <returns>The results.</returns>
let private byNumbers curve source =
    let target = Array.zeroCreate (Array.length source)
    Shaper.applyNumbers curve (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The columns of the stored soft-clip table: the float32 input and the five reference columns.
/// </summary>
/// <returns>The inputs and, for each of the columns tanh, rational, cubic, arctangent and hard clip, its values.</returns>
let private columns () =
    let rows = StoredVectors.rows 6 "effects/soft-clip"
    let column index = rows |> Array.map (fun row -> row[index])
    rows |> Array.map (fun row -> float32 row[0]), [| for index in 1..5 -> column index |]

/// <summary>
/// The hyperbolic tangent through the kernel is within the kernel's analysed 12.21 units of the stored column.
/// </summary>
/// <remarks>
/// The bound is the one written beforehand in the remarks of the kernel's tests (P1.S10a): the curve adds no operation to
/// the kernel, and the inputs k/64 are float32 numbers, so there is no rounding of the input to correct. The kernel
/// measured 4.43 against its own table.
/// </remarks>
[<Fact>]
let ``the hyperbolic tangent curve is within the kernel's analysed bound of the stored column`` () =
    let inputs, references = columns ()
    same 513 inputs.Length
    notAbove "tanh" 12.21 inputs references[0] (Array.map (Shaper.number HyperbolicTangentCurve) inputs)

/// <summary>
/// The rational curve is within 2.0001 units of the stored column.
/// </summary>
/// <remarks>
/// Analysed before any run. The curve is x / (1 + |x|), two roundings: the sum 1 + |x| (a relative error of at most 2^-24 of
/// the sum) and the quotient (at most 2^-24 of the quotient). The first is felt in the quotient as the same relative
/// error with the opposite sign. Together at most 2^-23 relative, which is two units in the last place for a result at the
/// top of its binade, and the product of the two errors, 2^-48, is the 0.0001. The inputs k/64 are float32 numbers.
/// </remarks>
[<Fact>]
let ``the rational curve is within 2.0001 units of the stored column`` () =
    let inputs, references = columns ()
    notAbove "rational" 2.0001 inputs references[1] (Array.map (Shaper.number RationalCurve) inputs)

/// <summary>
/// The cubic curve is within 2.5 units of the stored column.
/// </summary>
/// <remarks>
/// Analysed before any run. The order is x * (1.5 - 0.5 * (x * x)) with every operation rounded. The square has a relative
/// error of at most 2^-24, so 0.5 times it has an absolute error of at most 2^-25 (the square is at most one); the
/// subtraction gives a number from 1 to 1.5 and rounds by at most half a unit of that range, 2^-24; so the factor is wrong
/// by at most 1.5 * 2^-24, a relative error of the same size as the factor is at least one; the final product adds 2^-24
/// relative. Together at most 2.5 * 2^-24 relative: 2.5 units in the last place for a result at the top of its binade.
/// </remarks>
[<Fact>]
let ``the cubic curve is within 2.5 units of the stored column`` () =
    let inputs, references = columns ()
    notAbove "cubic" 2.5 inputs references[2] (Array.map (Shaper.number CubicCurve) inputs)

/// <summary>
/// The hard clip is exactly the stored column, bit for bit, and the stored arctangent column is not a curve of the engine.
/// </summary>
[<Fact>]
let ``the hard clip is exactly the stored column`` () =
    let inputs, references = columns ()
    let expected = references[4] |> Array.map float32
    same (patternsOf expected) (patternsOf (Array.map (Shaper.number HardClipCurve) inputs))

/// <summary>
/// Each curve is odd bit for bit, so that a negative zero stays negative and the negative of every edge is the negative of
/// its result.
/// </summary>
[<Fact>]
let ``every curve is odd bit for bit`` () =
    let inputs, _ = columns ()
    let source = Array.append inputs (Array.ofList edges)

    for curve, _ in curves do
        let positive = Array.map (Shaper.number curve) source
        let negative = Array.map (fun value -> Shaper.number curve -value) source
        same (patternsOf (Array.map (fun value -> -value) positive)) (patternsOf negative)

/// <summary>
/// No curve leaves the range from minus one to one, infinity gives one, and a not-a-number gives a not-a-number.
/// </summary>
[<Fact>]
let ``every curve stays within one and gives one at infinity`` () =
    let sweep = Array.init 200001 (fun index -> float32 (index - 100000) * 0.0003f)
    let source = Array.concat [ sweep; Array.ofList edges ]

    for curve, _ in curves do
        let result = Array.map (Shaper.number curve) source
        same true (result |> Array.forall (fun value -> value >= -1.0f && value <= 1.0f))
        same 1.0f (Shaper.number curve Single.PositiveInfinity)
        same -1.0f (Shaper.number curve Single.NegativeInfinity)
        same true (Single.IsNaN(Shaper.number curve Single.NaN))
        same 0u (BitConverter.SingleToUInt32Bits(Shaper.number curve 0.0f))
        same 0x80000000u (BitConverter.SingleToUInt32Bits(Shaper.number curve -0.0f))

/// <summary>
/// The values that can be written by hand: the rational curve at one and at three, the cubic at one half and at the ends,
/// the hyperbolic tangent saturated from its limit, the hard clip inside and outside its range.
/// </summary>
[<Fact>]
let ``the curves give the values written by hand`` () =
    same 0.5f (Shaper.number RationalCurve 1.0f)
    same 0.75f (Shaper.number RationalCurve 3.0f)
    same -0.75f (Shaper.number RationalCurve -3.0f)
    same 1.0f (Shaper.number RationalCurve 1.0e30f)
    same 1.0f (Shaper.number RationalCurve Single.PositiveInfinity)
    same 0.6875f (Shaper.number CubicCurve 0.5f)
    same 1.0f (Shaper.number CubicCurve 1.0f)
    same -1.0f (Shaper.number CubicCurve -1.0f)
    same 1.0f (Shaper.number CubicCurve 1.0000001f)
    same 1.0f (Shaper.number CubicCurve 3.0e38f)
    same -1.0f (Shaper.number CubicCurve Single.NegativeInfinity)
    same 1.0f (Shaper.number HyperbolicTangentCurve 9.5f)
    same 1.0f (Shaper.number HardClipCurve 2.0f)
    same -1.0f (Shaper.number HardClipCurve -2.0f)
    same 0.25f (Shaper.number HardClipCurve 0.25f)
    same 1.0f (Shaper.number HardClipCurve 1.0f)

/// <summary>
/// The cubic curve never passes one and is not negative on the unit interval, for every float32 from a thousandth below one
/// up to one and for every thirteenth pattern between zero and one: the rounding of its order of operations does not carry it
/// over the end it is held at.
/// </summary>
[<Fact>]
let ``the cubic curve never passes one on the unit interval`` () =
    let near = seq { 0x3F7FC000u .. 0x3F800000u }
    let wide = seq { 0u .. 13u .. 0x3F800000u }

    let within pattern =
        let result = Shaper.number CubicCurve (BitConverter.UInt32BitsToSingle pattern)
        result >= 0.0f && result <= 1.0f

    same true (Seq.forall within near)
    same true (Seq.forall within wide)

/// <summary>
/// The vector form, the scalar form and the number by number form agree bit for bit on every length, over a ramp and the
/// edges.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form on every length`` () =
    let edgeArray = Array.ofList edges

    for curve, _ in curves do
        for length in lengths do
            let source = Array.init length (fun index -> match index % 4 with
                                                          | 0 -> edgeArray[index % edgeArray.Length]
                                                          | _ -> float32 (index - 9) * 0.173f)

            let expected = Array.map (Shaper.number curve) source
            same (patternsOf expected) (patternsOf (byNumbers curve source))
            same (patternsOf expected) (patternsOf (byLanes curve source))

/// <summary>
/// The vector form equals the scalar form on random blocks of up to 71 numbers of every size, the edges among them.
/// </summary>
[<Property>]
let ``the vector form equals the scalar form on random blocks`` () =
    let numbers =
        Gen.frequency
            [ 1, Gen.elements edges
              9, Gen.map (fun count -> float32 count / 100000.0f) (Gen.choose (-3000000, 3000000)) ]

    let blocks = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.arrayOfLength length numbers)

    Prop.forAll (Arb.fromGen blocks) (fun source ->
        curves |> List.forall (fun (curve, _) -> patternsOf (byNumbers curve source) = patternsOf (byLanes curve source)))

/// <summary>
/// Each curve gives its stored hash over the stored input, by the vector form and by the scalar form.
/// </summary>
[<Fact>]
let ``each curve gives its stored hash over the stored input`` () =
    let input = storedInput "shaper"
    same true (input.Length > 1500)

    for curve, name in curves do
        StoredHash.expectHash (storedHash $"shaper-{name}") (byLanes curve input)
        StoredHash.expectHash (storedHash $"shaper-{name}") (byNumbers curve input)
