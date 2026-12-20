module Fonia.Analysis.Tests.FourierPlanTests

open System
open System.Numerics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Analysis
open Fonia.Analysis.Tests.Support

/// <summary>
/// The in-place transform of a plan on numbers placed at the plan's order, as two arrays.
/// </summary>
/// <param name="size">The number of points.</param>
/// <param name="points">The numbers of the input, in natural order.</param>
/// <returns>The real and the imaginary parts of the spectrum.</returns>
let private inPlace size points =
    let plan = FourierPlan.create (pointCountOf size)
    let order = FourierPlan.order plan
    let real = Array.zeroCreate size
    let imaginary = Array.zeroCreate size

    blockOf points
    |> Block.points
    |> Array.iteri (fun index point ->
        real[order[index]] <- point.Real
        imaginary[order[index]] <- point.Imaginary)

    FourierPlan.transformPlaced plan real imaginary
    real, imaginary

/// <summary>
/// Fails the test unless the in-place transform of some numbers has, in every part of every point, the very bits of the recursive transform.
/// </summary>
/// <param name="points">The numbers, whose count is a power of two.</param>
let private sameBitsAsRecursive points =
    let expected = Fourier.forward (blockOf points) |> Block.points
    let real, imaginary = inPlace (Array.length points) points

    for index in 0 .. Array.length points - 1 do
        if BitConverter.DoubleToInt64Bits expected[index].Real <> BitConverter.DoubleToInt64Bits real[index]
           || BitConverter.DoubleToInt64Bits expected[index].Imaginary <> BitConverter.DoubleToInt64Bits imaginary[index] then
            Assert.Fail $"size {Array.length points}, point {index}: expected {expected[index].Real:R} {expected[index].Imaginary:R} but got {real[index]:R} {imaginary[index]:R}"

/// <summary>
/// A deterministic run of numbers of mixed size and sign from a seed.
/// </summary>
/// <param name="seed">The seed of a linear congruence.</param>
/// <param name="count">How many complex numbers.</param>
/// <param name="imaginaryToo">Whether the imaginary parts are drawn or all zero, as the loss's frames are.</param>
/// <returns>The numbers.</returns>
let private numbersOf seed count imaginaryToo =
    let draws =
        Array.unfold
            (fun (state, left) ->
                match left with
                | 0 -> None
                | _ ->
                    let value = state * 6364136223846793005UL + 1442695040888963407UL
                    Some(float (int (value >>> 40) - 8388608) / 8388608.0 * Math.Pow(2.0, float (int ((value >>> 8) % 40UL) - 20)), (value, left - 1)))
            (uint64 seed + 1UL, 2 * count)

    Array.init count (fun index -> Complex(draws[2 * index], if imaginaryToo then draws[2 * index + 1] else 0.0))

/// <summary>
/// The in-place transform has the bits of the recursive one at every size from one point to 32 768, for real input as the loss frames it and for complex input.
/// </summary>
[<Fact>]
let ``the in-place transform has the bits of the recursive transform at every size`` () =
    for exponent in 0..15 do
        let size = 1 <<< exponent
        sameBitsAsRecursive (numbersOf exponent size false)
        sameBitsAsRecursive (numbersOf (100 + exponent) size true)

/// <summary>
/// Signed zeros, an impulse, a constant and the smallest and largest magnitudes give the bits of the recursive transform.
/// </summary>
[<Fact>]
let ``the in-place transform has the bits of the recursive transform on the edge inputs`` () =
    let at size value = Array.create size value
    let impulse size = Array.init size (fun index -> if index = 0 then Complex(1.0, 0.0) else Complex(0.0, 0.0))
    let lastImpulse size = Array.init size (fun index -> if index = size - 1 then Complex(1.0, 0.0) else Complex(0.0, 0.0))

    for size in [ 1; 2; 4; 8; 1024 ] do
        sameBitsAsRecursive (at size (Complex(0.0, 0.0)))
        sameBitsAsRecursive (at size (Complex(-0.0, -0.0)))
        sameBitsAsRecursive (at size (Complex(1.0, 0.0)))
        sameBitsAsRecursive (at size (Complex(Double.Epsilon, -Double.Epsilon)))
        sameBitsAsRecursive (at size (Complex(1e300, -1e300)))
        sameBitsAsRecursive (impulse size)
        sameBitsAsRecursive (lastImpulse size)

/// <summary>
/// For generated sizes and generated numbers the in-place transform has the bits of the recursive one.
/// </summary>
[<Property(MaxTest = 60)>]
let ``the in-place transform has the bits of the recursive transform for generated input`` () =
    let cases =
        gen {
            let! exponent = Gen.choose (0, 11)
            let! seed = Gen.choose (0, 1000000)
            let! imaginaryToo = Gen.elements [ true; false ]
            return numbersOf seed (1 <<< exponent) imaginaryToo
        }

    Prop.forAll (Arb.fromGen cases) (fun points ->
        sameBitsAsRecursive points
        true)

/// <summary>
/// The order of a plan is a permutation of the points that reverses the bits of an index, and a plan of one point places it at zero.
/// </summary>
[<Fact>]
let ``the order of a plan reverses the bits of every index`` () =
    same [| 0 |] (FourierPlan.order (FourierPlan.create (pointCountOf 1)))
    same [| 0; 1 |] (FourierPlan.order (FourierPlan.create (pointCountOf 2)))
    same [| 0; 4; 2; 6; 1; 5; 3; 7 |] (FourierPlan.order (FourierPlan.create (pointCountOf 8)))

    for exponent in 0..14 do
        let order = FourierPlan.order (FourierPlan.create (pointCountOf (1 <<< exponent)))
        same (Array.init (1 <<< exponent) id) (Array.sort order)

/// <summary>
/// A plan reports the size it was made for, and one plan transforms any number of inputs with the same result each time.
/// </summary>
[<Fact>]
let ``a plan is reusable and reports its size`` () =
    let plan = FourierPlan.create (pointCountOf 64)
    same 64 (PointCount.value (FourierPlan.size plan))
    let points = numbersOf 7 64 false
    let order = FourierPlan.order plan

    let run () =
        let real = Array.zeroCreate 64
        let imaginary = Array.zeroCreate 64
        blockOf points |> Block.points |> Array.iteri (fun index point -> real[order[index]] <- point.Real)
        FourierPlan.transformPlaced plan real imaginary
        Array.append real imaginary |> Array.map BitConverter.DoubleToInt64Bits

    same (run ()) (run ())
