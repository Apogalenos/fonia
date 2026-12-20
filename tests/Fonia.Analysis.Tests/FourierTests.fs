module Fonia.Analysis.Tests.FourierTests

open System
open System.Numerics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Analysis
open Fonia.Analysis.Tests.Support

let private storedCases =
    [
        "impulse-8"
        "constant-8"
        "sinusoid-on-bin-1024"
        "sinusoid-between-bins-1024"
        "noise-1"
        "noise-2"
        "noise-8"
        "noise-1024"
        "noise-16384"
    ]

/// <summary>
/// The result of a forward transform as an array.
/// </summary>
/// <param name="points">The numbers to transform.</param>
/// <returns>The numbers of the spectrum.</returns>
let private spectrumOf points = blockOf points |> Fourier.forward |> Block.points

/// <summary>
/// Fails the test unless a spectrum is within the single-transform bound of its expected values, relative to the
/// norm of the expected values, with an extra allowance for the input.
/// </summary>
/// <param name="allowance">Relative error allowed beyond the transform's own.</param>
/// <param name="expected">The spectrum stated by hand.</param>
/// <param name="actual">The spectrum the code produced.</param>
let private nearBy allowance expected actual =
    let bound = (singleBound (Array.length expected) + allowance) * norm expected
    let error = distance expected actual

    if error > bound then
        Assert.Fail $"error {error} exceeds {bound} for expected %A{expected} and actual %A{actual}"

/// <summary>
/// Each stored case, transformed forward, agrees with NumPy within two single-transform bounds.
/// </summary>
[<Fact>]
let ``the forward transform agrees with NumPy on every stored case`` () =
    for case in storedCases do
        let input = storedBlock $"spectra/fft/{case}/input"
        let reference = storedBlock $"spectra/fft/{case}/output" |> Block.points
        let actual = Fourier.forward input |> Block.points
        let bound = 2.0 * singleBound (Array.length reference) * norm reference
        let error = distance reference actual

        if error > bound then
            Assert.Fail $"{case}: error {error} exceeds {bound}"

/// <summary>
/// Each stored NumPy spectrum, transformed back, gives the stored input within two single-transform bounds.
/// </summary>
[<Fact>]
let ``the inverse transform of NumPy's spectrum is the stored input on every stored case`` () =
    for case in storedCases do
        let reference = storedBlock $"spectra/fft/{case}/output"
        let input = storedBlock $"spectra/fft/{case}/input" |> Block.points
        let actual = Fourier.inverse reference |> Block.points
        let bound = 2.0 * singleBound (Array.length input) * norm input
        let error = distance input actual

        if error > bound then
            Assert.Fail $"{case}: error {error} exceeds {bound}"

/// <summary>
/// One point is its own transform, exactly, in both directions.
/// </summary>
[<Fact>]
let ``a transform of one point is the identity`` () =
    let point = [| Complex(3.25, -4.5) |]
    same point (spectrumOf point)
    same point (blockOf point |> Fourier.inverse |> Block.points)

/// <summary>
/// Two points give their sum and their difference, exactly, and the inverse halves them back.
/// </summary>
[<Fact>]
let ``a transform of two points is the sum and the difference`` () =
    let points = [| Complex(1.0, 2.0); Complex(4.0, -1.0) |]
    same [| Complex(5.0, 1.0); Complex(-3.0, 3.0) |] (spectrumOf points)
    same points (blockOf (spectrumOf points) |> Fourier.inverse |> Block.points)

/// <summary>
/// A unit impulse transforms to eight ones, exactly.
/// </summary>
[<Fact>]
let ``an impulse transforms to a constant of ones`` () =
    same (Array.create 8 Complex.One) (spectrumOf (Array.init 8 (fun at -> if at = 0 then Complex.One else Complex.Zero)))

/// <summary>
/// Eight ones transform to eight at bin zero and nothing elsewhere, exactly.
/// </summary>
[<Fact>]
let ``a constant transforms to an impulse of its sum`` () =
    same (Array.init 8 (fun at -> if at = 0 then Complex(8.0, 0.0) else Complex.Zero)) (spectrumOf (Array.create 8 Complex.One))

/// <summary>
/// The numbers 1 to 4 transform to 10, -2+2i, -2 and -2-2i.
/// </summary>
[<Fact>]
let ``the numbers one to four transform to the values worked by hand`` () =
    let expected = [| Complex(10.0, 0.0); Complex(-2.0, 2.0); Complex(-2.0, 0.0); Complex(-2.0, -2.0) |]
    nearBy 0.0 expected (spectrumOf (Array.init 4 (fun at -> Complex(float (at + 1), 0.0))))

/// <summary>
/// A sine of three cycles in sixteen points has -8i in bin 3 and 8i in bin 13 and nothing elsewhere.
/// </summary>
[<Fact>]
let ``a sinusoid exactly on a bin has two bins and nothing else`` () =
    let input = Array.init 16 (fun at -> Complex(Math.Sin(2.0 * Math.PI * float (3 * at % 16) / 16.0), 0.0))

    let expected =
        Array.init 16 (fun bin ->
            match bin with
            | 3 -> Complex(0.0, -8.0)
            | 13 -> Complex(0.0, 8.0)
            | _ -> Complex.Zero)

    nearBy (16.0 * roundoff) expected (spectrumOf input)

/// <summary>
/// A shift of the input by one place turns bin k by the angle 2 pi k / N, checked on eight points.
/// </summary>
[<Fact>]
let ``a shift of the input by one place rotates each bin by its angle`` () =
    let input = Array.init 8 (fun at -> Complex(float (at * at) - 3.0, float at))
    let shifted = Array.init 8 (fun at -> input[(at + 7) % 8])
    let expected = spectrumOf input |> Array.mapi (fun bin value -> value * Complex.FromPolarCoordinates(1.0, -2.0 * Math.PI * float bin / 8.0))
    nearBy (16.0 * roundoff) expected (spectrumOf shifted)

/// <summary>
/// Every power of two from one to 2^30 is a point count, and the number of points is read back.
/// </summary>
[<Fact>]
let ``every power of two is a point count`` () =
    for exponent in 0..30 do
        same (1 <<< exponent) (PointCount.value (pointCountOf (1 <<< exponent)))

/// <summary>
/// Lengths that are not a positive power of two are refused with the length found.
/// </summary>
[<Fact>]
let ``a length that is not a power of two is refused with the length`` () =
    for length in [ 0; 3; 5; 6; 7; 12; 1000; 1023; 1025; -1; -2; -4; -1024; Int32.MinValue; Int32.MaxValue; (1 <<< 30) + 1 ] do
        same (Error(NotAPowerOfTwo length)) (PointCount.create length)

/// <summary>
/// An array whose length is not a power of two does not make a block, and one whose length is does.
/// </summary>
[<Fact>]
let ``an array of a length that is not a power of two is not a block`` () =
    for length in [ 0; 3; 6; 100 ] do
        same (Error(NotAPowerOfTwo length)) (Block.ofPoints (Array.create length Complex.One) |> Result.map Block.points)

    for length in [ 1; 2; 4; 64 ] do
        same (Ok length) (Block.ofPoints (Array.create length Complex.One) |> Result.map (Block.points >> Array.length))

/// <summary>
/// A block copies the array it was made from, so writing to the array afterwards changes nothing in the block.
/// </summary>
[<Fact>]
let ``a block does not change when the array it was made from is written`` () =
    let points = [| Complex.One; Complex.Zero |]
    let block = blockOf points
    points[0] <- Complex(9.0, 9.0)
    same [| Complex.One; Complex.Zero |] (Block.points block)

/// <summary>
/// A block made by init holds the points computed from their indices.
/// </summary>
[<Fact>]
let ``a block made by init holds the points of its indices`` () =
    same [| Complex(0.0, 0.0); Complex(1.0, 0.0); Complex(2.0, 0.0); Complex(3.0, 0.0) |] (Block.init (pointCountOf 4) (fun at -> Complex(float at, 0.0)) |> Block.points)

/// <summary>
/// The inverse of the forward transform gives back the input within two single-transform bounds.
/// </summary>
/// <param name="block">The input.</param>
/// <returns>Whether the round trip holds.</returns>
let private roundTripHolds block =
    let points = Block.points block
    let back = block |> Fourier.forward |> Fourier.inverse |> Block.points
    distance points back <= 2.0 * singleBound (Array.length points) * norm points

/// <summary>
/// The sum of the squared magnitudes of the spectrum is N times that of the input, within the transform's bound and
/// the roundoff of the two sums.
/// </summary>
/// <param name="block">The input.</param>
/// <returns>Whether Parseval's identity holds.</returns>
/// <remarks>
/// The relative error of a squared norm is twice that of the norm: two transforms' worth (the bound of the
/// spectrum and that of the identity) times two, plus a roundoff for each of the N additions in each of the two sums.
/// </remarks>
let private energyHolds block =
    let points = Block.points block
    let count = float (Array.length points)
    let inputEnergy = norm points ** 2.0
    let spectrumEnergy = norm (block |> Fourier.forward |> Block.points) ** 2.0
    let allowance = 4.0 * singleBound (Array.length points) + (2.0 * count + 4.0) * roundoff
    abs (spectrumEnergy - count * inputEnergy) <= allowance * count * inputEnergy

/// <summary>
/// The transform of a combination is the combination of the transforms, within three single-transform bounds and four
/// roundoffs, relative to the sum of the scaled spectra's norms.
/// </summary>
/// <param name="scales">The pair of real factors.</param>
/// <param name="blocks">The two inputs, of one length.</param>
/// <returns>Whether linearity holds.</returns>
let private linearityHolds scales blocks =
    let scaleLeft, scaleRight = scales
    let left, right = blocks
    let combine = Array.map2 (fun l r -> Complex(scaleLeft, 0.0) * l + Complex(scaleRight, 0.0) * r)
    let leftPoints = Block.points left
    let rightPoints = Block.points right
    let transformed = blockOf (combine leftPoints rightPoints) |> Fourier.forward |> Block.points
    let leftSpectrum = left |> Fourier.forward |> Block.points
    let rightSpectrum = right |> Fourier.forward |> Block.points
    let combined = combine leftSpectrum rightSpectrum
    let scale = abs scaleLeft * norm leftSpectrum + abs scaleRight * norm rightSpectrum
    distance transformed combined <= (3.0 * singleBound (Array.length leftPoints) + 4.0 * roundoff) * scale

/// <summary>
/// A generator of two blocks of one length, with real and imaginary parts between -1000 and 1000.
/// </summary>
/// <param name="pointCount">The number of points of each block, a power of two.</param>
/// <returns>The generator of pairs.</returns>
let private pairOfBlocks pointCount =
    let value = Gen.choose (-1000000, 1000000) |> Gen.map (fun scaled -> float scaled / 1000.0)
    let point = gen {
        let! real = value
        let! imaginary = value
        return Complex(real, imaginary)
    }
    let block = Gen.arrayOfLength pointCount point |> Gen.map blockOf
    Gen.zip block block

let private blockSizes = Gen.choose (0, 10) |> Gen.map (fun exponent -> 1 <<< exponent)

let private edgeBlocks =
    [
        [| Complex(3.0, -4.0) |]
        [| Complex(1.0, 0.0); Complex(-1.0, 0.5) |]
        Array.zeroCreate 8
        Array.init 16 (fun at -> if at % 2 = 0 then Complex.One else -Complex.One)
        Array.init 4096 (fun at -> Complex(float at, -float at / 2.0))
    ]
    |> List.map blockOf

/// <summary>
/// The round trip holds for blocks of random sizes from one to 1024 points.
/// </summary>
[<Property>]
let ``the inverse of the forward transform is the input`` () =
    Prop.forAll (Arb.fromGen (blockSizes |> Gen.bind pairOfBlocks |> Gen.map fst)) roundTripHolds

/// <summary>
/// The round trip holds at the edges: one point, two, zeros, alternating signs, and 4096 points.
/// </summary>
[<Fact>]
let ``the inverse of the forward transform is the input at the edges`` () =
    same [] (edgeBlocks |> List.filter (roundTripHolds >> not) |> List.map (Block.points >> Array.length))

/// <summary>
/// Energy is conserved, with the factor N, for blocks of random sizes from one to 1024 points.
/// </summary>
[<Property>]
let ``energy is conserved by the forward transform`` () =
    Prop.forAll (Arb.fromGen (blockSizes |> Gen.bind pairOfBlocks |> Gen.map fst)) energyHolds

/// <summary>
/// Energy is conserved at the edges.
/// </summary>
[<Fact>]
let ``energy is conserved at the edges`` () =
    same [] (edgeBlocks |> List.filter (energyHolds >> not) |> List.map (Block.points >> Array.length))

/// <summary>
/// The transform is linear, for random factors and blocks of random sizes from one to 1024 points.
/// </summary>
[<Property>]
let ``the forward transform is linear`` () =
    let factors = Gen.choose (-10000, 10000) |> Gen.map (fun scaled -> float scaled / 1000.0)
    let generated = gen {
        let! count = blockSizes
        let! pair = pairOfBlocks count
        let! scaleLeft = factors
        let! scaleRight = factors
        return ((scaleLeft, scaleRight), pair)
    }
    Prop.forAll (Arb.fromGen generated) (fun (scales, pair) -> linearityHolds scales pair)

/// <summary>
/// Linearity holds at the edges: one point, two, zeros, and 4096 points, with zero, unit and negative factors.
/// </summary>
[<Fact>]
let ``the forward transform is linear at the edges`` () =
    let failures =
        [
            for scales in [ (0.0, 0.0); (1.0, 0.0); (1.0, -1.0); (2.5, -0.125) ] do
                for block in edgeBlocks do
                    if not (linearityHolds scales (block, block)) then
                        yield (scales, Array.length (Block.points block))
        ]

    same [] failures

/// <summary>
/// The least point count not below a number is the next power of two, at the edges and beyond the largest.
/// </summary>
[<Fact>]
let ``the least point count not below a number is the next power of two`` () =
    let cases = [ (Int32.MinValue, 1); (-5, 1); (0, 1); (1, 1); (2, 2); (3, 4); (1000, 1024); (1024, 1024); (1025, 2048); (1 <<< 30, 1 <<< 30); (Int32.MaxValue, 1 <<< 30) ]

    for least, expected in cases do
        same expected (PointCount.value (PointCount.atLeast least))
