module Fonia.Analysis.Tests.Support

open System
open System.IO
open System.Numerics
open Xunit
open Fonia.Analysis
open Fonia.Vectors

let private storedRoot = Path.Combine(AppContext.BaseDirectory, "vectors")

let roundoff = Math.Pow(2.0, -53.0)

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The point count of a length that must be a power of two, or a failed test.
/// </summary>
/// <param name="length">The length.</param>
/// <returns>The point count.</returns>
let pointCountOf length =
    match PointCount.create length with
    | Ok count -> count
    | Error error -> failwithf "the length %d was refused with %A" length error

/// <summary>
/// The block of an array whose length must be a power of two, or a failed test.
/// </summary>
/// <param name="points">The complex numbers.</param>
/// <returns>The block.</returns>
let blockOf points =
    match Block.ofPoints points with
    | Ok block -> block
    | Error error -> failwithf "the block was refused with %A" error

/// <summary>
/// The hop of a number of samples that must be positive, or a failed test.
/// </summary>
/// <param name="samples">The step in samples.</param>
/// <returns>The hop.</returns>
let hopOf samples =
    match Hop.create samples with
    | Ok hop -> hop
    | Error error -> failwithf "the hop %d was refused with %A" samples error

/// <summary>
/// A stored reference vector, or a failed test.
/// </summary>
/// <param name="name">The vector's name without its extension.</param>
/// <returns>The values.</returns>
let stored name =
    match Vector.load storedRoot name with
    | Ok values -> values
    | Error error -> failwithf "the vector %s was refused with %A" name error

/// <summary>
/// A stored complex sequence, from its real and imaginary vectors.
/// </summary>
/// <param name="prefix">The name before the suffixes -re and -im.</param>
/// <returns>The block.</returns>
let storedBlock prefix =
    Array.map2 (fun real imaginary -> Complex(real, imaginary)) (stored $"{prefix}-re") (stored $"{prefix}-im")
    |> blockOf

/// <summary>
/// The base-two logarithm of a number of points, as a float.
/// </summary>
/// <param name="points">A positive power of two.</param>
/// <returns>The exponent.</returns>
let log2Of points = float (BitOperations.Log2(uint32 points))

/// <summary>
/// The bound on the relative error of one radix-2 transform with twiddle factors computed to four roundoffs.
/// </summary>
/// <param name="points">The number of points N, a power of two.</param>
/// <returns>10 log2(N) u, with u = 2^-53; zero for one point, where the transform is the identity.</returns>
/// <remarks>
/// From Higham, Accuracy and Stability of Numerical Algorithms, theorem 24.2: the error in the 2-norm relative to the
/// norm of the result is at most log2(N) times eta, with eta = mu + gamma4 (sqrt 2 + mu), mu the error of a twiddle
/// factor and gamma4 = 4u / (1 - 4u). A twiddle factor is a cosine and a sine of an argument rounded to u times 2 pi
/// at most, so mu is below 4u and eta is below 9.7u.
/// </remarks>
let singleBound points = 10.0 * log2Of points * roundoff

/// <summary>
/// The Euclidean norm of complex numbers.
/// </summary>
/// <param name="points">The numbers.</param>
/// <returns>The square root of the sum of the squared magnitudes.</returns>
let norm points =
    points
    |> Array.sumBy (fun point ->
        let magnitude = Complex.Abs point
        magnitude * magnitude)
    |> sqrt

/// <summary>
/// The Euclidean norm of the difference of two sequences of one length.
/// </summary>
/// <param name="left">One sequence.</param>
/// <param name="right">The other.</param>
/// <returns>The norm of left minus right.</returns>
let distance left right = Array.map2 (-) left right |> norm

/// <summary>
/// The bound on the error of the magnitudes of one windowed frame, in the 2-norm over its bins.
/// </summary>
/// <param name="points">The frame size N.</param>
/// <param name="sampleNorm">The norm of the frame's samples before the window.</param>
/// <param name="allowance">The relative error of the samples themselves, beyond the window's 9u and the transform's.</param>
/// <returns>(9u + allowance + 2 singleBound N) times the square root of N times the norm of the samples.</returns>
/// <remarks>
/// The window differs by 8u from the reference and the product rounds by u, which is 9u of each sample; the unwindowed
/// spectrum has the norm of the samples times the square root of N, and the transform of the reference and ours are
/// each within one single-transform bound.
/// </remarks>
let frameBound points sampleNorm allowance =
    (9.0 * roundoff + allowance + 2.0 * singleBound points) * sqrt (float points) * sampleNorm
