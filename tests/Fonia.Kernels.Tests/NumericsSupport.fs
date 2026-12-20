module Fonia.Kernels.Tests.NumericsSupport

open System
open Fonia.Kernels

let blockLengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

/// <summary>
/// The number with the given bit pattern.
/// </summary>
/// <param name="bits">The pattern.</param>
/// <returns>The number.</returns>
let numberOf bits = BitConverter.UInt32BitsToSingle bits

/// <summary>
/// The bit pattern of a number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let bitsOf number = BitConverter.SingleToUInt32Bits number

/// <summary>
/// The patterns of a block, so that a comparison is bit for bit and tells zeros of different signs apart.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let patternsOf block = Array.map bitsOf block

/// <summary>
/// The error of a float32 result against a reference held in double, in units in the last place of the reference.
/// </summary>
/// <param name="reference">The true value as accurately as double holds it.</param>
/// <param name="result">The float32 result.</param>
/// <returns>The distance in units of the float32 spacing at the magnitude of the reference; infinite when the reference is zero and the result is not.</returns>
let unitsInTheLastPlace reference result =
    match reference with
    | 0.0 -> if result = 0.0f then 0.0 else Double.PositiveInfinity
    | _ -> abs (float result - reference) / Math.ScaleB(1.0, max (Math.ILogB reference) -126 - 23)

/// <summary>
/// The value of a function at the float32 nearest to a stored argument, from the stored row, by the first two terms of
/// the Taylor series about the stored argument.
/// </summary>
/// <param name="slope">The derivative of the function at the stored argument.</param>
/// <param name="curvature">The second derivative of the function at the stored argument.</param>
/// <param name="argument">The stored argument, a double.</param>
/// <param name="value">The stored value, a double.</param>
/// <returns>The float32 argument and the value the function has there.</returns>
let atNearestSingle slope curvature argument value =
    let nearest = float32 argument
    let offset = float nearest - argument
    nearest, value + slope * offset + curvature * offset * offset / 2.0

/// <summary>
/// A block through the scalar application of a body.
/// </summary>
/// <param name="body">The body.</param>
/// <param name="source">The numbers.</param>
/// <returns>The block written.</returns>
let byNumbers body source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapNumbers body (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// A block through the vector application of a body.
/// </summary>
/// <param name="body">The body.</param>
/// <param name="source">The numbers.</param>
/// <returns>The block written.</returns>
let byLanes body source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapLanes body (ReadOnlySpan<float32> source) (Span<float32> target)
    target
