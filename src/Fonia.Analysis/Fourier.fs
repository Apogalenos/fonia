namespace Fonia.Analysis

open System.Numerics

/// <summary>
/// Why a length is not a number of points a transform can take.
/// </summary>
type PointCountError = NotAPowerOfTwo of length: int

/// <summary>
/// The number of points of a transform or of a frame: a positive power of two.
/// </summary>
/// <remarks>
/// Built only by PointCount.create, so every transform and every frame has a length the radix-2 recursion can halve
/// down to one point.
/// </remarks>
type PointCount =
    private
        {
            /// The number of points, a power of two from 1 to 2^30.
            PointTotal: int
        }

module PointCount =

    /// <summary>
    /// The only maker of a point count.
    /// </summary>
    /// <param name="length">The number of points wanted.</param>
    /// <returns>The point count, or the length when it is not a positive power of two.</returns>
    let create length =
        match length with
        | length when length > 0 && System.Numerics.BitOperations.IsPow2 length -> Ok { PointTotal = length }
        | length -> Error(NotAPowerOfTwo length)

    /// <summary>
    /// The number of points.
    /// </summary>
    /// <param name="count">The point count.</param>
    /// <returns>A positive power of two.</returns>
    let value count = count.PointTotal

    /// <summary>
    /// The least point count not below a number.
    /// </summary>
    /// <param name="least">The number of points wanted at least; below one it is taken as one.</param>
    /// <returns>The least power of two that is at least the number, up to 2^30.</returns>
    let atLeast least = { PointTotal = int (min 1073741824u (System.Numerics.BitOperations.RoundUpToPowerOf2(uint32 (max 1 least)))) }

/// <summary>
/// A sequence of complex numbers whose length is a power of two: the input and the output of a transform.
/// </summary>
/// <remarks>
/// Built only by Block.ofPoints and Block.init. The array is never written after the block is made, by convention.
/// </remarks>
type Block =
    private
        {
            /// The complex numbers, in order.
            BlockPoints: Complex[]
        }

module Block =

    /// <summary>
    /// A block of the given number of points, each computed from its index.
    /// </summary>
    /// <param name="count">How many points.</param>
    /// <param name="point">The point at an index from 0 to one less than the count.</param>
    /// <returns>The block.</returns>
    let init count point = { BlockPoints = Array.init (PointCount.value count) point }

    /// <summary>
    /// A block from an array of complex numbers.
    /// </summary>
    /// <param name="points">The numbers, whose count must be a positive power of two.</param>
    /// <returns>The block, or the length found when it is not a power of two.</returns>
    let ofPoints points =
        PointCount.create (Array.length points)
        |> Result.map (fun _ -> { BlockPoints = Array.copy points })

    /// <summary>
    /// The numbers of a block.
    /// </summary>
    /// <param name="block">The block.</param>
    /// <returns>The array of the block, not to be written.</returns>
    let points block = block.BlockPoints

    /// <summary>
    /// The number of points of a block.
    /// </summary>
    /// <param name="block">The block.</param>
    /// <returns>The point count, which is always a power of two.</returns>
    let pointCount block = { PointTotal = Array.length block.BlockPoints }

    /// <summary>
    /// A block whose points are those of another block, each changed by a function.
    /// </summary>
    /// <param name="change">The function applied to each point.</param>
    /// <param name="block">The block.</param>
    /// <returns>A block of the same point count.</returns>
    let map change block = { BlockPoints = Array.map change block.BlockPoints }

module Fourier =

    /// <summary>
    /// The discrete Fourier transform, X[k] = sum over n of x[n] exp(-2 pi i k n / N), without scaling.
    /// </summary>
    /// <param name="block">The numbers x.</param>
    /// <returns>The numbers X.</returns>
    let forward block =
        let points = Block.points block
        let count = Array.length points

        let twiddles =
            Array.init (count / 2) (fun index ->
                Complex.FromPolarCoordinates(1.0, -2.0 * System.Math.PI * float index / float count))

        let rec transform stride points =
            match Array.length points with
            | 1 -> points
            | length ->
                let half = length / 2
                let evens = Array.init half (fun index -> points[2 * index])
                let odds = Array.init half (fun index -> points[2 * index + 1])
                let even = transform (2 * stride) evens
                let odd = transform (2 * stride) odds
                let rotated = Array.mapi (fun index point -> twiddles[index * stride] * point) odd

                Array.append (Array.map2 (+) even rotated) (Array.map2 (-) even rotated)

        let transformed = transform 1 points
        Block.init (Block.pointCount block) (fun index -> transformed[index])

    /// <summary>
    /// The inverse of the forward transform, x[n] = (1 / N) sum over k of X[k] exp(2 pi i k n / N).
    /// </summary>
    /// <param name="block">The numbers X.</param>
    /// <returns>The numbers x.</returns>
    /// <remarks>
    /// The conjugate of the forward transform of the conjugate, divided by N.
    /// </remarks>
    let inverse block =
        let count = float (PointCount.value (Block.pointCount block))

        block
        |> Block.map Complex.Conjugate
        |> forward
        |> Block.map (fun point -> Complex.Conjugate point / count)
