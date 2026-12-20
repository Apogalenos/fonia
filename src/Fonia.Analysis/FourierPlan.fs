namespace Fonia.Analysis

open System.Numerics

/// <summary>
/// The tables of the radix-2 transform of one size: the twiddle factors and the order in which the input is placed.
/// </summary>
/// <remarks>
/// Built only by FourierPlan.create, once per size, and never written afterwards: it is the immutable part of a transform whose buffers the caller lends. Its twiddle factors are those of Fourier.forward, made by the same call, so that the transform in place has the very bits of the recursive one.
/// </remarks>
[<NoEquality; NoComparison>]
type FourierPlan =
    private
        {
            /// The number of points.
            TransformPoints: PointCount
            /// The real parts of exp(-2 pi i k / N) for k from 0 to N / 2 - 1.
            TransformCosines: float[]
            /// The imaginary parts of the same.
            TransformSines: float[]
            /// For each index of the input, the position at which it is placed: the index with its bits reversed.
            TransformOrder: int[]
        }

module FourierPlan =

    /// <summary>
    /// An index with the lowest bits of a given count reversed.
    /// </summary>
    /// <param name="bitCount">How many low bits are reversed.</param>
    /// <param name="value">The rest of the index, still to be taken from.</param>
    /// <param name="accumulated">The reversed bits so far.</param>
    /// <returns>The index whose lowest bitCount bits are in the opposite order.</returns>
    [<TailCall>]
    let rec private reversed bitCount value accumulated =
        match bitCount with
        | 0 -> accumulated
        | _ -> reversed (bitCount - 1) (value >>> 1) ((accumulated <<< 1) ||| (value &&& 1))

    /// <summary>
    /// The plan of a size.
    /// </summary>
    /// <param name="size">The number of points.</param>
    /// <returns>The plan.</returns>
    let create size =
        let count = PointCount.value size
        let bitCount = System.Numerics.BitOperations.Log2(uint32 count)

        let twiddle index =
            Complex.FromPolarCoordinates(1.0, -2.0 * System.Math.PI * float index / float count)

        let twiddles = Array.init (count / 2) twiddle

        { TransformPoints = size
          TransformCosines = twiddles |> Array.map _.Real
          TransformSines = twiddles |> Array.map _.Imaginary
          TransformOrder = Array.init count (fun index -> reversed bitCount index 0) }

    /// <summary>
    /// The number of points of a plan.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The point count.</returns>
    let size plan = plan.TransformPoints

    /// <summary>
    /// The positions at which the input is placed before the transform in place.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>For each index of the input the position that holds it: the index with its bits reversed; the caller must not change it.</returns>
    let order plan = plan.TransformOrder

    /// <summary>
    /// The discrete Fourier transform in place, X[k] = sum over n of x[n] exp(-2 pi i k n / N), without scaling, of an input already placed at the plan's order.
    /// </summary>
    /// <param name="plan">The plan of the size.</param>
    /// <param name="real">The real parts: the input placed at the plan's order on entry, the spectrum in natural order on exit; at least as many as the plan has points.</param>
    /// <param name="imaginary">The imaginary parts, likewise.</param>
    /// <remarks>
    /// The butterflies are those of Fourier.forward in the same order of operations: the twiddle factor times the odd point as (a c - b d, b c + a d), then the even point plus and minus it. The result is therefore the same in every bit.
    /// </remarks>
    let transformPlaced plan real imaginary =
        let count = PointCount.value plan.TransformPoints
        let cosines = plan.TransformCosines
        let sines = plan.TransformSines

        for stage in 1 .. System.Numerics.BitOperations.Log2(uint32 count) do
            let length = 1 <<< stage
            let half = length / 2
            let stride = count / length

            for start in 0 .. length .. count - 1 do
                for index in 0 .. half - 1 do
                    let low = start + index
                    let high = low + half
                    let cosine = cosines[index * stride]
                    let sine = sines[index * stride]
                    let oddReal = Array.get real high
                    let oddImaginary = Array.get imaginary high
                    let rotatedReal = cosine * oddReal - sine * oddImaginary
                    let rotatedImaginary = sine * oddReal + cosine * oddImaginary
                    let evenReal = Array.get real low
                    let evenImaginary = Array.get imaginary low
                    real[low] <- evenReal + rotatedReal
                    imaginary[low] <- evenImaginary + rotatedImaginary
                    real[high] <- evenReal - rotatedReal
                    imaginary[high] <- evenImaginary - rotatedImaginary
