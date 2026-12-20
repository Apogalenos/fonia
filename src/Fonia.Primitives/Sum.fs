namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// The sum of two blocks as a body: one addition per sample, the first operand first.
/// </summary>
[<Struct>]
type Addition =
    | Addition

    interface IPairBody with
        /// <summary>The sum of two numbers, rounded once.</summary>
        /// <param name="first">The number of the first block.</param>
        /// <param name="second">The number of the second block.</param>
        /// <returns>The sum.</returns>
        member _.Number(first, second) = first + second
        /// <summary>The sum of four pairs of numbers.</summary>
        /// <param name="first">Four numbers of the first block.</param>
        /// <param name="second">Four numbers of the second block.</param>
        /// <returns>The four sums.</returns>
        member _.Lanes(first, second) = first + second

module Sum =

    /// <summary>
    /// Sums two blocks sample by sample, one pair at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="first">The first block.</param>
    /// <param name="second">The second block.</param>
    /// <param name="target">The block written; it may be either source.</param>
    /// <remarks>
    /// As many samples are made as the three spans hold. Each element is read from both sources before it is written, so
    /// the target may be either source. The first operand is first, and one float32 addition is rounded once, not fused,
    /// not repeated.
    /// </remarks>
    let addNumbers first second target = BlockApplication.zipNumbers Addition first second target

    /// <summary>
    /// Sums two blocks sample by sample, four pairs at a time.
    /// </summary>
    /// <param name="first">The first block.</param>
    /// <param name="second">The second block.</param>
    /// <param name="target">The block written; it may be either source.</param>
    /// <remarks>
    /// As many samples are made as the three spans hold. Each element is read from both sources before it is written, so
    /// the target may be either source. The first operand is first, and one float32 addition is rounded once, not fused,
    /// not repeated.
    /// </remarks>
    let addLanes first second target = BlockApplication.zipLanes Addition first second target
