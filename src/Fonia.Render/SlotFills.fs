namespace Fonia.Render

open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// A block filled with one value: the body of a constant step.
/// </summary>
/// <remarks>
/// An immutable struct that holds the value, applied to a block by `BlockApplication.fillLanes`, so that the one write of a
/// block stays in the block application.
/// </remarks>
[<Struct>]
type ConstantFill =
    {
        /// The value of every sample.
        Value: float32
    }

    interface IIndexBody with
        /// <summary>The value, whatever the index.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The value.</returns>
        member body.Number _ = body.Value
        /// <summary>The value in four lanes.</summary>
        /// <param name="first">The index of the first lane.</param>
        /// <returns>Four copies of the value.</returns>
        member body.Lanes _ = Vector128.Create body.Value

/// <summary>
/// A block copied unchanged: the body that moves a slot of the workspace into the output.
/// </summary>
/// <remarks>
/// The identity is applied by `BlockApplication.mapLanes`, so the copy is a fill through the block application like every other
/// write. A number goes through unchanged, whatever its pattern, a not-a-number's payload and the sign of a zero included.
/// </remarks>
[<Struct>]
type CopyFill =
    | CopyFill

    interface IMapBody with
        /// <summary>The sample as it is.</summary>
        /// <param name="value">The sample.</param>
        /// <returns>The sample.</returns>
        member _.Number value = value
        /// <summary>Four samples as they are.</summary>
        /// <param name="values">The four samples.</param>
        /// <returns>The four samples.</returns>
        member _.Lanes values = values
