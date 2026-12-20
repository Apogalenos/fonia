module Fonia.Primitives.Tests.StoredVectors

open System
open System.IO
open Fonia.Vectors

let private storedVectors = Path.Combine(AppContext.BaseDirectory, "vectors")

/// <summary>
/// The rows of a stored two-dimensional vector.
/// </summary>
/// <param name="columns">The number of columns the vector has.</param>
/// <param name="name">The vector's name, such as oscillators/sine-fixed-48000-a.</param>
/// <returns>The rows, in the order stored, each an array of the columns.</returns>
let rows columns name =
    match Vector.load storedVectors name with
    | Ok values -> values |> Array.chunkBySize columns
    | Error error -> failwith $"the vector {name} cannot be loaded: %A{error}"

/// <summary>
/// The spacing of float32 numbers at the magnitude of a reference value.
/// </summary>
/// <param name="reference">The value, not zero.</param>
/// <returns>One unit in the last place of a float32 at that magnitude.</returns>
let unitInTheLastPlace reference =
    let exponent = int ((BitConverter.DoubleToInt64Bits(abs reference) >>> 52) &&& 0x7FFL) - 1023
    Math.Pow(2.0, float (max exponent -126 - 23))

/// <summary>
/// The error of a float32 result against a reference, in units in the last place of the reference.
/// </summary>
/// <param name="reference">The true value, in double.</param>
/// <param name="actual">The result, in double.</param>
/// <returns>Zero for an exact result; the distance over one unit in the last place otherwise.</returns>
let unitsOfError reference actual =
    match actual - reference, reference with
    | 0.0, _ -> 0.0
    | _, 0.0 -> Double.PositiveInfinity
    | difference, _ -> abs difference / unitInTheLastPlace reference
