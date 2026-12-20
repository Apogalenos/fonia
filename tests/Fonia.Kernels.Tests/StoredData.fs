module Fonia.Kernels.Tests.StoredData

open System
open System.IO
open System.Security.Cryptography
open Fonia.Vectors

let private storedVectors = Path.Combine(AppContext.BaseDirectory, "vectors")

/// <summary>
/// The rows of a stored function table: the input and the reference value, as the generator stored them in double.
/// </summary>
/// <param name="name">The vector's name, such as numerics/sin-quarter-pi.</param>
/// <returns>The rows, in the order stored.</returns>
let table name =
    match Vector.load storedVectors name with
    | Ok values -> values |> Array.chunkBySize 2 |> Array.map (fun row -> row[0], row[1])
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

/// <summary>
/// The largest error of a kernel against the rows of a stored table, and the input where it occurs.
/// </summary>
/// <param name="rows">The rows: input and stored value.</param>
/// <param name="slope">The derivative of the function, to correct the stored value for the rounding of the input to float32.</param>
/// <param name="kernel">The kernel under test, on a float32 input.</param>
/// <returns>The largest units of error, and the input of that row; a result that is not a number counts as infinitely wrong.</returns>
/// <remarks>
/// The kernel takes a float32 and the table's input is a double, so the reference is the stored value moved to the
/// float32 input by the slope; the term neglected is below 1e-15.
/// </remarks>
let largestError rows slope kernel =
    rows
    |> Array.map (fun (input, stored) ->
        let rounded = float32 input
        let reference = stored + slope input * (float rounded - input)
        let result = kernel rounded

        match Single.IsNaN result with
        | true -> Double.PositiveInfinity, input
        | false -> unitsOfError reference (float result), input)
    |> Array.maxBy fst

/// <summary>
/// A stored input of a hash: the bit patterns of a block of numbers, four little-endian bytes each.
/// </summary>
/// <param name="name">The name beside the hash, without the extension.</param>
/// <returns>The patterns.</returns>
let storedInput name =
    let bytes = File.ReadAllBytes(Path.Combine(storedVectors, "hashes", name + ".input"))
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToUInt32(bytes, 4 * index))

/// <summary>
/// The stored hash of a kernel's output over its stored input.
/// </summary>
/// <param name="name">The name beside the input, without the extension.</param>
/// <returns>The hash, 64 lower-case hexadecimal digits.</returns>
let storedHash name =
    File.ReadAllText(Path.Combine(storedVectors, "hashes", name + ".sha256")).Trim()
