module Fonia.Place.Tests.PlaceSupport

open System
open System.IO
open Xunit
open Fonia.Vectors

/// <summary>
/// The rows of a stored table of the panning set.
/// </summary>
/// <param name="name">The vector's name, such as panning/pan-laws.</param>
/// <param name="columns">The number of columns of a row.</param>
/// <returns>The rows in the order stored.</returns>
let table name columns =
    match Vector.load (Path.Combine(AppContext.BaseDirectory, "vectors")) name with
    | Ok values -> Array.chunkBySize columns values
    | Error error -> failwith $"the vector {name} cannot be loaded: %A{error}"

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Fails the test when a gain is not within a bound of its reference.
/// </summary>
/// <param name="what">What was compared, for the message.</param>
/// <param name="bound">The largest difference allowed.</param>
/// <param name="reference">The reference value in double.</param>
/// <param name="actual">The float32 the code produced.</param>
let within what bound reference actual =
    let difference = abs (float (actual + 0.0f) - reference)

    if not (difference <= bound) then
        Assert.Fail $"{what}: {actual} differs from {reference} by {difference}, above the bound {bound}"

/// <summary>
/// The bit pattern of a float32, so that a comparison tells zeros apart and is exact.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>Its bit pattern.</returns>
let patternOf value = BitConverter.SingleToUInt32Bits value

/// <summary>
/// The stored hash of a place function.
/// </summary>
/// <param name="name">The name of the file without its extension.</param>
/// <returns>The 64 hexadecimal digits.</returns>
let storedHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".sha256")).Trim()

/// <summary>
/// The stored inputs of a place function's hash, as float32 numbers.
/// </summary>
/// <param name="name">The name of the file without its extension.</param>
/// <returns>The inputs, from their little-endian bit patterns.</returns>
let storedInputs name =
    File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".input"))
    |> Array.chunkBySize 4
    |> Array.map (fun bytes -> BitConverter.ToSingle(bytes, 0))

let roundoff = Math.Pow(2.0, -23.0)

/// <summary>
/// A number written in a stored text file of a place function.
/// </summary>
/// <param name="text">The digits, with a point and no grouping.</param>
/// <returns>The nearest double.</returns>
let storedNumber text =
    Double.Parse(string text, Globalization.CultureInfo.InvariantCulture)
