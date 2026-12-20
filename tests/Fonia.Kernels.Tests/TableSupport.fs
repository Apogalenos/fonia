module Fonia.Kernels.Tests.TableSupport

open System
open System.IO
open FsCheck.FSharp
open Xunit
open Fonia.Vectors

let private storedRoot = Path.Combine(AppContext.BaseDirectory, "vectors")

let roundoff = Math.Pow(2.0, -53.0)

let sweepBound = 128.0 * roundoff

let identityBound = 8192.0 * roundoff

let squaresBound = 512.0 * roundoff

let subnormalSlack = 256.0 * BitConverter.Int64BitsToDouble 1L

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Fails the test when a number is further from the expected one than a tolerance.
/// </summary>
/// <param name="what">What is compared, for the message.</param>
/// <param name="tolerance">The greatest difference allowed.</param>
/// <param name="expected">The stored or stated number.</param>
/// <param name="actual">The number the code produced.</param>
let near what tolerance expected actual =
    if not (Double.Abs(expected - actual) <= tolerance) then
        Assert.Fail $"{what}: expected {expected} within {tolerance} but got {actual}"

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
/// The rows of a stored table.
/// </summary>
/// <param name="name">The vector's name without its extension.</param>
/// <param name="width">The number of columns.</param>
/// <returns>The rows, each of the width.</returns>
let rowsOf name width = stored name |> Array.chunkBySize width

/// <summary>
/// A generator of arguments from 0 to 30 that, one time in four, is one of the stored arguments, so the edges (zero,
/// the zeros of the order 0, the double just below 30) are always among the cases.
/// </summary>
/// <param name="stored">The stored arguments.</param>
/// <returns>The generator.</returns>
let argumentsWith stored =
    Gen.frequency
        [ 1, Gen.elements (List.ofArray stored)
          3, Gen.map (fun steps -> float steps / 1.0e6) (Gen.choose (0, 30000000)) ]
    |> Arb.fromGen
