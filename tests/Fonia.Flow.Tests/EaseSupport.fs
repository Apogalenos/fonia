module Fonia.Flow.Tests.EaseSupport

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Flow
open Fonia.Vectors

let private storedVectors = Path.Combine(AppContext.BaseDirectory, "vectors")

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// A stored vector of doubles.
/// </summary>
/// <param name="name">The vector's name, such as eases/inputs.</param>
/// <returns>The values.</returns>
let stored name =
    match Vector.load storedVectors name with
    | Ok values -> values
    | Error error -> failwith $"the vector {name} cannot be loaded: %A{error}"

/// <summary>
/// The bit patterns of float32 numbers, so that a comparison is bit for bit and tells zeros of different signs apart.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

let smoothEases =
    [ "linear", Ease.linear, 0.0
      "smooth", Ease.smooth, 4.0
      "quadratic-in", Ease.quadraticIn, 1.0
      "quadratic-out", Ease.quadraticOut, 4.0
      "quadratic-both", Ease.quadraticInOut, 2.0
      "cubic-in", Ease.cubicIn, 2.0
      "cubic-out", Ease.cubicOut, 6.0
      "cubic-both", Ease.cubicInOut, 3.0
      "quintic-in", Ease.quinticIn, 4.0
      "quintic-out", Ease.quinticOut, 10.0
      "quintic-both", Ease.quinticInOut, 5.0
      "exponential-in", Ease.exponentialIn, 16.0
      "exponential-out", Ease.exponentialOut, 20.0
      "exponential-both", Ease.exponentialInOut, 16.0
      "sinusoidal-in", Ease.sinusoidalIn, 8.0
      "sinusoidal-out", Ease.sinusoidalOut, 4.0
      "sinusoidal-both", Ease.sinusoidalInOut, 10.0 ]

let stepCounts = [ 1; 2; 3; 4; 7; 16; 100; 1000 ]

/// <summary>
/// The ease of a count of steps that is known to be valid.
/// </summary>
/// <param name="count">The count.</param>
/// <returns>The ease.</returns>
let stepsOf count =
    match Ease.steps count with
    | Ok ease -> ease
    | Error error -> failwith $"%A{error}"

let allEases =
    (smoothEases |> List.map (fun (name, ease, _) -> name, ease))
    @ (stepCounts |> List.map (fun count -> $"steps-{count}", stepsOf count))

let inputs = stored "eases/inputs" |> Array.map float32

/// <summary>
/// The stored input of a hash: bit patterns of float32 numbers.
/// </summary>
/// <param name="name">The name beside the hash, without the extension.</param>
/// <returns>The patterns.</returns>
let storedInput name =
    let bytes = File.ReadAllBytes(Path.Combine(storedVectors, "hashes", name + ".input"))
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToUInt32(bytes, 4 * index))

/// <summary>
/// The stored hash beside an input.
/// </summary>
/// <param name="name">The name beside the hash, without the extension.</param>
/// <returns>The hash, 64 lower-case hexadecimal digits.</returns>
let storedHash name =
    File.ReadAllText(Path.Combine(storedVectors, "hashes", name + ".sha256")).Trim()

/// <summary>
/// The SHA-256 of the bit patterns of float32 numbers, four little-endian bytes each.
/// </summary>
/// <param name="values">The numbers.</param>
/// <returns>The hash, 64 lower-case hexadecimal digits.</returns>
let hashOf values =
    let bytes = values |> Array.collect (BitConverter.SingleToUInt32Bits >> BitConverter.GetBytes)
    Convert.ToHexStringLower(SHA256.HashData(ReadOnlySpan<byte> bytes))
