module Fonia.Primitives.Tests.EffectSupport

open System
open System.IO
open Xunit

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand or by a stored file.</param>
/// <param name="actual">The value the code produced.</param>
let same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The patterns of a block, every not-a-number counted as one pattern, so that a comparison is bit for bit and tells zeros
/// of different signs apart but does not ask for a payload that nothing promises.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let patternsOf block =
    block |> Array.map (fun value -> BitConverter.SingleToUInt32Bits(if Single.IsNaN value then Single.NaN else value))

/// <summary>
/// The stored input of a hash case, as float32 numbers.
/// </summary>
/// <param name="name">The name beside the hash, without the extension.</param>
/// <returns>The numbers, decoded from little-endian bit patterns.</returns>
let storedInput name =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".input"))
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToSingle(bytes, 4 * index))

/// <summary>
/// The stored hash of a hash case.
/// </summary>
/// <param name="name">The name beside the input, without the extension.</param>
/// <returns>The hash, trimmed of its line ending.</returns>
let storedHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".sha256")).Trim()

/// <summary>
/// A float32 number as a double, through its bits so that nothing before the call has to name its type.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The same number in double.</returns>
let widened value =
    float (BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits value))

/// <summary>
/// Fails the test when the largest error of a block against a reference, in units in the last place, is above a limit.
/// </summary>
/// <param name="description">What is measured, for the message.</param>
/// <param name="limit">The limit in units in the last place.</param>
/// <param name="inputs">The inputs, for the message.</param>
/// <param name="references">The reference values in double.</param>
/// <param name="results">The results of the code.</param>
let notAbove description limit inputs references results =
    let units =
        Array.init (Array.length results) (fun index ->
            StoredVectors.unitsOfError (Array.item index references) (widened (Array.item index results)), widened (Array.item index inputs))

    let worst, where = Array.maxBy fst units

    if not (worst <= limit) then
        Assert.Fail $"{description}: {worst} units in the last place at {where}, above {limit}"
