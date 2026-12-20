module Fonia.Primitives.Tests.SumHashTests

open System
open System.IO
open Xunit
open Fonia.Primitives
open Fonia.Vectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by the stored file.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The stored input words of one hash case, each as a uint32 read little-endian.
/// </summary>
/// <param name="name">The name beside the hash, without the extension.</param>
/// <returns>The words.</returns>
let private storedInput name =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".input"))
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToUInt32(bytes, 4 * index))

/// <summary>
/// The stored hash of one hash case.
/// </summary>
/// <param name="name">The name beside the input, without the extension.</param>
/// <returns>The hash, trimmed of its line ending.</returns>
let private storedHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".sha256")).Trim()

/// <summary>
/// A block of float32 numbers decoded from uint32 bit patterns in the input words.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <param name="start">The index of the first pattern of the block.</param>
/// <param name="length">The number of samples in the block.</param>
/// <returns>The decoded block.</returns>
let private blockOf words start length =
    Array.init length (fun index -> BitConverter.UInt32BitsToSingle (Array.item (start + index) words))

/// <summary>
/// The summed block written by the scalar form and by the four-lane form.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <param name="length">The number of samples in the block.</param>
/// <returns>The block of the scalar form and the block of the four-lane form.</returns>
let private sumBlocks words length =
    let first = blockOf words 2 length
    let second = blockOf words (2 + length) length
    let byNumbers = Array.create length -99.0f
    let byLanes = Array.create length -99.0f
    Sum.addNumbers (ReadOnlySpan<float32> first) (ReadOnlySpan<float32> second) (Span<float32> byNumbers)
    Sum.addLanes (ReadOnlySpan<float32> first) (ReadOnlySpan<float32> second) (Span<float32> byLanes)
    byNumbers, byLanes

/// <summary>
/// The stored sum case gives its stored hash in both forms and the two forms agree bit for bit.
/// </summary>
[<Fact>]
let ``the sum kernel gives its stored hash by both forms`` () =
    let words = storedInput "product-sum"
    let expected = storedHash "product-sum"
    let length = int words[1]
    same 4u words[0]
    let byNumbers, byLanes = sumBlocks words length
    StoredHash.expectHash expected byNumbers
    StoredHash.expectHash expected byLanes
    same (Array.map BitConverter.SingleToUInt32Bits byNumbers) (Array.map BitConverter.SingleToUInt32Bits byLanes)
