module Fonia.Primitives.Tests.NoiseHashTests

open System
open System.IO
open Xunit
open Fonia.Kernels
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
/// A 64-bit word whose halves are two uint32 words, the low half first.
/// </summary>
/// <param name="low">The low 32 bits.</param>
/// <param name="high">The high 32 bits.</param>
/// <returns>The word.</returns>
let private wordOfHalves low high =
    (uint64 high <<< 32) ||| uint64 low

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
/// The key, the start index and the length of a stored noise case.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <returns>The key, the absolute index of the first sample and the length of the block.</returns>
let private decodeCase words =
    let first = wordOfHalves (Array.item 0 words) (Array.item 1 words)
    let second = wordOfHalves (Array.item 2 words) (Array.item 3 words)
    let start = wordOfHalves (Array.item 4 words) (Array.item 5 words)
    let length = int (Array.item 6 words)
    NoiseKey.ofSeed first second, start, length

/// <summary>
/// A block of noise filled one sample at a time.
/// </summary>
/// <param name="key">The key of the stream.</param>
/// <param name="start">The absolute index of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockByNumbers key start length =
    let target = Array.create length -99.0f
    Noise.fillNumbers key (start * 1UL<sample>) (Span<float32> target) |> ignore
    target

/// <summary>
/// A block of noise filled four samples at a time.
/// </summary>
/// <param name="key">The key of the stream.</param>
/// <param name="start">The absolute index of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockByLanes key start length =
    let target = Array.create length -99.0f
    Noise.fillLanes key (start * 1UL<sample>) (Span<float32> target) |> ignore
    target

/// <summary>
/// A block of noise filled one sample at a time in three pieces cut at 1 and at 1000.
/// </summary>
/// <param name="key">The key of the stream.</param>
/// <param name="start">The absolute index of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private piecesByNumbers key start length =
    let target = Array.create length -99.0f
    Noise.fillNumbers key (start * 1UL<sample>) (Span<float32>(target, 0, 1)) |> ignore
    Noise.fillNumbers key ((start + 1UL) * 1UL<sample>) (Span<float32>(target, 1, 999)) |> ignore
    Noise.fillNumbers key ((start + 1000UL) * 1UL<sample>) (Span<float32>(target, 1000, length - 1000)) |> ignore
    target

/// <summary>
/// A block of noise filled four samples at a time in three pieces cut at 1 and at 1000.
/// </summary>
/// <param name="key">The key of the stream.</param>
/// <param name="start">The absolute index of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private piecesByLanes key start length =
    let target = Array.create length -99.0f
    Noise.fillLanes key (start * 1UL<sample>) (Span<float32>(target, 0, 1)) |> ignore
    Noise.fillLanes key ((start + 1UL) * 1UL<sample>) (Span<float32>(target, 1, 999)) |> ignore
    Noise.fillLanes key ((start + 1000UL) * 1UL<sample>) (Span<float32>(target, 1000, length - 1000)) |> ignore
    target

let private names =
    [ "noise-a"
      "noise-b"
      "noise-c"
      "noise-d" ]

/// <summary>
/// For each stored noise case, both the form of one sample at a time and the form of four lanes write the block whose
/// bit patterns give the stored hash.
/// </summary>
[<Fact>]
let ``the noise kernel gives its stored hashes by both forms`` () =
    for name in names do
        let key, start, length = decodeCase (storedInput name)
        let expected = storedHash name
        StoredHash.expectHash expected (blockByNumbers key start length)
        StoredHash.expectHash expected (blockByLanes key start length)

/// <summary>
/// The four stored noise hashes differ from each other.
/// </summary>
[<Fact>]
let ``the four stored noise hashes differ from each other`` () =
    let hashes = names |> List.map storedHash
    same 4 (hashes |> List.distinct |> List.length)

/// <summary>
/// The stored hash of case b equals the hash of its block filled in three pieces at cuts 1 and 1000, by both forms.
/// </summary>
[<Fact>]
let ``the noise kernel fills one block equally in three pieces and whole`` () =
    let key, start, length = decodeCase (storedInput "noise-b")
    let expected = storedHash "noise-b"
    StoredHash.expectHash expected (piecesByNumbers key start length)
    StoredHash.expectHash expected (piecesByLanes key start length)
