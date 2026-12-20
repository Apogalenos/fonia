module Fonia.Primitives.Tests.ProductHashTests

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
/// A ramp that must be valid.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The ramp.</returns>
let private rampOf startSample startValue endSample endValue =
    match Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue with
    | Ok ramp -> ramp
    | Error error -> failwith $"a ramp of a stored hash is refused: %A{error}"

/// <summary>
/// The double whose bit pattern is two uint32 words, the low half first.
/// </summary>
/// <param name="low">The low 32 bits.</param>
/// <param name="high">The high 32 bits.</param>
/// <returns>The double.</returns>
let private doubleOfWords low high =
    let low, high = low &&& 0xFFFFFFFFu, high &&& 0xFFFFFFFFu
    BitConverter.Int64BitsToDouble((int64 high <<< 32) ||| int64 low)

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
/// The ring-modulated block written by the scalar form and by the four-lane form.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <param name="length">The number of samples in the block.</param>
/// <returns>The block of the scalar form and the block of the four-lane form.</returns>
let private ringBlocks words length =
    let carrier = blockOf words 2 length
    let modulator = blockOf words (2 + length) length
    let byNumbers = Array.create length -99.0f
    let byLanes = Array.create length -99.0f
    Product.multiplyNumbers (ReadOnlySpan<float32> carrier) (ReadOnlySpan<float32> modulator) (Span<float32> byNumbers)
    Product.multiplyLanes (ReadOnlySpan<float32> carrier) (ReadOnlySpan<float32> modulator) (Span<float32> byLanes)
    byNumbers, byLanes

/// <summary>
/// The gained block written by the scalar form and by the four-lane form.
/// </summary>
/// <param name="factor">The gain factor.</param>
/// <param name="source">The source block.</param>
/// <returns>The block of the scalar form and the block of the four-lane form.</returns>
let private gainBlocks factor source =
    let length = Array.length source
    let byNumbers = Array.create length -99.0f
    let byLanes = Array.create length -99.0f
    Product.gainNumbers factor (ReadOnlySpan<float32> source) (Span<float32> byNumbers)
    Product.gainLanes factor (ReadOnlySpan<float32> source) (Span<float32> byLanes)
    byNumbers, byLanes

/// <summary>
/// The ramped-gained block written by the scalar form and by the four-lane form, each with a fresh scratch.
/// </summary>
/// <param name="ramp">The ramp of the gain.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="source">The source block.</param>
/// <returns>The block of the scalar form and the block of the four-lane form.</returns>
let private rampedBlocks ramp clock source =
    let length = Array.length source
    let byNumbers = Array.create length -99.0f
    let byLanes = Array.create length -99.0f
    Product.rampedGainNumbers ramp clock (Span<float32>(Array.zeroCreate<float32> length)) (ReadOnlySpan<float32> source) (Span<float32> byNumbers)
    Product.rampedGainLanes ramp clock (Span<float32>(Array.zeroCreate<float32> length)) (ReadOnlySpan<float32> source) (Span<float32> byLanes)
    byNumbers, byLanes

/// <summary>
/// The amplitude-modulated block written by the scalar form and by the four-lane form.
/// </summary>
/// <param name="depth">The depth of the modulation.</param>
/// <param name="words">The stored input words.</param>
/// <param name="length">The number of samples in the block.</param>
/// <returns>The block of the scalar form and the block of the four-lane form.</returns>
let private modulationBlocks depth words length =
    let carrier = blockOf words 3 length
    let modulator = blockOf words (3 + length) length
    let byNumbers = Array.create length -99.0f
    let byLanes = Array.create length -99.0f
    Product.amplitudeModulateNumbers depth (ReadOnlySpan<float32> carrier) (ReadOnlySpan<float32> modulator) (Span<float32> byNumbers)
    Product.amplitudeModulateLanes depth (ReadOnlySpan<float32> carrier) (ReadOnlySpan<float32> modulator) (Span<float32> byLanes)
    byNumbers, byLanes

let private names = [ "product-ring"; "product-gain"; "product-ramped-gain"; "product-modulation" ]

/// <summary>
/// For each stored product case, both the scalar form and the form of four lanes write the block whose bit patterns give
/// the stored hash.
/// </summary>
[<Fact>]
let ``the product kernels give their stored hashes by both forms`` () =
    for name in names do
        let words = storedInput name
        let expected = storedHash name
        let length = int words[1]

        let byNumbers, byLanes =
            match words[0] with
            | 0u -> ringBlocks words length
            | 1u -> gainBlocks (BitConverter.UInt32BitsToSingle words[2]) (blockOf words 3 length)
            | 2u ->
                let ramp =
                    rampOf
                        (int64 words[3])
                        (doubleOfWords words[4] words[5])
                        (int64 words[6])
                        (doubleOfWords words[7] words[8])

                rampedBlocks ramp (int64 words[2] * 1L<sample>) (blockOf words 9 length)
            | 3u -> modulationBlocks (BitConverter.UInt32BitsToSingle words[2]) words length
            | tag -> failwith $"a stored hash has an unknown tag {tag}"

        StoredHash.expectHash expected byNumbers
        StoredHash.expectHash expected byLanes

/// <summary>
/// The four stored product hashes differ from each other.
/// </summary>
[<Fact>]
let ``the four stored product hashes differ from each other`` () =
    let hashes = names |> List.map storedHash
    same 4 (hashes |> List.distinct |> List.length)
