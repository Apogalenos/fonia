module Fonia.Primitives.Tests.AdditiveBankHashTests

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
/// The rate of a number of hertz.
/// </summary>
/// <param name="hertz">The hertz, positive.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error error -> failwith $"a rate of a stored hash is refused: %A{error}"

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
/// One partial of a stored additive bank case, decoded from its sixteen input words.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <param name="at">The index of the first of the sixteen words.</param>
/// <returns>The partial.</returns>
let private partialOf words at =
    let item offset = Array.item (at + offset) words
    let frequency =
        match item 0 with
        | 0u -> Steady(doubleOfWords (item 2) (item 3) * 1.0<hertz>)
        | 1u ->
            Sweeping(
                rampOf
                    (int64 (item 1))
                    (doubleOfWords (item 2) (item 3))
                    (int64 (item 4))
                    (doubleOfWords (item 5) (item 6))
            )
        | kind -> failwith $"a stored hash has an unknown frequency kind {kind}"

    let level =
        match item 7 with
        | 0u -> Constant(BitConverter.UInt32BitsToSingle (item 8))
        | 1u ->
            Moving(
                rampOf
                    (int64 (item 9))
                    (doubleOfWords (item 10) (item 11))
                    (int64 (item 12))
                    (doubleOfWords (item 13) (item 14))
            )
        | kind -> failwith $"a stored hash has an unknown level kind {kind}"

    { Frequency = frequency
      Level = level
      StartPhase = Phase.ofSteps (item 15) }

/// <summary>
/// The bank, the clock and the length of a stored additive bank case.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <returns>The bank, the clock of the first sample and the length of the block.</returns>
let private decodeCase words =
    let rate = rateOf (int (Array.item 0 words))
    let clock = int64 (Array.item 1 words) * 1L<sample>
    let length = int (Array.item 2 words)
    let count = int (Array.item 3 words)
    let partials = List.init count (fun index -> partialOf words (4 + 16 * index))
    { Rate = rate; Partials = partials }, clock, length

/// <summary>
/// The block of a stored additive bank case written one sample at a time, with three fresh arrays.
/// </summary>
/// <param name="bank">The bank.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockByNumbers bank clock length =
    let sines = Array.zeroCreate<float32> length
    let levels = Array.zeroCreate<float32> length
    let target = Array.create length -99.0f
    AdditiveBank.fillNumbers bank [] clock (Span<float32>(sines)) (Span<float32>(levels)) (Span<float32>(target)) |> ignore
    target

/// <summary>
/// The block of a stored additive bank case written four samples at a time, with three fresh arrays.
/// </summary>
/// <param name="bank">The bank.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockByLanes bank clock length =
    let sines = Array.zeroCreate<float32> length
    let levels = Array.zeroCreate<float32> length
    let target = Array.create length -99.0f
    AdditiveBank.fillLanes bank [] clock (Span<float32>(sines)) (Span<float32>(levels)) (Span<float32>(target)) |> ignore
    target

let private names = [ "additive-bank-steady"; "additive-bank-moving" ]

/// <summary>
/// For each stored additive bank case, both the scalar form and the four-lane form write the block whose bit
/// patterns give the stored hash.
/// </summary>
[<Fact>]
let ``the additive bank gives its stored hashes by both forms`` () =
    for name in names do
        let bank, clock, length = decodeCase (storedInput name)
        let expected = storedHash name
        StoredHash.expectHash expected (blockByNumbers bank clock length)
        StoredHash.expectHash expected (blockByLanes bank clock length)

/// <summary>
/// The two stored additive bank hashes differ from each other.
/// </summary>
[<Fact>]
let ``the two stored additive bank hashes differ from each other`` () =
    let hashes = names |> List.map storedHash
    same 2 (hashes |> List.distinct |> List.length)
