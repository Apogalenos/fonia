module Fonia.Primitives.Tests.EnvelopeHashTests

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
/// One operation of a stored envelope case: a straight or exponential segment from a value, or from the running value at its start.
/// </summary>
type private Operation =
    | Linear of startSample: int64 * startValue: float * endSample: int64 * endValue: float
    | Exponential of startSample: int64 * startValue: float * endSample: int64 * octaves: float
    | LinearFrom of startSample: int64 * endSample: int64 * endValue: float
    | ExponentialFrom of startSample: int64 * endSample: int64 * octaves: float

/// <summary>
/// Decodes one operation of a stored envelope case from its seven words.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <param name="index">The index of the first word of the operation.</param>
/// <returns>The operation.</returns>
let private decodeOperation words index =
    let kind = Array.item index words
    let startSample = int64 (Array.item (index + 1) words)
    let endSample = int64 (Array.item (index + 2) words)
    let a = doubleOfWords (Array.item (index + 3) words) (Array.item (index + 4) words)
    let b = doubleOfWords (Array.item (index + 5) words) (Array.item (index + 6) words)

    match kind with
    | 0u -> Linear(startSample, a, endSample, b)
    | 1u -> Exponential(startSample, a, endSample, b)
    | 2u -> LinearFrom(startSample, endSample, b)
    | 3u -> ExponentialFrom(startSample, endSample, b)
    | tag -> failwith $"a stored envelope has an unknown operation kind {tag}"

/// <summary>
/// The clock, the length and the operations of a stored envelope case.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <returns>The clock as a sample count, the length of the block and the operations in order.</returns>
let private decodeCase words =
    let clock = int64 (Array.item 0 words) * 1L<sample>
    let length = int (Array.item 1 words)
    let count = int (Array.item 2 words)
    let operations = List.init count (fun index -> decodeOperation words (3 + 7 * index))
    clock, length, operations

/// <summary>
/// Applies one operation to a running envelope.
/// </summary>
/// <param name="running">The envelope so far.</param>
/// <param name="operation">The operation to apply.</param>
/// <returns>The envelope after the operation, or the first fault.</returns>
let private applyOperation running operation =
    match operation with
    | Linear(startSample, startValue, endSample, endValue) -> Envelope.linear startSample startValue endSample endValue
    | Exponential(startSample, startValue, endSample, octaves) -> Envelope.exponential startSample startValue endSample octaves
    | LinearFrom(startSample, endSample, endValue) -> Envelope.linearFrom running startSample endSample endValue
    | ExponentialFrom(startSample, endSample, octaves) -> Envelope.exponentialFrom running startSample endSample octaves

/// <summary>
/// Builds the envelope of a stored case by folding its operations in order from silence.
/// </summary>
/// <param name="operations">The operations of the case.</param>
/// <returns>The envelope.</returns>
let private buildEnvelope operations =
    operations
    |> List.fold (fun state operation -> state |> Result.bind (fun running -> applyOperation running operation)) (Ok Envelope.silence)
    |> function
        | Ok envelope -> envelope
        | Error error -> failwith $"a stored envelope is refused: %A{error}"

/// <summary>
/// A block of an envelope filled one sample at a time.
/// </summary>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockByNumbers envelope clock length =
    let target = Array.create length -99.0f
    Envelope.fillNumbers envelope clock (Span<float32> target)
    target

/// <summary>
/// A block of an envelope filled four samples at a time.
/// </summary>
/// <param name="envelope">The envelope.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockByLanes envelope clock length =
    let target = Array.create length -99.0f
    Envelope.fillLanes envelope clock (Span<float32> target)
    target

let private names = [ "envelope-chain"; "envelope-decay" ]

/// <summary>
/// For each stored envelope case, both the scalar form and the form of four lanes write the block whose bit patterns
/// give the stored hash.
/// </summary>
[<Fact>]
let ``the envelope gives its stored hashes by both forms`` () =
    for name in names do
        let words = storedInput name
        let clock, length, operations = decodeCase words
        let envelope = buildEnvelope operations
        let expected = storedHash name
        StoredHash.expectHash expected (blockByNumbers envelope clock length)
        StoredHash.expectHash expected (blockByLanes envelope clock length)

/// <summary>
/// The two stored envelope hashes differ from each other.
/// </summary>
[<Fact>]
let ``the two stored envelope hashes differ`` () =
    let hashes = names |> List.map storedHash
    same 2 (hashes |> List.distinct |> List.length)
