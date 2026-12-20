module Fonia.Primitives.Tests.SineOscillatorHashTests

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
/// A ramp of frequency that must be valid.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The frequency at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The frequency at the end.</param>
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
/// The pitch, the start phase, the clock and the length of a stored oscillator case.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <returns>The pitch, the start phase, the clock as a sample count and the length of the block.</returns>
let private decodeCase words =
    let rate = rateOf (int (Array.item 1 words))
    let phase = Phase.ofSteps (Array.item 2 words)
    let clock = int64 (Array.item 3 words) * 1L<sample>
    let length = int (Array.item 4 words)

    match Array.item 0 words with
    | 0u -> Pitch.held rate (doubleOfWords (Array.item 5 words) (Array.item 6 words) * 1.0<hertz>), phase, clock, length
    | 1u ->
        let ramp =
            rampOf
                (int64 (Array.item 5 words))
                (doubleOfWords (Array.item 6 words) (Array.item 7 words))
                (int64 (Array.item 8 words))
                (doubleOfWords (Array.item 9 words) (Array.item 10 words))

        Pitch.gliding rate ramp, phase, clock, length
    | tag -> failwith $"a stored hash has an unknown tag {tag}"

/// <summary>
/// A block of the oscillator filled one sample at a time.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="phase">The phase of the first sample.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockByNumbers pitch phase clock length =
    let target = Array.create length -99.0f
    SineOscillator.fillNumbers pitch phase clock (Span<float32> target) |> ignore
    target

/// <summary>
/// A block of the oscillator filled four samples at a time.
/// </summary>
/// <param name="pitch">How the pitch moves.</param>
/// <param name="phase">The phase of the first sample.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockByLanes pitch phase clock length =
    let target = Array.create length -99.0f
    SineOscillator.fillLanes pitch phase clock (Span<float32> target) |> ignore
    target

let private names =
    [ "sine-oscillator-held-a"
      "sine-oscillator-held-b"
      "sine-oscillator-gliding-a"
      "sine-oscillator-gliding-b" ]

/// <summary>
/// For each stored sine oscillator case, both the scalar form and the form of four lanes write the block whose bit
/// patterns give the stored hash.
/// </summary>
[<Fact>]
let ``the sine oscillator gives its stored hashes by both forms`` () =
    for name in names do
        let pitch, phase, clock, length = decodeCase (storedInput name)
        let expected = storedHash name
        StoredHash.expectHash expected (blockByNumbers pitch phase clock length)
        StoredHash.expectHash expected (blockByLanes pitch phase clock length)

/// <summary>
/// The four stored sine oscillator hashes differ from each other.
/// </summary>
[<Fact>]
let ``the four stored sine oscillator hashes differ from each other`` () =
    let hashes = names |> List.map storedHash
    same 4 (hashes |> List.distinct |> List.length)
