module Fonia.Primitives.Tests.ShapeHashTests

open System
open System.IO
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.ShapeSupport
open Fonia.Vectors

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
/// The pitch, the start phase, the clock, the length and the words that follow the pitch's own, of a stored case.
/// </summary>
/// <param name="words">The stored input words.</param>
/// <returns>The pitch, the start phase, the clock, the length of the block and the extra words.</returns>
let private decodeCase words =
    let rate = rateOf (int (Array.item 1 words))
    let phase = Phase.ofSteps (Array.item 2 words)
    let clock = int64 (Array.item 3 words)
    let length = int (Array.item 4 words)

    match Array.item 0 words with
    | 0u -> Pitch.held rate (doubleOfWords (Array.item 5 words) (Array.item 6 words) * 1.0<hertz>), phase, clock, length, Array.skip 7 words
    | 1u ->
        let ramp =
            rampOf
                (int64 (Array.item 5 words))
                (doubleOfWords (Array.item 6 words) (Array.item 7 words))
                (int64 (Array.item 8 words))
                (doubleOfWords (Array.item 9 words) (Array.item 10 words))

        Pitch.gliding rate ramp, phase, clock, length, Array.skip 11 words
    | tag -> failwith $"a stored hash has an unknown tag {tag}"

let private sawNames = [ "saw-held-a"; "saw-held-b"; "saw-gliding-a"; "saw-backward" ]

let private pulseNames = [ "pulse-held-a"; "pulse-held-b"; "pulse-gliding-a"; "pulse-narrow" ]

let private triangleNames = [ "triangle-held-a"; "triangle-held-b"; "triangle-gliding-a"; "triangle-backward"; "triangle-overlap" ]

/// <summary>
/// For each stored saw case, both forms write the block whose bit patterns give the stored hash.
/// </summary>
[<Fact>]
let ``the saw gives its stored hashes by both forms`` () =
    for name in sawNames do
        let pitch, phase, clock, length, extra = decodeCase (storedInput name)
        same 0 extra.Length

        for form in [ ByNumbers; ByLanes ] do
            StoredHash.expectHash (storedHash name) (fst (blockOf BandLimitedSaw form pitch phase clock length))

/// <summary>
/// For each stored pulse case, both forms write the block whose bit patterns give the stored hash, the duty being the
/// last stored word.
/// </summary>
[<Fact>]
let ``the pulse gives its stored hashes by both forms`` () =
    for name in pulseNames do
        let pitch, phase, clock, length, extra = decodeCase (storedInput name)
        same 1 extra.Length

        let duty =
            match Duty.ofThreshold (Array.item 0 extra) with
            | Ok duty -> duty
            | Error error -> failwith $"the stored duty of {name} is refused: %A{error}"

        for form in [ ByNumbers; ByLanes ] do
            StoredHash.expectHash (storedHash name) (fst (blockOf (BandLimitedPulse duty) form pitch phase clock length))

/// <summary>
/// The stored hashes of the saw and the pulse differ from each other.
/// </summary>
[<Fact>]
let ``the eight stored saw and pulse hashes differ from each other`` () =
    let hashes = sawNames @ pulseNames |> List.map storedHash
    same 8 (hashes |> List.distinct |> List.length)

/// <summary>
/// For each stored triangle case, both forms write the block whose bit patterns give the stored hash.
/// </summary>
[<Fact>]
let ``the triangle gives its stored hashes by both forms`` () =
    for name in triangleNames do
        let pitch, phase, clock, length, extra = decodeCase (storedInput name)
        same 0 extra.Length

        for form in [ ByNumbers; ByLanes ] do
            StoredHash.expectHash (storedHash name) (fst (blockOf BandLimitedTriangle form pitch phase clock length))

/// <summary>
/// The five stored triangle hashes differ from each other and from the eight of the saw and the pulse.
/// </summary>
[<Fact>]
let ``the five stored triangle hashes differ from each other and from the saw and the pulse`` () =
    let hashes = sawNames @ pulseNames @ triangleNames |> List.map storedHash
    same 13 (hashes |> List.distinct |> List.length)
