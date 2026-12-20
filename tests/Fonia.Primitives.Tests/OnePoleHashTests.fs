module Fonia.Primitives.Tests.OnePoleHashTests

open System
open System.IO
open Xunit
open Fonia.Primitives
open Fonia.Vectors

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
/// Whether a stored case is read by the filter from a zero state to the stored hash, in one block and in blocks of seven.
/// </summary>
/// <param name="name">The name of the case.</param>
let private checkCase name =
    let words = storedInput name
    let pole = BitConverter.UInt32BitsToSingle words[0]
    let length = int words[1]
    let source = Array.init length (fun index -> BitConverter.UInt32BitsToSingle words[2 + index])

    let coefficient =
        match OnePole.create pole with
        | Ok coefficient -> coefficient
        | Error fault -> failwith $"a stored pole is refused: %A{fault}"

    let target = Array.create length StoredHash.sentinel
    OnePole.apply coefficient 0.0f (ReadOnlySpan<float32>(source)) (Span<float32>(target)) |> ignore
    StoredHash.expectHash (storedHash name) target

    let pieces = Array.create length StoredHash.sentinel

    [ 0..7 .. length - 1 ]
    |> List.fold
        (fun state start ->
            let count = min 7 (length - start)
            OnePole.apply coefficient state (ReadOnlySpan<float32>(source, start, count)) (Span<float32>(pieces, start, count)))
        0.0f
    |> ignore

    StoredHash.expectHash (storedHash name) pieces

/// <summary>
/// The impulse response of a pole of 0.9 to the stored hash.
/// </summary>
[<Fact>]
let ``The impulse response gives its stored hash`` () = checkCase "one-pole-impulse"

/// <summary>
/// The step response of a pole of 0.75 to the stored hash.
/// </summary>
[<Fact>]
let ``The step response gives its stored hash`` () = checkCase "one-pole-step"

/// <summary>
/// A signal with pinned edge samples through a pole of 0.3 to the stored hash.
/// </summary>
[<Fact>]
let ``A signal through a pole that rounds gives its stored hash`` () = checkCase "one-pole-signal"

/// <summary>
/// A signal through a pole of zero to the stored hash.
/// </summary>
[<Fact>]
let ``A signal through a pole of zero gives its stored hash`` () = checkCase "one-pole-hold"

/// <summary>
/// A signal through a pole of 0.999 to the stored hash.
/// </summary>
[<Fact>]
let ``A signal through a slow pole gives its stored hash`` () = checkCase "one-pole-slow"
