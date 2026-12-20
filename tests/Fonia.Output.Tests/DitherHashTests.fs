module Fonia.Output.Tests.DitherHashTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

/// <summary>
/// The bytes of the stored signal dithered by a key from a position, or a failed test when it is refused.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <param name="key">The key.</param>
/// <param name="position">The position of the first sample.</param>
/// <returns>The bytes.</returns>
let private ditheredBytes encoding key position =
    let signal = hashSignal ()
    let target = Array.zeroCreate (int (SampleEncoding.byteCount encoding signal.Length))

    match Packing.packDithered encoding (Triangular key) (position * 1UL<sample>) (ReadOnlySpan<float32>(signal)) (Span<byte>(target)) with
    | Ok() -> target
    | Error refusal -> failwithf "refused with %A" refusal

let private key = NoiseKey.ofSeed 0x1234UL 7UL

/// <summary>
/// Each dithered encoding of the stored signal from a position far from zero has the hash of the independent evaluation, which draws
/// its noise from its own Philox in exact integers (tools/oracles/sets/noise.py) and adds it in binary64.
/// </summary>
[<Fact>]
let ``each dithered encoding has the hash of the independent evaluation`` () =
    for name, encoding in
        [ "output-int16-triangular", Integer16
          "output-int24-triangular", Integer24Packed
          "output-int24-in-32-triangular", Integer24In32
          "output-int32-triangular", Integer32 ] do
        same (storedHash name) (hashOf (ditheredBytes encoding key 1000000007UL))

/// <summary>
/// Another key from the first position, and the original key from a position where the indices wrap, have their own stored hashes.
/// </summary>
[<Fact>]
let ``another key and the wrap of the indices have the hashes of the independent evaluation`` () =
    same (storedHash "output-int16-triangular-second-key") (hashOf (ditheredBytes Integer16 (NoiseKey.ofSeed 0xFFFFFFFFFFFFFFFFUL 0x8000000000000001UL) 0UL))
    same (storedHash "output-int16-triangular-wrapping") (hashOf (ditheredBytes Integer16 key ((1UL <<< 63) - 100UL)))
