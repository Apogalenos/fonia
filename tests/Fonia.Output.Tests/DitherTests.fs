module Fonia.Output.Tests.DitherTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Output
open Fonia.Output.Tests.PackingSupport
open Fonia.Output.Tests.StoredStreams

/// <summary>
/// No dither adds nothing at any position, the first, the last and the middle of the range of a 64-bit count.
/// </summary>
[<Fact>]
let ``no dither is a zero offset at every position`` () =
    for position in [ 0UL; 1UL; 12345UL; 1UL <<< 63; UInt64.MaxValue ] do
        same 0.0 (Dither.offsetAt NoDither (position * 1UL<sample>))

/// <summary>
/// The offset at a position is half the sum of the stored samples at the stream's indices twice that position and one more,
/// for the first 1024 positions of the stored streams of keys 1 and 4 (made by NumPy's Philox).
/// </summary>
[<Fact>]
let ``the triangular offset is half the sum of two stored samples of the noise stream`` () =
    for keyIndex in [ 1; 4 ] do
        let samples = firstStream keyIndex
        let key = storedKey keyIndex

        let wrong =
            [ for position in 0..1023 do
                  let expected = (samples[2 * position] + samples[2 * position + 1]) * 0.5
                  let found = Dither.offsetAt (Triangular key) (uint64 position * 1UL<sample>)

                  if BitConverter.DoubleToInt64Bits expected <> BitConverter.DoubleToInt64Bits found then
                      yield keyIndex, position, expected, found ]

        same List.empty wrong

/// <summary>
/// Near the largest positions the pair of indices is twice the position, then one more, and the count of the index wraps
/// modulo 2 to the power 64: the stored span at the largest indices, then position 2^63 giving the first pair and
/// the largest position the last pair of that span.
/// </summary>
[<Fact>]
let ``the indices wrap modulo two to the 64 at the largest positions`` () =
    let key = storedKey 1
    let first = firstStream 1
    let span = lastSpan 1

    let wrong =
        [ for pair in 0..15 do
              let position = (1UL <<< 63) - 16UL + uint64 pair
              let expected = (span[2 * pair] + span[2 * pair + 1]) * 0.5
              let found = Dither.offsetAt (Triangular key) (position * 1UL<sample>)

              if expected <> found then
                  yield position, expected, found

          for position in [ 0UL; 1UL; 5UL; 1000UL ] do
              let wrapped = Dither.offsetAt (Triangular key) (((1UL <<< 63) + position) * 1UL<sample>)
              let expected = (first[2 * int position] + first[2 * int position + 1]) * 0.5

              if wrapped <> expected then
                  yield (1UL <<< 63) + position, expected, wrapped ]

    same List.empty wrong

/// <summary>
/// The offset lies in [-1, 1) steps, and with the same key it is the same at the same position, whatever was asked before.
/// </summary>
[<Fact>]
let ``the offset is within one step either side and repeats`` () =
    let key = NoiseKey.ofSeed 0x1234UL 7UL
    let offsets = [| for position in 0..65535 -> Dither.offsetAt (Triangular key) (uint64 position * 1UL<sample>) |]
    let again = [| for position in 65535 .. -1 .. 0 -> Dither.offsetAt (Triangular key) (uint64 position * 1UL<sample>) |] |> Array.rev
    same offsets again
    Assert.True(Array.min offsets >= -1.0 && Array.max offsets < 1.0)

/// <summary>
/// Two keys give different offsets at almost every position.
/// </summary>
[<Fact>]
let ``two keys give different offsets`` () =
    let offsetsOf key = [| for position in 0..1023 -> Dither.offsetAt (Triangular key) (uint64 position * 1UL<sample>) |]
    let first = offsetsOf (NoiseKey.ofSeed 0x1234UL 7UL)
    let second = offsetsOf (NoiseKey.ofSeed 0x1234UL 8UL)
    let third = offsetsOf (NoiseKey.ofSeed 0x1235UL 7UL)
    let differences left right = Array.map2 (<>) left right |> Array.filter id |> Array.length
    Assert.True(differences first second > 1000)
    Assert.True(differences first third > 1000)

/// <summary>
/// The default is a triangular dither for a 16-bit word and none for any other encoding.
/// </summary>
[<Fact>]
let ``only a 16-bit word is dithered by default`` () =
    let key = NoiseKey.ofSeed 3UL 4UL

    same
        [ NoDither; Triangular key; NoDither; NoDither; NoDither ]
        (encodings |> List.map (fun encoding -> Dither.defaultFor encoding key))

/// <summary>
/// A dither asked for the floating-point encoding is refused whole, nothing is written; none is accepted and gives the bits of pack.
/// </summary>
[<Fact>]
let ``a dither on float32 is refused and none is accepted`` () =
    let source = [| 0.5f; -0.25f |]
    let target = Array.create 8 0xAAuy

    match Packing.packDithered FloatingPoint32 (Triangular(NoiseKey.ofSeed 1UL 2UL)) 0UL<sample> (ReadOnlySpan<float32>(source)) (Span<byte>(target)) with
    | Error(DitherNotApplicable FloatingPoint32) -> ()
    | other -> Assert.Fail $"expected the refusal but got %A{other}"

    same (Array.create 8 0xAAuy) target

    match Packing.packDithered FloatingPoint32 NoDither 0UL<sample> (ReadOnlySpan<float32>(source)) (Span<byte>(target)) with
    | Ok() -> same (packed FloatingPoint32 source) target
    | Error refusal -> Assert.Fail $"no dither was refused with %A{refusal}"

/// <summary>
/// The 16-bit code of a block of zeros dithered by the key is the stored offset rounded half to even, at each position; a block of
/// plus full scale is always the largest code (the clip after the dither: before it, a positive offset would wrap to the smallest);
/// a block of minus full scale is never below the smallest code.
/// </summary>
[<Fact>]
let ``the dither is added before the clip and the rounding`` () =
    let samples = firstStream 1
    let key = storedKey 1
    let count = 1024

    let codesOf value start =
        let target = Array.zeroCreate (2 * count)
        let source = Array.create count value

        match Packing.packDithered Integer16 (Triangular key) (start * 1UL<sample>) (ReadOnlySpan<float32>(source)) (Span<byte>(target)) with
        | Ok() -> Array.init count (fun index -> int (BitConverter.ToInt16(target, 2 * index)))
        | Error refusal -> failwithf "refused with %A" refusal

    let expectedZero =
        [| for position in 0 .. count - 1 -> int (Math.Round((samples[2 * position] + samples[2 * position + 1]) * 0.5, MidpointRounding.ToEven)) |]

    same expectedZero (codesOf 0.0f 0UL)
    same (Array.create count 32767) (codesOf 1.0f 0UL)
    Assert.True(codesOf -1.0f 0UL |> Array.forall (fun code -> code >= -32768 && code <= -32767))

/// <summary>
/// Two seeds give different bytes of the same samples, and one seed gives the same bytes twice.
/// </summary>
[<Fact>]
let ``two seeds give different bytes and one seed the same`` () =
    let source = Array.create 256 0.0001f

    let bytesOf key =
        let target = Array.zeroCreate 512
        Packing.packDithered Integer16 (Triangular key) 0UL<sample> (ReadOnlySpan<float32>(source)) (Span<byte>(target)) |> ignore
        target

    let first = bytesOf (NoiseKey.ofSeed 1UL 0UL)
    same first (bytesOf (NoiseKey.ofSeed 1UL 0UL))
    Assert.NotEqual<byte[]>(first, bytesOf (NoiseKey.ofSeed 2UL 0UL))
