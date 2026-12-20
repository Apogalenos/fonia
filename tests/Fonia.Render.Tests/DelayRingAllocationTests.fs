[<Xunit.Collection("allocation")>]
module Fonia.Render.Tests.DelayRingAllocationTests

open System
open Xunit
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Tests.Allocation

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The bytes of an array of a number of elements of a size each on a 64-bit runtime: a header of 24 bytes, rounded up to eight.
/// </summary>
/// <param name="elementBytes">The size of one element.</param>
/// <param name="count">The number of elements.</param>
/// <returns>The bytes.</returns>
let private arrayBytes elementBytes count = (24L + int64 elementBytes * int64 count + 7L) / 8L * 8L

/// <summary>
/// The bytes one write allocates, measured.
/// </summary>
/// <param name="ring">The ring written to.</param>
/// <param name="source">The samples written.</param>
/// <returns>The bytes.</returns>
let private measured ring (source: float32[]) =
    bytesOf (fun () -> DelayRing.write Verbatim (ReadOnlySpan<float32>(source)) ring |> ignore)

/// <summary>
/// The bytes one write allocates by the formula: the blocks, the array of references, the new tail, and the new ring.
/// </summary>
/// <param name="ring">The ring written to.</param>
/// <param name="count">The number of samples written.</param>
/// <param name="recordBytes">The bytes of the ring itself.</param>
/// <returns>The bytes.</returns>
let private formula ring count recordBytes =
    let allocation = DelayRing.writeAllocation ring count
    let blocks = int64 allocation.NewBlocks * arrayBytes 4 (DelayRing.blockLength ring)
    let references = if allocation.NewReferences > 0 then arrayBytes 8 allocation.NewReferences else 0L
    let tail = if allocation.NewTailSamples > 0 then arrayBytes 4 allocation.NewTailSamples else 0L

    match count with
    | 0 -> 0L
    | _ -> blocks + references + tail + recordBytes

let private ringBytes =
    let ring = ringOf 8 8
    measured ring [| 1.0f |] - arrayBytes 4 1

/// <summary>
/// The ring itself is a small object of a few dozen bytes.
/// </summary>
[<Fact>]
let ``The ring itself is a small object of a few dozen bytes`` () =
    Assert.InRange(ringBytes, 32L, 64L)

/// <summary>
/// A write allocates the blocks, the references, the tail and the ring that the formula counts and nothing else.
/// </summary>
/// <remarks>
/// The figure counts every allocation of the code. The project sets TieredCompilation to false so that no object is kept on the stack by the optimiser's profile-guided escape analysis (PITFALLS T-022). The test proves that the code allocates exactly what is counted when nothing is elided; under the default tiering the optimiser may keep some of these objects on the stack, so the engine then allocates the same or less, never more.
/// </remarks>
[<Fact>]
let ``A write allocates the blocks, the references, the tail and the ring that the formula counts and nothing else`` () =
    for blockLength in [ 1; 3; 8; 128 ] do
        for capacity in [ 1; 5; 20; 300 ] do
            for before in [ 0; 1; 5; 9; 30; 130; 700 ] do
                let ring = ringOf blockLength capacity |> writeAll Verbatim (Array.zeroCreate before)

                for count in [ 0; 1; 2; 7; 8; 9; 25; 100; 129; 1000 ] do
                    let expected = formula ring count ringBytes
                    let actual = measured ring (Array.zeroCreate count)

                    if expected <> actual then
                        Assert.Fail $"block {blockLength} capacity {capacity} before {before} count {count}: expected {expected} bytes but got {actual}; record {ringBytes}"

/// <summary>
/// A write that completes no block shares the array of references of the ring before it.
/// </summary>
[<Fact>]
let ``A write that completes no block shares the array of references of the ring before it`` () =
    let ring = ringOf 8 30 |> writeAll Verbatim (Array.zeroCreate 20)
    same 0 (DelayRing.writeAllocation ring 2).NewReferences
    same 0 (DelayRing.writeAllocation ring 2).NewBlocks
    same 6 (DelayRing.writeAllocation ring 2).NewTailSamples

/// <summary>
/// A read allocates nothing.
/// </summary>
[<Fact>]
let ``A read allocates nothing`` () =
    let ring = ringOf 8 30 |> writeAll Verbatim (Array.zeroCreate 100)
    let target = Array.zeroCreate 25
    same 0L (bytesOf (fun () -> DelayRing.read 30 ring (Span<float32>(target)) |> ignore))
