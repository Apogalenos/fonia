module Fonia.Output.Tests.DitherCutTests

open System
open Xunit
open FsCheck.Xunit
open Fonia.Primitives
open Fonia.Output
open Fonia.Output.Tests.PackingSupport

let private dither = Triangular(NoiseKey.ofSeed 0x1234UL 7UL)

/// <summary>
/// The bytes a block is packed into at a position of the stream, or a failed test when it is refused.
/// </summary>
/// <param name="encoding">The encoding.</param>
/// <param name="position">The position of the block's first sample.</param>
/// <param name="samples">The block.</param>
/// <returns>The bytes.</returns>
let private packedAt encoding position samples =
    let target = Array.zeroCreate (int (SampleEncoding.byteCount encoding (Array.length samples)))

    match Packing.packDithered encoding dither (position * 1UL<sample>) (ReadOnlySpan<float32>(samples)) (Span<byte>(target)) with
    | Ok() -> target
    | Error refusal -> failwithf "refused with %A" refusal

/// <summary>
/// A stream of the stored signal's first samples cut in two at every point gives the bytes of the whole when each piece is given the position of its first sample, at a position that is not near zero.
/// </summary>
[<Fact>]
let ``every cut in two gives the bytes of the whole with dither`` () =
    let block = Array.sub (hashSignal ()) 0 70

    for encoding in [ Integer16; Integer24Packed; Integer24In32; Integer32 ] do
        for start in [ 0UL; 999UL; UInt64.MaxValue - 69UL ] do
            let whole = hashOf (packedAt encoding start block)

            for split in 0..70 do
                let together =
                    Array.append (packedAt encoding start block[.. split - 1]) (packedAt encoding (start + uint64 split) block[split..])

                same whole (hashOf together)

/// <summary>
/// Any cut of any block, at any position, with every float32 FsCheck draws, gives the bytes of the whole.
/// </summary>
/// <param name="samples">The block.</param>
/// <param name="cuts">The sizes of the pieces.</param>
/// <param name="start">The position of the first sample.</param>
[<Property>]
let ``any cut of any block at any position gives the bytes of the whole with dither`` (samples: float32[]) (cuts: int list) (start: uint64) =
    [ Integer16; Integer24Packed; Integer24In32; Integer32 ]
    |> List.forall (fun encoding ->
        let whole = packedAt encoding start samples

        let step (pieces, rest, at) size =
            let take = abs size % (Array.length rest + 1)
            (packedAt encoding at (Array.sub rest 0 take) :: pieces), Array.sub rest take (Array.length rest - take), at + uint64 take

        let pieces, last, at = List.fold step ([], samples, start) cuts
        let joined = Array.concat (List.rev (packedAt encoding at last :: pieces))
        whole = joined)

/// <summary>
/// The same cut with every piece given the position zero (the place in the block, not in the stream) gives other bytes than the whole: the specification's pitfall is visible to this suite.
/// </summary>
[<Fact>]
let ``a piece given the place in its block and not in the stream changes the bytes`` () =
    let block = Array.create 64 0.0f
    let whole = packedAt Integer16 0UL block
    let wrong = Array.append (packedAt Integer16 0UL block[.. 31]) (packedAt Integer16 0UL block[32..])
    Assert.NotEqual<byte[]>(whole, wrong)
