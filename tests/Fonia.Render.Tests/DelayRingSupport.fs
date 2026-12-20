module Fonia.Render.Tests.DelayRingSupport

open System
open Fonia.Render

/// <summary>
/// A ring that must be valid.
/// </summary>
/// <param name="blockLength">The block length.</param>
/// <param name="capacity">The capacity.</param>
/// <returns>The empty ring.</returns>
let ringOf blockLength capacity =
    match DelayRing.create blockLength capacity with
    | Ok ring -> ring
    | Error error -> failwith $"a ring of the test is refused: %A{error}"

/// <summary>
/// The bit patterns of a block, so that comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let bitsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The samples of a list of bit patterns.
/// </summary>
/// <param name="patterns">The bit patterns.</param>
/// <returns>The numbers.</returns>
let samplesOf patterns = patterns |> List.map BitConverter.UInt32BitsToSingle |> Array.ofList

/// <summary>
/// Writes an array of samples to a ring.
/// </summary>
/// <param name="storage">What is stored of the samples.</param>
/// <param name="samples">The samples.</param>
/// <param name="ring">The ring before.</param>
/// <returns>The ring after.</returns>
let writeAll storage samples ring = DelayRing.write storage (ReadOnlySpan<float32>(Array.ofSeq samples)) ring

let sentinel = BitConverter.UInt32BitsToSingle 0xFFC0DEADu

/// <summary>
/// Reads a block of a ring that must be accepted.
/// </summary>
/// <param name="ago">The distance back of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <param name="ring">The ring.</param>
/// <returns>The block read.</returns>
let readBlock ago length ring =
    let target = Array.create length sentinel

    match DelayRing.read ago ring (Span<float32>(target)) with
    | Filled -> target
    | refused -> failwith $"a read of the test is refused: %A{refused}"

/// <summary>
/// The textbook delay: all that was written, in one array, read by its index.
/// </summary>
/// <param name="history">Every sample written so far, in order.</param>
/// <param name="ago">The distance back of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The samples, positive zero where the clock is before the first write.</returns>
let plainRead history ago length =
    Array.init length (fun index ->
        let clock = Array.length history - ago + index

        match clock < 0 with
        | true -> 0.0f
        | false -> Array.item clock history)

/// <summary>
/// Whether a ring reads, at every distance back to its capacity and for a block of one sample and of the whole distance, what the
/// textbook delay gives, bit for bit.
/// </summary>
/// <param name="history">Every sample written so far.</param>
/// <param name="ring">The ring.</param>
/// <returns>True when every read agrees.</returns>
let agreesWithPlain history ring =
    [ 1 .. DelayRing.capacity ring ]
    |> List.forall (fun ago ->
        bitsOf (readBlock ago 1 ring) = bitsOf (plainRead history ago 1)
        && bitsOf (readBlock ago ago ring) = bitsOf (plainRead history ago ago))

/// <summary>
/// The product of a block and a gain, in a new block, by the kernel of the engine.
/// </summary>
/// <param name="gain">The factor.</param>
/// <param name="source">The block.</param>
/// <returns>The new block.</returns>
let gained gain (source: float32[]) =
    let target = Array.zeroCreate (Array.length source)
    Fonia.Primitives.Product.gainLanes gain (ReadOnlySpan<float32>(source)) (Span<float32>(target))
    target

/// <summary>
/// The sum of two blocks, the first operand first, in a new block, by the kernel of the engine.
/// </summary>
/// <param name="first">The first block.</param>
/// <param name="second">The second block.</param>
/// <returns>The new block.</returns>
let summed (first: float32[]) (second: float32[]) =
    let target = Array.zeroCreate (Array.length first)
    Fonia.Primitives.Sum.addLanes (ReadOnlySpan<float32>(first)) (ReadOnlySpan<float32>(second)) (Span<float32>(target))
    target

/// <summary>
/// The feedback delay of decision D6 of the reference renders on a source, rendered in inner blocks of stated lengths: for each
/// block, read, gain, sum, write the cut value.
/// </summary>
/// <param name="blockLength">The block length of the ring.</param>
/// <param name="delay">The delay in samples, which is also the capacity of the ring.</param>
/// <param name="gain">The loop gain.</param>
/// <param name="source">The input, as long as the output.</param>
/// <param name="cycle">The inner block lengths, used in turn and repeated; each at most the delay.</param>
/// <returns>The output.</returns>
let feedbackLoop blockLength delay gain source cycle =
    let rec go ring clock lengths blocks =
        match clock < Array.length source with
        | false -> Array.concat (List.rev blocks)
        | true ->
            let length = min (List.head lengths) (Array.length source - clock)
            let read = readBlock delay length ring
            let output = summed (Array.sub source clock length) (gained gain read)
            go (DelayRing.write Cut (ReadOnlySpan<float32>(output)) ring) (clock + length) (List.tail lengths @ [ List.head lengths ]) (output :: blocks)

    go (ringOf blockLength delay) 0 cycle []

/// <summary>
/// A unit impulse at clock zero.
/// </summary>
/// <param name="length">The length of the block.</param>
/// <returns>One followed by zeros.</returns>
let impulse length = Array.init length (fun index -> match index with 0 -> 1.0f | _ -> 0.0f)

/// <summary>
/// The stored samples of a reference render, as its file holds them.
/// </summary>
/// <param name="name">The name of the render, without the prefix.</param>
/// <returns>The samples.</returns>
let storedRender name =
    let bytes = IO.File.ReadAllBytes(IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"render-{name}.samples"))
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToSingle(bytes, 4 * index))

/// <summary>
/// The stored hash of a reference render.
/// </summary>
/// <param name="name">The name of the render, without the prefix.</param>
/// <returns>The hash in lower-case hexadecimal.</returns>
let storedHash name =
    IO.File.ReadAllText(IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"render-{name}.sha256")).Trim()

/// <summary>
/// The SHA-256 of the bit patterns of a block, four bytes each, little-endian.
/// </summary>
/// <param name="block">The block.</param>
/// <returns>The hash in lower-case hexadecimal.</returns>
let hashOf block =
    block
    |> Array.collect (fun sample -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits sample))
    |> Security.Cryptography.SHA256.HashData
    |> Convert.ToHexStringLower
