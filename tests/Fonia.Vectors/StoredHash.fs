namespace Fonia.Vectors

open System
open System.Security.Cryptography

module StoredHash =

    let sentinel = -99.0f

    /// <summary>
    /// The SHA-256 of the bit patterns of a block, each as four little-endian bytes, in lower-case hexadecimal.
    /// </summary>
    /// <param name="block">The numbers.</param>
    /// <returns>The hash.</returns>
    let hashOfPatterns block =
        let bytes = Array.zeroCreate (4 * Array.length block)
        block |> Array.iteri (fun index value -> BitConverter.TryWriteBytes(Span<byte>(bytes, 4 * index, 4), BitConverter.SingleToUInt32Bits value) |> ignore)
        Convert.ToHexStringLower(SHA256.HashData bytes)

    /// <summary>
    /// What a block shows of its own history: how many of its elements are not the sentinel.
    /// </summary>
    /// <param name="block">The numbers a kernel was to write over a block filled with the sentinel.</param>
    /// <returns>The sentence that names the state of the block.</returns>
    /// <remarks>
    /// A written element that happens to equal the sentinel bit for bit is counted as not written; no stored case
    /// produces one. A block that was not filled with the sentinel reports every element as written.
    /// </remarks>
    let describe block =
        let length = Array.length block
        let written =
            block
            |> Array.filter (fun value -> BitConverter.SingleToUInt32Bits value <> BitConverter.SingleToUInt32Bits sentinel)
            |> Array.length
        match written with
        | 0 -> $"the kernel wrote nothing: all {length} elements are still the sentinel {sentinel}"
        | _ -> $"{written} of {length} elements differ from the sentinel {sentinel}"

    /// <summary>
    /// Fails the test when the hash of a block is not the stored one, and says whether the kernel wrote anything.
    /// </summary>
    /// <param name="expected">The stored hash.</param>
    /// <param name="block">The block the kernel wrote.</param>
    let expectHash expected block =
        match hashOfPatterns block with
        | hash when hash = expected -> ()
        | hash -> failwith $"expected the stored hash {expected} but the block hashes to {hash}: {describe block}"
