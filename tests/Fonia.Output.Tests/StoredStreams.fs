module Fonia.Output.Tests.StoredStreams

open System
open System.IO
open Fonia.Primitives
open Fonia.Vectors

/// <summary>
/// The rows of a stored vector of six columns.
/// </summary>
/// <param name="name">The vector's name, such as noise/stream-key1-first.</param>
/// <returns>The rows, in the order stored.</returns>
let private rowsOf name =
    match Vector.load (Path.Combine(AppContext.BaseDirectory, "vectors")) name with
    | Ok values -> values |> Array.chunkBySize 6
    | Error error -> failwith $"the vector {name} cannot be loaded: %A{error}"

/// <summary>
/// The noise key of a stored stream: key 1 is the seed one and stream zero, key 4 the two words 0123456789ABCDEF and FEDCBA9876543210.
/// </summary>
/// <param name="index">The number of the stored key, 1 or 4.</param>
/// <returns>The key.</returns>
let storedKey index =
    match index with
    | 1 -> NoiseKey.ofSeed 1UL 0UL
    | _ -> NoiseKey.ofSeed 0x0123456789ABCDEFUL 0xFEDCBA9876543210UL

/// <summary>
/// The samples of the stored stream of a key at the indices 0 to 2047, made by NumPy's Philox.
/// </summary>
/// <param name="index">The number of the stored key, 1 or 4.</param>
/// <returns>The 2048 samples, each exact in double.</returns>
let firstStream index =
    rowsOf $"noise/stream-key{index}-first" |> Array.map (fun row -> row[5])

/// <summary>
/// The 32 samples of the stored stream of a key at the largest indices, 2^64 - 32 to 2^64 - 1.
/// </summary>
/// <param name="index">The number of the stored key, 1 or 4.</param>
/// <returns>The 32 samples, each exact in double.</returns>
let lastSpan index =
    rowsOf $"noise/stream-key{index}-spans" |> Array.skip 64 |> Array.map (fun row -> row[5])
