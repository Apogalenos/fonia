module Fonia.Render.Tests.ReferenceRenderTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.ReferencePatches

/// <summary>
/// The bit patterns of a stored file of samples, four bytes each, little-endian.
/// </summary>
/// <param name="name">The name of the render.</param>
/// <returns>The patterns.</returns>
let private storedSamples name =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"render-{name}.samples"))
    Array.init (Array.length bytes / 4) (fun index -> BitConverter.ToUInt32(bytes, 4 * index))

/// <summary>
/// The stored hash of a render.
/// </summary>
/// <param name="name">The name of the render.</param>
/// <returns>The 64 hexadecimal digits.</returns>
let private storedHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"render-{name}.sha256")).Trim()

/// <summary>
/// The SHA-256 of bit patterns written four bytes each, little-endian.
/// </summary>
/// <param name="patterns">The patterns.</param>
/// <returns>The 64 lower-case hexadecimal digits.</returns>
let private hashOf patterns =
    patterns
    |> Array.collect (fun pattern -> [| byte pattern; byte (pattern >>> 8); byte (pattern >>> 16); byte (pattern >>> 24) |])
    |> SHA256.HashData
    |> Convert.ToHexString
    |> _.ToLowerInvariant()

/// <summary>
/// What is wrong with one rendering of a reference render, if anything: a refusal, a first differing sample against the stored
/// samples, or a hash that is not the stored one.
/// </summary>
/// <param name="blockLength">The outer block length.</param>
/// <param name="reference">The reference render.</param>
/// <returns>The finding, or none when the engine's samples are the stored samples bit for bit.</returns>
let private finding blockLength reference =
    match Render.inBlocks blockLength (specificationFor reference) with
    | Error fault -> Some $"{reference.Name} at {blockLength}: refused: %A{fault}"
    | Ok rendering ->
        match Rendering.output 0 rendering with
        | None -> Some $"{reference.Name} at {blockLength}: no output"
        | Some samples ->
            let actual = bitsOf (samples.ToArray())
            let stored = storedSamples reference.Name

            match Array.tryFindIndex id (Array.map2 (<>) (Array.truncate (min actual.Length stored.Length) actual) (Array.truncate (min actual.Length stored.Length) stored)) with
            | Some index ->
                Some $"{reference.Name} at {blockLength}: first differing sample {index}: engine 0x{actual[index]:X8}, stored 0x{stored[index]:X8}"
            | None when actual.Length <> stored.Length ->
                Some $"{reference.Name} at {blockLength}: {actual.Length} samples against {stored.Length} stored"
            | None when hashOf actual <> storedHash reference.Name ->
                Some $"{reference.Name} at {blockLength}: the samples are the stored samples but the hash is not the stored hash"
            | None -> None

/// <summary>
/// Fails the test when any of the lengths gives a finding.
/// </summary>
/// <param name="lengths">The outer block lengths to try.</param>
/// <param name="reference">The reference render.</param>
let private holdsAt lengths reference =
    let findings = lengths |> List.choose (fun length -> finding length reference)
    Assert.True(List.isEmpty findings, String.Join("; ", findings))

let private pinned = [ 1; 7; 64; 127; 128; 129; 1000; 4096; 9599; 9600; 9601; 20000 ]

/// <summary>
/// The stored hash is the hash of the stored samples, so a reference that does not match is the engine's difference.
/// </summary>
[<Fact>]
let ``the stored hashes are the hashes of the stored samples`` () =
    for reference in sevenRenders @ threeImpulses @ [ recordingEcho ] do
        Assert.Equal(storedHash reference.Name, hashOf (storedSamples reference.Name))

/// <summary>
/// The phase-modulated pair under an exponential decay renders to its stored samples.
/// </summary>
[<Fact>]
let ``pm-pair renders to its stored samples in every block length`` () = holdsAt (4096 :: pinned) pmPair

/// <summary>
/// The additive bell renders to its stored samples.
/// </summary>
[<Fact>]
let ``bell renders to its stored samples in every block length`` () = holdsAt (4096 :: pinned) bell

/// <summary>
/// The noise burst under a ramped gain renders to its stored samples.
/// </summary>
[<Fact>]
let ``noise-burst renders to its stored samples in every block length`` () = holdsAt (4096 :: pinned) noiseBurst

/// <summary>
/// The ring-modulated pair renders to its stored samples.
/// </summary>
[<Fact>]
let ``ring-pair renders to its stored samples in every block length`` () = holdsAt (4096 :: pinned) ringPair

/// <summary>
/// The echo of 9600 samples renders to its stored samples, in blocks shorter and longer than the delay and around it.
/// </summary>
[<Fact>]
let ``echo-long renders to its stored samples in every block length`` () = holdsAt (4096 :: pinned) echoLong

/// <summary>
/// The echo of one sample renders to its stored samples in every block length.
/// </summary>
[<Fact>]
let ``echo-one renders to its stored samples in every block length`` () = holdsAt (4096 :: pinned) echoOne

/// <summary>
/// The recording of the stored input through the echo of twelve thousand samples renders to its stored samples, in blocks shorter and longer than the delay and the recording and around both.
/// </summary>
[<Fact>]
let ``recording-echo renders to its stored samples in every block length`` () =
    holdsAt (11999 :: 12000 :: 12001 :: 23999 :: 24000 :: 24001 :: 4096 :: pinned) recordingEcho

/// <summary>
/// The decaying source through a delay off every feedback path renders to its stored samples, whose delayed values below the
/// cut-off are kept as they are, in blocks shorter and longer than the delay and around it.
/// </summary>
[<Fact>]
let ``forward-delay renders to its stored samples in every block length`` () =
    holdsAt (4799 :: 4800 :: 4801 :: 4096 :: pinned) forwardDelay

/// <summary>
/// The three impulse responses of the delay alone render to their stored samples, around their delays.
/// </summary>
[<Fact>]
let ``the impulse responses render to their stored samples in every block length`` () =
    for reference in threeImpulses do
        holdsAt [ 1; 2; 3; 4; 7; 64; 127; 128; 129; 1000; 9599; 9600; 9601; 28801 ] reference
