module Fonia.Effects.Tests.InputFedHashTests

open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Effects
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Effects.Tests.StoredHashTests
open Fonia.Effects.Tests.EffectReference

/// <summary>
/// The stored levels through a compressor's output and then through its gain, one render each, as the stored hash takes the two rows.
/// </summary>
/// <param name="output">The compressor.</param>
/// <param name="gain">The gain computer of the same settings.</param>
/// <param name="blockLength">The outer block length.</param>
/// <returns>The 8192 samples.</returns>
let private compressorRows output gain blockLength =
    let levels = rowPatch "levels"
    Array.append (renderedIn 4096L blockLength (levels |> output)) (renderedIn 4096L blockLength (levels |> gain))

let private lengths = [ 1; 2; 7; 127; 128; 129; 1000; 4096; 4097 ]

/// <summary>
/// Checks that the bit crusher over the stored noise of 512 samples gives the stored float32 hash of its composed form at every block length, which no patch without a sample source could feed.
/// </summary>
[<Fact>]
let ``the bit crusher over the stored noise gives its stored hash`` () =
    for blockLength in lengths do
        Assert.Equal(
            storedText "effect-bitcrush-hold.sha256",
            hashOf (renderedIn 512L blockLength (rowPatch "noise-512" |> Distortion.bitCrush 6 (float 5 / 48000.0)))
        )

/// <summary>
/// Checks that the compressor, with each detector, and the limiter over the stored levels give their stored hashes: the output, then the gain.
/// </summary>
[<Fact>]
let ``the compressors and the limiter over the stored levels give their stored hashes`` () =
    let decoupled = burstSettings
    let branching = { burstSettings with Detector = Branching }

    for blockLength in lengths do
        Assert.Equal(
            storedText "effect-compressor.sha256",
            hashOf (compressorRows (Dynamics.compress 4.0 decoupled) (Dynamics.gainComputer (RatioSetting.finite 4.0f) decoupled) blockLength)
        )

        Assert.Equal(
            storedText "effect-compressor-branching.sha256",
            hashOf (compressorRows (Dynamics.compress 4.0 branching) (Dynamics.gainComputer (RatioSetting.finite 4.0f) branching) blockLength)
        )

        Assert.Equal(
            storedText "effect-limiter.sha256",
            hashOf (compressorRows (Dynamics.limit decoupled) (Dynamics.gainComputer RatioSetting.Limiting decoupled) blockLength)
        )
