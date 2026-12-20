module Fonia.Effects.Tests.EffectReference

open System
open System.IO
open System.Text.Json
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Vectors
open Fonia.Effects
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.EffectSupport
open Fonia.Effects.Tests.StoredHashTests

let private hashesFolder = Path.Combine(AppContext.BaseDirectory, "vectors", "hashes")

let private signals =
    File.ReadAllBytes(Path.Combine(hashesFolder, "effect-signals.input"))
    |> Array.chunkBySize 4
    |> Array.map (fun bytes -> BitConverter.ToSingle(bytes, 0))

let private rows =
    Map [ "impulse", (0, 4096); "noise", (4096, 4096); "sine", (8192, 4096); "levels", (12288, 4096); "noise-512", (16384, 512) ]

/// <summary>
/// The samples of a stored input signal.
/// </summary>
/// <param name="name">The name of the signal: impulse, noise, sine, levels or noise-512.</param>
/// <returns>The float32 samples.</returns>
let rowSamples name =
    let first, length = Map.find name rows
    signals[first .. first + length - 1]

/// <summary>
/// A stored input signal as a patch: the sample source holding it.
/// </summary>
/// <param name="name">The name of the signal.</param>
/// <returns>The patch with no input and one output.</returns>
let rowPatch name = Patch.sampleSource (Clip.ofSamples 48000 (rowSamples name))

/// <summary>
/// The length of a stored input signal.
/// </summary>
/// <param name="name">The name of the signal.</param>
/// <returns>The number of samples.</returns>
let rowLength name = snd (Map.find name rows) |> int64

/// <summary>
/// The output of an effect over each of several stored inputs, one after the other, each from a fresh state.
/// </summary>
/// <param name="build">The effect.</param>
/// <param name="names">The names of the input signals.</param>
/// <param name="blockLength">The outer block length.</param>
/// <returns>The samples of every row, concatenated.</returns>
let outputOver build names blockLength =
    names
    |> List.map (fun name -> renderedIn (rowLength name) blockLength (rowPatch name |> build))
    |> Array.concat

/// <summary>
/// The block lengths a stored hash is checked at: the short ones, ones that divide nothing, and the reach of every delay and range of the effect with one either side.
/// </summary>
/// <param name="build">The effect.</param>
/// <returns>The lengths, each at least one.</returns>
let lengthsOf build =
    [ 1; 2; 3; 7; 31; 33; 127; 128; 129; 1000; 4097 ] @ reachesOf (build Patch.wire)
    |> List.distinct

/// <summary>
/// Fails the test unless an effect renders its stored float32 hash over its stored inputs at every block length of `lengthsOf`.
/// </summary>
/// <param name="stored">The name of the hash file without `effect-` and `.sha256`.</param>
/// <param name="build">The effect.</param>
/// <param name="names">The names of the input signals, in the order the hash takes them.</param>
let checkStoredHash stored build names =
    let expected = storedText $"effect-{stored}.sha256"

    for blockLength in lengthsOf build do
        Assert.True(
            (expected = hashOf (outputOver build names blockLength)),
            $"{stored}: the hash differs at block length {blockLength}"
        )

let private storedFolder = Path.Combine(AppContext.BaseDirectory, "vectors")

/// <summary>
/// A stored float64 vector of the effects folder.
/// </summary>
/// <param name="name">The name of the vector.</param>
/// <returns>The values.</returns>
let storedDoubles name =
    match Vector.load storedFolder $"effects/{name}" with
    | Ok values -> values
    | Error error -> failwith $"the vector {name} cannot be loaded: %A{error}"

/// <summary>
/// The all-pass in its composed one-delay-line form, evaluated in double by the oracle, both rows.
/// </summary>
/// <returns>8192 values.</returns>
let composedAllPassDoubles () =
    let bytes = File.ReadAllBytes(Path.Combine(hashesFolder, "effect-allpass-composed.doubles"))
    Array.init (Array.length bytes / 8) (fun index -> BitConverter.ToDouble(bytes, 8 * index))

/// <summary>
/// The largest running error bound the oracle's tool stored for a row of an effect, written before the run.
/// </summary>
/// <param name="stored">The name of the effect.</param>
/// <param name="row">The row, 0 or 1.</param>
/// <returns>The bound.</returns>
let storedBound stored row =
    use document = JsonDocument.Parse(File.ReadAllText(Path.Combine(hashesFolder, "effect-references.json")))

    document.RootElement.GetProperty($"effect-{stored}").GetProperty($"row{row}").GetProperty("bound_max").GetDouble()

/// <summary>
/// The largest distance of each row of an output from a reference of the same shape.
/// </summary>
/// <param name="output">The float32 output, rows of 4096 one after the other.</param>
/// <param name="reference">The float64 reference of the same length.</param>
/// <returns>The largest distance of each row.</returns>
let distancesPerRow output reference =
    Array.zip output reference
    |> Array.map (fun (value, stored) -> abs (float value - stored))
    |> Array.chunkBySize 4096
    |> Array.map Array.max

/// <summary>
/// Fails the test unless every row of an effect lies within the stored bound of the stored float64 vector.
/// </summary>
/// <param name="stored">The name of the effect and of its vector.</param>
/// <param name="build">The effect.</param>
/// <param name="names">The names of the two input signals.</param>
let checkWithinBound stored build names =
    let output = outputOver build names 4096

    distancesPerRow output (storedDoubles stored)
    |> Array.iteri (fun row distance ->
        let bound = storedBound stored row
        Assert.True((distance <= bound), $"{stored} row {row}: the distance {distance} exceeds the bound {bound}"))

let echoEffects =
    [ "delay-feedback", Echo.echo (float 1000 / 48000.0) 0.5, [ "impulse"; "noise" ]
      "comb", Comb.comb (float 100 / 48000.0) 0.8, [ "impulse"; "noise" ]
      "allpass", Comb.allPass (float 100 / 48000.0) 0.7, [ "impulse"; "noise" ]
      "comb-damped", Comb.damped (float 100 / 48000.0) 0.8 9197.675, [ "impulse"; "noise" ] ]
