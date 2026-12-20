module Fonia.Effects.Tests.TremoloTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Effects
open Fonia.Synth
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Effects.Tests.StoredHashTests
open Fonia.Effects.Tests.HandTables
open Fonia.Effects.Tests.EffectReference
open Fonia.Effects.Tests.ModulationReference

/// <summary>
/// Checks that a tremolo is, as a canonical table and by patch hash, the patch written by hand from the node list of 12.4, for several depths and frequencies.
/// </summary>
[<Fact>]
let ``a tremolo equals the patch written by hand from its node list`` () =
    for depth, hertz in [ 0.8, 58.59375; 0.5, 5.0; 1.0, 440.0; 0.0, 1.0; 0.123, 0.25 ] do
        sameTable (tremoloByHand depth hertz) (Patch.wire |> Tremolo.tremolo depth (Synth.hertz hertz))

/// <summary>
/// Checks that a tremolo piped into a source is the sequence of the source and the tremolo.
/// </summary>
[<Fact>]
let ``piping a source into a tremolo is the sequence of the source and the tremolo`` () =
    let source = Synth.saw (Synth.hertz 220.0)
    sameTable (Operators.sequence source (tremoloByHand 0.8 58.59375)) (source |> Tremolo.tremolo 0.8 (cyclesHertz 5.0))

/// <summary>
/// Checks that the tremolo renders its stored float32 hash over the stored sine and noise at every block length.
/// </summary>
[<Fact>]
let ``a tremolo renders its stored hash at every block length`` () =
    let _, build, names = modulationEffects |> List.find (fun (name, _, _) -> name = "tremolo")
    checkStoredHash "tremolo" build names

/// <summary>
/// Checks that the tremolo lies within the stored bound of the stored float64 vector on both rows.
/// </summary>
[<Fact>]
let ``a tremolo lies within the stored bound of the stored float64 vector`` () =
    let _, build, names = modulationEffects |> List.find (fun (name, _, _) -> name = "tremolo")
    checkWithinBound "tremolo" build names

/// <summary>
/// Checks the gain of a tremolo over a constant one against its closed form, one minus half d times one plus d over two minus d times the sine, within 1e-6 (the oscillator's 1.43e-7 times the gain's swing of 0.4, and a few roundings of 6e-8).
/// </summary>
[<Fact>]
let ``the gain of a tremolo over a constant is its closed form and never exceeds one`` () =
    let depth = 0.8
    let output = renderedIn 4096L 1000 (Synth.constant 1.0 |> Tremolo.tremolo depth (cyclesHertz 5.0))

    output
    |> Array.iteri (fun index value ->
        let sine = Math.Sin(2.0 * Math.PI * 5.0 * float index / 4096.0)
        let closed = (1.0 - depth / 2.0) * (1.0 + depth / (2.0 - depth) * sine)
        Assert.InRange(float value - closed, -1e-6, 1e-6)
        Assert.True((value <= 1.0f + 1e-6f && value >= float32 (1.0 - depth) - 1e-6f), $"sample {index}: {value}"))

/// <summary>
/// Checks that a tremolo of depth zero is the source, bit for bit.
/// </summary>
[<Fact>]
let ``a tremolo of depth zero is the source`` () =
    let source = bitsOf (renderedIn 4096L 4096 (rowPatch "noise"))

    for block in [ 4096; 1; 7; 1000 ] do
        Assert.True((source = bitsOf (renderedIn 4096L block (rowPatch "noise" |> Tremolo.tremolo 0.0 (cyclesHertz 5.0)))), $"block {block}")
