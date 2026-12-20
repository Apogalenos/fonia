module Fonia.Effects.Tests.ModulatedDelayTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Effects
open Fonia.Synth
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.ReferencePatches
open Fonia.Effects.Tests.StoredHashTests
open Fonia.Effects.Tests.HandTables
open Fonia.Effects.Tests.EffectReference
open Fonia.Effects.Tests.ModulationReference

/// <summary>
/// The frequency of a sine that makes so many cycles in 4096 samples at 48000 hertz.
/// </summary>
/// <param name="cycles">The number of cycles.</param>
/// <returns>The frequency in hertz as a plain number.</returns>
let private hertzOf cycles = cycles * 48000.0 / 4096.0

let private sweeps =
    [ 240, 120, 5.0; 1008, 144, 4.0; 96, 64, 3.0; 1, 0, 1.0; 5, 4, 2.0; 100, 0, 7.0 ]

/// <summary>
/// Checks that a vibrato, a chorus and a flanger are, as canonical tables and by patch hash, the patches written by hand from the node lists of 12.5 to 12.7, for several sweeps.
/// </summary>
[<Fact>]
let ``a vibrato, a chorus and a flanger equal the patches written by hand from their node lists`` () =
    for centre, depth, cycles in sweeps do
        let sweep = sweepOf (float centre / 48000.0) (float depth / 48000.0) cycles
        let hertz = hertzOf cycles
        sameTable (vibratoByHand hertz centre depth) (Patch.wire |> ModulatedDelay.vibrato sweep)
        sameTable (chorusByHand hertz centre depth 0.5 0.5) (Patch.wire |> ModulatedDelay.chorus sweep 0.5 0.5)
        sameTable (chorusByHand hertz centre depth 0.7 0.2) (Patch.wire |> ModulatedDelay.chorus sweep 0.7 0.2)
        sameTable (flangerByHand hertz centre depth 0.5) (Patch.wire |> ModulatedDelay.flanger sweep 0.5)
        sameTable (flangerByHand hertz centre depth -0.75) (Patch.wire |> ModulatedDelay.flanger sweep -0.75)

/// <summary>
/// Checks that piping a source into a flanger is the sequence of the source and the flanger written by hand.
/// </summary>
[<Fact>]
let ``piping a source into a flanger is the sequence of the source and the flanger`` () =
    let source = Synth.noise 3UL
    let sweep = sweepOf (float 96 / 48000.0) (float 64 / 48000.0) 3.0
    sameTable (Operators.sequence source (flangerByHand (hertzOf 3.0) 96 64 0.5)) (source |> ModulatedDelay.flanger sweep 0.5)

/// <summary>
/// Checks that two effects of the modulated kind in one chain are piped one after the other as their composition.
/// </summary>
[<Fact>]
let ``piping a chorus and a flanger one by one is piping their composition`` () =
    let chorus = ModulatedDelay.chorus (sweepOf (float 864 / 48000.0) (float 144 / 48000.0) 2.0) 0.5 0.5
    let flanger = ModulatedDelay.flanger (sweepOf (float 96 / 48000.0) (float 64 / 48000.0) 3.0) 0.5
    sameTable (Synth.noise 3UL |> chorus |> flanger) (Synth.noise 3UL |> (chorus >> flanger))

/// <summary>
/// Checks that each of the three effects renders its stored float32 hash over the stored impulse and noise at every block length, among them the least delay of its range and one less and one more.
/// </summary>
[<Fact>]
let ``a vibrato, a chorus and a flanger render their stored hashes at every block length`` () =
    for stored, build, names in modulationEffects |> List.filter (fun (name, _, _) -> List.contains name [ "vibrato"; "chorus"; "flanger" ]) do
        checkStoredHash stored build names

/// <summary>
/// Checks that each of the three lies within the stored bound of the stored float64 vector, the bound the specification analysed before the run and which the vibrato and the chorus meet to 0.99: it is not widened.
/// </summary>
[<Fact>]
let ``a vibrato, a chorus and a flanger lie within the stored bound of the stored float64 vectors`` () =
    for stored, build, names in modulationEffects |> List.filter (fun (name, _, _) -> List.contains name [ "vibrato"; "chorus"; "flanger" ]) do
        checkWithinBound stored build names

/// <summary>
/// Checks that a vibrato of depth zero is a fixed delay: the source shifted by the centre, bit for bit.
/// </summary>
[<Fact>]
let ``a vibrato of depth zero is the source shifted by its centre`` () =
    let source = rowSamples "noise"
    let shifted = Array.init 4096 (fun index -> match index >= 100 with | true -> source[index - 100] | false -> 0.0f)

    for block in [ 4096; 1; 99; 100; 101; 1000 ] do
        let made = renderedIn 4096L block (rowPatch "noise" |> ModulatedDelay.vibrato (sweepOf (float 100 / 48000.0) (float 0 / 48000.0) 7.0))
        Assert.True((bitsOf shifted = bitsOf made), $"block {block}")

/// <summary>
/// Checks that a chorus whose wet weight is nothing is the source, and one whose dry weight is nothing is the vibrato, bit for bit.
/// </summary>
[<Fact>]
let ``a chorus of dry one and wet nothing is the source and of dry nothing and wet one is the vibrato`` () =
    let sweep = sweepOf (float 864 / 48000.0) (float 144 / 48000.0) 4.0
    let source = bitsOf (renderedIn 4096L 4096 (rowPatch "noise"))

    for block in [ 4096; 1; 719; 720; 721; 1000 ] do
        Assert.True((source = bitsOf (renderedIn 4096L block (rowPatch "noise" |> ModulatedDelay.chorus sweep 1.0 0.0))), $"dry, block {block}")

        let wet = bitsOf (renderedIn 4096L block (rowPatch "noise" |> ModulatedDelay.vibrato sweep))
        let chorused = bitsOf (renderedIn 4096L block (rowPatch "noise" |> ModulatedDelay.chorus sweep 0.0 1.0))
        Assert.True((wet = chorused), $"wet, block {block}")

/// <summary>
/// Checks that a flanger without feedback is the source plus the vibrato of the source, bit for bit, over the stored noise.
/// </summary>
[<Fact>]
let ``a flanger without feedback is the source plus its vibrato`` () =
    let sweep = sweepOf (float 96 / 48000.0) (float 64 / 48000.0) 3.0

    let summed =
        Operators.sequence
            (Operators.split (rowPatch "noise") (Operators.alongside Patch.wire (ModulatedDelay.vibrato sweep Patch.wire)))
            Patch.add

    for block in [ 4096; 1; 31; 32; 33; 1000 ] do
        Assert.True(
            (bitsOf (renderedIn 4096L block summed) = bitsOf (renderedIn 4096L block (rowPatch "noise" |> ModulatedDelay.flanger sweep 0.0))),
            $"block {block}"
        )

/// <summary>
/// Checks the head of a chorus: before the least delay nothing the delay holds has reached the read, so the output is the dry signal at its weight, exactly.
/// </summary>
[<Fact>]
let ``a chorus before its least delay is half the source exactly`` () =
    let made = renderedIn 4096L 1000 (rowPatch "noise" |> ModulatedDelay.chorus (sweepOf (float 864 / 48000.0) (float 144 / 48000.0) 4.0) 0.5 0.5)
    let source = rowSamples "noise"

    for index in 0..719 do
        Assert.Equal(0.5f * source[index], made[index])

/// <summary>
/// Checks the chorus on the bell of 5.2 as a whole render: the bell through the chorus of 18.3 gives the stored samples and hash at block lengths around its range.
/// </summary>
[<Fact>]
let ``the bell through a chorus renders the stored chorus-bell`` () =
    let sweep =
        { SweepCentre = float 864 / 48000.0
          SweepDepth = float 144 / 48000.0
          SweepFrequency = Synth.hertz 1.46484375 }

    let patch = bell.Patch |> ModulatedDelay.chorus sweep 0.5 0.5

    for block in [ 1; 719; 720; 721; 1008; 1009; 5000; 48000 ] do
        let made = renderedIn 48000L block patch
        Assert.True((bitsOf (storedRender "chorus-bell") = bitsOf made), $"block {block}")
        Assert.Equal(storedHash "chorus-bell", hashOf made)
