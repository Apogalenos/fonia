module Fonia.Effects.Tests.WholeEffectTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Render
open Fonia.Effects
open Fonia.Synth
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.EffectSupport
open Fonia.Render.Tests.RenderSupport
open Fonia.Effects.Tests.StoredHashTests
open Fonia.Effects.Tests.EffectReference
open Fonia.Effects.Tests.ModulationReference

let private noise = Synth.noise 21UL

let private chains =
    [ "an echo", noise |> Echo.echo (float 700 / 48000.0) 0.5
      "a delay", noise |> Echo.delay (float 331 / 48000.0)
      "a comb", noise |> Comb.comb (float 100 / 48000.0) 0.8
      "an all-pass", noise |> Comb.allPass (float 100 / 48000.0) 0.7
      "a damped comb", noise |> Comb.damped (float 100 / 48000.0) 0.8 9197.675
      "a tremolo", noise |> Tremolo.tremolo 0.8 (cyclesHertz 5.0)
      "a vibrato", noise |> ModulatedDelay.vibrato (sweepOf (float 240 / 48000.0) (float 120 / 48000.0) 5.0)
      "a chorus", noise |> ModulatedDelay.chorus (sweepOf (float 1008 / 48000.0) (float 144 / 48000.0) 4.0) 0.5 0.5
      "a flanger", noise |> ModulatedDelay.flanger (sweepOf (float 96 / 48000.0) (float 64 / 48000.0) 3.0) 0.5
      "a flanger near one sample", noise |> ModulatedDelay.flanger (sweepOf (float 5 / 48000.0) (float 4 / 48000.0) 3.0) 0.5
      "a reverberation", noise |> Reverberation.schroeder Reverberation.storedSettings
      "a small reverberation",
      noise
      |> Reverberation.schroeder
          { CombDelays = [ float 11 / 48000.0; float 17 / 48000.0 ]
            AllPassStages =
              [ { StageDelay = float 5 / 48000.0
                  StageGain = 0.6 } ]
            DecayLength = float 500 / 48000.0 }
      "everything in one chain",
      Synth.saw (Synth.hertz 110.0)
      |> Filter.lowPass 2000.0<hertz> 0.7071
      |> Tremolo.tremolo 0.5 (Synth.hertz 6.0)
      |> ModulatedDelay.chorus (sweepOf (float 300 / 48000.0) (float 40 / 48000.0) 2.0) 0.5 0.5
      |> Comb.damped (float 150 / 48000.0) 0.6 7000.0
      |> Echo.echo (float 1200 / 48000.0) 0.4
      |> Reverberation.schroeder Reverberation.storedSettings ]

/// <summary>
/// The outer block lengths a chain is cut at: the short ones, ones that divide nothing, and the reach of every delay and range of the chain with one either side.
/// </summary>
/// <param name="patch">The chain.</param>
/// <returns>The lengths.</returns>
let private cutsOf patch =
    [ 1; 2; 3; 7; 31; 32; 33; 127; 128; 129; 1000; 2999 ] @ reachesOf patch |> List.filter (fun length -> length < 3000) |> List.distinct

/// <summary>
/// Checks that any outer block length renders the same bits as one block.
/// </summary>
[<Fact>]
let ``every effect chain renders the same bits at every outer block length`` () =
    for name, patch in chains do
        let whole = bitsOf (renderedIn 3000L 3000 patch)

        for blockLength in cutsOf patch do
            Assert.True((whole = bitsOf (renderedIn 3000L blockLength patch)), $"{name} at {blockLength}")

/// <summary>
/// Checks that a state taken in the middle and stepped to the end gives the same samples and final state as the straight run.
/// </summary>
[<Fact>]
let ``a state taken in the middle of an effect chain replays to the same end`` () =
    for name, patch in chains do
        let plan = planOfPatch patch
        let workspace = workspaceOf plan
        let straight, _, straightState = renderCuts plan 700 [ 700 ]

        for middle in [ 1; 2; 3; 4; 5; 6; 11; 12; 31; 32; 33; 82; 83; 127; 128; 129; 333; 699 ] do
            let head, _, state = stepBlock plan workspace (initialOf plan) middle
            let tail, _, final = stepBlock plan workspace state (700 - middle)
            Assert.True((bitsOf straight = bitsOf (Array.append head tail)), $"{name} cut at {middle}")
            Assert.True(State.equal straightState final, $"{name} cut at {middle}: the final state differs")

/// <summary>
/// Checks that rendering twice gives the same bits, and that the state a step started from is not changed by it.
/// </summary>
[<Fact>]
let ``an effect chain rendered twice gives the same bits and leaves the starting state as it was`` () =
    for name, patch in chains do
        let plan = planOfPatch patch
        let workspace = workspaceOf plan
        let start = initialOf plan
        let first, _, _ = stepBlock plan workspace start 500
        let second, _, _ = stepBlock plan workspace start 500
        Assert.True((bitsOf first = bitsOf second), $"{name}: twice")
        Assert.True(State.equal start (initialOf plan), $"{name}: the starting state changed")

/// <summary>
/// Checks that a chain with several faulty parameters is built, and that compile reports every one of them together with the others.
/// </summary>
[<Fact>]
let ``a chain with several faulty parameters reports all of them from compile`` () =
    let faulty =
        noise
        |> Echo.delay (float 0 / 48000.0)
        |> Echo.echo (float 100 / 48000.0) Double.NaN
        |> Comb.comb (float 0 / 48000.0) 0.5
        |> Comb.allPass (float (-3) / 48000.0) 0.5
        |> Comb.damped (float 50 / 48000.0) 0.5 (-1.5)
        |> Tremolo.tremolo Double.NaN (Synth.hertz 5.0)
        |> ModulatedDelay.vibrato (sweepOf (float 3 / 48000.0) (float 5 / 48000.0) 2.0)
        |> ModulatedDelay.flanger (sweepOf (float 4 / 48000.0) (float 10 / 48000.0) 2.0) Double.NaN
        |> Reverberation.schroeder
            { CombDelays = [ float 0 / 48000.0; float 100 / 48000.0 ]
              AllPassStages =
                [ { StageDelay = float (-1) / 48000.0
                    StageGain = 0.7 } ]
              DecayLength = float 96000 / 48000.0 }

    let draft =
        { RenderDraft.Patch = faulty
          RateHertz = 48000
          LengthSamples = 1000L
          Moves = []
          Budgets = Budgets.defaults
          EngineVersion = RenderSpecification.engineVersion }

    match RenderSpecification.create draft |> Result.mapError (fun _ -> []) |> Result.bind Compile.compile with
    | Ok _ -> Assert.Fail "a patch with faulty parameters compiled"
    | Error errors ->
        let count isThat = errors |> List.filter isThat |> List.length
        Assert.Equal(3, count (function DelayTooShort _ -> true | _ -> false))
        Assert.Equal(2, count (function DelayTimeRefused _ -> true | _ -> false))
        Assert.Equal(1, count (function PoleRefused _ -> true | _ -> false))
        Assert.Equal(2, count (function RangeTimeRefused _ -> true | _ -> false))
        Assert.Equal(4, count (function ParameterRefused _ -> true | _ -> false))
        Assert.Equal(12, List.length errors)
