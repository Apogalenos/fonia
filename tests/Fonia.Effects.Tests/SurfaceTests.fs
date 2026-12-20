module Fonia.Effects.Tests.SurfaceTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Effects
open Fonia.Synth

/// <summary>
/// Fails the test unless two patches are one canonical table with one hash.
/// </summary>
/// <param name="expected">The patch built by hand.</param>
/// <param name="actual">The patch built with the surface.</param>
let private same expected actual =
    Assert.True((expected = actual), $"tables differ:\n{Print.patch expected}\n{Print.patch actual}")
    Assert.Equal(PatchHash.hash expected, PatchHash.hash actual)

let private source = Synth.noise 7UL

let private settings =
    { LevelSettings.ThresholdDecibels = -20.0
      KneeDecibels = 6.0
      AttackSeconds = 0.002
      ReleaseSeconds = 0.02
      Detector = Decoupled }

/// <summary>
/// The side chain of a compressor made by hand: the level in decibels, the curve, the follower and the gain of the reduction.
/// </summary>
/// <param name="ratio">The ratio setting.</param>
/// <param name="form">The detector.</param>
/// <returns>The patch with one input and one output, the gain.</returns>
let private gainByHand ratio form =
    Patch.decibelLevel
    |> fun level -> Operators.sequence level (Patch.gainCurve -20.0f ratio 6.0f)
    |> fun curve -> Operators.sequence curve (Patch.levelFollower (key "follower") form 0.002f 0.02f)
    |> fun followed -> Operators.sequence followed Patch.decibelGain

/// <summary>
/// A compressor made by hand: the signal split into itself and the side chain, then their product.
/// </summary>
/// <param name="ratio">The ratio setting.</param>
/// <param name="form">The detector.</param>
/// <param name="patch">The patch compressed.</param>
/// <returns>The patch.</returns>
let private compressorByHand ratio form patch =
    let split = Operators.split Patch.wire (Operators.alongside Patch.wire (gainByHand ratio form))
    Operators.sequence patch (Operators.sequence split Patch.multiply)

/// <summary>
/// Checks that a shaper is the shaper node of its curve, for each of the four curves, the hard clip included.
/// </summary>
[<Fact>]
let ``a shaper is the shaper node of its curve for each curve`` () =
    for curve in [ HyperbolicTangentCurve; RationalCurve; CubicCurve; HardClipCurve ] do
        same (Operators.sequence source (Patch.shaper curve)) (source |> Distortion.shape curve)

/// <summary>
/// Checks that the four curves give four different patches.
/// </summary>
[<Fact>]
let ``the four soft clips are four different patches`` () =
    let hashes =
        [ HyperbolicTangentCurve; RationalCurve; CubicCurve; HardClipCurve ]
        |> List.map (fun curve -> PatchHash.hash (source |> Distortion.shape curve))

    Assert.Equal(4, List.length (List.distinct hashes))

/// <summary>
/// Checks that the fixed state-variable stages take a cut-off in hertz and are the node over a constant of that many hertz, and that the same hertz is the same patch at any rate: the patch holds no rate.
/// </summary>
[<Fact>]
let ``the fixed state-variable stages are the node over a constant in hertz`` () =
    let byHand output =
        Operators.sequence
            (Operators.alongside source (Patch.constant 4800.0f))
            (Patch.stateVariableFilter (key "state-variable") output 2.0)

    same (byHand LowPassOutput) (source |> StateVariable.lowPass 4800.0<hertz> 2.0)
    same (byHand BandPassOutput) (source |> StateVariable.bandPass 4800.0<hertz> 2.0)
    same (byHand HighPassOutput) (source |> StateVariable.highPass 4800.0<hertz> 2.0)

/// <summary>
/// Checks that the swept state-variable stages take a patch of hertz and are the node over that patch.
/// </summary>
[<Fact>]
let ``the swept state-variable stages take a patch of hertz`` () =
    let hertz = Patch.ramp (Synth.line 0.0 (float 1000 / 48000.0) 480.0 9600.0)

    let byHand output =
        Operators.sequence (Operators.alongside source hertz) (Patch.stateVariableFilter (key "state-variable") output 3.0)

    same (byHand LowPassOutput) (source |> StateVariable.sweptLowPass hertz 3.0)
    same (byHand BandPassOutput) (source |> StateVariable.sweptBandPass hertz 3.0)
    same (byHand HighPassOutput) (source |> StateVariable.sweptHighPass hertz 3.0)

/// <summary>
/// Checks that a bit crusher is the quantiser and then the hold.
/// </summary>
[<Fact>]
let ``a bit crusher is the quantiser and then the hold`` () =
    same
        (Operators.sequence source (Operators.sequence (Patch.quantiser 6) (Patch.hold (key "hold") (float 5 / 48000.0))))
        (source |> Distortion.bitCrush 6 (float 5 / 48000.0))

/// <summary>
/// Checks that the gain computer is the side chain alone, for each detector.
/// </summary>
[<Fact>]
let ``the gain computer is the side chain of the compressor for each detector`` () =
    for form in [ Decoupled; Branching ] do
        same
            (Operators.sequence source (gainByHand (RatioSetting.finite 4.0f) form))
            (source |> Dynamics.gainComputer (RatioSetting.finite 4.0f) { settings with Detector = form })

/// <summary>
/// Checks that a compressor is the signal times the gain of its side chain, for each detector.
/// </summary>
[<Fact>]
let ``a compressor is the signal times the gain of its side chain for each detector`` () =
    for form in [ Decoupled; Branching ] do
        same
            (compressorByHand (RatioSetting.finite 4.0f) form source)
            (source |> Dynamics.compress 4.0 { settings with Detector = form })

/// <summary>
/// Checks that the compressor is the node layout a draft states node by node.
/// </summary>
[<Fact>]
let ``a compressor of an input has the nodes of the reference table`` () =
    let reference =
        settled
            { Draft.Inputs = 1
              Outputs = [ 5 ]
              Nodes =
                [ node (Prim.Input 0) []
                  node Prim.DecibelLevel [ 0 ]
                  node (Prim.GainCurve(real32 -20.0f, RatioSetting.finite 4.0f, real32 6.0f)) [ 1 ]
                  node (Prim.LevelFollower(key "follower", Decoupled, real32 0.002f, real32 0.02f)) [ 2 ]
                  node Prim.DecibelGain [ 3 ]
                  node Prim.Multiply [ 0; 4 ] ] }

    same reference (Patch.wire |> Dynamics.compress 4.0 settings)

/// <summary>
/// Checks that a limiter is the compressor at the ratio without limit, a case and not a large number.
/// </summary>
[<Fact>]
let ``a limiter is the compressor at the ratio without limit and not at a large ratio`` () =
    same (compressorByHand RatioSetting.Limiting Decoupled source) (source |> Dynamics.limit settings)
    Assert.True(
        (PatchHash.hash (source |> Dynamics.compress (float Single.MaxValue) settings)
         <> PatchHash.hash (source |> Dynamics.limit settings))
    )

/// <summary>
/// Checks that each of the nine filters is the biquad of its kind with exactly the parameters it uses.
/// </summary>
[<Fact>]
let ``each of the nine filters is the biquad of its kind`` () =
    let cutOff = 1200.0<hertz>
    let biquad kind = Operators.sequence source (Patch.biquad (key "biquad") kind)

    same (biquad (Lowpass(1200.0, 0.7071))) (source |> Filter.lowPass cutOff 0.7071)
    same (biquad (Highpass(1200.0, 0.7071))) (source |> Filter.highPass cutOff 0.7071)
    same (biquad (BandpassSkirt(1200.0, 2.0))) (source |> Filter.bandPassSkirt cutOff 2.0)
    same (biquad (BandpassPeak(1200.0, 2.0))) (source |> Filter.bandPassPeak cutOff 2.0)
    same (biquad (Notch(1200.0, 4.0))) (source |> Filter.notch cutOff 4.0)
    same (biquad (Allpass(1200.0, 0.5))) (source |> Filter.allPass cutOff 0.5)
    same (biquad (Peaking(1200.0, 1.5, 6.0))) (source |> Filter.peaking cutOff 1.5 6.0)
    same (biquad (Lowshelf(1200.0, -3.0))) (source |> Filter.lowShelf cutOff -3.0)
    same (biquad (Highshelf(1200.0, 4.5))) (source |> Filter.highShelf cutOff 4.5)

/// <summary>
/// Checks that two filters in a chain are two nodes with keys by their copy numbers, and that the chain is one table however it is evaluated.
/// </summary>
[<Fact>]
let ``two filters of one kind are two biquads with their own keys`` () =
    let chain = source |> Filter.lowPass 500.0<hertz> 0.7 |> Filter.lowPass 500.0<hertz> 0.7
    let biquadKeys =
        Patch.nodes chain
        |> List.choose (fun each -> match each.Prim with Prim.Biquad(owner, _) -> Some owner | _ -> None)

    Assert.Equal(2, List.length (List.distinct biquadKeys))
    same chain (source |> Filter.lowPass 500.0<hertz> 0.7 |> Filter.lowPass 500.0<hertz> 0.7)

/// <summary>
/// Checks that piping stages one after another is the composition of the stages.
/// </summary>
[<Fact>]
let ``piping the stages one by one is piping their composition`` () =
    let crush = Distortion.bitCrush 8 (float 3 / 48000.0)
    let clip = Distortion.shape CubicCurve
    let squeeze = Dynamics.compress 3.0 settings
    let tone = Filter.highPass 80.0<hertz> 0.7071

    same (source |> tone |> crush |> squeeze |> clip) (source |> (tone >> crush >> squeeze >> clip))

/// <summary>
/// Checks that a chain with faulty parameters is built and that compile reports every one of them together.
/// </summary>
[<Fact>]
let ``a chain with several faulty parameters reports all of them from compile`` () =
    let faulty =
        source
        |> Filter.lowPass 30000.0<hertz> 0.7
        |> Filter.highPass 100.0<hertz> 0.0
        |> Distortion.bitCrush 0 (float 0 / 48000.0)
        |> Dynamics.compress 0.5
            { settings with
                ThresholdDecibels = Double.NaN
                KneeDecibels = -1.0
                AttackSeconds = -1.0
                ReleaseSeconds = Double.NaN }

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
        Assert.Equal(2, count (function BiquadRefused _ -> true | _ -> false))
        Assert.Equal(1, count (function BitDepthRefused _ -> true | _ -> false))
        Assert.Equal(1, count (function HoldTooShort _ -> true | _ -> false))
        Assert.Equal(1, count (function ThresholdRefused _ -> true | _ -> false))
        Assert.Equal(1, count (function RatioRefused _ -> true | _ -> false))
        Assert.Equal(1, count (function KneeRefused _ -> true | _ -> false))
        Assert.Equal(2, count (function TimeConstantRefused _ -> true | _ -> false))
        Assert.Equal(9, List.length errors)
