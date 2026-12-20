module Fonia.Patch.Tests.NewPrimitiveValidationTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

/// <summary>
/// The patch of a noise source through one node of one source, a table of two nodes with the primitive at index one.
/// </summary>
/// <param name="prim">The primitive, of one source.</param>
/// <returns>The patch.</returns>
let private throughOne prim =
    settled
        { Draft.Inputs = 0
          Outputs = [ 1 ]
          Nodes = [ node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []; node prim [ 0 ] ] }

/// <summary>
/// The patch of a noise source written into a modulated delay whose position is a constant: the constant, the noise and the delay, in that order.
/// </summary>
/// <param name="least">The least delay.</param>
/// <param name="greatest">The greatest delay.</param>
/// <returns>The patch.</returns>
let private modulatedWith least greatest =
    settled
        { Draft.Inputs = 0
          Outputs = [ 2 ]
          Nodes =
            [ node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []
              node (Prim.Constant(real32 100.0f)) []
              node (Prim.ModulatedDelay(key "m", real64 (float least / 48000.0), real64 (float greatest / 48000.0))) [ 0; 1 ] ] }

/// <summary>
/// The faults a patch is refused with, which it must be.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The faults.</returns>
let private refused patch = faultsOf (compiled patch)

let private highest = BiquadCoefficients.highestCutOffFraction * 48000.0

/// <summary>
/// A biquad node of a kind.
/// </summary>
/// <param name="kind">The kind.</param>
/// <returns>The primitive.</returns>
let private biquadOf kind = Prim.Biquad(key "q", BiquadResponse.ofKind kind)

/// <summary>
/// A cut-off, a quality or a gain outside the maker's range is refused with its facts, all at once and in the maker's order.
/// </summary>
[<Fact>]
let ``a biquad out of range is refused with every fault of its parameters`` () =
    same
        [ BiquadRefused(1, [ CutOffOutsideRange(30000.0, highest); QualityOutsideRange(0.0, 0.001, 1000.0) ]) ]
        (refused (throughOne (biquadOf (Lowpass(30000.0, 0.0)))))

    same
        [ BiquadRefused(1, [ CutOffOutsideRange(-1.0, highest); QualityOutsideRange(1001.0, 0.001, 1000.0); GainOutsideRange(121.0, 120.0) ]) ]
        (refused (throughOne (biquadOf (Peaking(-1.0, 1001.0, 121.0)))))

    same [ BiquadRefused(1, [ GainOutsideRange(-120.5, 120.0) ]) ] (refused (throughOne (biquadOf (Lowshelf(200.0, -120.5)))))

    match refused (throughOne (biquadOf (Highpass(Double.NaN, Double.NaN)))) with
    | [ BiquadRefused(1, [ CutOffOutsideRange(cutOff, _); QualityOutsideRange(quality, _, _) ]) ] ->
        Assert.True(Double.IsNaN cutOff && Double.IsNaN quality)
    | other -> Assert.Fail $"a not-a-number is refused wrongly: %A{other}"

/// <summary>
/// The edges of every parameter's range pass.
/// </summary>
[<Fact>]
let ``the edges of a biquad's ranges are accepted`` () =
    for kind in
        [ Lowpass(0.0, 0.001)
          Highpass(highest, 1000.0)
          Notch(1.0, 0.7)
          Peaking(1000.0, 0.7, 120.0)
          Peaking(1000.0, 0.7, -120.0)
          Lowshelf(highest, -120.0)
          Highshelf(0.0, 120.0) ] do
        same [] (match compiled (throughOne (biquadOf kind)) with Ok _ -> [] | Error faults -> faults)

/// <summary>
/// A range of delays the read could leave is refused with the range's own fault.
/// </summary>
[<Fact>]
let ``a modulated delay's range is refused with its fact`` () =
    same [ DelayRangeRefused(2, LeastBelowOne 0.5f) ] (refused (modulatedWith 0.5f 100.0f))
    same [ DelayRangeRefused(2, LeastBelowOne 0.0f) ] (refused (modulatedWith 0.0f 100.0f))
    same [ DelayRangeRefused(2, GreatestBelowLeast(10.0f, 5.0f)) ] (refused (modulatedWith 10.0f 5.0f))
    same [ DelayRangeRefused(2, GreatestBeyondLimit 20000000.0f) ] (refused (modulatedWith 1.0f 20000000.0f))

    same [ RangeTimeRefused(2, TimeNotNumber) ] (refused (modulatedWith Single.NaN 100.0f))

/// <summary>
/// The smallest and the largest range, and a range of one sample, are accepted.
/// </summary>
[<Fact>]
let ``the edges of a modulated delay's range are accepted`` () =
    let roomy = { Budgets.defaults with MostDelaySamples = 20000000 }

    for least, greatest in [ 1.0f, 1.0f; 1.0f, 2.0f; 96.5f, 100.25f; 1.0f, 16777216.0f ] do
        let draft = { draftFor (modulatedWith least greatest) with Budgets = roomy }
        same [] (match Compile.compile (specificationOf draft) with Ok _ -> [] | Error faults -> faults)

/// <summary>
/// A cut-off of zero or less, at or above half the rate, with a pole of one, an infinity or not a number is refused with the hertz and the rate (rule R9).
/// </summary>
[<Fact>]
let ``a one-pole whose cut-off is out of range is refused with the hertz and the rate`` () =
    for hertz in [ 0.0f; -0.0f; -0.1f; 24000.0f; 24000.5f; 1e30f; 1e-6f; Single.PositiveInfinity; Single.NegativeInfinity ] do
        same [ PoleRefused(1, HertzHasNoPole(hertz, rateOf 48000)) ] (refused (throughOne (Prim.OnePole(key "p", real32 hertz))))

    match refused (throughOne (Prim.OnePole(key "p", real32 Single.NaN))) with
    | [ PoleRefused(1, HertzHasNoPole(hertz, rate)) ] ->
        Assert.True(Single.IsNaN hertz)
        same (rateOf 48000) rate
    | other -> Assert.Fail $"a not-a-number is refused wrongly: %A{other}"

    for hertz in [ 0.001f; 0.9f; 9197.675f; BitConverter.UInt32BitsToSingle 0x46BB7FFFu ] do
        Assert.True((compiled (throughOne (Prim.OnePole(key "p", real32 hertz)))).IsOk)

/// <summary>
/// A bit depth below one or above twenty-four is refused with the number; one and twenty-four are accepted.
/// </summary>
[<Fact>]
let ``a quantiser's depth is refused outside one to twenty-four bits`` () =
    same [ BitDepthRefused(1, BitsBelowOne 0) ] (refused (throughOne (Prim.Quantiser 0)))
    same [ BitDepthRefused(1, BitsBelowOne Int32.MinValue) ] (refused (throughOne (Prim.Quantiser Int32.MinValue)))
    same [ BitDepthRefused(1, BitsAboveTwentyFour 25) ] (refused (throughOne (Prim.Quantiser 25)))

    for bits in [ 1; 8; 24 ] do
        Assert.True((compiled (throughOne (Prim.Quantiser bits))).IsOk)

/// <summary>
/// A hold of a period below one sample is refused with the number; one sample is accepted.
/// </summary>
[<Fact>]
let ``a hold's period is refused below one sample`` () =
    same [ HoldTooShort(1, 48000, 0.0) ] (refused (throughOne (Prim.Hold(key "h", real64 0.0))))

    same
        [ HoldTimeRefused(1, TimeNegative (-3.0 / 48000.0)) ]
        (refused (throughOne (Prim.Hold(key "h", real64 (-3.0 / 48000.0)))))

    for period in [ 1; 5; 64 ] do
        Assert.True((compiled (throughOne (Prim.Hold(key "h", real64 (float period / 48000.0))))).IsOk)

/// <summary>
/// Each time constant of a follower that is not above zero is refused, the attack first, both at once.
/// </summary>
[<Fact>]
let ``a follower's times are refused when they are not positive`` () =
    same
        [ TimeConstantRefused(1, AttackTime, TimeConstantNotPositive 0.0f)
          TimeConstantRefused(1, ReleaseTime, TimeConstantNotPositive -1.0f) ]
        (refused (throughOne (Prim.LevelFollower(key "f", Decoupled, real32 0.0f, real32 -1.0f))))

    same
        [ TimeConstantRefused(1, ReleaseTime, TimeConstantNotPositive 0.0f) ]
        (refused (throughOne (Prim.LevelFollower(key "f", Branching, real32 0.002f, real32 0.0f))))

    for form in [ Decoupled; Branching ] do
        Assert.True((compiled (throughOne (Prim.LevelFollower(key "f", form, real32 0.002f, real32 0.02f)))).IsOk)

/// <summary>
/// The threshold, the ratio and the knee of a gain curve are each refused with their facts, all at once; a limiter has no ratio to refuse.
/// </summary>
[<Fact>]
let ``a gain curve out of range is refused with every fault`` () =
    same
        [ ThresholdRefused(1, ThresholdOutsideRange 2000.0f)
          RatioRefused(1, RatioOutsideRange 0.5f)
          KneeRefused(1, KneeOutsideRange -1.0f) ]
        (refused (throughOne (Prim.GainCurve(real32 2000.0f, RatioSetting.finite 0.5f, real32 -1.0f))))

    same
        [ ThresholdRefused(1, ThresholdOutsideRange -1000.5f); KneeRefused(1, KneeOutsideRange 1000.5f) ]
        (refused (throughOne (Prim.GainCurve(real32 -1000.5f, RatioSetting.Limiting, real32 1000.5f))))

    for threshold, ratio, knee in
        [ -1000.0f, RatioSetting.finite 1.0f, 0.0f
          1000.0f, RatioSetting.Limiting, 1000.0f
          -20.0f, RatioSetting.finite Single.MaxValue, 6.0f ] do
        Assert.True((compiled (throughOne (Prim.GainCurve(real32 threshold, ratio, real32 knee)))).IsOk)

/// <summary>
/// The shaper, the two decibel conversions and the curves of the ratio take no parameter that can be wrong: they always compile.
/// </summary>
[<Fact>]
let ``nodes without a range to break compile`` () =
    for prim in
        [ Prim.Shaper HyperbolicTangentCurve
          Prim.Shaper RationalCurve
          Prim.Shaper CubicCurve
          Prim.Shaper HardClipCurve
          Prim.DecibelLevel
          Prim.DecibelGain ] do
        Assert.True((compiled (throughOne prim)).IsOk)

/// <summary>
/// Every fault of every node is reported at once, in the order of the nodes, and with the faults of the budgets after.
/// </summary>
[<Fact>]
let ``the faults of several new nodes are all reported in the order of the table`` () =
    let patch =
        settled
            { Draft.Inputs = 0
              Outputs = [ 5 ]
              Nodes =
                [ node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []
                  node (Prim.OnePole(key "p", real32 -2.0f)) [ 0 ]
                  node (Prim.Quantiser 0) [ 1 ]
                  node (Prim.Hold(key "h", real64 0.0)) [ 2 ]
                  node (biquadOf (Lowpass(-5.0, 0.7))) [ 3 ]
                  node (Prim.GainCurve(real32 0.0f, RatioSetting.finite 0.0f, real32 0.0f)) [ 4 ] ] }

    same
        [ PoleRefused(1, HertzHasNoPole(-2.0f, rateOf 48000))
          BitDepthRefused(2, BitsBelowOne 0)
          HoldTooShort(3, 48000, 0.0)
          BiquadRefused(4, [ CutOffOutsideRange(-5.0, highest) ])
          RatioRefused(5, RatioOutsideRange 0.0f) ]
        (refused patch)

/// <summary>
/// The faults of a new node come with the faults of the patch's ports and of the old nodes, all in one list.
/// </summary>
[<Fact>]
let ``a new node's fault comes with the others of the patch`` () =
    let patch =
        settled
            { Draft.Inputs = 0
              Outputs = [ 1; 2; 1 ]
              Nodes =
                [ node (Prim.Sine(key "s", Tuning.Steady(real64 99999.0))) []
                  node (Prim.Quantiser 30) [ 0 ]
                  node (Prim.Hold(key "h", real64 (1.0 / 48000.0))) [ 0 ] ] }

    same
        [ TooManyOutputs(3, Validation.mostOutputs)
          ParameterRefused(
              0,
              { Parameter = Parameter.whole Frequency
                Found = 99999.0
                Violation = AboveHighest 24000.0 }
          )
          BitDepthRefused(1, BitsAboveTwentyFour 30) ]
        (refused patch)

/// <summary>
/// A modulated delay whose written source depends on its own read is a legal loop, and the fault of its range is still reported.
/// </summary>
[<Fact>]
let ``a loop through a modulated delay's written source is accepted and its range is still checked`` () =
    let loop least =
        settled
            { Draft.Inputs = 0
              Outputs = [ 4 ]
              Nodes =
                [ node (Prim.Noise(NoiseKey.ofSeed 1UL 2UL)) []
                  node (Prim.Constant(real32 100.0f)) []
                  node (Prim.ModulatedDelay(key "m", real64 (float least / 48000.0), real64 (160.0 / 48000.0))) [ 4; 1 ]
                  node (Prim.Gain(real32 0.5f)) [ 2 ]
                  node Prim.Add [ 0; 3 ] ] }

    Assert.True((compiled (loop 32.0f)).IsOk)
    same [ DelayRangeRefused(2, LeastBelowOne 0.25f) ] (refused (loop 0.25f))
