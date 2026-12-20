module Fonia.Primitives.Tests.LevelFollowerTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Primitives.Tests.EffectSupport
open Fonia.Vectors

/// <summary>
/// The two detectors, for the tests that run both.
/// </summary>
type private Form =
    | Decoupled
    | Branching

/// <summary>
/// The state of either detector as the tests carry it between calls: the peak (the branching form has none and hands it on
/// unchanged) and the level.
/// </summary>
type private Carried =
    {
        /// The peak of the first stage of the decoupled form.
        FollowedPeak: float32
        /// The smoothed level.
        FollowedLevel: float32
    }

let private startState = { FollowedPeak = 0.0f; FollowedLevel = 0.0f }

let private flushLimit = BitConverter.UInt32BitsToSingle 0x0D800000u

let private roundingUnit = Math.Pow(2.0, -24.0)

/// <summary>
/// A smoothing that must be valid.
/// </summary>
/// <param name="hertz">The sample rate.</param>
/// <param name="seconds">The time constant.</param>
/// <returns>The smoothing.</returns>
let private smoothingOf hertz seconds =
    match SampleRate.create hertz, TimeConstant.create seconds with
    | Ok rate, Ok constant -> Smoothing.create rate constant
    | _ -> failwith "a rate or a time constant of the tests is refused"

/// <summary>
/// The settings with the attack and release of a case at a rate.
/// </summary>
/// <param name="hertz">The sample rate.</param>
/// <param name="attack">The attack time constant in seconds.</param>
/// <param name="release">The release time constant in seconds.</param>
/// <returns>The settings.</returns>
let private settingsOf hertz attack release =
    { FollowerAttack = smoothingOf hertz attack
      FollowerRelease = smoothingOf hertz release }

let private storedSettings = settingsOf 48000 0.002f 0.02f

/// <summary>
/// A block run through the detector of a form, the carried state converted to the form's own state type and back.
/// </summary>
/// <param name="form">The detector.</param>
/// <param name="settings">The settings.</param>
/// <param name="carried">The state before.</param>
/// <param name="source">The levels read.</param>
/// <param name="target">The levels written.</param>
/// <returns>The state after.</returns>
let private runForm form settings carried (source: ReadOnlySpan<float32>) (target: Span<float32>) =
    match form with
    | Decoupled ->
        let after =
            LevelFollower.applyDecoupled settings { DecoupledPeak = carried.FollowedPeak; DecoupledLevel = carried.FollowedLevel } source target

        { FollowedPeak = after.DecoupledPeak; FollowedLevel = after.DecoupledLevel }
    | Branching ->
        let after = LevelFollower.applyBranching settings { BranchingLevel = carried.FollowedLevel } source target
        { carried with FollowedLevel = after.BranchingLevel }

/// <summary>
/// A block followed from a state, whole.
/// </summary>
/// <param name="form">The detector.</param>
/// <param name="settings">The settings.</param>
/// <param name="state">The state before.</param>
/// <param name="source">The levels.</param>
/// <returns>The smoothed levels and the state after.</returns>
let private follow form settings state source =
    let target = Array.zeroCreate (Array.length source)
    let after = runForm form settings state (ReadOnlySpan<float32> source) (Span<float32> target)
    target, after

/// <summary>
/// A block followed in pieces of a length, the state passed from each piece to the next.
/// </summary>
/// <param name="form">The detector.</param>
/// <param name="settings">The settings.</param>
/// <param name="pieceLength">The length of every piece but the last.</param>
/// <param name="source">The levels.</param>
/// <returns>The smoothed levels and the state after the last piece.</returns>
let private followInPieces form settings pieceLength source =
    let target = Array.zeroCreate (Array.length source)

    let state =
        [ 0 .. pieceLength .. Array.length source - 1 ]
        |> List.fold
            (fun state first ->
                let length = min pieceLength (Array.length source - first)
                runForm form settings state (ReadOnlySpan<float32>(source, first, length)) (Span<float32>(target, first, length)))
            startState

    target, state

/// <summary>
/// The bit patterns of a state, for a comparison that tells zeros of different signs apart.
/// </summary>
/// <param name="state">The state.</param>
/// <returns>The patterns of its two numbers.</returns>
let private patternsOfState state = BitConverter.SingleToUInt32Bits state.FollowedPeak, BitConverter.SingleToUInt32Bits state.FollowedLevel

/// <summary>
/// The stored signal of the compressor's tests as float32.
/// </summary>
/// <returns>The 4096 samples.</returns>
let private storedSignal () = (StoredVectors.rows 4096 "signals/levels-4096")[0] |> Array.map float32

/// <summary>
/// The whole compressor of the stored vectors made of the kernels: level, reduction by the curve of threshold -20, ratio 4
/// and knee 6, the follower, the gain, and the product with the signal.
/// </summary>
/// <param name="form">The detector.</param>
/// <param name="settings">The follower's settings.</param>
/// <returns>The compressed signal and the gains.</returns>
let private compressor form settings =
    let signal = storedSignal ()

    let curve =
        match Threshold.create -20.0f, Ratio.create 4.0f, KneeWidth.create 6.0f with
        | Ok level, Ok ratio, Ok width -> GainCurve.make level (Finite ratio) width
        | _ -> failwith "the curve of the stored compressor is refused"

    let levels = Array.zeroCreate (Array.length signal)
    GainCurve.levelsNumbers (ReadOnlySpan<float32> signal) (Span<float32> levels)
    let reductions = Array.zeroCreate (Array.length signal)
    GainCurve.reductionsNumbers curve (ReadOnlySpan<float32> levels) (Span<float32> reductions)
    let smoothed, _ = follow form settings startState reductions
    let gains = Array.zeroCreate (Array.length signal)
    GainCurve.gainsNumbers (ReadOnlySpan<float32> smoothed) (Span<float32> gains)
    Array.map2 (*) signal gains, gains

/// <summary>
/// The largest error of the compressor's outputs and gains against the stored rows, relative to each reference value, and
/// where the worst of each lies.
/// </summary>
/// <param name="form">The detector.</param>
/// <param name="settings">The follower's settings.</param>
/// <param name="vectorName">The stored vector.</param>
/// <returns>The largest relative error of the output and of the gain.</returns>
let private errorsAgainst form settings vectorName =
    let rows = StoredVectors.rows 4096 vectorName
    let outputs, gains = compressor form settings

    let worst produced reference =
        reference
        |> Array.mapi (fun index expected -> abs (widened (Array.item index produced) - expected) / (abs expected + 4.3e-42))
        |> Array.max

    worst outputs rows[0], worst gains rows[1]

/// <summary>
/// The time constant is checked once, by its maker: any finite number above zero is accepted, zero, negatives, infinity and
/// not-a-number are a typed error that carries the number.
/// </summary>
[<Fact>]
let ``the maker of a time constant accepts a finite number above zero and refuses the rest`` () =
    for value in [ 1.4e-45f; 0.002f; 1.0f; Single.MaxValue ] do
        match TimeConstant.create value with
        | Ok(TimeConstant.Seconds kept) -> same value kept
        | Error error -> Assert.Fail $"{value} is refused: %A{error}"

    for value in [ 0.0f; -0.0f; -1.0f; Single.NegativeInfinity; Single.PositiveInfinity; Single.NaN ] do
        match TimeConstant.create value with
        | Error(TimeConstantNotPositive carried) -> same (BitConverter.SingleToUInt32Bits value) (BitConverter.SingleToUInt32Bits carried)
        | Ok _ -> Assert.Fail $"the time constant {value} is accepted"

/// <summary>
/// The coefficient alpha = exp(-1 / (tau fs)) of the smoothing against the double formula for the attack and the release of
/// the stored compressor and for other times and rates, and its complement is one minus it, exactly.
/// </summary>
/// <remarks>
/// Bound written before the run. The exponent x = -1 / (tau fs) is two roundings (the product and the quotient) after the
/// time constant, which is a float32 and exact in the reference; the product with log2(e) rounds the constant (2^-24) and
/// the product (2^-24): at most 4 * 2^-24 of |x| log2(e), which moves alpha by ln 2 times that times alpha. The power
/// kernel's stated error is 1.00 unit in the last place of its result. The sum is the bound; for alpha from one half up one
/// unit in the last place is 2^-24 = 5.96e-8. The complement 1 - alpha is exact for alpha at least a half and rounded once
/// below, 2^-24 of itself at most.
/// </remarks>
[<Fact>]
let ``the smoothing coefficient is exp of minus one over tau fs within the analysed bound`` () =
    for hertz, seconds in [ 48000, 0.002f; 48000, 0.02f; 44100, 0.0005f; 44100, 0.1f; 8000, 1.0f; 96000, 0.0001f; 48000, 0.00001f; 48000, 3.0f ] do
        let (Smoothing.Coefficients(coefficient, complement)) = smoothingOf hertz seconds
        let exponent = -1.0 / (widened seconds * float hertz)
        let reference = Math.Exp exponent
        let bound = StoredVectors.unitInTheLastPlace reference + reference * 0.6932 * 4.0 * roundingUnit * abs exponent * 1.4427
        let error = abs (widened coefficient - reference)

        if not (error <= bound) then
            Assert.Fail $"{hertz} hertz, {seconds} seconds: the coefficient is {coefficient}, {error} from {reference}, above {bound}"

        same (BitConverter.SingleToUInt32Bits(1.0f - coefficient)) (BitConverter.SingleToUInt32Bits complement)

/// <summary>
/// The decoupled detector, the whole compressor against the stored output and gain of `effects/compressor`: the stored
/// signal of 0.05 then 1.0 then 0.05 times a sine, a threshold of -20, a ratio of 4, a knee of 6, 2 ms and 20 ms at 48000.
/// </summary>
/// <remarks>
/// Bound written before the run, in decibels of reduction and then relative to the gain. Reductions are at most V = 15 dB
/// (0.75 * 20); u = 2^-24. The input of the follower is off by e_x: the level (3.82e-7 of its magnitude, at most 23 dB where
/// it matters, plus 8.686 u for the signal rounded to float32) through a slope of at most 0.75, plus the curve's 8 u (20 + 6):
/// e_x = 1.94e-5 dB. The first stage y1 = max(x, aR y1 + (1 - aR) x) is a maximum, which is 1-Lipschitz, of x and a convex
/// combination, so the error of y1 is at most e_x plus (L + dV) / (1 - aR), L the local rounding 2 u V = 1.79e-6 (two
/// products and a sum) and d the error of a coefficient (stated above, 6.3e-8) acting on a difference of at most V:
/// 1 - aR = 1.0411e-3 gives 2.64e-3. The second stage adds (L + dV) / (1 - aA) with 1 - aA = 1.0363e-2: 2.6e-4. In all
/// 2.91e-3 dB, taken as 3.0e-3 dB. The gain 10^(-r/20) moves by ln 10 / 20 = 0.1151 of that: 3.46e-4; the product r * k
/// (2 u of 0.1661 * 15, times ln 2) 2.1e-7 and the power kernel 2^-23 = 1.2e-7: the gain is within 3.5e-4 of itself, relative,
/// and the output, one more product and the float32 signal, within 3.51e-4 of itself, plus the half unit of the smallest
/// subnormal float32 (the stored signal has a sample of -1e-51, which the float32 signal holds as negative zero): the output
/// error is measured over the reference plus 4.3e-42, which adds at most 1.5e-45 to the bound. The stored decoupled and
/// branching gains differ from each other by 0.377.
/// </remarks>
[<Fact>]
let ``the decoupled compressor gives the stored output and gain within the analysed bound`` () =
    let outputError, gainError = errorsAgainst Decoupled storedSettings "effects/compressor"

    if not (gainError <= 3.5e-4) then
        Assert.Fail $"the gain is {gainError} from the stored one, relative, above 3.5e-4"

    if not (outputError <= 3.51e-4) then
        Assert.Fail $"the output is {outputError} from the stored one, relative, above 3.51e-4"

/// <summary>
/// The branching detector, the same whole compressor against `effects/compressor-branching`.
/// </summary>
/// <remarks>
/// Bound written before the run. The one stage F(y, x) = y + phi(x - y) is continuous and piecewise linear with slopes 1 - aA
/// (up) and 1 - aR (down), so the error of the state is at most aR times its last error plus (1 - aA) e_x plus L + dV, a
/// branch chosen differently by the two evaluations costing nothing more: (0.0104 * 1.94e-5 + 1.79e-6 + 9.5e-7) / 1.0411e-3
/// = 2.82e-3 dB, inside the same 3.0e-3 dB, and so the same relative bounds, 3.5e-4 for the gain and 3.51e-4 for the output.
/// </remarks>
[<Fact>]
let ``the branching compressor gives the stored output and gain within the analysed bound`` () =
    let outputError, gainError = errorsAgainst Branching storedSettings "effects/compressor-branching"

    if not (gainError <= 3.5e-4) then
        Assert.Fail $"the gain is {gainError} from the stored one, relative, above 3.5e-4"

    if not (outputError <= 3.51e-4) then
        Assert.Fail $"the output is {outputError} from the stored one, relative, above 3.51e-4"

/// <summary>
/// The bound has the power to tell a wrong follower from the right one: the attack and the release swapped, the other
/// detector, and a release ten percent too long each leave the stored gain by more than the bound.
/// </summary>
[<Fact>]
let ``a planted wrong follower leaves the stored gain by more than the bound`` () =
    let swapped = Decoupled, settingsOf 48000 0.02f 0.002f
    let otherForm = Branching, storedSettings
    let longer = Decoupled, settingsOf 48000 0.002f 0.022f

    for form, wrong in [ swapped; otherForm; longer ] do
        let _, gainError = errorsAgainst form wrong "effects/compressor"
        same true (gainError > 3.5e-4)

/// <summary>
/// The time constant of a step, within one sample: from silence a step up to one reaches one minus 1/e of it after the attack
/// time constant of 96 samples (both detectors), and from one a step down to zero falls to 1/e of it after the release time
/// constant of 960 samples (the branching detector, whose fall is the single smoothing).
/// </summary>
/// <remarks>
/// The exact values are 96 and 960 samples; the crossing of the threshold by a float32 recursion lies on the same sample or
/// the next, because the exact value falls on the boundary and the stated error of the coefficient moves the time by 0.06
/// sample. The tolerance of one sample on either side covers both.
/// </remarks>
[<Fact>]
let ``a step reaches its time constant within one sample`` () =
    let rise = 1.0f - float32 (Math.Exp -1.0)
    let fall = float32 (Math.Exp -1.0)

    for form in [ Decoupled; Branching ] do
        let up, _ = follow form storedSettings startState (Array.create 400 1.0f)
        let crossing = 1 + Array.findIndex (fun value -> value >= rise) up
        same true (crossing >= 95 && crossing <= 97)

    let held = { FollowedPeak = 0.0f; FollowedLevel = 1.0f }
    let down, _ = follow Branching storedSettings held (Array.zeroCreate 1500)
    let crossing = 1 + Array.findIndex (fun value -> value <= fall) down
    same true (crossing >= 959 && crossing <= 961)

/// <summary>
/// The first sample of a step up in the decoupled form is the step itself in the first stage and the attack smoothing of it
/// in the second, and a block of no samples gives the state back.
/// </summary>
[<Fact>]
let ``the first samples and the unused peak are as the equations say`` () =
    let (Smoothing.Coefficients(_, attackComplement)) = smoothingOf 48000 0.002f
    let settings = storedSettings
    let first, afterOne = follow Decoupled settings startState [| 10.0f |]
    same (BitConverter.SingleToUInt32Bits(attackComplement * 10.0f)) (BitConverter.SingleToUInt32Bits first[0])
    same (BitConverter.SingleToUInt32Bits 10.0f) (BitConverter.SingleToUInt32Bits afterOne.FollowedPeak)
    let held = { FollowedPeak = 3.5f; FollowedLevel = 0.25f }
    let none, afterNone = follow Decoupled settings held [||]
    same 0 none.Length
    same (patternsOfState held) (patternsOfState afterNone)

/// <summary>
/// A block cut anywhere gives the same bits and the same final state, for both detectors, at the stored settings and at
/// another, over the stored input of the hash and a long run; a run from the middle with the state of the first half is the
/// second half of the whole; and the target may be the source.
/// </summary>
[<Fact>]
let ``any cut into blocks gives the same bits and the same final state`` () =
    let input = storedInput "level-follower"
    same true (input.Length >= 4096)

    for form in [ Decoupled; Branching ] do
        for settings in [ storedSettings; settingsOf 44100 0.0005f 0.1f ] do
            let whole, wholeState = follow form settings startState input

            for pieceLength in [ 1; 2; 3; 7; 64; 1000; 4095; 4096 ] do
                let pieces, pieceState = followInPieces form settings pieceLength input
                same (patternsOf whole) (patternsOf pieces)
                same (patternsOfState wholeState) (patternsOfState pieceState)

            let half = input.Length / 2
            let _, middle = follow form settings startState input[.. half - 1]
            let rest, restState = follow form settings middle input[half..]
            same (patternsOf whole[half..]) (patternsOf rest)
            same (patternsOfState wholeState) (patternsOfState restState)
            let inPlace = Array.copy input
            let inPlaceState = runForm form settings startState (ReadOnlySpan<float32> inPlace) (Span<float32> inPlace)
            same (patternsOf whole) (patternsOf inPlace)
            same (patternsOfState wholeState) (patternsOfState inPlaceState)

/// <summary>
/// The cut-off of ADR-0009 at each write of the state: a number whose magnitude is below 2^-100 is written as positive zero
/// whatever its sign, in both detectors and in both states; and a long decay runs down to exact zero, never through a
/// subnormal number.
/// </summary>
/// <remarks>
/// Built by hand: a state of -1e-31 or 1e-31 with an input of zero gives c * 1e-31 + 0, below 2^-100 = 7.9e-31, so the
/// written state is positive zero in the bits. A decay from one with an input of zero in the decoupled form runs
/// 80 000 samples (the closed form needs ln(2^100) / (1 - aR) = 66 500 for the first stage); every sample written is zero or
/// at least 2^-100 in magnitude and the last is positive zero.
/// </remarks>
[<Fact>]
let ``a state below the cut-off is written as positive zero and a decay ends at zero`` () =
    for form in [ Decoupled; Branching ] do
        for tiny in [ 1.0e-31f; -1.0e-31f ] do
            let held = { FollowedPeak = tiny; FollowedLevel = tiny }
            let written, after = follow form storedSettings held [| 0.0f |]
            same 0u (BitConverter.SingleToUInt32Bits written[0])
            same 0u (BitConverter.SingleToUInt32Bits after.FollowedLevel)

            if form = Decoupled then
                same 0u (BitConverter.SingleToUInt32Bits after.FollowedPeak)

        let decay, last = follow form storedSettings { FollowedPeak = 1.0f; FollowedLevel = 1.0f } (Array.zeroCreate 80000)

        for value in decay do
            same true (value = 0.0f || abs value >= flushLimit)

        same 0u (BitConverter.SingleToUInt32Bits decay[decay.Length - 1])
        same 0u (BitConverter.SingleToUInt32Bits last.FollowedLevel)

/// <summary>
/// Each detector at each settings gives its stored hash over the stored input, whole and in pieces of seven samples with
/// the state passed; the hashes come from an independent float32 evaluation in Python, the coefficients through the power
/// kernel's own evaluation.
/// </summary>
[<Fact>]
let ``each detector gives its stored hash over the stored input`` () =
    let input = storedInput "level-follower"
    same 4096 input.Length

    for form, name in [ Decoupled, "decoupled"; Branching, "branching" ] do
        for settings, case in [ storedSettings, "a"; settingsOf 44100 0.0005f 0.1f, "b" ] do
            let whole, _ = follow form settings startState input
            StoredHash.expectHash (storedHash $"level-follower-{name}-{case}") whole
            let pieces, _ = followInPieces form settings 7 input
            StoredHash.expectHash (storedHash $"level-follower-{name}-{case}") pieces
