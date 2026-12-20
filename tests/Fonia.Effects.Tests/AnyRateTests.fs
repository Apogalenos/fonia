module Fonia.Effects.Tests.AnyRateTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Effects
open Fonia.Synth
open Fonia.Patch.Tests.DraftSupport
open Fonia.Render.Tests.RenderSupport

let private pinnedRates = [ 44100; 48000; 88200; 96000; 192000 ]

let private drawnRates =
    Gen.choose (0, 1000000)
    |> Gen.map (fun step -> int (4000.0 * Math.Pow(500.0, float step / 1000000.0)))

/// <summary>
/// The amplitude of a tone of a whole number of samples to the period in a stretch of a signal, by the projection on the tone's own sine and cosine.
/// </summary>
/// <param name="period">The samples to a period of the tone.</param>
/// <param name="from">The first sample of the stretch.</param>
/// <param name="signal">The samples.</param>
/// <returns>The amplitude, over the longest whole number of periods in the stretch from the sample.</returns>
let private amplitudeOfTone period from signal =
    let count = (Array.length signal - from) / period * period
    let angle index = 2.0 * Math.PI * float (index % period) / float period

    let sine = seq { 0 .. count - 1 } |> Seq.sumBy (fun index -> float signal[from + index] * sin (angle index))
    let cosine = seq { 0 .. count - 1 } |> Seq.sumBy (fun index -> float signal[from + index] * cos (angle index))
    2.0 * sqrt (sine * sine + cosine * cosine) / float count

let private kindsWithGainAtCutOff =
    [ "low-pass", (fun cutOff quality -> Lowpass(cutOff, quality)), (fun quality -> quality)
      "high-pass", (fun cutOff quality -> Highpass(cutOff, quality)), (fun quality -> quality)
      "band-pass skirt", (fun cutOff quality -> BandpassSkirt(cutOff, quality)), (fun quality -> quality)
      "band-pass peak", (fun cutOff quality -> BandpassPeak(cutOff, quality)), (fun _ -> 1.0)
      "notch", (fun cutOff quality -> Notch(cutOff, quality)), (fun _ -> 0.0)
      "all-pass", (fun cutOff quality -> Allpass(cutOff, quality)), (fun _ -> 1.0) ]

/// <summary>
/// Checks that a filter written with a cut-off in hertz has, at that cut-off, the gain its kind has there in closed form, whatever the rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <remarks>
/// The rates drawn run from 4000 hertz (a cut-off of a hundredth of the rate is 40 hertz and a period of the tone that measures it is 100 samples) to 2000000 hertz (the highest at which the renders of a few thousand samples finish in a moment), spread evenly in the logarithm. The kinds whose gain at their own cut-off is known in closed form are the low-pass, the high-pass and the band-pass of skirt gain (the quality there), the band-pass of peak gain and the all-pass (one) and the notch (zero). The cut-off is a fraction of the rate with a whole number of samples to its period (1/100, 1/20, 1/8, 1/5, 1/4, 1/3 of the rate), so the tone that measures it is exact over whole periods; it is written in hertz as that fraction times the rate. The tone is rendered through the filter and the amplitude is read over whole periods after 4000 samples, when every transient of a quality up to 2 at a cut-off of a hundredth of the rate is gone (its time constant is under 70 samples). The bound is `2 * 10^-3` absolute, written before the run: the coefficients are narrowed to single precision once, a relative error of `6 * 10^-8` in each, which moves the response at the cut-off by at most four times that over the square of the angular cut-off (`3.9 * 10^-3` at a hundredth), a few `10^-5`; the rest is the ten-thousandth of the tone's own drift (the phase increment is rounded to a step of `2^-32` of a turn).
/// </remarks>
let private gainAtCutOffIsTheKindsOwn rate =
    for name, kind, expected in kindsWithGainAtCutOff do
        for quality in [ 0.5; 0.7071067811865476; 2.0 ] do
            for period in [ 100; 20; 8; 5; 4; 3 ] do
                let cutOff = float rate / float period
                let tone = Patch.sine (key "t") (steady cutOff)
                let filtered = Operators.sequence tone (Patch.biquad (key "f") (kind cutOff quality))
                let signal = renderedAtRate rate 6000 filtered
                let found = amplitudeOfTone period 4000 signal
                let gain = expected quality

                if not (abs (found - gain) <= 2e-3) then
                    Assert.Fail $"the {name} at {cutOff} hertz of {rate} hertz (quality {quality}) has gain {found} at its cut-off, not {gain}"

/// <summary>
/// The cookbook filters have, at their own cut-off, the gain of their kind at the five pinned rates.
/// </summary>
[<Fact>]
let ``the cookbook filters have their own gain at their cut-off at the pinned rates`` () =
    for rate in pinnedRates do
        gainAtCutOffIsTheKindsOwn rate

/// <summary>
/// The cookbook filters have, at their own cut-off, the gain of their kind at rates drawn across a wide range.
/// </summary>
[<Property(MaxTest = 12)>]
let ``the cookbook filters have their own gain at their cut-off at any rate`` () =
    Prop.forAll (Arb.fromGen drawnRates) (fun rate ->
        gainAtCutOffIsTheKindsOwn rate
        true)

let private allKinds =
    [ (fun cutOff quality -> Lowpass(cutOff, quality))
      (fun cutOff quality -> Highpass(cutOff, quality))
      (fun cutOff quality -> BandpassSkirt(cutOff, quality))
      (fun cutOff quality -> BandpassPeak(cutOff, quality))
      (fun cutOff quality -> Notch(cutOff, quality))
      (fun cutOff quality -> Allpass(cutOff, quality))
      (fun cutOff quality -> Peaking(cutOff, quality, 6.0))
      (fun cutOff quality -> Peaking(cutOff, quality, -9.0))
      (fun cutOff _ -> Lowshelf(cutOff, 6.0))
      (fun cutOff _ -> Highshelf(cutOff, -9.0)) ]

/// <summary>
/// Checks that the impulse response of every cookbook kind at every cut-off from a two-hundredth to 0.45 of the rate is finite, bounded and dies away, whatever the rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <remarks>
/// Stable means the response to a unit impulse decays: after 20000 samples nothing above `10^-6` remains, and at no sample is it above 64 (the largest gain of a kind here is under 4 and a response of this quality sums to under 16 times that). The slowest pole at a two-hundredth of the rate with quality 2 has a radius of about `1 - 0.0079`, which is `e^-157` after 20000 samples.
/// </remarks>
let private everyKindIsStable rate =
    let impulse = Array.init 20000 (fun index -> if index = 0 then 1.0f else 0.0f)

    for kind in allKinds do
        for fraction in [ 0.005; 0.02; 0.1; 0.25; 0.4; 0.45 ] do
            for quality in [ 0.5; 0.7071067811865476; 2.0 ] do
                let cutOff = fraction * float rate
                let patch = Operators.sequence (Patch.sampleSource (Clip.ofSamples rate impulse)) (Patch.biquad (key "f") (kind cutOff quality))
                let response = renderedAtRate rate 20000 patch
                let largest = response |> Array.map (float >> abs) |> Array.max
                let tail = response[19000..] |> Array.map (float >> abs) |> Array.max

                if not (Array.forall Single.IsFinite response && largest <= 64.0 && tail <= 1e-6) then
                    Assert.Fail $"%A{kind cutOff quality} at {rate} hertz is not stable: largest {largest}, tail {tail}"

/// <summary>
/// Every cookbook kind is stable and bounded at the five pinned rates.
/// </summary>
[<Fact>]
let ``every cookbook filter is stable and bounded at the pinned rates`` () =
    for rate in pinnedRates do
        everyKindIsStable rate

/// <summary>
/// Every cookbook kind is stable and bounded at rates drawn across a wide range.
/// </summary>
[<Property(MaxTest = 10)>]
let ``every cookbook filter is stable and bounded at any rate`` () =
    Prop.forAll (Arb.fromGen drawnRates) (fun rate ->
        everyKindIsStable rate
        true)

/// <summary>
/// Checks that the state-variable filter written with a cut-off in hertz has the gain of a second-order low-pass and high-pass at that cut-off, the quality, whatever the rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <remarks>
/// As for the cookbook filters: the trapezoidal filter is prewarped at its cut-off, so its gain there is the quality for the low-pass and the high-pass; the bound is `2 * 10^-3`, as the narrowing of the warp to single precision is the same size of error.
/// </remarks>
let private stateVariableGainAtCutOff rate =
    for name, stage, expected in
        [ "low-pass", (fun cutOff quality -> StateVariable.lowPass (cutOff * 1.0<hertz>) quality), (fun quality -> quality)
          "high-pass", (fun cutOff quality -> StateVariable.highPass (cutOff * 1.0<hertz>) quality), (fun quality -> quality) ] do
        for quality in [ 0.7071067811865476; 2.0 ] do
            for period in [ 100; 20; 8; 5; 4; 3 ] do
                let cutOff = float rate / float period
                let filtered = Patch.sine (key "t") (steady cutOff) |> stage cutOff quality
                let signal = renderedAtRate rate 6000 filtered
                let found = amplitudeOfTone period 4000 signal

                if not (abs (found - expected quality) <= 2e-3) then
                    Assert.Fail $"the state-variable {name} at {cutOff} hertz of {rate} hertz (quality {quality}) has gain {found} at its cut-off, not {expected quality}"

/// <summary>
/// The state-variable filter has its own gain at its cut-off in hertz at the five pinned rates.
/// </summary>
[<Fact>]
let ``the state-variable filter has its own gain at its cut-off at the pinned rates`` () =
    for rate in pinnedRates do
        stateVariableGainAtCutOff rate

/// <summary>
/// The state-variable filter has its own gain at its cut-off in hertz at rates drawn across a wide range.
/// </summary>
[<Property(MaxTest = 12)>]
let ``the state-variable filter has its own gain at its cut-off at any rate`` () =
    Prop.forAll (Arb.fromGen drawnRates) (fun rate ->
        stateVariableGainAtCutOff rate
        true)

/// <summary>
/// Checks that the state-variable filter is stable and bounded for a cut-off across and beyond its range, constant and moving, at a rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <remarks>
/// A unit impulse through each of the three outputs at constant cut-offs from a two-hundredth to 0.449 of the rate (a constant at 0.45 of the rate in hertz may round above the edge as a float32 and is refused, which the compile tests state) must be finite, within 64 and dead below `10^-6` after 20000 samples; noise through a cut-off that sweeps from minus a tenth to 0.6 of the rate in hertz (the kernel holds what is outside) at quality 2 must stay finite and within 64 (the noise is within 1, the filter's gain at quality 2 is at most 2 and a swept recursion's growth is bounded by the held range).
/// </remarks>
let private stateVariableIsStable rate =
    let impulse = Array.init 20000 (fun index -> if index = 0 then 1.0f else 0.0f)

    for fraction in [ 0.005; 0.02; 0.1; 0.25; 0.4; 0.449 ] do
        for stage in [ StateVariable.lowPass; StateVariable.bandPass; StateVariable.highPass ] do
            let patch = Patch.sampleSource (Clip.ofSamples rate impulse) |> stage ((fraction * float rate) * 1.0<hertz>) 2.0
            let response = renderedAtRate rate 20000 patch
            let largest = response |> Array.map (float >> abs) |> Array.max
            let tail = response[19000..] |> Array.map (float >> abs) |> Array.max

            if not (Array.forall Single.IsFinite response && largest <= 64.0 && tail <= 1e-6) then
                Assert.Fail $"the state-variable filter at {fraction} of {rate} hertz is not stable: largest {largest}, tail {tail}"

    let noise = Patch.noise (NoiseKey.ofSeed 7UL 11UL)
    let sweep = Patch.ramp (Synth.line 0.0 (12000.0 / float rate) (-0.1 * float rate) (0.6 * float rate))
    let swept = Operators.sequence (Operators.alongside noise sweep) (Patch.stateVariableFilter (key "s") LowPassOutput 2.0)
    let heard = renderedAtRate rate 12000 swept

    if not (Array.forall Single.IsFinite heard && (heard |> Array.map (float >> abs) |> Array.max) <= 64.0) then
        Assert.Fail $"the swept state-variable filter at {rate} hertz is not bounded"

/// <summary>
/// The state-variable filter is stable and bounded at the five pinned rates.
/// </summary>
[<Fact>]
let ``the state-variable filter is stable and bounded at the pinned rates`` () =
    for rate in pinnedRates do
        stateVariableIsStable rate

/// <summary>
/// The state-variable filter is stable and bounded at rates drawn across a wide range.
/// </summary>
[<Property(MaxTest = 10)>]
let ``the state-variable filter is stable and bounded at any rate`` () =
    Prop.forAll (Arb.fromGen drawnRates) (fun rate ->
        stateVariableIsStable rate
        true)

/// <summary>
/// The gain of the digital one-pole low-pass of the pole exp(-w) at the angular frequency w, in closed form from the true pole.
/// </summary>
/// <param name="period">The samples to a period of the tone, so that w is a turn over the period.</param>
/// <returns>The gain (1 - d) / sqrt(1 - 2 d cos w + d^2) with d = exp(-w).</returns>
let private onePoleGainAtCutOff period =
    let angle = 2.0 * Math.PI / float period
    let pole = Math.Exp(-angle)
    (1.0 - pole) / sqrt (1.0 - 2.0 * pole * cos angle + pole * pole)

/// <summary>
/// Checks that a one-pole low-pass written with a cut-off in hertz has, at that cut-off, the gain of the closed form of its true pole, whatever the rate.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <remarks>
/// The analysis, written before the run, for the fractions 1/100, 1/20, 1/8, 1/5, 1/4 and 1/3 of the rate (the same gain whatever the rate, since the pole depends on the fraction alone): the gain is c / sqrt(1 - 2 d cos w + d^2) with the input gain c = 1 - d and w = 2 pi times the fraction. The pole's error is at most (1.06 + 0.6932 x) units in the last place (R9, x = w log2(e)), moving the gain by at most the slope (5.6 at the fraction 1/100, 1.1 at 1/20, under 0.4 beyond) times it; the input gain rounds by at most 2^-25 and moves the gain by at most that over c; the float32 recursion adds at most three roundings over (1 - d) of the output, 2.1e-6 at 1/100. The sum is 2.8e-6 at the fraction 1/100 and less beyond; the narrowed cut-off (a rate not divisible by the period) moves it by under 1e-7, and the tone's own error is of the order 1e-6. The bound is therefore `2 * 10^-5` absolute, seven times the largest sum. The tone is read after 4000 samples, when the pole 0.939 of the slowest case has fallen to e^-251.
/// </remarks>
let private onePoleGainAtCutOffIsTheClosedForm rate =
    for period in [ 100; 20; 8; 5; 4; 3 ] do
        let cutOff = float rate / float period
        let filtered = Patch.sine (key "t") (steady cutOff) |> fun tone -> Operators.sequence tone (Patch.onePole (key "p") (float32 cutOff))
        let signal = renderedAtRate rate 6000 filtered
        let found = amplitudeOfTone period 4000 signal
        let gain = onePoleGainAtCutOff period

        if not (abs (found - gain) <= 2e-5) then
            Assert.Fail $"the one-pole at {cutOff} hertz of {rate} hertz has gain {found} at its cut-off, not {gain}"

/// <summary>
/// The one-pole low-pass has the gain of the closed form at its cut-off in hertz at the five pinned rates.
/// </summary>
[<Fact>]
let ``the one-pole low-pass has the closed form gain at its cut-off at the pinned rates`` () =
    for rate in pinnedRates do
        onePoleGainAtCutOffIsTheClosedForm rate

/// <summary>
/// The one-pole low-pass has the gain of the closed form at its cut-off in hertz at rates drawn across a wide range.
/// </summary>
[<Property(MaxTest = 12)>]
let ``the one-pole low-pass has the closed form gain at its cut-off at any rate`` () =
    Prop.forAll (Arb.fromGen drawnRates) (fun rate ->
        onePoleGainAtCutOffIsTheClosedForm rate
        true)

/// <summary>
/// The cut-off in hertz that the pole of a one-pole patch has at a rate: the impulse response's ratio of neighbours is the pole, and minus the rate times its logarithm over two pi is the cut-off.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="hertz">The cut-off the patch is written with.</param>
/// <returns>The cut-off recovered from the pole, and the bound of its distance from the one written.</returns>
/// <remarks>
/// The bound is written before the run. The pole is within `(1.06 + 0.6932 x)` units in the last place of the true pole (R9), so its relative error is at most `(1.06 + 0.6932 x) 2^-23`; the ratio of two neighbours of the response rounds once (`2^-24`); the logarithm turns a relative error of the ratio into an absolute error of the same size in minus the logarithm, and the rate over two pi turns it into hertz. The bound is that error times the rate over two pi, with a third of the sum added as slack for the second rounding of the narrowed hertz (`2^-24` relative of the hertz).
/// </remarks>
let private recoveredCutOff rate hertz =
    let clip = Clip.ofSamples rate (Array.init 16 (fun index -> if index = 0 then 1.0f else 0.0f))
    let patch = Operators.sequence (Patch.sampleSource clip) (Patch.onePole (key "p") hertz)
    let signal = renderedAtRate rate 16 patch |> Array.map float
    let ratios = [ for index in 0..7 -> signal[index + 1] / signal[index] ]
    let recovered = ratios |> List.map (fun ratio -> -(float rate) * log ratio / (2.0 * Math.PI))
    let exponent = 2.0 * Math.PI * float hertz / float rate * 1.4426950408889634
    let relative = (1.06 + 0.6932 * exponent) * Math.Pow(2.0, -23.0) + Math.Pow(2.0, -24.0) + Math.Pow(2.0, -24.0)
    recovered, float rate / (2.0 * Math.PI) * relative * 1.34

/// <summary>
/// A one-pole patch written with one cut-off in hertz has that cut-off, recovered from its pole, at the five pinned rates.
/// </summary>
[<Fact>]
let ``the same one-pole patch has the same cut-off in hertz at 44100 and 96000 and the other pinned rates`` () =
    for hertz in [ 100.0f; 1000.0f; 5000.0f; 9197.675f ] do
        for rate in pinnedRates do
            let recovered, bound = recoveredCutOff rate hertz

            for found in recovered do
                if not (abs (found - float hertz) <= bound) then
                    Assert.Fail $"the one-pole of {hertz} hertz at {rate} hertz has the cut-off {found}, bound {bound}"
