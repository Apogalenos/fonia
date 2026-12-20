module Fonia.Effects.Tests.FlowInSoundTests

open System
open System.Security.Cryptography
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Synth
open Fonia.Effects
open Fonia.Flow
open Fonia.Effects.Tests.StoredHashTests

let private blockLengths = [ 1; 7; 127; 128; 129; 1000; 4096 ]

/// <summary>
/// The SHA-256 of samples written four bytes each, little-endian, by their bit patterns.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The 64 lower-case hexadecimal digits.</returns>
let private hashOfSamples samples =
    samples
    |> Array.collect (fun sample -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits sample))
    |> SHA256.HashData
    |> Convert.ToHexString
    |> _.ToLowerInvariant()

/// <summary>
/// The bit patterns of samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The patterns.</returns>
let private bits samples = Array.map BitConverter.SingleToUInt32Bits samples

/// <summary>
/// Checks that a patch renders to a stored hash at every block length.
/// </summary>
/// <param name="name">The name of the stored file, without its extension.</param>
/// <param name="length">The samples rendered.</param>
/// <param name="patch">The patch.</param>
let private storedAtEveryLength name length patch =
    for blockLength in blockLengths do
        Assert.Equal(storedText $"{name}.sha256", hashOfSamples (renderedIn length blockLength patch))

/// <summary>
/// The two lines a user writes to sweep the cut-off of a filter with a flow give the stored render of the oracle's Python, at every block length.
/// </summary>
/// <remarks>
/// The expected hash is made by tools/hashes/flow_sound_hashes.py from the flow's own evaluation, the saw, and the moving filter of the oracle, none of them the code under test.
/// </remarks>
[<Fact>]
let ``the lines of a user sweeping a filter with a flow give the stored render`` () =
    let sweep =
        Flow.between (hertz 2600.0) (hertz 480.0) (seconds 0.3) Ease.smooth

    let lead =
        Synth.saw (hertz 220.0)
        |> StateVariable.sweptLowPass (Synth.flow sweep) 4.0

    storedAtEveryLength "flow-sound-svf-sweep" 16000L lead

/// <summary>
/// A flow in hertz drives the pitch of a saw: the stored render of the oracle, at every block length.
/// </summary>
[<Fact>]
let ``a flow driving the pitch of a saw gives the stored render`` () =
    let sweep =
        Flow.between (hertz 220.0) (hertz 1760.0) (seconds 0.05) Ease.smooth

    storedAtEveryLength "flow-sound-saw-sweep" 4000L (Synth.sawAt (Synth.flow sweep))

/// <summary>
/// A vibrato, a flow made of a constant and a sine, drives the pitch of a sine: the stored render of the oracle, at every block length.
/// </summary>
[<Fact>]
let ``a vibrato flow driving the pitch of a sine gives the stored render`` () =
    let vibrato =
        Flow.add (Flow.constant (hertz 440.0)) (Flow.scale (hertz 12.0) (Flow.sine (hertz 5.0)))

    storedAtEveryLength "flow-sound-sine-vibrato" 6000L (Synth.sineAt (Synth.flow vibrato))

/// <summary>
/// A flow with no unit fades a saw in by ring modulation: the stored render of the oracle, at every block length.
/// </summary>
[<Fact>]
let ``a flow fading a saw in by ring modulation gives the stored render`` () =
    let fade = Flow.between 0.0 1.0 (seconds 0.1) Ease.linear

    let faded =
        Synth.saw (hertz 220.0)
        |> Synth.ringModulate (Synth.flow fade)

    storedAtEveryLength "flow-sound-ring-fade" 6000L faded

/// <summary>
/// Renders a patch for a number of samples in blocks of 128.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <param name="patch">The patch.</param>
/// <returns>The bit patterns of the samples.</returns>
let private patternsOf length patch = bits (renderedIn length 128 patch)

let private everyDrivenOscillator =
    [ "sine", Synth.sineAt, Synth.sine
      "saw", Synth.sawAt, Synth.saw
      "triangle", Synth.triangleAt, Synth.triangle
      "pulse", Synth.pulseAt 0.3, Synth.pulse 0.3 ]

/// <summary>
/// A static flow through a driven stage is the number through the same stage, bit for bit and plan for plan: the plan of the one is the plan of the other, whatever the number, a frequency that float32 does not hold included.
/// </summary>
/// <remarks>
/// `compile` classes the flow as static and gives it the constant step of its value, the float32 of the number, which is what `Synth.constant` makes; nothing of the flow remains in the plan.
/// </remarks>
[<Fact>]
let ``a static flow through a driven stage equals the constant through it`` () =
    for name, driven, _ in everyDrivenOscillator do
        for frequency in [ 220.0; 261.625; 440.1; 261.63; 1000.3; 12345.678 ] do
            let ofFlow = driven (Synth.flow (Flow.constant (hertz frequency)))
            let ofNumber = driven (Synth.constant frequency)
            Assert.True(patternsOf 2000L ofFlow = patternsOf 2000L ofNumber, $"{name} at {frequency}")

/// <summary>
/// A static flow through a driven stage equals the fixed stage when the number is one float32 holds, and the fixed stage at the float32 of the number whatever it is: the driven kernel reads a float32 frequency and the fixed one a float64.
/// </summary>
/// <remarks>
/// The fixed oscillator takes its increment from the float64 frequency (R1), the driven one from the float32 signal's value widened: they agree where the float32 of the frequency is the frequency (220, 261.625, 440: exact in binary32) and the increments of the other two agree exactly when rounding the frequency to float32 does not move the rounded increment. The next test shows that they do not always.
/// </remarks>
[<Fact>]
let ``a static flow equals the fixed stage at the float32 of the number`` () =
    for name, driven, fixedStage in everyDrivenOscillator do
        for frequency in [ 220.0; 261.625; 440.0; 440.1; 261.63; 1000.3; 880.55; 12345.678 ] do
            let ofFlow = driven (Synth.flow (Flow.constant (hertz frequency)))
            let narrowed = fixedStage (hertz (float (float32 frequency)))
            Assert.True(patternsOf 2000L ofFlow = patternsOf 2000L narrowed, $"{name} at {frequency}")

        for frequency in [ 220.0; 261.625; 440.0; 1024.5 ] do
            let ofFlow = driven (Synth.flow (Flow.constant (hertz frequency)))
            let fixedAtNumber = fixedStage (hertz frequency)
            Assert.True(patternsOf 2000L ofFlow = patternsOf 2000L fixedAtNumber, $"{name} at {frequency}, exact in binary32")

/// <summary>
/// A static flow through a driven stage does NOT equal the fixed stage when the frequency is not one float32 holds and the rounding moves the phase increment: the claim of identity with `Synth.saw` is not made for such a number.
/// </summary>
/// <remarks>
/// The independent Python gives the increments for 440.1 hertz at 48000: 39379481 held as a float64 and 39379482 from its float32; for 261.63, 23410256 and 23410257. One step of a turn in 2^32 each sample, so the renders part within the first few hundred samples.
/// </remarks>
[<Fact>]
let ``a static flow differs from the fixed stage where float32 moves the increment`` () =
    for frequency in [ 440.1; 261.63 ] do
        let ofFlow = Synth.sawAt (Synth.flow (Flow.constant (hertz frequency)))
        let fixedAtNumber = Synth.saw (hertz frequency)
        Assert.True(patternsOf 4000L ofFlow <> patternsOf 4000L fixedAtNumber, $"saw at {frequency}")

/// <summary>
/// Any frequency in the audible range: a static flow gives the fixed stage at the float32 of the frequency, bit for bit.
/// </summary>
/// <param name="seed">A number that picks the frequency.</param>
[<Property(MaxTest = 60)>]
let ``a static flow is the fixed saw at the float32 of the frequency`` seed =
    let frequency = 20.0 + float (seed + 0us) * 0.3
    let ofFlow = Synth.sawAt (Synth.flow (Flow.constant (hertz frequency)))
    let narrowed = Synth.saw (hertz (float (float32 frequency)))
    patternsOf 700L ofFlow = patternsOf 700L narrowed

/// <summary>
/// A flow that is static on each leg, with the same number on every leg, takes the moving form and gives the bits of the number it holds.
/// </summary>
[<Fact>]
let ``a flow static on each leg with equal legs gives the bits of its number`` () =
    let legs =
        Flow.sequence [ Flow.forSeconds (seconds 0.01) (Flow.constant (hertz 220.0)) ] (Flow.constant (hertz 220.0))

    Assert.True(patternsOf 3000L (Synth.sawAt (Synth.flow legs)) = patternsOf 3000L (Synth.saw (hertz 220.0)))

/// <summary>
/// A flow that is static through the filter's cut-off stage is the fixed cut-off, bit for bit, for each of the three responses and every number: both give the filter the float32 of the cut-off as a block.
/// </summary>
[<Fact>]
let ``a static flow as a cut-off equals the fixed cut-off`` () =
    let source = Synth.noise 7UL

    for cutOff in [ 440.0; 440.1; 1234.567; 8000.0 ] do
        let flow = Synth.flow (Flow.constant (hertz cutOff))

        for fixedStage, swept in
            [ StateVariable.lowPass, StateVariable.sweptLowPass
              StateVariable.bandPass, StateVariable.sweptBandPass
              StateVariable.highPass, StateVariable.sweptHighPass ] do
            let ofFlow = source |> swept flow 4.0
            let ofNumber = source |> fixedStage (hertz cutOff) 4.0
            Assert.True(patternsOf 3000L ofFlow = patternsOf 3000L ofNumber, $"cut-off {cutOff}")

/// <summary>
/// A flow that is static as the level of a ring modulation equals the constant through it, and a gain of the same factor, bit for bit: one float32 product each.
/// </summary>
[<Fact>]
let ``a static flow as a ring modulation equals the constant and the gain`` () =
    let source = Synth.saw (hertz 220.0)

    for level in [ 0.5; 0.3; 1.7; -0.25 ] do
        let ofFlow = source |> Synth.ringModulate (Synth.flow (Flow.constant level))
        let ofConstant = source |> Synth.ringModulate (Synth.constant level)
        let ofGain = source |> Synth.gain level
        Assert.True(patternsOf 2000L ofFlow = patternsOf 2000L ofConstant, $"constant {level}")
        Assert.True(patternsOf 2000L ofFlow = patternsOf 2000L ofGain, $"gain {level}")

/// <summary>
/// A static flow as the carrier of a phase-modulated operator equals the constant through it.
/// </summary>
[<Fact>]
let ``a static flow as the pitch of an operator equals the constant`` () =
    let modulator = Synth.sine (hertz 220.0)

    for frequency in [ 110.0; 110.3 ] do
        let ofFlow = modulator |> Synth.modulateOperatorAt (Synth.flow (Flow.constant (hertz frequency))) 0.75
        let ofConstant = modulator |> Synth.modulateOperatorAt (Synth.constant frequency) 0.75
        Assert.True(patternsOf 2000L ofFlow = patternsOf 2000L ofConstant, $"operator at {frequency}")
