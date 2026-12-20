module Fonia.Effects.Tests.FlowAgainstOlderTests

open System
open Xunit
open Fonia.Patch
open Fonia.Synth
open Fonia.Effects.Tests.StoredHashTests

let private blockLengths = [ 1; 127; 128; 129; 1000; 4096 ]

/// <summary>
/// The bit patterns of the samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The patterns.</returns>
let private bits samples = Array.map BitConverter.SingleToUInt32Bits samples

/// <summary>
/// Renders a patch at each block length and checks that every render equals the render in blocks of 4096 samples bit for bit.
/// </summary>
/// <param name="length">The number of samples.</param>
/// <param name="patch">The patch with no input.</param>
/// <returns>The samples rendered in blocks of 4096 samples.</returns>
let private renderedAtAllBlockLengths length patch =
    let reference = renderedIn length 4096 patch
    for blockLength in blockLengths do
        Assert.True(bits (renderedIn length blockLength patch) = bits reference, $"block length {blockLength}")
    reference

/// <summary>
/// Checks that a line and a linear flow between the same values over a power-of-two length agree bit for bit at every sample and block length.
/// </summary>
/// <remarks>
/// The line is the one float32 rounding of the double line `s + ((e - s) * float k) / float L`, with `float32 e` at and after `L` and `float32 s` at and before zero (Ramp.valueAt). With `s = 0` it is the one rounding of `(e * k) / L`. The flow `between s e D linear` is `s32 + (e32 - s32) * p` in float32, where `p = k / L` is a float32 division and `L = round(D * 48000)` (R5). Here `L` is a power of two and `k < L < 2^24`, so `p = k / L` is exact in float32; `s32 = 0` and `e` is a short dyadic number (0.75 = 3 * 2^-2, 1, 3), so `e32 * p` has at most fourteen significant bits and is exact, its rounding is the identity, and `0 + e32 * p` is exact. The double line is exact too (division by a power of two only changes the exponent), so both are the same float32 at every sample before the end, and both hold `float32 e` from `L` on.
/// </remarks>
[<Fact>]
let ``a line of a power-of-two length equals its linear flow bit for bit`` () =
    for samples, length, finish in [ 1024, 1500L, 1.0; 256, 5000L, 0.75; 4096, 5000L, 3.0 ] do
        let duration = float samples / 48000.0
        let linePatch = Patch.ramp (Synth.line 0.0 duration 0.0 finish)
        let flowPatch = Synth.flow (Fonia.Flow.Flow.between 0.0 finish (Fonia.Flow.Units.seconds duration) Fonia.Flow.Ease.linear)
        let fromLine = renderedAtAllBlockLengths length linePatch
        let fromFlow = renderedAtAllBlockLengths length flowPatch
        Assert.True(bits fromLine = bits fromFlow, $"samples {samples}, finish {finish}")

/// <summary>
/// Checks that a line from 100 to 2000 over 4800 samples stays within the derived bound of its linear flow, that identity is not claimed here and that a bit differs at least once.
/// </summary>
/// <remarks>
/// The line at sample `k` of `L` is the one float32 rounding of the double `s + ((e - s) * float k) / float L` (Ramp.valueAt), so it lies within `2^-24 |v|` of the exact `v = s + (e - s) k / L`, plus terms of order `2^-52` that the factor below covers. The flow `between s e D linear` at sample `k` of `L = round(D * 48000)` is `s32 + ((e32 - s32) * p)` in float32, where `p = float32 k / float32 L` is one float32 division and each operation is rounded to float32. Let `D = |e - s|`, `M = max(|s|, |e|)`, `t = k / L` and `r` the rounded flow value: the rounding of `p` and of the product `(e32 - s32) * p` moves the product by at most `2^-24 * 2 D t`, and the final sum by at most `2^-24 |r|`, with `|r| <= M`, so the flow lies within `2^-24 (2 D t + |r|)` of `v` (Evaluation.fs, RampBody; Ease.fs, EaseKernel.number). The difference of the two is therefore at most `2^-24 (2 D + 2 M)` times `(1 + 2^-20)`, which covers the second-order factors of the roundings. At `s = 100` and `e = 2000` that is `2^-24 * (2 * 1900 + 2 * 2000) * (1 + 2^-20)`; the two arithmetics differ in the last bits of the ramp because `L = 4800` is not a power of two, so `k / L` rounds in the flow and the line rounds only once. The first sample, the last and every sample from 4800 on are exact in both.
/// </remarks>
[<Fact>]
let ``a line from 100 to 2000 over 4800 samples stays within the derived bound of its linear flow but is not identical bit for bit`` () =
    let duration = float 4800 / 48000.0
    let linePatch = Patch.ramp (Synth.line 0.0 duration 100.0 2000.0)
    let flowPatch = Synth.flow (Fonia.Flow.Flow.between 100.0 2000.0 (Fonia.Flow.Units.seconds duration) Fonia.Flow.Ease.linear)
    let fromLine = renderedAtAllBlockLengths 6000L linePatch
    let fromFlow = renderedAtAllBlockLengths 6000L flowPatch
    let distance = 2000.0 - 100.0
    let magnitude = max 100.0 2000.0
    let bound = (2.0 ** -24.0) * (2.0 * distance + 2.0 * magnitude) * (1.0 + 2.0 ** -20.0)

    let sameAt index =
        BitConverter.SingleToUInt32Bits (Array.item index fromLine) = BitConverter.SingleToUInt32Bits (Array.item index fromFlow)

    let differs = Array.exists2 (fun one other -> BitConverter.SingleToUInt32Bits one <> BitConverter.SingleToUInt32Bits other) fromLine fromFlow
    Assert.True(differs, "the line and the flow should differ by a bit in at least one sample")
    Assert.True(sameAt 0, "sample 0")
    Assert.True(sameAt 5999, "the last sample")

    for index in 4800 .. 5999 do
        Assert.True(sameAt index, $"hold at index {index}")

    for index in 0 .. 5999 do
        let difference = abs (float (Array.item index fromLine) - float (Array.item index fromFlow))
        Assert.True(difference <= bound, $"index {index}: difference {difference} above {bound}")

/// <summary>
/// Checks that a straight envelope segment equals a ramp of the same line bit for bit at every sample and block length.
/// </summary>
/// <remarks>
/// A straight segment of an envelope is `float32 (Ramp.valueAt ramp clock)` (Envelope.fs, levelAt) and a ramp of a patch is `float32 (Ramp.valueAt ramp clock)` (Ramp.fs, valueAtIndex), the same double arithmetic with the same start and end samples and values and one rounding to float32.
/// </remarks>
[<Fact>]
let ``a straight envelope segment equals a ramp of the same line bit for bit`` () =
    let duration = float 4800 / 48000.0
    let envelopePatch = Patch.envelope [ Synth.straight 0.0 duration 100.0 2000.0 ]
    let rampPatch = Patch.ramp (Synth.line 0.0 duration 100.0 2000.0)
    let fromEnvelope = renderedAtAllBlockLengths 6000L envelopePatch
    let fromRamp = renderedAtAllBlockLengths 6000L rampPatch
    Assert.True(bits fromEnvelope = bits fromRamp)

/// <summary>
/// Checks that an exponential envelope segment stays within 2^-19 relative of its exponential-in flow, is equal at the start and from the end on, that identity is not claimed here and that a bit differs at least once.
/// </summary>
/// <remarks>
/// The envelope segment `exponential 0.0 t 0.5 10.0` over `L = round(t * 48000) = 4800` samples at sample `k` forms `x = (10 * float k) / float L` in double, takes the nearest whole number `w` (ties to even), `PowerOfTwo.number (float32 (x - w))`, multiplies by `0.5` and by the exact double `2^w`, rounds once to float32 and cuts below `2^-100` (Envelope.fs, exponentialLevel): its relative error is at most `1.7 * 2^-23 + 2^-46` (CONTRACTS.md, Envelope), where `2^-46` is far below the units below. The flow `between 0.5 512.0 D Ease.exponentialIn` at sample `k` is `0.5 + (511.5) * e` in float32 with `t = k / L` rounded to float32 as `p`, `e = (PowerOfTwo.number (10 * p) - 1) / 1023`, each operation rounded to float32 (Evaluation.fs, RampBody; Ease.fs, exponentialOf), which mathematically is `0.5 * 2^(10 t)`, the same value as the envelope's `0.5 * 2^(10 k / L)`. The flow's relative error is bounded as follows: the rounding of `p = k / L` moves it by at most `2^-24 t`, the rounding of `10 * p` by at most `2^-24 * 10 t`, so the exponent is moved by at most `2 * 2^-24 * 10 t` and `2^` amplifies a relative argument error of `delta` by `ln 2 * delta`, giving `20 ln 2 * t * 2^-24`, at most `13.9 * 2^-24` at `t = 1`; the power kernel adds at most `1.06` units in the last place, `1.06 * 2^-23 = 2.12 * 2^-24` relative (CONTRACTS.md, PowerOfTwo); four more float32 roundings follow (the subtraction `2^(10 p) - 1` bounded by `2^-24` of `2^(10 p)`, the division by 1023, the product by 511.5 and the sum with 0.5), at most `4 * 2^-24` relative to the final value. The flow is therefore within `(13.9 + 4 + 2.12) * 2^-24` relative of the exact value and the envelope within `1.7 * 2^-23 = 3.4 * 2^-24`, so the two differ by at most `(13.9 + 4 + 2.12 + 3.4) * 2^-24 = 23.4 * 2^-24`, rounded up to `32 * 2^-24 = 2^-19`, relative to the envelope's value. The start and end are exact in both: at zero both hold `float32 0.5`, and at and after `L` both hold `float32 512`. Identity is not claimed in between because the envelope forms its exponent in double while the flow forms it in float32.
/// </remarks>
[<Fact>]
let ``an exponential envelope segment stays within 2^-19 relative of its exponential-in flow but is not identical bit for bit`` () =
    let duration = float 4800 / 48000.0
    let envelopePatch = Patch.envelope [ Synth.exponential 0.0 duration 0.5 10.0 ]
    let flowPatch = Synth.flow (Fonia.Flow.Flow.between 0.5 512.0 (Fonia.Flow.Units.seconds duration) Fonia.Flow.Ease.exponentialIn)
    let fromEnvelope = renderedAtAllBlockLengths 6000L envelopePatch
    let fromFlow = renderedAtAllBlockLengths 6000L flowPatch

    let sameAt index =
        BitConverter.SingleToUInt32Bits (Array.item index fromEnvelope) = BitConverter.SingleToUInt32Bits (Array.item index fromFlow)

    let differs = Array.exists2 (fun one other -> BitConverter.SingleToUInt32Bits one <> BitConverter.SingleToUInt32Bits other) fromEnvelope fromFlow
    Assert.True(sameAt 0, "sample 0")

    for index in 4800 .. 5999 do
        Assert.True(sameAt index, $"hold at index {index}")

    Assert.True(differs, "the envelope and the flow should differ by a bit in at least one sample")
    let relative = 2.0 ** -19.0

    for index in 0 .. 5999 do
        let envelopeValue = float (Array.item index fromEnvelope)
        let difference = abs (float (Array.item index fromFlow) - envelopeValue)
        Assert.True(difference <= relative * (abs envelopeValue), $"index {index}: difference {difference} above {relative * abs envelopeValue}")

/// <summary>
/// Checks that a line starting at 0.01 seconds equals its shifted flow sequence through the start and stays within the derived bound afterwards.
/// </summary>
/// <remarks>
/// The line `Synth.line 0.01 0.11 100.0 2000.0` starts at sample `480` and ends at sample `5280` by R5 (`0.01 * 48000 = 480`, `0.11 * 48000 = 5280`); the sequence's leg `forSeconds (seconds 0.01) (constant 100.0)` lasts 480 samples by the exact cumulative-sum rule of R5, and the last flow `between 100.0 2000.0 (seconds 0.1) linear` starts at sequence sample 480 with length 4800. At samples 0 to 480 the line holds its start value `float32 100` and the flow holds the constant leg's `float32 100` or the move's start value at its local sample zero, so they are bit for bit equal. From sample 480 on the line's value at sample `k` is the line of `k - 480` in a double, the same arithmetic as the line of 100 to 2000 over 4800 samples, and the flow's value at sample `k` is the linear flow of `k - 480`, so the bound derived in the test of that line applies unchanged: `2^-24 * (2 * D + 2 * M) * (1 + 2^-20)` with `D = 1900` and `M = 2000`.
/// </remarks>
[<Fact>]
let ``a line starting at 0.01 seconds equals its shifted flow sequence at the start and stays within the derived bound after`` () =
    let linePatch = Patch.ramp (Synth.line 0.01 0.11 100.0 2000.0)

    let flowPatch =
        Synth.flow (
            Fonia.Flow.Flow.sequence
                [ Fonia.Flow.Flow.forSeconds (Fonia.Flow.Units.seconds 0.01) (Fonia.Flow.Flow.constant 100.0) ]
                (Fonia.Flow.Flow.between 100.0 2000.0 (Fonia.Flow.Units.seconds 0.1) Fonia.Flow.Ease.linear)
        )

    let fromLine = renderedAtAllBlockLengths 6000L linePatch
    let fromFlow = renderedAtAllBlockLengths 6000L flowPatch
    let distance = 2000.0 - 100.0
    let magnitude = max 100.0 2000.0
    let bound = (2.0 ** -24.0) * (2.0 * distance + 2.0 * magnitude) * (1.0 + 2.0 ** -20.0)

    for index in 0 .. 480 do
        Assert.True(BitConverter.SingleToUInt32Bits (Array.item index fromLine) = BitConverter.SingleToUInt32Bits (Array.item index fromFlow), $"start at index {index}")

    for index in 480 .. 5999 do
        let difference = abs (float (Array.item index fromLine) - float (Array.item index fromFlow))
        Assert.True(difference <= bound, $"index {index}: difference {difference} above {bound}")
