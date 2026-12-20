module Fonia.Render.Tests.StoredThroughPatchTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Primitives.Tests.MovingReference
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// The words of a stored input file, each as a uint32 read little-endian.
/// </summary>
/// <param name="name">The name beside the hash, without the extension.</param>
/// <returns>The words.</returns>
let private storedWords name =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".input"))
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToUInt32(bytes, 4 * index))

/// <summary>
/// The numbers of a stored input file.
/// </summary>
/// <param name="name">The name beside the hash, without the extension.</param>
/// <returns>The words read as single-precision bit patterns.</returns>
let private storedInput name = storedWords name |> Array.map BitConverter.UInt32BitsToSingle

/// <summary>
/// The stored hash of a case.
/// </summary>
/// <param name="name">The name beside the input, without the extension.</param>
/// <returns>The 64 hexadecimal digits.</returns>
let private storedHash name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".sha256")).Trim()

/// <summary>
/// The SHA-256 of numbers written as four little-endian bytes each.
/// </summary>
/// <param name="numbers">The numbers.</param>
/// <returns>The 64 lower-case hexadecimal digits.</returns>
let private hashOf numbers =
    numbers
    |> Array.collect (fun number -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits number))
    |> SHA256.HashData
    |> Convert.ToHexString
    |> _.ToLowerInvariant()

/// <summary>
/// What a stored input gives through one node: the recording of the input played at the render's rate, then the node, rendered in blocks of the given lengths.
/// </summary>
/// <param name="rate">The rate of the recording and of the render.</param>
/// <param name="node">The patch of one input and one output that is the kernel's node.</param>
/// <param name="input">The numbers of the stored input.</param>
/// <param name="cuts">The lengths of the blocks, taken in turn.</param>
/// <returns>The numbers rendered, as many as the input.</returns>
let private throughNode rate node input cuts =
    let patch = Operators.sequence (Patch.sampleSource (Clip.ofSamples rate input)) node

    let specification =
        specificationOf
            { draftFor patch with
                RateHertz = rate
                LengthSamples = int64 (Array.length input) }

    match Compile.compile specification with
    | Error faults -> failwith $"the patch of a stored case is refused: %A{faults}"
    | Ok plan ->
        let first, _, _ = renderCuts plan (Array.length input) cuts
        first

/// <summary>
/// Fails the test unless the stored hash is the hash of what the input gives through the node, in one run of blocks of every length of a short list and in blocks of seven.
/// </summary>
/// <param name="hashName">The name of the stored hash.</param>
/// <param name="rate">The rate of the recording and of the render.</param>
/// <param name="node">The patch of one input and one output that is the kernel's node.</param>
/// <param name="input">The numbers of the stored input.</param>
let private holds hashName rate node input =
    for cuts in [ [ 4096 ]; [ 7 ]; [ 1; 127; 128; 129 ] ] do
        let produced = throughNode rate node input cuts
        Assert.True((storedHash hashName = hashOf produced), $"{hashName} through a patch in blocks of %A{cuts}")

/// <summary>
/// The four shapers give their stored hashes over the stored input, through a patch fed by a recording of it.
/// </summary>
[<Fact>]
let ``each shaper gives its stored hash through a patch`` () =
    let input = storedInput "shaper"
    Assert.True(Array.length input > 1500)

    for curve, name in [ HyperbolicTangentCurve, "hyperbolic"; RationalCurve, "rational"; CubicCurve, "cubic"; HardClipCurve, "hard-clip" ] do
        holds $"shaper-{name}" 48000 (Patch.shaper curve) input

/// <summary>
/// Each quantiser gives its stored hash over the stored input, through a patch.
/// </summary>
[<Fact>]
let ``each quantiser gives its stored hash through a patch`` () =
    let input = storedInput "quantiser"
    Assert.True(Array.length input > 1000)

    for bits in [ 1; 2; 4; 8; 16; 24 ] do
        holds $"quantiser-{bits}" 48000 (Patch.quantiser bits) input

/// <summary>
/// Each hold period gives its stored hash over the stored input, through a patch whose state is carried across the blocks.
/// </summary>
[<Fact>]
let ``each hold gives its stored hash through a patch`` () =
    let input = storedInput "hold"
    Assert.True(Array.length input > 1000)

    for period in [ 1; 2; 3; 5; 7; 64 ] do
        holds $"hold-{period}" 48000 (Patch.hold (key "h") (float period / 48000.0)) input

/// <summary>
/// Each one-pole case whose pole a cut-off in hertz reaches, whose input file holds the pole, the length and the samples, gives its stored hash through a patch written in hertz.
/// </summary>
/// <remarks>
/// The hertz and the rate of each case are recordings found by the independent evaluation of rule R9 (the float32 neighbours of the ideal cut-off whose pole has the stored bits); the pole 0.3 is not reached at 48000 hertz, so that case is made at 44100. The pole zero of `one-pole-hold` has no cut-off in hertz (the pole of any accepted cut-off is above 0.043), and its stored hash is the kernel's alone.
/// </remarks>
[<Fact>]
let ``each one-pole case that a cut-off reaches gives its stored hash through a patch`` () =
    for name, rate, hertzBits, poleBits in
        [ "one-pole-impulse", 48000, 0x44493947u, 0x3F666666u
          "one-pole-step", 48000, 0x45095BA9u, 0x3F400000u
          "one-pole-signal", 44100, 0x46040974u, 0x3E99999Au
          "one-pole-slow", 48000, 0x40F4949Fu, 0x3F7FBE77u ] do
        let words = storedWords name
        Assert.Equal(poleBits, words[0])
        let samples = words |> Array.skip 2 |> Array.truncate (int words[1]) |> Array.map BitConverter.UInt32BitsToSingle
        holds name rate (Patch.onePole (key "p") (BitConverter.UInt32BitsToSingle hertzBits)) samples

/// <summary>
/// The level of a signal in decibels and the gain of a reduction give their stored hashes through a patch, and each curve of the compressor gives the stored hash of its reductions.
/// </summary>
[<Fact>]
let ``the level the gain and each curve give their stored hashes through a patch`` () =
    holds "gain-curve-level" 48000 Patch.decibelLevel (storedInput "gain-curve-level")
    holds "gain-curve-gain" 48000 Patch.decibelGain (storedInput "gain-curve-gain")

    for name, threshold, ratio, knee in
        [ "a", -20.0f, RatioSetting.finite 4.0f, 6.0f
          "b", -18.0f, RatioSetting.finite 3.0f, 4.0f
          "limiting", -20.0f, RatioSetting.Limiting, 6.0f
          "hard", -12.5f, RatioSetting.finite 2.0f, 0.0f ] do
        holds $"gain-curve-reduction-{name}" 48000 (Patch.gainCurve threshold ratio knee) (storedInput "gain-curve-reduction")

/// <summary>
/// Each detector at each settings gives its stored hash over the stored levels, through a patch rendered at the settings' own rate.
/// </summary>
[<Fact>]
let ``each level follower gives its stored hash through a patch`` () =
    let input = storedInput "level-follower"
    Assert.Equal(4096, Array.length input)

    for form, name in [ Decoupled, "decoupled"; Branching, "branching" ] do
        for case, rate, attack, release in [ "a", 48000, 0.002f, 0.02f; "b", 44100, 0.0005f, 0.1f ] do
            holds $"level-follower-{name}-{case}" rate (Patch.levelFollower (key "f") form attack release) input

/// <summary>
/// Each biquad vector gives its stored hash through four patches, one for each of the four stored signals, each from the zero state, the four outputs joined.
/// </summary>
[<Fact>]
let ``each biquad gives its stored hash through patches`` () =
    let signals = storedInput "filter-signals" |> Array.chunkBySize 512
    Assert.Equal(4, Array.length signals)

    let kinds =
        [ "lowpass", (fun cutOff quality _ -> Lowpass(cutOff, quality))
          "highpass", (fun cutOff quality _ -> Highpass(cutOff, quality))
          "bandpass-skirt", (fun cutOff quality _ -> BandpassSkirt(cutOff, quality))
          "bandpass-peak", (fun cutOff quality _ -> BandpassPeak(cutOff, quality))
          "notch", (fun cutOff quality _ -> Notch(cutOff, quality))
          "allpass", (fun cutOff quality _ -> Allpass(cutOff, quality))
          "peaking", (fun cutOff quality gainDb -> Peaking(cutOff, quality, gainDb))
          "lowshelf", (fun cutOff _ gainDb -> Lowshelf(cutOff, gainDb))
          "highshelf", (fun cutOff _ gainDb -> Highshelf(cutOff, gainDb)) ]

    for name, kind in kinds do
        for set, cutOff, quality, gainDb in [ "a", 1000.0, 0.7071067811865476, 6.0; "b", 9000.0, 3.0, -9.0 ] do
            let produced =
                signals
                |> Array.collect (fun signal -> throughNode 48000 (Patch.biquad (key "q") (kind cutOff quality gainDb)) signal [ 128 ])

            Assert.True((storedHash $"biquad-{name}-{set}" = hashOf produced), $"biquad-{name}-{set} through patches")

/// <summary>
/// What a signal gives through a state-variable filter whose cut-off is a patch: both played by sample sources at 48000 hertz, rendered from the first state in blocks of the given lengths.
/// </summary>
/// <param name="signal">The numbers filtered.</param>
/// <param name="cutOff">The patch that gives the cut-off of each sample in hertz.</param>
/// <param name="output">The response written.</param>
/// <param name="quality">The quality.</param>
/// <param name="cuts">The lengths of the blocks, taken in turn.</param>
/// <returns>The numbers rendered, as many as the signal.</returns>
let private throughFilter signal cutOff output quality cuts =
    let patch =
        Operators.sequence
            (Operators.alongside (Patch.sampleSource (Clip.ofSamples 48000 signal)) cutOff)
            (Patch.stateVariableFilter (key "sv") output quality)

    let specification = specificationOf { draftFor patch with LengthSamples = int64 (Array.length signal) }

    match Compile.compile specification with
    | Error faults -> failwith $"the patch of a stored case is refused: %A{faults}"
    | Ok plan ->
        let first, _, _ = renderCuts plan (Array.length signal) cuts
        first

/// <summary>
/// The cut-off in hertz that rule R8 turns, at 48000 hertz, into a stored fraction of the rate: found among the neighbours of the fraction times 48000, each judged by the test's own quotient.
/// </summary>
/// <param name="fraction">The stored fraction of the rate.</param>
/// <returns>A float32 cut-off whose float64 quotient by 48000, narrowed once, is the fraction bit for bit; a zero or a number that is not finite stands for itself, and a fraction above the edge that no float32 of hertz reaches (the next float32 above 0.45 is one) is given the nearest, which the kernel holds to the same edge.</returns>
let private hertzOf fraction =
    let near = float32 (float fraction * 48000.0)
    let bits = BitConverter.SingleToInt32Bits near

    match Single.IsFinite fraction && fraction <> 0.0f with
    | false -> fraction
    | true ->
        [ 0; 1; -1; 2; -2; 3; -3; 4; -4 ]
        |> List.map (fun step -> BitConverter.Int32BitsToSingle(bits + step))
        |> List.tryFind (fun hertz -> float32 (float hertz / 48000.0) = fraction)
        |> Option.defaultWith (fun () ->
            match fraction > float32 BiquadCoefficients.highestCutOffFraction with
            | true -> near
            | false -> failwith $"no cut-off in hertz gives the fraction {fraction}")

let private outputs = [ LowPassOutput; BandPassOutput; HighPassOutput ]

let private pieces = [ [ 4096 ]; [ 1 ]; [ 7 ]; [ 127 ]; [ 128 ]; [ 129 ]; [ 1; 127; 128; 129 ]; [ 31; 33; 64 ]; [ 300; 1; 211 ] ]

/// <summary>
/// The twelve outputs of each fixed set give their stored hash through a patch whose cut-off is a constant in hertz (1000 and 9000 are exact in float32, and rule R8 gives the fraction the kernel's test makes), in blocks of every pinned length.
/// </summary>
/// <remarks>
/// The input is `filter-signals.input` (four signals of 512), each filtered from the first state; the hash covers the low-pass, band-pass and high-pass outputs one after the other, each over the four signals in order, as the kernel's own test reads it.
/// </remarks>
[<Fact>]
let ``each fixed state-variable set gives its stored hash through a patch with a constant cut-off`` () =
    let signals = storedInput "filter-signals" |> Array.chunkBySize 512
    Assert.Equal(4, Array.length signals)

    for name, cutOff, quality in [ "a", 1000.0, 0.7071067811865476; "b", 9000.0, 3.0 ] do
        for cuts in pieces do
            let produced =
                outputs
                |> List.toArray
                |> Array.collect (fun output ->
                    signals
                    |> Array.collect (fun signal ->
                        throughFilter signal (Patch.constant (float32 cutOff)) output quality cuts))

            Assert.True((storedHash $"svf-{name}" = hashOf produced), $"svf-{name} through patches in blocks of %A{cuts}")

/// <summary>
/// The three movements of the cut-off on noise give their stored hash through a patch whose cut-off is a recording of hertz that rule R8 turns into the fractions of the kernel's test (found by `hertzOf`), at every pinned block length.
/// </summary>
/// <remarks>
/// The noise and the fractions are those of the kernel's test (`MovingReference`, linked), the quality 0.7071067811865476; the hash covers the three outputs one after the other.
/// </remarks>
[<Fact>]
let ``each moving cut-off gives its stored hash through a patch`` () =
    let noise = Array.init signalLength noiseAt

    for movement, name in [ RampUp, "ramp-up"; RampDown, "ramp-down"; Step, "step" ] do
        let hertz = Array.init signalLength (fractionAt movement >> hertzOf)

        for cuts in pieces do
            let produced =
                outputs
                |> List.toArray
                |> Array.collect (fun output ->
                    throughFilter noise (Patch.sampleSource (Clip.ofSamples 48000 hertz)) output 0.7071067811865476 cuts)

            Assert.True((storedHash $"svf-moving-{name}" = hashOf produced), $"svf-moving-{name} through patches in blocks of %A{cuts}")

/// <summary>
/// A cut-off driven to both edges and beyond, with a not-a-number, both infinities, minus zero and 1e30 among its samples, gives its stored hash through a patch: the kernel holds what the patch cannot check.
/// </summary>
[<Fact>]
let ``a cut-off beyond the range gives its stored hash through a patch`` () =
    let noise = Array.init edgeLength noiseAt
    let hertz = edgeFractions () |> Array.map hertzOf

    for cuts in pieces do
        let produced =
            outputs
            |> List.toArray
            |> Array.collect (fun output ->
                throughFilter noise (Patch.sampleSource (Clip.ofSamples 48000 hertz)) output 10.0 cuts)

        Assert.True((storedHash "svf-moving-edges" = hashOf produced), $"svf-moving-edges through patches in blocks of %A{cuts}")
