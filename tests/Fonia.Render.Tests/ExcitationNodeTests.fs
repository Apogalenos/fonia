module Fonia.Render.Tests.ExcitationNodeTests

open System
open System.Numerics
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.RenderSupport
open Fonia.Tests.StringOracle

let private length = 40000
let private hertz = 250.0f
let private noiseKey = NoiseKey.ofSeed 11UL 2UL

/// <summary>
/// The pattern of a single-precision number, so that a comparison is bit for bit.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

/// <summary>
/// A clip that must have been made.
/// </summary>
/// <param name="made">The result of a maker.</param>
/// <returns>The clip.</returns>
let private clipOf made =
    match made with
    | Ok clip -> clip
    | Error fault -> failwith $"an excitation of the test is refused: %A{fault}"

/// <summary>
/// The first output of a patch rendered in one call.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The samples.</returns>
let private rendered patch =
    let plan = planOf (Compile.compile (specificationOf { draftFor patch with LengthSamples = int64 length }))
    let first, _, _ = renderCuts plan length [ 128 ]
    first

/// <summary>
/// A string of 250 hertz, the period of which is a whole 192 samples, struck by an excitation after a place along it.
/// </summary>
/// <param name="excitation">The clip that excites it.</param>
/// <param name="place">The place along the string as a fraction of its length, or none to strike it as it is.</param>
/// <returns>The patch with no input and one output.</returns>
let private struck excitation place =
    let pitch = Patch.sampleSource (Clip.ofSamples 48000 (Array.create length hertz))
    let burst = Patch.sampleSource excitation

    let driven =
        match place with
        | None -> burst
        | Some fraction -> Operators.sequence (Operators.alongside burst pitch) (Patch.pickup (key "place") ReadCubic fraction Displacement 55.0f)

    Operators.sequence (Operators.alongside driven pitch) (Patch.stringLoop (key "string") ReadCubic 0.05f 0.9995f 55.0f)

/// <summary>
/// The size of the partial of a number of the fundamental in a block, in the window of the other string tests.
/// </summary>
/// <param name="harmonic">The number of the partial.</param>
/// <param name="block">The block.</param>
/// <returns>The magnitude.</returns>
let private partial harmonic block =
    let fundamental, _ = pole ReadCubic 0.05 0.9995 (float hertz)
    (demodulated block (fundamental * float harmonic) 3000 8000).Magnitude

/// <summary>
/// The burst as a clip is what the noise node of the same key renders, bit for bit, so that one seed gives one stream whichever way it enters.
/// </summary>
[<Fact>]
let ``a noise burst is what the noise node of its key renders`` () =
    let clip = clipOf (Excitation.noiseBurst noiseKey 48000 0.004)
    let heard = rendered (Patch.noise noiseKey)

    for index in 0 .. Clip.length clip - 1 do
        Assert.True(bitsOf (Clip.sampleAt (int64 index) clip) = bitsOf heard[index], $"sample {index} differs")

/// <summary>
/// Striking a string after a place along it removes from the harmonics what the comb of that place removes: each harmonic's size is the unplaced string's times twice the absolute sine of pi times the harmonic times the place, to within a twentieth, at a quarter and at a half, and a harmonic with a node at the place is absent.
/// </summary>
[<Fact>]
let ``a string struck at a place lacks the harmonics that have a node there`` () =
    let burst = clipOf (Excitation.noiseBurst noiseKey 48000 0.004)
    let plain = rendered (struck burst None)

    for place in [ 0.25f; 0.5f ] do
        let placed = rendered (struck burst (Some place))

        for harmonic in 1..8 do
            let ratio = partial harmonic placed / partial harmonic plain
            let expected = abs (2.0 * Math.Sin(Math.PI * float harmonic * float place))
            Assert.True(abs (ratio - expected) < 0.05, $"place {place}, harmonic {harmonic}: {ratio} against {expected}")

/// <summary>
/// A string struck by two hammers of two widths sounds each harmonic in the proportion of the two pulses' spectra at that harmonic, the spectra being summed from the samples of the clips: the soft hammer is the duller.
/// </summary>
[<Fact>]
let ``a string struck by hammers of two widths has each harmonic in the proportion of the spectra`` () =
    let narrow = clipOf (Excitation.hammer 48000 (24.0 / 48000.0) 1.0f)
    let wide = clipOf (Excitation.hammer 48000 (60.0 / 48000.0) 1.0f)
    let fundamental, _ = pole ReadCubic 0.05 0.9995 (float hertz)

    let spectrum clip harmonic =
        Seq.init (Clip.length clip) (fun index ->
            Complex(float (Clip.sampleAt (int64 index) clip), 0.0) * Complex.Exp(Complex(0.0, -fundamental * float harmonic * float index)))
        |> Seq.fold (+) Complex.Zero
        |> _.Magnitude

    let fromNarrow = rendered (struck narrow None)
    let fromWide = rendered (struck wide None)

    for harmonic in 1..6 do
        let left = partial harmonic fromNarrow * spectrum wide harmonic
        let right = partial harmonic fromWide * spectrum narrow harmonic
        Assert.True(abs (left - right) <= 0.01 * max left right + 1.0e-4, $"harmonic {harmonic}: {left} against {right}")

    Assert.True(partial 6 fromNarrow / partial 1 fromNarrow > partial 6 fromWide / partial 1 fromWide, "the narrow hammer is not the brighter")
