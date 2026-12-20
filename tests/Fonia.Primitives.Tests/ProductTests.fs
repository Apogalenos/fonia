module Fonia.Primitives.Tests.ProductTests

open System
open System.Numerics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Analysis
open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The two forms of filling a block.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

/// <summary>
/// What is done to a block or two.
/// </summary>
type private Operation =
    | Ring
    | Gain of factor: float32
    | Ramped of ramp: Ramp
    | Modulate of depth: float32

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

let private pool = [| 1.0e8f; 1.0f; -1.0e8f; 0.1f; 3.3f; -0.7f; 0.0f; -0.0f; 1.0e-30f; 123456.78f; -2.5f; 0.5f |]

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// A ramp that must be valid.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The ramp.</returns>
let private rampOf startSample startValue endSample endValue =
    match Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue with
    | Ok ramp -> ramp
    | Error error -> failwith $"a ramp of the test is refused: %A{error}"

/// <summary>
/// The rate of a number of hertz.
/// </summary>
/// <param name="hertz">The hertz, positive.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error error -> failwith $"a rate of the test is refused: %A{error}"

/// <summary>
/// Applies an operation to a part of two blocks with one of the two forms, writing the same part of the target.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="operation">What is done.</param>
/// <param name="clock">The clock of the first element of the blocks.</param>
/// <param name="first">The first block, which is the only one read by a gain.</param>
/// <param name="second">The second block.</param>
/// <param name="target">The block written.</param>
/// <param name="start">The index of the first element of the part.</param>
/// <param name="length">The length of the part.</param>
let private applyPart form operation clock first second target start length =
    let one = ReadOnlySpan<float32>(first, start, length)
    let two = ReadOnlySpan<float32>(second, start, length)
    let written = Span<float32>(target, start, length)
    let scratch = Span<float32>(Array.zeroCreate<float32> length)
    let at = (clock + int64 start) * 1L<sample>

    match form, operation with
    | ByNumbers, Ring -> Product.multiplyNumbers one two written
    | ByLanes, Ring -> Product.multiplyLanes one two written
    | ByNumbers, Gain factor -> Product.gainNumbers factor one written
    | ByLanes, Gain factor -> Product.gainLanes factor one written
    | ByNumbers, Ramped ramp -> Product.rampedGainNumbers ramp at scratch one written
    | ByLanes, Ramped ramp -> Product.rampedGainLanes ramp at scratch one written
    | ByNumbers, Modulate depth -> Product.amplitudeModulateNumbers depth one two written
    | ByLanes, Modulate depth -> Product.amplitudeModulateLanes depth one two written

/// <summary>
/// Applies an operation to two whole blocks.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="operation">What is done.</param>
/// <param name="first">The first block.</param>
/// <param name="second">The second block.</param>
/// <returns>The block written, as long as the first.</returns>
let private applied form operation first second =
    let target = Array.create (Array.length first) -99.0f
    applyPart form operation 0L first second target 0 (Array.length first)
    target

/// <summary>
/// Applies an operation to the same blocks cut at the given places and written piece by piece.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="operation">What is done.</param>
/// <param name="cuts">The sizes of the pieces, in order; the last piece takes what is left.</param>
/// <param name="first">The first block.</param>
/// <param name="second">The second block.</param>
/// <returns>The block written.</returns>
let private appliedInPieces form operation cuts first second =
    let target = Array.create (Array.length first) -99.0f

    let pieces =
        cuts
        |> List.scan (fun start size -> min (Array.length first) (start + size)) 0
        |> List.pairwise
        |> List.map (fun (start, finish) -> start, finish - start)

    for start, size in pieces do
        applyPart form operation 0L first second target start size

    let done' = pieces |> List.sumBy snd
    applyPart form operation 0L first second target done' (Array.length first - done')
    target

let private pairs =
    Gen.choose (0, 71)
    |> Gen.bind (fun length -> Gen.zip (Gen.arrayOfLength length (Gen.elements pool)) (Gen.arrayOfLength length (Gen.elements pool)))
    |> Arb.fromGen

let private operations =
    [ Ring
      Gain 0.3f
      Gain -0.0f
      Ramped(rampOf 3L 0.25 40L -1.5)
      Modulate 0.75f
      Modulate -3.0f ]

/// <summary>
/// The product of two blocks is the product of each pair, rounded once, built by hand with a signed zero and a result that
/// is not exact, in both forms.
/// </summary>
[<Fact>]
let ``the product of two blocks is the product of each pair by hand`` () =
    let first = [| 2.0f; -3.0f; 0.5f; 0.25f; -0.0f; 7.0f; 0.1f |]
    let second = [| 4.0f; 0.5f; -8.0f; 0.25f; 5.0f; 0.0f; 0.3f |]
    let expected = [| 8.0f; -1.5f; -4.0f; 0.0625f; -0.0f; 0.0f; 0.1f * 0.3f |]

    for form in [ ByNumbers; ByLanes ] do
        same (patternsOf expected) (patternsOf (applied form Ring first second))

/// <summary>
/// The product does not depend on the order of the two blocks, bit for bit.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``the product of two blocks does not depend on their order`` () =
    Prop.forAll pairs (fun (first, second) -> patternsOf (applied ByLanes Ring first second) = patternsOf (applied ByLanes Ring second first))

/// <summary>
/// A gain of a constant is the number times the factor, and a gain of one leaves every number as it was, a signed zero
/// included.
/// </summary>
[<Fact>]
let ``a constant gain multiplies each number once`` () =
    let source = [| 1.0f; -2.0f; 3.0f; 0.0f; -0.0f; 5.5f; 1.0e-30f |]

    for form in [ ByNumbers; ByLanes ] do
        same (patternsOf [| 0.5f; -1.0f; 1.5f; 0.0f; -0.0f; 2.75f; 0.5e-30f |]) (patternsOf (applied form (Gain 0.5f) source source))
        same (patternsOf source) (patternsOf (applied form (Gain 1.0f) source source))
        same (patternsOf [| -1.0f; 2.0f; -3.0f; -0.0f; 0.0f; -5.5f; -1.0e-30f |]) (patternsOf (applied form (Gain -1.0f) source source))

/// <summary>
/// A gain that is a ramp is the source times the ramp's value at the clock of each sample, rounded once to single
/// precision, and a block that starts later begins at the ramp's value there.
/// </summary>
[<Fact>]
let ``a ramped gain follows the ramp from the clock of each sample`` () =
    let ramp = rampOf 4L 0.0 12L 1.0
    let source = Array.create 20 2.0f
    let values = [| for clock in 0..19 -> 2.0f * float32 (Ramp.valueAt ramp (int64 clock * 1L<sample>)) |]

    for form in [ ByNumbers; ByLanes ] do
        same (patternsOf values) (patternsOf (applied form (Ramped ramp) source source))
        let target = Array.create 10 -99.0f
        applyPart form (Ramped ramp) 10L source source target 0 10
        same (patternsOf values[10..]) (patternsOf target)

    same (patternsOf [| 0.0f; 0.0f; 0.0f; 0.0f; 0.0f; 0.25f; 0.5f; 0.75f; 1.0f; 1.25f; 1.5f; 1.75f; 2.0f |]) (patternsOf values[..12])

/// <summary>
/// Amplitude modulation is the carrier times one plus the depth times the modulator, built by hand on numbers that are
/// exact.
/// </summary>
[<Fact>]
let ``amplitude modulation is the carrier times one plus the depth times the modulator`` () =
    let carrier = [| 1.0f; 2.0f; -1.0f; 0.5f; 4.0f |]
    let modulator = [| 0.0f; 1.0f; -1.0f; 0.5f; -2.0f |]

    for form in [ ByNumbers; ByLanes ] do
        same (patternsOf [| 1.0f; 3.0f; -0.5f; 0.625f; 0.0f |]) (patternsOf (applied form (Modulate 0.5f) carrier modulator))
        same (patternsOf carrier) (patternsOf (applied form (Modulate 0.0f) carrier modulator))

/// <summary>
/// The operations of the amplitude are three in float32 in the written order, none fused: the result is the same as the
/// three operations written out, bit for bit, on the generated blocks.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``amplitude modulation is three rounded operations in the written order`` () =
    Prop.forAll pairs (fun (carrier, modulator) ->
        let depth = 0.1f
        let written = Array.map2 (fun c m -> c * (1.0f + depth * m)) carrier modulator
        patternsOf (applied ByLanes (Modulate depth) carrier modulator) = patternsOf written)

/// <summary>
/// The vector form equals the scalar form bit for bit on every operation, on any blocks of up to 71 numbers.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``the vector form equals the scalar form on every operation`` () =
    Prop.forAll pairs (fun (first, second) ->
        operations |> List.forall (fun operation -> patternsOf (applied ByNumbers operation first second) = patternsOf (applied ByLanes operation first second)))

/// <summary>
/// The edges of the vector form: on each pinned length from zero to a length that is no multiple of four, both forms agree
/// for every operation and the same block in every length.
/// </summary>
[<Fact>]
let ``both forms agree on every pinned length for every operation`` () =
    for length in lengths do
        let first = Array.init length (fun index -> float32 (index - 5) * 0.37f)
        let second = Array.init length (fun index -> float32 (index % 7) - 2.5f)

        for operation in operations do
            same (patternsOf (applied ByNumbers operation first second)) (patternsOf (applied ByLanes operation first second))

/// <summary>
/// A block cut anywhere and written piece by piece, in either form, equals the whole bit for bit, for every operation;
/// the ramp's pieces start at their own clocks.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``blocks cut anywhere give the same bits as the whole`` () =
    let cuts = Gen.listOf (Gen.choose (0, 20))
    let cases = Gen.zip (Arb.toGen pairs) cuts |> Arb.fromGen

    Prop.forAll cases (fun ((first, second), pieces) ->
        operations
        |> List.forall (fun operation ->
            [ ByNumbers; ByLanes ]
            |> List.forall (fun form -> patternsOf (applied form operation first second) = patternsOf (appliedInPieces form operation pieces first second))))

/// <summary>
/// The target may be either source: a block written over the first, or over the second, equals one written elsewhere.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``a block may be written over either source`` () =
    Prop.forAll pairs (fun (first, second) ->
        [ Ring; Modulate 0.75f ]
        |> List.forall (fun operation ->
            let elsewhere = applied ByLanes operation first second
            let overFirst = Array.copy first
            applyPart ByLanes operation 0L overFirst second overFirst 0 first.Length
            let overSecond = Array.copy second
            applyPart ByLanes operation 0L first overSecond overSecond 0 first.Length
            patternsOf elsewhere = patternsOf overFirst && patternsOf elsewhere = patternsOf overSecond))

/// <summary>
/// Only as many numbers are written as the three spans hold, and nothing beyond them is touched.
/// </summary>
[<Fact>]
let ``only as many samples are written as the shortest of the three spans holds`` () =
    let first = [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f |]
    let second = [| 2.0f; 2.0f; 2.0f; 2.0f; 2.0f |]

    for form in [ ByNumbers; ByLanes ] do
        let target = Array.create 6 -99.0f
        applyPart form Ring 0L first second target 0 5
        same (patternsOf [| 2.0f; 4.0f; 6.0f; 8.0f; 10.0f; -99.0f |]) (patternsOf target)

    let short = Array.create 3 -99.0f
    Product.multiplyLanes (ReadOnlySpan<float32> first) (ReadOnlySpan<float32> second) (Span<float32> short)
    same (patternsOf [| 2.0f; 4.0f; 6.0f |]) (patternsOf short)

/// <summary>
/// A planted wrong answer: the sum of the two blocks in place of their product. The hand-built check refuses it.
/// </summary>
[<Fact>]
let ``the product check refuses a sum`` () =
    let first = [| 2.0f; -3.0f; 0.5f |]
    let second = [| 4.0f; 0.5f; -8.0f |]
    let planted = Array.map2 (+) first second
    same false (patternsOf [| 8.0f; -1.5f; -4.0f |] = patternsOf planted)
    same true (patternsOf [| 8.0f; -1.5f; -4.0f |] = patternsOf (applied ByLanes Ring first second))

/// <summary>
/// A planted wrong answer: the modulator added to the carrier in place of multiplying it. The hand-built check refuses it.
/// </summary>
[<Fact>]
let ``the amplitude check refuses an added modulator`` () =
    let carrier = [| 1.0f; 2.0f; -1.0f; 0.5f; 4.0f |]
    let modulator = [| 0.0f; 1.0f; -1.0f; 0.5f; -2.0f |]
    let planted = Array.map2 (fun c m -> c + 0.5f * m) carrier modulator
    same false (patternsOf [| 1.0f; 3.0f; -0.5f; 0.625f; 0.0f |] = patternsOf planted)

/// <summary>
/// A planted wrong answer: the multiply and add fused, which rounds once in place of twice. The generated blocks show a
/// difference somewhere, so the three-operation check refuses a fused form.
/// </summary>
[<Fact>]
let ``the three-operation check refuses a fused multiply and add`` () =
    let carrier = Array.init 1000 (fun index -> float32 (index % 13) * 0.37f + 0.1f)
    let modulator = Array.init 1000 (fun index -> float32 (index % 17) * 0.11f - 0.9f)
    let written = Array.map2 (fun c m -> c * (1.0f + 0.1f * m)) carrier modulator
    let fused = Array.map2 (fun c m -> c * MathF.FusedMultiplyAdd(0.1f, m, 1.0f)) carrier modulator
    same false (patternsOf written = patternsOf fused)

/// <summary>
/// A planted wrong answer: every piece of a ramped gain begins its ramp at clock zero. The cut check refuses it.
/// </summary>
[<Fact>]
let ``the cut check refuses a ramp that forgets its clock`` () =
    let ramp = rampOf 3L 0.25 40L -1.5
    let source = Array.create 30 1.5f
    let whole = applied ByLanes (Ramped ramp) source source
    let target = Array.create 30 -99.0f

    for start in [ 0; 10; 20 ] do
        applyPart ByLanes (Ramped ramp) (int64 -start) source source target start 10

    same false (patternsOf whole = patternsOf target)
    same true (patternsOf whole = patternsOf (appliedInPieces ByLanes (Ramped ramp) [ 10; 10 ] source source))

let private pointCount = 4096

let private spectralRate = 65536

let private sineError = 2.4 * Math.Pow(2.0, -23.0)

let private rounding = Math.Pow(2.0, -24.0)

let private transformError = 1e-12

/// <summary>
/// The sine of a steady pitch in a frame, by the oscillator.
/// </summary>
/// <param name="bins">The pitch in bins of the frame.</param>
/// <returns>The frame.</returns>
let private tone bins =
    let block = Array.zeroCreate pointCount
    SineOscillator.fillLanes (Pitch.held (rateOf spectralRate) (float bins * float spectralRate / float pointCount * 1.0<hertz>)) Phase.zero 0L<sample> (Span<float32> block) |> ignore
    block

/// <summary>
/// The line amplitudes of a frame: for each bin from zero to half the frame, the coefficient of the sine and the
/// coefficient of the cosine. Bin k of the transform of a sine of N points and amplitude b is minus i N b over two, and of
/// a cosine N b over two.
/// </summary>
/// <param name="samples">The frame.</param>
/// <returns>The two coefficients of each bin.</returns>
let private lines samples =
    let block =
        match Block.ofPoints (samples |> Array.map (fun sample -> Complex(float sample, 0.0))) with
        | Ok block -> block
        | Error error -> failwith $"the frame is refused: %A{error}"

    let points = Fourier.forward block |> Block.points
    [| for bin in 0 .. pointCount / 2 -> -2.0 * points[bin].Imaginary / float pointCount, 2.0 * points[bin].Real / float pointCount |]

/// <summary>
/// The worst distance of the lines of a frame from the lines it should have, in both coefficients.
/// </summary>
/// <param name="expected">For each bin that holds a line, the coefficient of the sine and of the cosine; every other bin is zero.</param>
/// <param name="samples">The frame.</param>
/// <returns>The worst distance and its bin.</returns>
let private worstLine expected samples =
    lines samples
    |> Array.mapi (fun bin (sine, cosine) ->
        let wantedSine, wantedCosine = Map.tryFind bin expected |> Option.defaultValue (0.0, 0.0)
        max (abs (sine - wantedSine)) (abs (cosine - wantedCosine)), bin)
    |> Array.max

let private ringError = 2.0 * sineError + sineError * sineError + rounding

/// <summary>
/// The error of one sample of an amplitude-modulated sine of a depth, analysed before the run: the modulator's error times
/// the depth, one rounding of the depth times the modulator and one of the sum, which is below two, give the factor's
/// error; the carrier's error times the factor, at most 1 + depth, and the factor's error times the carrier add to the
/// sample, with one rounding of the product, at most 2 to the power -24 times 1 + depth.
/// </summary>
/// <param name="depth">The depth, between zero and one.</param>
/// <returns>The bound on any sample.</returns>
let private modulationError depth =
    let factor = depth * sineError + depth * rounding + rounding
    factor + (1.0 + depth) * sineError + factor * sineError + (1.0 + depth) * rounding

/// <summary>
/// Ring modulation of two sines of whole bins holds a line of half amplitude at the difference of the frequencies and a
/// line of minus half amplitude at their sum, both of cosines, and nothing at either frequency or elsewhere, within the
/// bound that follows from the kernels' analysed errors and the transform's.
/// </summary>
[<Fact>]
let ``ring modulation of two sines holds the sum and the difference and neither sine`` () =
    for carrierBin, modulatorBin in [ 100, 37; 37, 100; 1000, 3; 5, 1 ] do
        let product = Array.zeroCreate pointCount
        Product.multiplyLanes (ReadOnlySpan<float32> (tone carrierBin)) (ReadOnlySpan<float32> (tone modulatorBin)) (Span<float32> product)
        let expected = Map [ abs (carrierBin - modulatorBin), (0.0, 0.5); carrierBin + modulatorBin, (0.0, -0.5) ]
        let worst, bin = worstLine expected product
        Assert.True(worst <= 2.0 * ringError + transformError, $"bins {carrierBin} and {modulatorBin}: {worst} off at bin {bin}")

/// <summary>
/// Amplitude modulation of a sine by a sine holds the carrier at its amplitude and two sidebands of half the depth, at the
/// difference of the frequencies and at their sum (the second of minus a half), and nothing elsewhere, within the bound of
/// the kernels and the transform.
/// </summary>
[<Fact>]
let ``amplitude modulation holds the carrier and two sidebands of half the depth`` () =
    for depth in [ 0.5; 1.0; 0.25 ] do
        for carrierBin, modulatorBin in [ 100, 37; 1000, 3 ] do
            let modulated = Array.zeroCreate pointCount
            Product.amplitudeModulateLanes (float32 depth) (ReadOnlySpan<float32> (tone carrierBin)) (ReadOnlySpan<float32> (tone modulatorBin)) (Span<float32> modulated)
            let expected = Map [ carrierBin, (1.0, 0.0); carrierBin - modulatorBin, (0.0, depth / 2.0); carrierBin + modulatorBin, (0.0, -depth / 2.0) ]
            let worst, bin = worstLine expected modulated
            Assert.True(worst <= 2.0 * modulationError depth + transformError, $"depth {depth}, bins {carrierBin} and {modulatorBin}: {worst} off at bin {bin}")

/// <summary>
/// The spectral checks refuse planted answers: a ring modulator that adds in place of multiplying, and an amplitude
/// modulator of twice the depth, each many times the bound off.
/// </summary>
[<Fact>]
let ``the spectral checks refuse an added pair and a doubled depth`` () =
    let added = Array.map2 (+) (tone 100) (tone 37)
    let ring = Map [ 63, (0.0, 0.5); 137, (0.0, -0.5) ]
    same true (fst (worstLine ring added) > 100.0 * (2.0 * ringError + transformError))
    let doubled = Array.zeroCreate pointCount
    Product.amplitudeModulateLanes 1.0f (ReadOnlySpan<float32> (tone 100)) (ReadOnlySpan<float32> (tone 37)) (Span<float32> doubled)
    let wanted = Map [ 100, (1.0, 0.0); 63, (0.0, 0.25); 137, (0.0, -0.25) ]
    same true (fst (worstLine wanted doubled) > 100.0 * (2.0 * modulationError 0.5 + transformError))
