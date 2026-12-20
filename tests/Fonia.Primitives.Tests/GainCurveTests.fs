module Fonia.Primitives.Tests.GainCurveTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Primitives.Tests.EffectSupport
open Fonia.Vectors

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

let private roundingUnit = Math.Pow(2.0, -24.0)

let private decibelsPerOctave = BitConverter.UInt32BitsToSingle 0x40C0A8C1u

let private levelFloor = BitConverter.UInt32BitsToSingle 0x358637BDu

/// <summary>
/// A finite ratio that must be valid.
/// </summary>
/// <param name="value">The ratio.</param>
/// <returns>The finite case of the compression ratio.</returns>
let private finite value =
    match Ratio.create value with
    | Ok ratio -> Finite ratio
    | Error error -> failwith $"a ratio of the tests is refused: %A{error}"

/// <summary>
/// The curve of a threshold, a ratio and a knee width that must all be valid.
/// </summary>
/// <param name="threshold">The threshold in decibels.</param>
/// <param name="ratio">The compression ratio.</param>
/// <param name="knee">The knee width in decibels.</param>
/// <returns>The curve.</returns>
let private curveOf threshold ratio knee =
    match Threshold.create threshold, KneeWidth.create knee with
    | Ok level, Ok width -> GainCurve.make level ratio width
    | _ -> failwith "a threshold or a knee width of the tests is refused"

let private standardCurve = curveOf -20.0f (finite 4.0f) 6.0f

let private curveSets =
    [ "a", -20.0f, finite 4.0f, 6.0f
      "b", -18.0f, finite 3.0f, 4.0f
      "limiting", -20.0f, Limiting, 6.0f
      "hard", -12.5f, finite 2.0f, 0.0f ]

let private otherSets =
    [ -30.0f, finite 8.0f, 10.0f
      -24.5f, finite 20.0f, 12.0f
      -10.0f, finite 1.0f, 6.0f
      -20.0f, Limiting, 0.0f
      -12.5f, finite 2.0f, 0.0f ]

/// <summary>
/// The levels of a block by the vector form.
/// </summary>
/// <param name="source">The numbers.</param>
/// <returns>The levels in decibels.</returns>
let private levelsByLanes source =
    let target = Array.zeroCreate (Array.length source)
    GainCurve.levels (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The levels of a block by the scalar form.
/// </summary>
/// <param name="source">The numbers.</param>
/// <returns>The levels in decibels.</returns>
let private levelsByNumbers source =
    let target = Array.zeroCreate (Array.length source)
    GainCurve.levelsNumbers (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The reductions of a block of levels by the vector form.
/// </summary>
/// <param name="curve">The curve.</param>
/// <param name="source">The levels in decibels.</param>
/// <returns>The reductions in decibels.</returns>
let private reductionsByLanes curve source =
    let target = Array.zeroCreate (Array.length source)
    GainCurve.reductions curve (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The reductions of a block of levels by the scalar form.
/// </summary>
/// <param name="curve">The curve.</param>
/// <param name="source">The levels in decibels.</param>
/// <returns>The reductions in decibels.</returns>
let private reductionsByNumbers curve source =
    let target = Array.zeroCreate (Array.length source)
    GainCurve.reductionsNumbers curve (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The gains of a block of reductions by the vector form.
/// </summary>
/// <param name="source">The reductions in decibels.</param>
/// <returns>The linear gains.</returns>
let private gainsByLanes source =
    let target = Array.zeroCreate (Array.length source)
    GainCurve.gains (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The gains of a block of reductions by the scalar form.
/// </summary>
/// <param name="source">The reductions in decibels.</param>
/// <returns>The linear gains.</returns>
let private gainsByNumbers source =
    let target = Array.zeroCreate (Array.length source)
    GainCurve.gainsNumbers (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The level in decibels of a number from its definition, in double: 20 log10 of the larger of the magnitude and 1e-6.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The level.</returns>
let private levelReference value = 20.0 * Math.Log10(max (abs (widened value)) 1.0e-6)

/// <summary>
/// The reduction in decibels of the paper's curve (Giannoulis, Massberg and Reiss 2012, equation 4) in double: x minus its
/// output, with the quadratic knee, written as the reduction itself.
/// </summary>
/// <param name="threshold">The threshold.</param>
/// <param name="ratio">The ratio; infinity for a limiter.</param>
/// <param name="knee">The knee width.</param>
/// <param name="level">The input level.</param>
/// <returns>The reduction.</returns>
let private reductionReference threshold ratio knee level =
    let over = level - threshold
    let slope = 1.0 - 1.0 / ratio
    let inside = over + knee / 2.0

    match 2.0 * over <= -knee, 2.0 * over >= knee with
    | true, _ -> 0.0
    | _, true -> over * slope
    | _ -> slope * inside * inside / (2.0 * knee)

/// <summary>
/// The analysed bound of the reduction in decibels, from the levels of the operations in the remarks of the tests: eight
/// times the rounding unit times the sum of the excess and the knee width.
/// </summary>
/// <param name="threshold">The threshold.</param>
/// <param name="knee">The knee width.</param>
/// <param name="level">The input level.</param>
/// <returns>The largest error allowed.</returns>
let private reductionBound threshold knee level = 8.0 * roundingUnit * (abs (level - threshold) + knee)

/// <summary>
/// The patterns of the magnitudes of a block, for a comparison where not-a-number counts as one pattern.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The bit pattern.</returns>
let private patternOf value = BitConverter.SingleToUInt32Bits value

/// <summary>
/// The threshold, the knee width and the ratio are each checked once, by their makers: the edges of each range are
/// accepted, anything outside them (and every not-a-number and infinity) is a typed error that carries the number.
/// </summary>
[<Fact>]
let ``the makers of the parameters accept their ranges and refuse the rest`` () =
    for value in [ -1000.0f; -20.0f; 0.0f; 1000.0f ] do
        match Threshold.create value with
        | Ok(Threshold.Decibels kept) -> same value kept
        | Error error -> Assert.Fail $"{value} is refused: %A{error}"

    for value in [ 0.0f; 6.0f; 1000.0f ] do
        match KneeWidth.create value with
        | Ok(KneeWidth.Decibels kept) -> same value kept
        | Error error -> Assert.Fail $"{value} is refused: %A{error}"

    for value in [ 1.0f; 4.0f; Single.MaxValue ] do
        match Ratio.create value with
        | Ok(Ratio.Value kept) -> same value kept
        | Error error -> Assert.Fail $"{value} is refused: %A{error}"

    let refusedThresholds = [ 1000.0001f; -1000.0001f; Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN; Single.MaxValue ]
    let refusedKnees = [ -0.0001f; -1.0f; 1000.0001f; Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN ]
    let refusedRatios = [ 0.99999994f; 0.0f; -4.0f; Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN ]

    for value in refusedThresholds do
        match Threshold.create value with
        | Error(ThresholdOutsideRange carried) -> same (patternOf value) (patternOf carried)
        | Ok _ -> Assert.Fail $"the threshold {value} is accepted"

    for value in refusedKnees do
        match KneeWidth.create value with
        | Error(KneeOutsideRange carried) -> same (patternOf value) (patternOf carried)
        | Ok _ -> Assert.Fail $"the knee width {value} is accepted"

    for value in refusedRatios do
        match Ratio.create value with
        | Error(RatioOutsideRange carried) -> same (patternOf value) (patternOf carried)
        | Ok _ -> Assert.Fail $"the ratio {value} is accepted"

/// <summary>
/// The level kernel against 20 log10 of the larger of the magnitude and 1e-6 in double, over every power of two from 2^-40
/// to 2^127 times seven mantissas, both signs, and the floor and its neighbours.
/// </summary>
/// <remarks>
/// Bound written before the run. The logarithm's stated error is 2.2 units in the last place of its result over the whole
/// domain (1.5 within a sixty-fourth of one), which is at most 2.2 * 2^-23 of the result in relative terms; the constant
/// 20 log10 2 is rounded to float32 once (relative error at most 2^-24) and the product is rounded once (2^-24). So the
/// level is within (2.2 * 2^-23 + 2 * 2^-24) = 3.82e-7 of its magnitude, relative. The floor of the engine is the float32
/// nearest 1e-6 and the reference's is 1e-6 itself: they differ by 20 log10(1e-6 / 1e-6f) = 1.1e-8 dB, covered by an added
/// 2e-8. The input is a float32, exact in both.
/// </remarks>
[<Fact>]
let ``the level is 20 log10 of the larger of the magnitude and the floor within the analysed bound`` () =
    let mantissas = [ 1.0f; 1.0000001f; 1.2f; 1.4142135f; 1.5f; 1.7320508f; 1.9999999f ]

    let inputs =
        [| for exponent in -40..127 do
               for mantissa in mantissas do
                   let value = mantissa * float32 (Math.Pow(2.0, float exponent))
                   yield value
                   yield -value
           for value in [ 0.0f; -0.0f; levelFloor; 1.4e-45f; 1.0e-40f; 1.0e-7f; 0.999999f; 1.000001f; 0.05f; 0.5f; Single.MaxValue ] do
               yield value
               yield -value |]

    let produced = levelsByNumbers inputs

    for index in 0 .. inputs.Length - 1 do
        let reference = levelReference inputs[index]
        let bound = 3.82e-7 * abs reference + 2.0e-8
        let error = abs (widened produced[index] - reference)

        if not (error <= bound) then
            Assert.Fail $"the level of {inputs[index]} is {produced[index]}, {error} from {reference}, above {bound}"

/// <summary>
/// The values of the level kernel that no bound is needed for, built by hand: a power of two from 2^-19 to 2^127 gives its
/// exponent exactly, so its level is that whole number times the float32 constant rounded once; one gives positive zero in
/// both signs; zero, negative zero, a subnormal and anything under the floor give the level of the floor; the infinities
/// give positive infinity and a not-a-number stays one.
/// </summary>
[<Fact>]
let ``the level of a power of two is its exponent times the constant, rounded once, and the floor and the edges are pinned`` () =
    for exponent in -19..127 do
        let value = float32 (Math.Pow(2.0, float exponent))
        let expected = float32 exponent * decibelsPerOctave
        same (patternOf expected) (patternOf (GainCurve.levelNumber value))
        same (patternOf expected) (patternOf (GainCurve.levelNumber -value))

    same 0u (patternOf (GainCurve.levelNumber 1.0f))
    same 0u (patternOf (GainCurve.levelNumber -1.0f))
    let atFloor = patternOf (GainCurve.levelNumber levelFloor)

    for value in [ 0.0f; -0.0f; 1.4e-45f; 1.0e-40f; 1.0e-7f; -1.0e-7f; 9.9999e-7f ] do
        same atFloor (patternOf (GainCurve.levelNumber value))

    same true (abs (widened (GainCurve.levelNumber levelFloor) + 120.0) < 1.0e-4)
    same (patternOf Single.PositiveInfinity) (patternOf (GainCurve.levelNumber Single.PositiveInfinity))
    same (patternOf Single.PositiveInfinity) (patternOf (GainCurve.levelNumber Single.NegativeInfinity))
    same true (Single.IsNaN(GainCurve.levelNumber Single.NaN))

/// <summary>
/// The curve in decibels against the stored table of the compressor (threshold -20, ratio 4, knee 6, input from -80 to 0 in
/// half decibels, the ends of the knee and the threshold among them).
/// </summary>
/// <remarks>
/// Bound written before the run, per point. The excess over = x - T is one rounding (2^-24 of itself), inside = over + W/2
/// one more, then q = inside * inside, p = q * s and the quotient p / 2W one each, with s = 1 - 1/R rounded twice (error at
/// most 1.5 * 2^-24, and none at all for R = 4). Above the knee xL = over * s is two roundings plus the error of s, at most
/// 3.5 * 2^-24 of the excess; inside the knee the errors of the two sums enter with a slope of at most s and the three
/// operations after them add 3 * 2^-24 of xL, in all at most 3.75 * 2^-24 of the knee width; a point where the float32
/// excess falls in the other region than the true one costs at most the rounding of the excess again. Eight times 2^-24
/// times (the excess + the knee width) covers all of them. The output is x - xL, one rounding more, 2^-24 of itself. Here
/// the excess is at most 60, the knee is 6 and the output at most 80 in magnitude: 3.15e-5 + 4.8e-6 = 3.63e-5 dB.
/// </remarks>
[<Fact>]
let ``the curve gives the stored table within the analysed bound`` () =
    let rows = StoredVectors.rows 2 "effects/compressor-curve"
    same 161 rows.Length

    for row in rows do
        let level = float32 row[0]
        let produced = widened (GainCurve.outputNumber standardCurve level)
        let bound = reductionBound -20.0 6.0 row[0] + roundingUnit * abs row[1]
        let error = abs (produced - row[1])

        if not (error <= bound) then
            Assert.Fail $"the curve at {level} dB is {produced}, {error} from the stored {row[1]}, above {bound}"

/// <summary>
/// The reduction against the formula in double for eight curves, among them a hard knee, a limiter, a ratio of one and
/// ratios that are not exact in float32, over levels from -130 to 60 in an eighth of a decibel and the ends of each knee
/// with their neighbours, by the vector and the scalar form.
/// </summary>
/// <remarks>
/// Bound written before the run: the per-point bound of the stored table above (eight times 2^-24 times the sum of the
/// excess and the knee width), which includes the error of the slope for any ratio. The slope is exact for the ratios 1, 2,
/// 4, 8 and the limiter and carries the error stated above for 3 and 20; every threshold and knee of the sets is exact.
/// </remarks>
[<Fact>]
let ``the reduction is the paper's formula within the analysed bound for other curves`` () =
    let sets = [ for _, threshold, ratio, knee in curveSets -> threshold, ratio, knee ] @ otherSets

    for threshold, ratio, knee in sets do
        let curve = curveOf threshold ratio knee

        let ratioNumber =
            match ratio with
            | Finite(Ratio.Value value) -> widened value
            | Limiting -> Double.PositiveInfinity

        let grid = [| for step in -1040..480 -> float32 step / 8.0f |]
        let low = threshold - knee / 2.0f
        let high = threshold + knee / 2.0f

        let ends =
            [| for value in [ low; high; threshold ] do
                   yield BitConverter.UInt32BitsToSingle(BitConverter.SingleToUInt32Bits value - 1u)
                   yield value
                   yield BitConverter.UInt32BitsToSingle(BitConverter.SingleToUInt32Bits value + 1u) |]

        let inputs = Array.append grid ends
        let byLanes = reductionsByLanes curve inputs
        same (patternsOf byLanes) (patternsOf (reductionsByNumbers curve inputs))

        for index in 0 .. inputs.Length - 1 do
            let level = widened inputs[index]
            let reference = reductionReference (widened threshold) ratioNumber (widened knee) level
            let bound = reductionBound (widened threshold) (widened knee) level
            let error = abs (widened byLanes[index] - reference)

            if not (error <= bound) then
                Assert.Fail $"threshold {threshold} knee {knee}: the reduction at {level} is {byLanes[index]}, {error} from {reference}, above {bound}"

/// <summary>
/// The pinned values of the reduction, built by hand on the curve of the stored table (threshold -20, ratio 4, knee 6): zero
/// at and below the start of the knee, the exact 0.5625 at the threshold, the exact 2.25 at the end of the knee from both
/// sides, the slope of three quarters above it, and the edges.
/// </summary>
[<Fact>]
let ``the reduction at the knee and the edges is pinned`` () =
    let reduction level = GainCurve.reductionNumber standardCurve level
    same 0u (patternOf (reduction -23.0f))
    same 0u (patternOf (reduction -80.0f))
    same 0u (patternOf (reduction Single.NegativeInfinity))
    same (patternOf 0.5625f) (patternOf (reduction -20.0f))
    same (patternOf 2.25f) (patternOf (reduction -17.0f))
    same (patternOf 7.5f) (patternOf (reduction -10.0f))
    same (patternOf 15.0f) (patternOf (reduction 0.0f))
    same (patternOf Single.PositiveInfinity) (patternOf (reduction Single.PositiveInfinity))
    same true (Single.IsNaN(reduction Single.NaN))
    same (patternOf -23.0f) (patternOf (GainCurve.outputNumber standardCurve -23.0f))
    let hard = curveOf -12.5f (finite 2.0f) 0.0f
    same 0u (patternOf (GainCurve.reductionNumber hard -12.5f))
    same 0u (patternOf (GainCurve.reductionNumber hard -12.6f))
    same (patternOf 0.5f) (patternOf (GainCurve.reductionNumber hard -11.5f))
    let noCompression = curveOf -20.0f (finite 1.0f) 6.0f

    for level in [ -80.0f; -20.0f; -10.0f; 0.0f; 700.0f ] do
        same 0u (patternOf (GainCurve.reductionNumber noCompression level))

    same true (Single.IsNaN(GainCurve.reductionNumber noCompression Single.PositiveInfinity))

/// <summary>
/// A ratio without limit is the limiter and is pinned: above the knee the output is the threshold itself, bit for bit (the
/// reduction is the whole excess), at the end of the knee it is the paper's value, and a ratio of the largest finite number
/// is not the same thing in the type.
/// </summary>
[<Fact>]
let ``a ratio without limit gives the threshold above the knee`` () =
    let limiter = curveOf -20.0f Limiting 6.0f

    for level in [ -16.5f; -16.0f; -10.0f; -3.5f; 0.0f; 24.0f ] do
        same (patternOf (level + 20.0f)) (patternOf (GainCurve.reductionNumber limiter level))
        same (patternOf -20.0f) (patternOf (GainCurve.outputNumber limiter level))

    same (patternOf 3.0f) (patternOf (GainCurve.reductionNumber limiter -17.0f))
    same (patternOf 0.75f) (patternOf (GainCurve.reductionNumber limiter -20.0f))
    same false (finite Single.MaxValue = Limiting)

/// <summary>
/// The bound has the power to tell a wrong curve from the right one: a hard knee in place of the soft one and a ratio of two
/// in place of four each leave the stored table by far more than the analysed bound of the table.
/// </summary>
[<Fact>]
let ``a planted wrong curve leaves the stored table by more than the bound`` () =
    let rows = StoredVectors.rows 2 "effects/compressor-curve"

    for wrong in [ curveOf -20.0f (finite 4.0f) 0.0f; curveOf -20.0f (finite 2.0f) 6.0f; curveOf -19.0f (finite 4.0f) 6.0f ] do
        let beyond =
            rows
            |> Array.exists (fun row ->
                let produced = widened (GainCurve.outputNumber wrong (float32 row[0]))
                abs (produced - row[1]) > reductionBound -20.0 6.0 row[0] + roundingUnit * abs row[1])

        same true beyond

/// <summary>
/// The gain kernel against 10^(-r/20) in double over reductions from -100 to 750 decibels.
/// </summary>
/// <remarks>
/// Bound written before the run, relative to the gain. The argument a = r * k is a float32 product with k = -log2(10)/20
/// rounded once: at most 2 * 2^-24 of |a|, and |a| = 0.1661 r, which moves the gain by ln 2 times that; the power kernel's
/// stated error is 1.00 unit in the last place, at most 2^-23 relative. So the relative error is at most
/// 0.6932 * 2 * 2^-24 * 0.1661 * r + 2^-23. For r = 100 that is 1.49e-6. The input is exact in both; 750 dB gives 3e-38,
/// still a normal number.
/// </remarks>
[<Fact>]
let ``the gain is ten to the minus reduction over twenty within the analysed bound`` () =
    let inputs = [| for step in -200..1500 -> float32 step / 2.0f |]
    let produced = gainsByNumbers inputs
    same (patternsOf produced) (patternsOf (gainsByLanes inputs))

    for index in 0 .. inputs.Length - 1 do
        let reduction = widened inputs[index]
        let reference = Math.Pow(10.0, -reduction / 20.0)
        let bound = (0.6932 * 2.0 * roundingUnit * 0.1661 * abs reduction + Math.Pow(2.0, -23.0)) * reference
        let error = abs (widened produced[index] - reference)

        if not (error <= bound) then
            Assert.Fail $"the gain of {reduction} dB is {produced[index]}, {error} from {reference}, above {bound}"

/// <summary>
/// The gain at the edges: no reduction is exactly one (of either zero), an infinite reduction and one that underflows give
/// positive zero, a negative reduction beyond the range gives positive infinity, a not-a-number stays one, and the gain of
/// the reduction 20 log10 2 is one half within the bound.
/// </summary>
[<Fact>]
let ``the gain at the edges is pinned`` () =
    same (patternOf 1.0f) (patternOf (GainCurve.gainNumber 0.0f))
    same (patternOf 1.0f) (patternOf (GainCurve.gainNumber -0.0f))
    same 0u (patternOf (GainCurve.gainNumber Single.PositiveInfinity))
    same 0u (patternOf (GainCurve.gainNumber 800.0f))
    same 0u (patternOf (GainCurve.gainNumber 3.0e38f))
    same (patternOf Single.PositiveInfinity) (patternOf (GainCurve.gainNumber -800.0f))
    same (patternOf Single.PositiveInfinity) (patternOf (GainCurve.gainNumber Single.NegativeInfinity))
    same true (Single.IsNaN(GainCurve.gainNumber Single.NaN))
    same true (abs (widened (GainCurve.gainNumber decibelsPerOctave) - 0.5) < 1.0e-6)

/// <summary>
/// The vector form equals the scalar form on every length around the vector widths, for the three kernels, over a ramp and
/// the edges, and in place the same bits as out of place.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form on every length`` () =
    let special = [| 0.0f; -0.0f; 1.0f; -23.0f; Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN; 1.0e-7f; 757.0f; 800.0f; -20.0f; -17.0f |]

    for length in lengths do
        let source = Array.init length (fun index -> if index % 4 = 3 then special[index / 4 % special.Length] else float32 (index - 11) * 3.7137f)
        same (patternsOf (Array.map GainCurve.levelNumber source)) (patternsOf (levelsByNumbers source))
        same (patternsOf (Array.map GainCurve.levelNumber source)) (patternsOf (levelsByLanes source))
        same (patternsOf (Array.map GainCurve.gainNumber source)) (patternsOf (gainsByNumbers source))
        same (patternsOf (Array.map GainCurve.gainNumber source)) (patternsOf (gainsByLanes source))

        for _, threshold, ratio, knee in curveSets do
            let curve = curveOf threshold ratio knee
            let expected = Array.map (GainCurve.reductionNumber curve) source
            same (patternsOf expected) (patternsOf (reductionsByNumbers curve source))
            same (patternsOf expected) (patternsOf (reductionsByLanes curve source))

        let inPlace = Array.copy source
        GainCurve.reductions standardCurve (ReadOnlySpan<float32> inPlace) (Span<float32> inPlace)
        same (patternsOf (reductionsByLanes standardCurve source)) (patternsOf inPlace)

/// <summary>
/// The vector form equals the scalar form on random blocks, for every curve and the other two kernels.
/// </summary>
[<Property>]
let ``the vector form equals the scalar form on random blocks`` () =
    let numbers = Gen.map (fun count -> float32 count / 7919.0f) (Gen.choose (-1500000000, 1500000000))
    let blocks = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.arrayOfLength length numbers)

    Prop.forAll (Arb.fromGen blocks) (fun source ->
        patternsOf (levelsByNumbers source) = patternsOf (levelsByLanes source)
        && patternsOf (gainsByNumbers source) = patternsOf (gainsByLanes source)
        && (curveSets
            |> List.forall (fun (_, threshold, ratio, knee) ->
                let curve = curveOf threshold ratio knee
                patternsOf (reductionsByNumbers curve source) = patternsOf (reductionsByLanes curve source))))

/// <summary>
/// Each kernel gives its stored hash over its stored input, by the vector form and by the scalar form; the hashes come from
/// an independent float32 evaluation in Python, the logarithm and the power through their own evaluations.
/// </summary>
[<Fact>]
let ``each kernel gives its stored hash over its stored input`` () =
    let levels = storedInput "gain-curve-level"
    same true (levels.Length > 1000)
    StoredHash.expectHash (storedHash "gain-curve-level") (levelsByLanes levels)
    StoredHash.expectHash (storedHash "gain-curve-level") (levelsByNumbers levels)

    let reductions = storedInput "gain-curve-reduction"
    same true (reductions.Length > 1700)

    for name, threshold, ratio, knee in curveSets do
        let curve = curveOf threshold ratio knee
        StoredHash.expectHash (storedHash $"gain-curve-reduction-{name}") (reductionsByLanes curve reductions)
        StoredHash.expectHash (storedHash $"gain-curve-reduction-{name}") (reductionsByNumbers curve reductions)

    let gains = storedInput "gain-curve-gain"
    same true (gains.Length > 1200)
    StoredHash.expectHash (storedHash "gain-curve-gain") (gainsByLanes gains)
    StoredHash.expectHash (storedHash "gain-curve-gain") (gainsByNumbers gains)
