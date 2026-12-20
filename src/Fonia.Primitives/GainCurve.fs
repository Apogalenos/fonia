namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// Why a number is not a threshold.
/// </summary>
type ThresholdFault = ThresholdOutsideRange of decibels: float32

/// <summary>
/// The level in decibels above which a compressor acts, from minus one thousand to one thousand.
/// </summary>
type Threshold =
    private
        {
            /// The level in decibels.
            ThresholdOf: float32
        }

module Threshold =

    /// <summary>
    /// Makes a threshold.
    /// </summary>
    /// <param name="decibels">The level in decibels.</param>
    /// <returns>The threshold, or the fault with the number.</returns>
    let create decibels =
        match abs decibels <= 1000.0f with
        | true -> Ok { ThresholdOf = decibels }
        | false -> Error(ThresholdOutsideRange decibels)

    /// <summary>
    /// The level of a threshold, for matching in place of an accessor.
    /// </summary>
    /// <param name="threshold">The threshold.</param>
    /// <returns>The level in decibels.</returns>
    let (|Decibels|) threshold = threshold.ThresholdOf

/// <summary>
/// Why a number is not a knee width.
/// </summary>
type KneeFault = KneeOutsideRange of decibels: float32

/// <summary>
/// The width in decibels of the soft knee around the threshold, from zero (a hard knee) to one thousand.
/// </summary>
type KneeWidth =
    private
        {
            /// The width in decibels.
            KneeOf: float32
        }

module KneeWidth =

    /// <summary>
    /// Makes a knee width.
    /// </summary>
    /// <param name="decibels">The width in decibels.</param>
    /// <returns>The width, or the fault with the number.</returns>
    let create decibels =
        match decibels >= 0.0f && decibels <= 1000.0f with
        | true -> Ok { KneeOf = decibels }
        | false -> Error(KneeOutsideRange decibels)

    /// <summary>
    /// The width of a knee, for matching in place of an accessor.
    /// </summary>
    /// <param name="knee">The knee width.</param>
    /// <returns>The width in decibels.</returns>
    let (|Decibels|) knee = knee.KneeOf

/// <summary>
/// Why a number is not a finite compression ratio.
/// </summary>
type RatioFault = RatioOutsideRange of ratio: float32

/// <summary>
/// A finite compression ratio, from one to the largest float32 number.
/// </summary>
type Ratio =
    private
        {
            /// The ratio of input decibels over threshold to output decibels over threshold.
            RatioOf: float32
        }

module Ratio =

    /// <summary>
    /// Makes a finite ratio.
    /// </summary>
    /// <param name="ratio">The ratio.</param>
    /// <returns>The ratio, or the fault with the number.</returns>
    let create ratio =
        match ratio >= 1.0f && ratio <= Single.MaxValue with
        | true -> Ok { RatioOf = ratio }
        | false -> Error(RatioOutsideRange ratio)

    /// <summary>
    /// The number of a ratio, for matching in place of an accessor.
    /// </summary>
    /// <param name="ratio">The ratio.</param>
    /// <returns>The ratio as a number.</returns>
    let (|Value|) ratio = ratio.RatioOf

/// <summary>
/// How hard a compressor works above its threshold: a finite ratio, or the ratio without limit of a limiter.
/// </summary>
type CompressionRatio =
    | Finite of Ratio
    | Limiting

/// <summary>
/// The static curve of a compressor, made once from validated parameters.
/// </summary>
type GainCurve =
    private
        {
            /// The threshold in decibels.
            CurveThreshold: float32
            /// One minus the reciprocal of the ratio, or one for a limiter.
            CurveSlope: float32
            /// The knee width in decibels.
            CurveKnee: float32
            /// Half the knee width.
            CurveHalfKnee: float32
            /// Twice the knee width.
            CurveDoubleKnee: float32
        }

module GainCurve =

    /// <summary>
    /// Makes the curve of a threshold, a ratio and a knee width.
    /// </summary>
    /// <param name="threshold">The threshold.</param>
    /// <param name="ratio">The compression ratio.</param>
    /// <param name="knee">The knee width.</param>
    /// <returns>The curve.</returns>
    /// <remarks>
    /// The slope is 1 - 1/R in float32, the division rounded and then the subtraction, and exactly one for a limiter. The half
    /// and the double of the knee width are exact.
    /// </remarks>
    let make threshold ratio knee =
        let (Threshold.Decibels level) = threshold
        let (KneeWidth.Decibels width) = knee

        let slope =
            match ratio with
            | Finite(Ratio.Value value) -> 1.0f - 1.0f / value
            | Limiting -> 1.0f

        { CurveThreshold = level
          CurveSlope = slope
          CurveKnee = width
          CurveHalfKnee = 0.5f * width
          CurveDoubleKnee = 2.0f * width }

    let private decibelsPerOctave = 0x40C0A8C1lf

    let private gainPerDecibel = 0xBE2A152Dlf

    let private levelFloor = 0x358637BDlf

    /// <summary>
    /// The level in decibels of one number, lifted to the floor first.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The binary logarithm of the lifted magnitude times the decibels per octave.</returns>
    let private levelOf value =
        let magnitude = abs value

        let lifted =
            match magnitude < levelFloor with
            | true -> levelFloor
            | false -> magnitude

        BinaryLogarithm.number lifted * decibelsPerOctave

    /// <summary>
    /// The level in decibels of four lanes, each as the scalar form gives it.
    /// </summary>
    /// <param name="values">The four numbers.</param>
    /// <returns>The four levels.</returns>
    let private levelLanesOf values =
        let magnitude = Vector128.Abs values
        let floor = Vector128.Create levelFloor
        let lifted = Vector128.ConditionalSelect(Vector128.LessThan(magnitude, floor), floor, magnitude)
        BinaryLogarithm.lanes lifted * Vector128.Create decibelsPerOctave

    /// <summary>
    /// The gain reduction in decibels the curve asks for at one level.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="level">The level in decibels.</param>
    /// <returns>The reduction in decibels.</returns>
    let private reductionOf curve level =
        let { CurveThreshold = threshold
              CurveSlope = slope
              CurveKnee = knee
              CurveHalfKnee = halfKnee
              CurveDoubleKnee = doubleKnee } =
            curve

        let over = level - threshold
        let twice = over + over

        match twice <= -knee, twice >= knee with
        | true, _ -> 0.0f
        | _, true -> over * slope
        | false, false ->
            let inside = over + halfKnee
            let q = inside * inside
            let p = q * slope
            p / doubleKnee

    /// <summary>
    /// The gain reduction in decibels the curve asks for at four lanes, each as the scalar form gives it.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="values">The four levels in decibels.</param>
    /// <returns>The four reductions.</returns>
    let private reductionLanesOf curve values =
        let { CurveThreshold = threshold
              CurveSlope = slope
              CurveKnee = knee
              CurveHalfKnee = halfKnee
              CurveDoubleKnee = doubleKnee } =
            curve

        let slopeLanes = Vector128.Create slope
        let over = values - Vector128.Create threshold
        let twice = over + over
        let below = Vector128.LessThanOrEqual(twice, Vector128.Create(-knee))
        let above = Vector128.GreaterThanOrEqual(twice, Vector128.Create knee)
        let inside = over + Vector128.Create halfKnee
        let q = inside * inside
        let p = q * slopeLanes
        let kneeValue = p / Vector128.Create doubleKnee
        Vector128.ConditionalSelect(below, Vector128<float32>.Zero, Vector128.ConditionalSelect(above, over * slopeLanes, kneeValue))

    /// <summary>
    /// The linear gain of a reduction in decibels for one number.
    /// </summary>
    /// <param name="reduction">The reduction in decibels.</param>
    /// <returns>Two to the power of the reduction times the gain per decibel.</returns>
    let private gainOf reduction = PowerOfTwo.number (reduction * gainPerDecibel)

    /// <summary>
    /// The linear gain of four reductions in decibels, each as the scalar form gives it.
    /// </summary>
    /// <param name="reductions">The four reductions.</param>
    /// <returns>The four gains.</returns>
    let private gainLanesOf reductions = PowerOfTwo.lanes (reductions * Vector128.Create gainPerDecibel)

    /// <summary>
    /// The level kernel as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type private LevelBody =
        | LevelBody

        interface IMapBody with
            /// <summary>The level kernel on one number.</summary>
            /// <param name="value">The number.</param>
            /// <returns>The level in decibels.</returns>
            member _.Number value = levelOf value
            /// <summary>The level kernel on four lanes.</summary>
            /// <param name="values">The four numbers.</param>
            /// <returns>The four levels in decibels.</returns>
            member _.Lanes values = levelLanesOf values

    /// <summary>
    /// The curve's reduction as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type private ReductionBody =
        {
            /// The curve applied.
            Curve: GainCurve
        }

        interface IMapBody with
            /// <summary>The reduction kernel on one number.</summary>
            /// <param name="value">The level in decibels.</param>
            /// <returns>The reduction in decibels.</returns>
            member body.Number value = reductionOf body.Curve value
            /// <summary>The reduction kernel on four lanes.</summary>
            /// <param name="values">The four levels in decibels.</param>
            /// <returns>The four reductions in decibels.</returns>
            member body.Lanes values = reductionLanesOf body.Curve values

    /// <summary>
    /// The gain kernel as a body for the application to a block.
    /// </summary>
    [<Struct>]
    type private GainBody =
        | GainBody

        interface IMapBody with
            /// <summary>The gain kernel on one number.</summary>
            /// <param name="value">The reduction in decibels.</param>
            /// <returns>The linear gain.</returns>
            member _.Number value = gainOf value
            /// <summary>The gain kernel on four lanes.</summary>
            /// <param name="values">The four reductions in decibels.</param>
            /// <returns>The four linear gains.</returns>
            member _.Lanes values = gainLanesOf values

    /// <summary>
    /// The level in decibels of one number.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The binary logarithm of the larger of the magnitude and 1e-6, times 20 log10 2.</returns>
    /// <remarks>
    /// The magnitude of the number is taken, then lifted to the floor 1e-6 when it is below it (a not-a-number compares
    /// false and stays), and the level is the binary logarithm of the lifted magnitude times the decibels per octave, each
    /// operation rounded in float32. Zero of either sign, a subnormal and everything whose magnitude is under the floor
    /// give the level of the floor; a power of two gives its exponent times the constant; either infinity gives positive
    /// infinity and a not-a-number gives a not-a-number.
    /// </remarks>
    let levelNumber value = levelOf value

    /// <summary>
    /// The level in decibels of four numbers.
    /// </summary>
    /// <param name="values">The numbers.</param>
    /// <returns>The four levels, each as levelNumber gives it.</returns>
    let levelLanes values = levelLanesOf values

    /// <summary>
    /// The level in decibels of a block, four numbers at a time.
    /// </summary>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written; it may be the source.</param>
    let levels (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.mapLanes LevelBody source target

    /// <summary>
    /// The level in decibels of a block, one number at a time.
    /// </summary>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written; it may be the source.</param>
    let levelsNumbers (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.mapNumbers LevelBody source target

    /// <summary>
    /// The gain reduction in decibels the curve asks for at one level.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="level">The level in decibels.</param>
    /// <returns>The level minus the curve's output at it, zero below the knee.</returns>
    /// <remarks>
    /// The excess over the threshold is the level minus the threshold, its double is the excess plus itself, and the
    /// branch is chosen from that double: at or below minus the knee width the result is positive zero, at or above the
    /// knee width it is the excess times the slope, and between them the knee is the excess plus half the knee width,
    /// squared, times the slope, divided by twice the knee width, each operation rounded in float32 in that order. A
    /// negative infinity gives positive zero; a positive infinity gives positive infinity, except that a ratio of one has
    /// slope zero and gives a not-a-number; a zero excess lies inside a soft knee, giving one eighth of the knee width
    /// times the slope, and takes the first branch for a hard knee; a not-a-number makes both comparisons false and falls
    /// to the knee formula, giving a not-a-number.
    /// </remarks>
    let reductionNumber curve level = reductionOf curve level

    /// <summary>
    /// The gain reduction in decibels the curve asks for at four levels.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="levels">The four levels in decibels.</param>
    /// <returns>The four reductions, each as reductionNumber gives it.</returns>
    let reductionLanes curve levels = reductionLanesOf curve levels

    /// <summary>
    /// The gain reduction of a block of levels, four numbers at a time.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="source">The levels read.</param>
    /// <param name="target">The reductions written; it may be the source.</param>
    let reductions curve (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.mapLanes { Curve = curve } source target

    /// <summary>
    /// The gain reduction of a block of levels, one number at a time.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="source">The levels read.</param>
    /// <param name="target">The reductions written; it may be the source.</param>
    let reductionsNumbers curve (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.mapNumbers { Curve = curve } source target

    /// <summary>
    /// The output level in decibels of the curve at one input level.
    /// </summary>
    /// <param name="curve">The curve.</param>
    /// <param name="level">The input level in decibels.</param>
    /// <returns>The level minus its reduction.</returns>
    /// <remarks>
    /// The reduction is taken as reductionNumber gives it and subtracted from the level in one float32 operation. A
    /// negative infinity level gives negative infinity; a positive infinity level gives positive infinity, except that a
    /// ratio of one gives a not-a-number; a level under the knee of a soft curve keeps its value bit for bit, since the
    /// reduction is positive zero; a not-a-number level gives a not-a-number.
    /// </remarks>
    let outputNumber curve level = level - reductionOf curve level

    /// <summary>
    /// The linear gain of a reduction in decibels, for one number.
    /// </summary>
    /// <param name="reduction">The reduction in decibels.</param>
    /// <returns>Two to the power of the reduction times minus log2(10) over 20.</returns>
    /// <remarks>
    /// The argument is the reduction times the gain per decibel, rounded once in float32, and the result is the power
    /// kernel applied to it. A reduction of either zero gives one exactly; a positive zero comes from an argument below
    /// minus 126, including a positive infinite reduction; a positive infinity comes from an argument at or above 128,
    /// including a negative infinite reduction; a not-a-number gives a not-a-number.
    /// </remarks>
    let gainNumber reduction = gainOf reduction

    /// <summary>
    /// The linear gain of four reductions in decibels.
    /// </summary>
    /// <param name="reductions">The four reductions.</param>
    /// <returns>The four gains, each as gainNumber gives it.</returns>
    let gainLanes reductions = gainLanesOf reductions

    /// <summary>
    /// The linear gain of a block of reductions, four numbers at a time.
    /// </summary>
    /// <param name="source">The reductions read.</param>
    /// <param name="target">The gains written; it may be the source.</param>
    let gains (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.mapLanes GainBody source target

    /// <summary>
    /// The linear gain of a block of reductions, one number at a time.
    /// </summary>
    /// <param name="source">The reductions read.</param>
    /// <param name="target">The gains written; it may be the source.</param>
    let gainsNumbers (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.mapNumbers GainBody source target
