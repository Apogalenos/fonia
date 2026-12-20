namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// Why a number of bits is not a bit depth.
/// </summary>
type BitDepthFault =
    | BitsBelowOne of bits: int
    | BitsAboveTwentyFour of bits: int

/// <summary>
/// A number of bits from one to 24.
/// </summary>
type BitDepth =
    private
        {
            /// The number of bits.
            Count: int
        }

module BitDepth =

    /// <summary>
    /// Makes a bit depth.
    /// </summary>
    /// <param name="bits">The number of bits.</param>
    /// <returns>The depth, or the fault with the number.</returns>
    let create bits =
        match bits < 1, bits > 24 with
        | true, _ -> Error(BitsBelowOne bits)
        | false, true -> Error(BitsAboveTwentyFour bits)
        | false, false -> Ok { Count = bits }

    /// <summary>
    /// The number of bits of a depth.
    /// </summary>
    /// <param name="depth">The depth.</param>
    /// <returns>The number of bits.</returns>
    let (|Bits|) depth = depth.Count

module internal QuantiserArithmetic =

    /// <summary>
    /// The quantised value of one number, from the levels and the threshold of a quantiser.
    /// </summary>
    /// <param name="levels">The number of levels per unit.</param>
    /// <param name="threshold">The magnitude from which a number is returned as it is.</param>
    /// <param name="value">The number.</param>
    /// <returns>The quantised number.</returns>
    let numberOf levels threshold value =
        match abs value >= threshold with
        | true -> value
        | false -> Single.Round(value * levels, MidpointRounding.ToEven) / levels

    /// <summary>
    /// The quantised values of four numbers, each as numberOf gives it.
    /// </summary>
    /// <param name="levels">The number of levels per unit.</param>
    /// <param name="threshold">The magnitude from which a number is returned as it is.</param>
    /// <param name="values">The four numbers.</param>
    /// <returns>The four quantised numbers.</returns>
    let lanesOf levels threshold values =
        let scale = Vector128.Create(float32 levels)
        let limit = Vector128.Create(float32 threshold)
        let large = Vector128.GreaterThanOrEqual(Vector128.Abs values, limit)
        let quantised = Vector128.Round(values * scale) / scale
        Vector128.ConditionalSelect(large, values, quantised)

/// <summary>
/// A quantiser: the number of levels per unit and the magnitude from which a number is left as it is.
/// </summary>
[<Struct>]
type Quantiser =
    {
        /// The number of levels per unit, two to the power of the bits minus one.
        Levels: float32
        /// The magnitude from which a number is returned as it is.
        Threshold: float32
    }

    interface IMapBody with
        /// <summary>The kernel on one number.</summary>
        /// <param name="value">The number.</param>
        /// <returns>The result.</returns>
        member body.Number value = QuantiserArithmetic.numberOf body.Levels body.Threshold value
        /// <summary>The kernel on four lanes.</summary>
        /// <param name="values">The numbers.</param>
        /// <returns>The results.</returns>
        member body.Lanes values = QuantiserArithmetic.lanesOf body.Levels body.Threshold values

module Quantiser =

    /// <summary>
    /// The quantiser of a bit depth.
    /// </summary>
    /// <param name="count">The number of bits.</param>
    /// <returns>The quantiser.</returns>
    let ofBitDepth (BitDepth.Bits count) =
        { Levels = float32 (1 <<< (count - 1)); Threshold = float32 (1 <<< (24 - count)) }

    /// <summary>
    /// A number quantised.
    /// </summary>
    /// <param name="quantiser">The quantiser.</param>
    /// <param name="value">The number.</param>
    /// <returns>The quantised number.</returns>
    /// <remarks>
    /// The domain is piecewise. A number whose magnitude is at least the threshold, two to the power of 24 minus the bits,
    /// is returned bit for bit as it is: its step is a whole unit or more, so the formula would return it unchanged, and
    /// this includes zero, both infinities and the largest finite number, which would overflow when multiplied by the
    /// levels. Otherwise the result is the value times the levels, rounded once to the nearest whole number with halves
    /// to the even one by the platform's Single.Round with MidpointRounding.ToEven (ADR-0014 rule 10: an exact platform
    /// operation, named here), divided by the levels. The levels are two to the power of the bits minus one, so the
    /// product is exact, and the division is exact too. A zero keeps its sign, a small negative number gives negative zero
    /// and a not-a-number falls to the formula and gives a not-a-number. A Python loop giving the same bits multiplies,
    /// rounds to nearest even in single precision, then divides by the levels.
    /// </remarks>
    let number quantiser value = QuantiserArithmetic.numberOf quantiser.Levels quantiser.Threshold value

    /// <summary>
    /// Four numbers quantised.
    /// </summary>
    /// <param name="quantiser">The quantiser.</param>
    /// <param name="values">The numbers.</param>
    /// <returns>The quantised numbers.</returns>
    /// <remarks>
    /// The same operations in the same order as number, in four lanes: the vector is multiplied by the levels, rounded
    /// with Vector128.Round (halves to the even one), divided by the levels, and each lane at or above the threshold in
    /// magnitude is selected from the original values. Every lane computes the quantised form, which may overflow to
    /// infinity, and a lane that is large or not-a-number does not use it.
    /// </remarks>
    let lanes quantiser values = QuantiserArithmetic.lanesOf quantiser.Levels quantiser.Threshold values

    /// <summary>
    /// A block quantised four numbers at a time.
    /// </summary>
    /// <param name="quantiser">The quantiser.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written; it may be the source.</param>
    let apply quantiser (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.mapLanes quantiser source target

    /// <summary>
    /// A block quantised one number at a time.
    /// </summary>
    /// <param name="quantiser">The quantiser.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written; it may be the source.</param>
    let applyNumbers quantiser (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.mapNumbers quantiser source target
