namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// The product of two blocks as a body: ring modulation, and a gain that is a block of values.
/// </summary>
[<Struct>]
type Multiply =
    | Multiply

    interface IPairBody with
        /// <summary>The product of two numbers, rounded once.</summary>
        /// <param name="first">The number of the first block.</param>
        /// <param name="second">The number of the second block.</param>
        /// <returns>The product.</returns>
        member _.Number(first, second) = first * second
        /// <summary>The product of four pairs of numbers.</summary>
        /// <param name="first">Four numbers of the first block.</param>
        /// <param name="second">Four numbers of the second block.</param>
        /// <returns>The four products.</returns>
        member _.Lanes(first, second) = first * second

/// <summary>
/// Amplitude modulation as a body: the carrier times one plus the depth times the modulator.
/// </summary>
/// <remarks>
/// The operations are three in float32, each rounded once and in this order: the depth times the modulator, one plus that,
/// the carrier times that. None is fused.
/// </remarks>
[<Struct>]
type AmplitudeModulation =
    {
        /// The depth of the modulation.
        Depth: float32
    }

    interface IPairBody with
        /// <summary>The carrier of one sample, modulated.</summary>
        /// <param name="carrier">The number of the carrier.</param>
        /// <param name="modulator">The number of the modulator.</param>
        /// <returns>The carrier times one plus the depth times the modulator.</returns>
        member body.Number(carrier, modulator) = carrier * (1.0f + body.Depth * modulator)
        /// <summary>The carrier of four samples, modulated.</summary>
        /// <param name="carrier">Four numbers of the carrier.</param>
        /// <param name="modulator">Four numbers of the modulator.</param>
        /// <returns>The four results, each as Number gives it.</returns>
        member body.Lanes(carrier, modulator) = carrier * (Vector128.Create 1.0f + Vector128.Create body.Depth * modulator)

/// <summary>
/// A gain that is one number, as a body over one block.
/// </summary>
[<Struct>]
type ConstantGain =
    {
        /// The factor every number is multiplied by.
        Factor: float32
    }

    interface IMapBody with
        /// <summary>The number times the factor, rounded once.</summary>
        /// <param name="value">The number.</param>
        /// <returns>The product.</returns>
        member body.Number value = value * body.Factor
        /// <summary>Four numbers times the factor.</summary>
        /// <param name="values">The numbers.</param>
        /// <returns>The products.</returns>
        member body.Lanes values = values * Vector128.Create body.Factor

module Product =

    /// <summary>
    /// Multiplies two blocks sample by sample, one pair at a time: ring modulation, the oracle of the vector form.
    /// </summary>
    /// <param name="first">The first block.</param>
    /// <param name="second">The second block.</param>
    /// <param name="target">The block written; it may be either source.</param>
    /// <remarks>
    /// As many samples are made as the three spans hold. The product is commutative bit for bit, so the order of the two
    /// blocks does not matter. Ring modulation of two sines holds the sum and the difference of their frequencies and
    /// neither of the two.
    /// </remarks>
    let multiplyNumbers first second target = BlockApplication.zipNumbers Multiply first second target

    /// <summary>
    /// Multiplies two blocks sample by sample, four pairs at a time.
    /// </summary>
    /// <param name="first">The first block.</param>
    /// <param name="second">The second block.</param>
    /// <param name="target">The block written; it may be either source.</param>
    let multiplyLanes first second target = BlockApplication.zipLanes Multiply first second target

    /// <summary>
    /// Multiplies a block by one gain, one number at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="gain">The factor.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    let gainNumbers gain source target = BlockApplication.mapNumbers { Factor = gain } source target

    /// <summary>
    /// Multiplies a block by one gain, four numbers at a time.
    /// </summary>
    /// <param name="gain">The factor.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    let gainLanes gain source target = BlockApplication.mapLanes { Factor = gain } source target

    /// <summary>
    /// Multiplies a block by the value a ramp has at each clock, one number at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="ramp">The ramp of the gain.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="scratch">A block the caller owns, written with the ramp's values; as many samples are made as it holds.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    /// <remarks>
    /// The ramp's value at each clock is rounded once to single precision (Ramp.fillNumbers) and the product is the
    /// product of two blocks, so a block cut anywhere gives the same bits as the whole. The scratch is the only place the
    /// ramp is written, so that the source may be the target.
    /// </remarks>
    let rampedGainNumbers ramp clock scratch source target =
        Ramp.fillNumbers ramp clock scratch
        BlockApplication.zipNumbers Multiply (Span<float32>.op_Implicit scratch) source target

    /// <summary>
    /// Multiplies a block by the value a ramp has at each clock, four numbers at a time.
    /// </summary>
    /// <param name="ramp">The ramp of the gain.</param>
    /// <param name="clock">The absolute clock of the first sample.</param>
    /// <param name="scratch">A block the caller owns, written with the ramp's values; as many samples are made as it holds.</param>
    /// <param name="source">The numbers read.</param>
    /// <param name="target">The block written; it may be the source itself.</param>
    let rampedGainLanes ramp clock scratch source target =
        Ramp.fillLanes ramp clock scratch
        BlockApplication.zipLanes Multiply (Span<float32>.op_Implicit scratch) source target

    /// <summary>
    /// Modulates the amplitude of a carrier by a modulator, one sample at a time: the oracle of the vector form.
    /// </summary>
    /// <param name="depth">The depth of the modulation.</param>
    /// <param name="carrier">The carrier.</param>
    /// <param name="modulator">The modulator.</param>
    /// <param name="target">The block written; it may be either source.</param>
    /// <remarks>
    /// Each sample is the carrier times (1 + depth times the modulator), the three float32 operations of
    /// AmplitudeModulation in that order. With a sine modulator of unit amplitude and a depth below one the spectrum is the
    /// carrier and two sidebands of half the depth, at the sum and at the difference of the frequencies.
    /// </remarks>
    let amplitudeModulateNumbers depth carrier modulator target = BlockApplication.zipNumbers { Depth = depth } carrier modulator target

    /// <summary>
    /// Modulates the amplitude of a carrier by a modulator, four samples at a time.
    /// </summary>
    /// <param name="depth">The depth of the modulation.</param>
    /// <param name="carrier">The carrier.</param>
    /// <param name="modulator">The modulator.</param>
    /// <param name="target">The block written; it may be either source.</param>
    let amplitudeModulateLanes depth carrier modulator target = BlockApplication.zipLanes { Depth = depth } carrier modulator target
