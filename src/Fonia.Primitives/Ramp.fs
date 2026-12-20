namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// Why a ramp is refused.
/// </summary>
type RampError =
    | SampleBeforeClock of sample: int64
    | EndBeforeStart of startSample: int64 * endSample: int64
    | ValueNotFinite of value: float

/// <summary>
/// A value that moves in a straight line from one value at one sample to another at a later one, and holds its ends
/// before and after (docs/spec/phase-conversions.md, R2).
/// </summary>
/// <remarks>
/// A ramp is evaluated from the absolute sample clock and has no history, so a replay from any sample gives the same value.
/// </remarks>
type Ramp =
    private
        {
            /// The clock where the ramp starts.
            StartSample: int64
            /// The value at the start and before it.
            StartValue: float
            /// The clock where the ramp ends.
            EndSample: int64
            /// The value at the end and after it.
            EndValue: float
        }

module Ramp =

    /// <summary>
    /// Makes a ramp from a value at one sample to a value at a later sample, holding its ends before and after.
    /// </summary>
    /// <param name="startSample">The clock where the ramp starts; it must not be before the clock.</param>
    /// <param name="startValue">The finite value at the start and before it.</param>
    /// <param name="endSample">The clock where the ramp ends; it must not be before the start.</param>
    /// <param name="endValue">The finite value at the end and after it.</param>
    /// <returns>The ramp, or the first fault in the order of the start before the clock, the end before the start,
    /// the start value not finite and the end value not finite.</returns>
    let create startSample startValue endSample endValue =
        let start = startSample / 1L<sample>
        let finish = endSample / 1L<sample>

        match start < 0L, finish < start, Double.IsFinite startValue, Double.IsFinite endValue with
        | true, _, _, _ -> Error(SampleBeforeClock start)
        | false, true, _, _ -> Error(EndBeforeStart(start, finish))
        | false, false, false, _ -> Error(ValueNotFinite startValue)
        | false, false, true, false -> Error(ValueNotFinite endValue)
        | false, false, true, true ->
            Ok
                { StartSample = start
                  StartValue = startValue
                  EndSample = finish
                  EndValue = endValue }

    /// <summary>
    /// The value of a ramp at a clock (docs/spec/phase-conversions.md, R2).
    /// </summary>
    /// <param name="ramp">The ramp.</param>
    /// <param name="clock">The sample clock.</param>
    /// <returns>The end value at or after the end; the start value at or before the start and before the end;
    /// otherwise the straight line in double, each operation once in the order written.</returns>
    let valueAt ramp clock =
        let position = clock / 1L<sample>

        match position >= ramp.EndSample, position <= ramp.StartSample with
        | true, _ -> ramp.EndValue
        | false, true -> ramp.StartValue
        | false, false ->
            ramp.StartValue
            + ((ramp.EndValue - ramp.StartValue) * float (position - ramp.StartSample))
              / float (ramp.EndSample - ramp.StartSample)

    /// <summary>
    /// Retargets a running ramp: a new ramp that starts at a sample from the value the running ramp has there, bit for
    /// bit, and ends at another sample with another value.
    /// </summary>
    /// <param name="running">The ramp in force when the new one starts.</param>
    /// <param name="startSample">The clock where the new ramp starts; it must not be before the clock.</param>
    /// <param name="endSample">The clock where the new ramp ends; it must not be before the start.</param>
    /// <param name="endValue">The finite value at the end and after it.</param>
    /// <returns>The new ramp, or the first fault that the maker gives.</returns>
    let retarget running startSample endSample endValue = create startSample (valueAt running startSample) endSample endValue

    /// <summary>
    /// The value of a ramp at the clock of an index from the start of a block, rounded once to single precision.
    /// </summary>
    /// <param name="ramp">The ramp.</param>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="index">The index from the start of the block.</param>
    /// <returns>The value.</returns>
    let private valueAtIndex ramp clock index = float32 (valueAt ramp ((clock + int64 index) * 1L<sample>))

    /// <summary>
    /// A body that gives the value of a ramp over a block generated from the index of each sample.
    /// </summary>
    [<Struct>]
    type private RampBody =
        {
            /// The ramp evaluated.
            Ramp: Ramp
            /// The clock of the first sample of the block.
            Clock: int64
        }

        interface IIndexBody with
            /// <summary>
            /// The value of the ramp at the clock of the index, rounded once to single precision.
            /// </summary>
            /// <param name="index">The index from the start of the block.</param>
            /// <returns>The value.</returns>
            member body.Number index = valueAtIndex body.Ramp body.Clock index

            /// <summary>
            /// The same value at four consecutive indices.
            /// </summary>
            /// <param name="first">The index of the first lane; the others follow.</param>
            /// <returns>The four values.</returns>
            member body.Lanes first =
                Vector128.Create(valueAtIndex body.Ramp body.Clock first, valueAtIndex body.Ramp body.Clock (first + 1), valueAtIndex body.Ramp body.Clock (first + 2), valueAtIndex body.Ramp body.Clock (first + 3))

    /// <summary>
    /// Fills a block with the value of a ramp at each clock, one value at a time.
    /// </summary>
    /// <param name="ramp">The ramp.</param>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    let fillNumbers ramp clock target =
        let body =
            { Ramp = ramp
              Clock = clock / 1L<sample> }

        BlockApplication.fillNumbers body target

    /// <summary>
    /// Fills a block with the value of a ramp at each clock, four values at a time.
    /// </summary>
    /// <param name="ramp">The ramp.</param>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <remarks>
    /// Each lane is the scalar value at its own clock rounded once to single precision, so a block cut anywhere gives
    /// the same bits as the whole.
    /// </remarks>
    let fillLanes ramp clock target =
        let body =
            { Ramp = ramp
              Clock = clock / 1L<sample> }

        BlockApplication.fillLanes body target
