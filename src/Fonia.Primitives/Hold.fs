namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// Why a number of samples is not a hold period.
/// </summary>
type HoldPeriodFault = PeriodBelowOne of samples: int

/// <summary>
/// The number of samples a value is held for, one or more.
/// </summary>
type HoldPeriod =
    private
        {
            /// The number of samples.
            Count: int
        }

module HoldPeriod =

    /// <summary>
    /// Makes a period.
    /// </summary>
    /// <param name="samples">The number of samples.</param>
    /// <returns>The period, or the fault with the number.</returns>
    let create samples =
        match samples < 1 with
        | true -> Error(PeriodBelowOne samples)
        | false -> Ok { Count = samples }

    /// <summary>
    /// The number of samples of a period.
    /// </summary>
    /// <param name="period">The period.</param>
    /// <returns>The number of samples.</returns>
    let (|Samples|) period = period.Count

/// <summary>
/// The state of a hold between two blocks.
/// </summary>
/// <remarks>
/// A struct, so that the step that carries it between blocks allocates no object for it (ADR-0013 rule 7).
/// </remarks>
[<Struct>]
type HoldState =
    {
        /// The value being held, read only until the next capture.
        Held: float32
        /// The position of the next sample within its period; zero means the next sample is captured.
        Position: int
    }

module Hold =

    let start = { Held = 0.0f; Position = 0 }

    /// <summary>
    /// The held value at one index of a block, from the block, the period and the state before it.
    /// </summary>
    /// <param name="source">The block read.</param>
    /// <param name="period">The number of samples a value is held for.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="index">The index from the start of the block.</param>
    /// <returns>The sample at the start of the group, or the value held from before the block.</returns>
    /// <remarks>
    /// An index past the source gives the held value; it only fills the unused lanes of the tail of the vector form.
    /// </remarks>
    let private heldAt (source: ReadOnlyMemory<float32>) period state index =
        let offset = int ((int64 state.Position + int64 index) % int64 period)
        let groupStart = index - offset

        match groupStart >= 0, groupStart < source.Length with
        | true, true -> source.Span[groupStart]
        | _, _ -> state.Held

    /// <summary>
    /// A hold over a block as a body generated from the index of each sample.
    /// </summary>
    [<Struct>]
    type private HoldBody =
        {
            /// The block read.
            Source: ReadOnlyMemory<float32>
            /// The number of samples a value is held for.
            Period: int
            /// The state before the block.
            State: HoldState
        }

        interface IIndexBody with
            /// <summary>
            /// The held value at one index of the block.
            /// </summary>
            /// <param name="index">The index from the start of the block.</param>
            /// <returns>The sample at the start of the group, or the value held from before the block.</returns>
            member body.Number index = heldAt body.Source body.Period body.State index

            /// <summary>
            /// The held value at four consecutive indices.
            /// </summary>
            /// <param name="first">The index of the first lane; the others follow.</param>
            /// <returns>The four values, each as Number gives it.</returns>
            member body.Lanes first =
                Vector128.Create(
                    heldAt body.Source body.Period body.State first,
                    heldAt body.Source body.Period body.State (first + 1),
                    heldAt body.Source body.Period body.State (first + 2),
                    heldAt body.Source body.Period body.State (first + 3)
                )

    /// <summary>
    /// The number of samples of a period.
    /// </summary>
    /// <param name="period">The period.</param>
    /// <returns>The number of samples.</returns>
    let private countOf period =
        let (HoldPeriod.Samples count) = period
        count

    /// <summary>
    /// The state after a number of samples, or the given state when none is made.
    /// </summary>
    /// <param name="period">The period.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="length">The number of samples made.</param>
    /// <param name="held">The value of the last sample of the block.</param>
    /// <returns>The state after the block.</returns>
    let private stateAfter period state length held =
        match length with
        | 0 -> state
        | _ ->
            { Held = held
              Position = int ((int64 state.Position + int64 length) % int64 (countOf period)) }

    /// <summary>
    /// A block held, four numbers at a time.
    /// </summary>
    /// <param name="period">The period.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written; it may be the source.</param>
    /// <returns>The state after the block.</returns>
    /// <remarks>
    /// The sample at global position n is the sample at n minus n modulo the period, the first of its group of the period.
    /// Position is the position of the next sample within its group, zero meaning the next sample starts a group and is
    /// captured, and Held is the value being held, read only until the next capture. The state is only meaningful with the
    /// period it was made with. As many samples are made as both the source and the target hold; the target may be the
    /// source itself, because a group start is copied to itself and later samples read only group starts or the state.
    /// </remarks>
    let apply period state (source: ReadOnlyMemory<float32>) (target: Span<float32>) =
        let length = min source.Length target.Length
        let body =
            { Source = source.Slice(0, length)
              Period = countOf period
              State = state }

        let held =
            match length with
            | 0 -> state.Held
            | _ -> heldAt body.Source body.Period state (length - 1)

        let after = stateAfter period state length held
        BlockApplication.fillLanes body (target.Slice(0, length))
        after

    /// <summary>
    /// A block held, one number at a time.
    /// </summary>
    /// <param name="period">The period.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written; it may be the source.</param>
    /// <returns>The state after the block.</returns>
    /// <remarks>
    /// The sample at global position n is the sample at n minus n modulo the period, the first of its group of the period.
    /// Position is the position of the next sample within its group, zero meaning the next sample starts a group and is
    /// captured, and Held is the value being held, read only until the next capture. The state is only meaningful with the
    /// period it was made with. As many samples are made as both the source and the target hold; the target may be the
    /// source itself, because a group start is copied to itself and later samples read only group starts or the state.
    /// </remarks>
    let applyNumbers period state (source: ReadOnlyMemory<float32>) (target: Span<float32>) =
        let length = min source.Length target.Length
        let body =
            { Source = source.Slice(0, length)
              Period = countOf period
              State = state }

        let held =
            match length with
            | 0 -> state.Held
            | _ -> heldAt body.Source body.Period state (length - 1)

        let after = stateAfter period state length held
        BlockApplication.fillNumbers body (target.Slice(0, length))
        after
