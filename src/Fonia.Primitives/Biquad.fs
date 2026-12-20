namespace Fonia.Primitives

open System
open Fonia.Kernels

/// <summary>
/// The two states of a transposed direct form II biquad, in float64.
/// </summary>
[<Struct>]
type BiquadState =
    {
        /// The first state, the part of the next output carried over.
        FirstState: float
        /// The second state.
        SecondState: float
    }

module Biquad =

    /// <summary>
    /// Applies the cut-off of ADR-0009 to a state in float64.
    /// </summary>
    /// <param name="value">The state about to be written.</param>
    /// <returns>The value, or positive zero when its magnitude is below the limit.</returns>
    /// <remarks>
    /// A value at the limit, an infinity and a not-a-number are kept.
    /// </remarks>
    let private cut value =
        match abs value < float CutOff.limit with
        | true -> 0.0
        | false -> value

    /// <summary>
    /// A biquad as a recurrence body: its coefficients held to step a state by one sample.
    /// </summary>
    [<Struct>]
    type private BiquadBody =
        {
            /// The coefficients stepped by.
            Coefficients: BiquadCoefficients
        }

        interface IRecurrenceBody<BiquadState> with
            /// <summary>Steps the biquad by one sample, in float64 and in the transposed direct form II order.</summary>
            /// <param name="state">The state before the sample.</param>
            /// <param name="value">The sample read.</param>
            /// <returns>The sample written and the state after it.</returns>
            member body.Step(state, value) =
                let x = float value
                let y = body.Coefficients.B0 * x + state.FirstState
                let first = cut ((body.Coefficients.B1 * x - body.Coefficients.A1 * y) + state.SecondState)
                let second = cut (body.Coefficients.B2 * x - body.Coefficients.A2 * y)
                struct (float32 y, { FirstState = first; SecondState = second })

    let initial = { FirstState = 0.0; SecondState = 0.0 }

    /// <summary>
    /// Filters a block through a biquad.
    /// </summary>
    /// <param name="coefficients">The coefficients.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The state after the block.</returns>
    /// <remarks>
    /// The step is transposed direct form II in float64, each operation rounded once and in this order, with the input
    /// widened once and the output narrowed once, and no fused multiply-add:
    /// 1. y = B0 * x + FirstState.
    /// 2. first = cut ((B1 * x - A1 * y) + SecondState).
    /// 3. second = cut (B2 * x - A2 * y).
    /// 4. the result is the output float32 y and the state { FirstState = first; SecondState = second }.
    /// Source: transposed direct form II, ADR-0010 rule 3, ADR-0014 rule 4 (float64 coefficients and states in a
    /// float32 engine).
    /// </remarks>
    let fill coefficients state (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.recurrence { Coefficients = coefficients } state source target
