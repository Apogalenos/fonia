namespace Fonia.Primitives

open System
open Fonia.Kernels

/// <summary>
/// The output of the state-variable filter that a block holds.
/// </summary>
type StateVariableOutput =
    | LowPassOutput
    | BandPassOutput
    | HighPassOutput

/// <summary>
/// The gains of the trapezoidal state-variable filter at one cut-off and quality, in float32.
/// </summary>
type StateVariableGains =
    {
        /// The warped cut-off, tan(pi f0 / fs).
        Warp: float32
        /// The damping, one over the quality.
        Damping: float32
        /// One over one plus the warp times the sum of the warp and the damping.
        Weight1: float32
        /// The warp times the first weight.
        Weight2: float32
        /// The warp times the second weight.
        Weight3: float32
    }

/// <summary>
/// The two integrator states of the state-variable filter, in float32.
/// </summary>
[<Struct>]
type StateVariableState =
    {
        /// The state of the first integrator.
        Integrator1: float32
        /// The state of the second integrator.
        Integrator2: float32
    }

module StateVariableFilter =

    let initial = { Integrator1 = 0.0f; Integrator2 = 0.0f }

    /// <summary>
    /// The gains for a cut-off and a quality.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="cutOff">The cut-off in hertz.</param>
    /// <param name="quality">The quality.</param>
    /// <returns>The gains, or every refusal.</returns>
    /// <remarks>
    /// A cut-off is accepted from zero to 0.45 of the sample rate inclusive and a quality from 0.001 to 1000 inclusive;
    /// every refusal is collected in the order cut-off then quality, and a value that fails a positive comparison,
    /// including a not-a-number, is refused. The arithmetic is in float32, each operation rounded once and in this order,
    /// with no fused multiply-add:
    /// 1. q = float32 (cut-off / rate), the quotient in float64 narrowed once.
    /// 2. g = Tangent.number q.
    /// 3. k = 1 / float32 quality.
    /// 4. s = g + k, m = g * s, d = 1 + m, w1 = 1 / d, w2 = g * w1, w3 = g * w2.
    /// 5. The gains are { Warp = g; Damping = k; Weight1 = w1; Weight2 = w2; Weight3 = w3 }.
    /// </remarks>
    let gains rate cutOff quality =
        let (SampleRate.Hertz hertz) = rate
        let highest = BiquadCoefficients.highestCutOffFraction * float hertz
        let faults =
            [
                if not (cutOff >= 0.0 && cutOff <= highest) then
                    CutOffOutsideRange(cutOff, highest)
                if not (quality >= BiquadCoefficients.leastQuality && quality <= BiquadCoefficients.greatestQuality) then
                    QualityOutsideRange(quality, BiquadCoefficients.leastQuality, BiquadCoefficients.greatestQuality)
            ]
        match faults with
        | [] ->
            let q = float32 (cutOff / float hertz)
            let g = Tangent.number q
            let k = 1.0f / float32 quality
            let s = g + k
            let m = g * s
            let d = 1.0f + m
            let w1 = 1.0f / d
            let w2 = g * w1
            let w3 = g * w2
            Ok
                { Warp = g
                  Damping = k
                  Weight1 = w1
                  Weight2 = w2
                  Weight3 = w3 }
        | refusals -> Error refusals

    /// <summary>
    /// Advances the state-variable filter by one sample, in float32 and in the trapezoidal order.
    /// </summary>
    /// <param name="output">The output written.</param>
    /// <param name="damping">The damping, one over the quality.</param>
    /// <param name="weight1">The first weight.</param>
    /// <param name="weight2">The second weight.</param>
    /// <param name="weight3">The third weight.</param>
    /// <param name="state">The state before the sample.</param>
    /// <param name="value">The sample read.</param>
    /// <returns>The sample written and the state after it.</returns>
    /// <remarks>
    /// The operations and their order are those of fill's remarks.
    /// </remarks>
    let inline advance output damping weight1 weight2 weight3 state value =
        let ic1 = state.Integrator1
        let ic2 = state.Integrator2
        let v3 = value - ic2
        let v1 = (weight1 * ic1) + (weight2 * v3)
        let v2 = (ic2 + (weight2 * ic1)) + (weight3 * v3)
        let next1 = CutOff.scalar ((2.0f * v1) - ic1)
        let next2 = CutOff.scalar ((2.0f * v2) - ic2)
        let written =
            match output with
            | LowPassOutput -> v2
            | BandPassOutput -> v1
            | HighPassOutput -> (value - (damping * v1)) - v2

        struct (written, { Integrator1 = next1; Integrator2 = next2 })

    /// <summary>
    /// The state-variable filter as a recurrence body: its gains and output held to step a state by one sample.
    /// </summary>
    [<Struct>]
    type private StateVariableBody =
        {
            /// The gains stepped by.
            Gains: StateVariableGains
            /// The output written.
            Output: StateVariableOutput
        }

        interface IRecurrenceBody<StateVariableState> with
            /// <summary>Steps the state-variable filter by one sample, in float32 and in the trapezoidal order.</summary>
            /// <param name="state">The state before the sample.</param>
            /// <param name="value">The sample read.</param>
            /// <returns>The sample written and the state after it.</returns>
            member body.Step(state, value) =
                advance body.Output body.Gains.Damping body.Gains.Weight1 body.Gains.Weight2 body.Gains.Weight3 state value

    /// <summary>
    /// Filters a block through the state-variable filter and writes one of its outputs.
    /// </summary>
    /// <param name="output">The output written.</param>
    /// <param name="gains">The gains.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="source">The block read.</param>
    /// <param name="target">The block written.</param>
    /// <returns>The state after the block.</returns>
    /// <remarks>
    /// The source is Zavalishin's "The Art of VA Filter Design", the topology-preserving transform, and ADR-0010 rules 1,
    /// 4 and 5. The step is in float32, each operation rounded once and in this order, with no fused multiply-add; x is the
    /// sample, ic1 and ic2 the two states, and the cut-off of ADR-0009 is applied at each of the two state writes:
    /// 1. v3 = x - ic2.
    /// 2. v1 = (w1 * ic1) + (w2 * v3).
    /// 3. v2 = (ic2 + (w2 * ic1)) + (w3 * v3).
    /// 4. next1 = cut ((2 * v1) - ic1) and next2 = cut ((2 * v2) - ic2).
    /// 5. The number written is v2 for the low-pass, v1 for the band-pass, and (x - (k * v1)) - v2 for the high-pass, with
    /// k the damping; the state after is { Integrator1 = next1; Integrator2 = next2 }.
    /// </remarks>
    let fill output gains state (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.recurrence { Gains = gains; Output = output } state source target
