namespace Fonia.Primitives

open System
open Fonia.Kernels

/// <summary>
/// Why a one-pole low-pass is refused: a pole outside its range, or a cut-off in hertz that has no pole at a rate.
/// </summary>
type OnePoleError =
    | PoleOutsideRange of pole: float32
    | HertzHasNoPole of hertz: float32 * rate: SampleRate

/// <summary>
/// The coefficient of a one-pole low-pass: its pole and the gain of the input, one minus the pole, made once.
/// </summary>
type OnePoleCoefficient =
    private
        {
            /// The pole, from zero up to but not including one.
            Pole: float32
            /// The gain of the input, one minus the pole in float32.
            Gain: float32
        }

module OnePole =

    /// <summary>
    /// Makes the coefficient of a pole.
    /// </summary>
    /// <param name="pole">The pole.</param>
    /// <returns>The coefficient, or the pole when it is outside zero up to but not including one.</returns>
    /// <remarks>
    /// A value that fails either comparison, including a not-a-number, is refused; the gain is computed once here in
    /// float32.
    /// </remarks>
    let create pole =
        match (pole >= 0.0f, pole < 1.0f) with
        | (true, true) -> Ok { Pole = pole; Gain = 1.0f - pole }
        | _ -> Error(PoleOutsideRange pole)

    let private exponentPerHertz = 9.064720283654388

    /// <summary>
    /// Makes the coefficient of a cut-off in hertz at a sample rate.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="hertz">The cut-off in hertz.</param>
    /// <returns>The coefficient, or the cut-off and the rate when the cut-off is not above zero and below half the rate, or its pole is not below one.</returns>
    /// <remarks>
    /// Rule R9 of docs/spec/phase-conversions.md, never by the platform's exponential: q = (h * K) / R in double with K the double nearest to two pi times log2(e), the exponent is the float32 of minus q (narrowed once), and the pole is PowerOfTwo.number of it. The pole of a cut-off is made here once, by `compile`; the kernel takes the pole as before.
    /// </remarks>
    let ofHertz rate hertz =
        let (SampleRate.Hertz whole) = rate
        let widened = float hertz
        let refusal = HertzHasNoPole(hertz, rate)

        match widened > 0.0 && widened < float whole / 2.0 with
        | true ->
            let exponent = float32 (-((widened * exponentPerHertz) / float whole))
            create (PowerOfTwo.number exponent) |> Result.mapError (fun _ -> refusal)
        | false -> Error refusal

    /// <summary>
    /// The pole and the gain of a coefficient, for matching in place of an accessor.
    /// </summary>
    /// <param name="coefficient">The coefficient.</param>
    /// <returns>The pole and the gain of the input, one minus the pole in float32.</returns>
    let (|PoleAndGain|) coefficient = coefficient.Pole, coefficient.Gain

    /// <summary>
    /// A one-pole low-pass as a recurrence body: its coefficient held to step a state by one sample.
    /// </summary>
    [<Struct>]
    type private OnePoleBody =
        {
            /// The coefficient stepped by.
            Coefficient: OnePoleCoefficient
        }

        interface IRecurrenceBody<float32> with
            /// <summary>Steps the one-pole low-pass by one sample, in float32 and with the cut-off at the state write.</summary>
            /// <param name="state">The state before the sample.</param>
            /// <param name="value">The sample read.</param>
            /// <returns>The sample written and the state after it.</returns>
            member body.Step(state, value) =
                let fromInput = body.Coefficient.Gain * value
                let fromState = body.Coefficient.Pole * state
                let sum = fromInput + fromState
                let written = CutOff.scalar sum
                struct (written, written)

    /// <summary>
    /// Filters a block from a state.
    /// </summary>
    /// <param name="coefficient">The coefficient.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="source">The input.</param>
    /// <param name="target">The output.</param>
    /// <returns>The state after the block.</returns>
    /// <remarks>
    /// s[n] = (1 - d) x[n] + d s[n-1], the output is the state, and a block cut anywhere gives the same bits.
    /// </remarks>
    let apply coefficient state (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.recurrence { Coefficient = coefficient } state source target
