namespace Fonia.Primitives

open System
open Fonia.Kernels

/// <summary>
/// Why a number of seconds is not a time constant.
/// </summary>
type TimeConstantFault = TimeConstantNotPositive of seconds: float32

/// <summary>
/// A time constant in seconds: a finite number above zero.
/// </summary>
type TimeConstant =
    private
        {
            /// The time constant in seconds.
            SecondsOf: float32
        }

module TimeConstant =

    /// <summary>
    /// Makes a time constant.
    /// </summary>
    /// <param name="seconds">The time constant in seconds.</param>
    /// <returns>The time constant, or the fault with the number.</returns>
    let create seconds =
        match seconds > 0.0f && seconds <= Single.MaxValue with
        | true -> Ok { SecondsOf = seconds }
        | false -> Error(TimeConstantNotPositive seconds)

    /// <summary>
    /// The seconds of a time constant, for matching in place of an accessor.
    /// </summary>
    /// <param name="constant">The time constant.</param>
    /// <returns>The time constant in seconds.</returns>
    let (|Seconds|) constant = constant.SecondsOf

/// <summary>
/// The smoothing coefficient of one time constant at one sample rate, and its complement, made once.
/// </summary>
type Smoothing =
    private
        {
            /// The coefficient alpha = exp(-1 / (tau fs)).
            SmoothingCoefficient: float32
            /// One minus the coefficient, rounded to float32.
            SmoothingComplement: float32
        }

module Smoothing =

    let private log2OfE = 0x3FB8AA3Blf

    /// <summary>
    /// Makes the smoothing of a time constant at a sample rate.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="constant">The time constant.</param>
    /// <returns>The smoothing.</returns>
    /// <remarks>
    /// Giannoulis, Massberg and Reiss 2012, equation 7: alpha = exp(-1 / (tau fs)), never by the platform's exponential:
    /// the exponent is -1 / (tau * fs) in float32 (the product, then the quotient), multiplied by log2(e) (float32, bits
    /// 0x3FB8AA3B) and given to PowerOfTwo.number. The complement is 1 - alpha in float32 (exact for alpha at least one half).
    /// </remarks>
    let create rate constant =
        let (SampleRate.Hertz hertz) = rate
        let (TimeConstant.Seconds seconds) = constant
        let coefficient = PowerOfTwo.number (-1.0f / (seconds * float32 hertz) * log2OfE)

        { SmoothingCoefficient = coefficient
          SmoothingComplement = 1.0f - coefficient }

    /// <summary>
    /// The coefficient and its complement of a smoothing, for matching in place of an accessor.
    /// </summary>
    /// <param name="smoothing">The smoothing.</param>
    /// <returns>The coefficient and its complement.</returns>
    let (|Coefficients|) smoothing = smoothing.SmoothingCoefficient, smoothing.SmoothingComplement

/// <summary>
/// What a level follower is made from: the smoothing of a rising level and of a falling one.
/// </summary>
type FollowerSettings =
    {
        /// The smoothing of a rising level.
        FollowerAttack: Smoothing
        /// The smoothing of a falling level.
        FollowerRelease: Smoothing
    }

/// <summary>
/// The state of the smooth decoupled peak detector between two samples: the peak of its first stage and the smoothed level.
/// </summary>
[<Struct>]
type DecoupledState =
    {
        /// The peak of the first stage.
        DecoupledPeak: float32
        /// The smoothed level, the number the follower writes.
        DecoupledLevel: float32
    }

/// <summary>
/// The state of the smooth branching peak detector between two samples: the smoothed level.
/// </summary>
[<Struct>]
type BranchingState =
    {
        /// The smoothed level, the number the follower writes.
        BranchingLevel: float32
    }

module LevelFollower =

    let startDecoupled = { DecoupledPeak = 0.0f; DecoupledLevel = 0.0f }

    let startBranching = { BranchingLevel = 0.0f }

    /// <summary>
    /// The smooth decoupled peak detector as a recurrence body: its two smoothings held to step a state by one sample.
    /// </summary>
    [<Struct>]
    type private DecoupledBody =
        {
            /// The settings stepped by.
            DecoupledSettings: FollowerSettings
        }

        interface IRecurrenceBody<DecoupledState> with
            /// <summary>Steps the decoupled detector by one sample.</summary>
            /// <param name="state">The state before the sample.</param>
            /// <param name="value">The gain reduction wanted in decibels.</param>
            /// <returns>The smoothed level written and the state after the sample.</returns>
            member body.Step(state, value) =
                let (Smoothing.Coefficients(attack, attackComplement)) = body.DecoupledSettings.FollowerAttack
                let (Smoothing.Coefficients(release, releaseComplement)) = body.DecoupledSettings.FollowerRelease
                let candidate = release * state.DecoupledPeak + releaseComplement * value

                let peak =
                    match candidate > value with
                    | true -> CutOff.scalar candidate
                    | false -> CutOff.scalar value

                let level = CutOff.scalar (attack * state.DecoupledLevel + attackComplement * peak)
                struct (level, { DecoupledPeak = peak; DecoupledLevel = level })

    /// <summary>
    /// The smooth branching peak detector as a recurrence body: its two smoothings held to step a state by one sample.
    /// </summary>
    [<Struct>]
    type private BranchingBody =
        {
            /// The settings stepped by.
            BranchingSettings: FollowerSettings
        }

        interface IRecurrenceBody<BranchingState> with
            /// <summary>Steps the branching detector by one sample.</summary>
            /// <param name="state">The state before the sample.</param>
            /// <param name="value">The gain reduction wanted in decibels.</param>
            /// <returns>The smoothed level written and the state after the sample.</returns>
            member body.Step(state, value) =
                let rising = value > state.BranchingLevel

                let (Smoothing.Coefficients(coefficient, complement)) =
                    match rising with
                    | true -> body.BranchingSettings.FollowerAttack
                    | false -> body.BranchingSettings.FollowerRelease

                let level = CutOff.scalar (coefficient * state.BranchingLevel + complement * value)
                struct (level, { BranchingLevel = level })

    /// <summary>
    /// A block of reductions followed by the smooth decoupled peak detector.
    /// </summary>
    /// <param name="settings">The two smoothings.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="source">The reductions read, in decibels.</param>
    /// <param name="target">The smoothed reductions written; it may be the source.</param>
    /// <returns>The state after the block.</returns>
    /// <remarks>
    /// Equation 17 of Giannoulis, Massberg and Reiss 2012 in float32, each product and sum rounded on its own, no fused
    /// multiply-add: candidate = aR * peak + (1 - aR) * x; peak = cut (candidate if it is above x, else x); level =
    /// cut (aA * level + (1 - aA) * peak); level is written. The cut is that of ADR-0009 at each write of the state.
    /// </remarks>
    let applyDecoupled settings state (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.recurrence { DecoupledSettings = settings } state source target

    /// <summary>
    /// A block of reductions followed by the smooth branching peak detector.
    /// </summary>
    /// <param name="settings">The two smoothings.</param>
    /// <param name="state">The state before the block.</param>
    /// <param name="source">The reductions read, in decibels.</param>
    /// <param name="target">The smoothed reductions written; it may be the source.</param>
    /// <returns>The state after the block.</returns>
    /// <remarks>
    /// Equation 16 of Giannoulis, Massberg and Reiss 2012 in float32, each product and sum rounded on its own, no fused
    /// multiply-add: the attack coefficient when x is above the level, else the release one, level = cut (c * level +
    /// (1 - c) * x); level is written. The cut is that of ADR-0009 at each write of the state.
    /// </remarks>
    let applyBranching settings state (source: ReadOnlySpan<float32>) (target: Span<float32>) =
        BlockApplication.recurrence { BranchingSettings = settings } state source target
