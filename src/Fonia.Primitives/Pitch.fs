namespace Fonia.Primitives

open Fonia.Kernels

/// <summary>
/// How the pitch of an oscillator moves: held, or following a ramp of frequency read from the clock.
/// </summary>
/// <remarks>
/// A held pitch is the increment of one frequency, made once. A gliding pitch carries the rate and the ramp, and the
/// increment of each sample is that of the ramp's value at the sample's clock (docs/spec/phase-conversions.md, C1 and R1),
/// so it needs no history.
/// </remarks>
[<Struct>]
type Pitch =
    | Held of increment: Phase
    | Gliding of rate: SampleRate * frequency: Ramp

module Pitch =

    /// <summary>
    /// A pitch held at one frequency.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <returns>The held pitch.</returns>
    let held rate frequency = Held(PhaseIncrement.ofFrequency rate frequency)

    /// <summary>
    /// A pitch that follows a ramp of frequency in hertz.
    /// </summary>
    /// <param name="rate">The sample rate.</param>
    /// <param name="frequency">The ramp of the frequency, in hertz.</param>
    /// <returns>The gliding pitch.</returns>
    let gliding rate frequency = Gliding(rate, frequency)

    /// <summary>
    /// The increment of the sample at a clock.
    /// </summary>
    /// <param name="pitch">The pitch.</param>
    /// <param name="clock">The absolute clock of the sample.</param>
    /// <returns>The steps the phase advances after the sample.</returns>
    let incrementAt pitch clock =
        match pitch with
        | Held increment -> increment
        | Gliding(rate, frequency) -> PhaseIncrement.ofFrequency rate (Ramp.valueAt frequency clock * 1.0<hertz>)
