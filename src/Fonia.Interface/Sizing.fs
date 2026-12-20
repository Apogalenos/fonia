namespace Fonia

open System

/// <summary>
/// How a control's size moves the pitch of its sound.
/// </summary>
type Sizing =
    {
        /// The size, in the toolkit's unit, that is not moved.
        Reference: float
        /// How many cents lower a doubling of the size makes the sound.
        Slope: float<cent>
        /// The most the pitch is moved either way.
        Limit: float<cent>
    }

module Sizing =

    let standard =
        { Reference = 64.0
          Slope = 300.0<cent>
          Limit = 400.0<cent> }

    /// <summary>
    /// Tells a length that can be measured from one that cannot.
    /// </summary>
    /// <param name="value">The length.</param>
    /// <returns>True when the length is positive and finite.</returns>
    let private measurable value =
        value > 0.0 && Double.IsFinite value

    /// <summary>
    /// The pitch offset of a control's size, by a stated rule.
    /// </summary>
    /// <param name="sizing">The reference, slope and limit.</param>
    /// <param name="bounds">The control's bounds.</param>
    /// <returns>The offset in whole cents.</returns>
    let centsBy sizing bounds =
        match measurable bounds.Width, measurable bounds.Height, measurable sizing.Reference with
        | true, true, true ->
            let size = sqrt (bounds.Width * bounds.Height)
            let raw = -(sizing.Slope / 1.0<cent>) * Math.Log2(size / sizing.Reference)
            let limit = sizing.Limit / 1.0<cent>
            let held = max -limit (min limit raw)
            let rounded = Math.Round(held, MidpointRounding.AwayFromZero) + 0.0
            LanguagePrimitives.FloatWithMeasure rounded
        | _, _, _ -> 0.0<cent>

    /// <summary>
    /// The pitch offset of a control's size by the standard rule.
    /// </summary>
    /// <param name="bounds">The control's bounds.</param>
    /// <returns>The offset in whole cents.</returns>
    let cents bounds =
        centsBy standard bounds
