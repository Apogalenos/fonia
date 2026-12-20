namespace Fonia.Engine

open Fonia.Primitives

/// <summary>
/// The level the caller sets on an instance or a bus: a held value, or a line from the value it had.
/// </summary>
/// <remarks>The caller's own level, kept apart from the fade that the engine owns (ADR-0020 rule 4): a release or a steal fades the instance and decides when it ends, whatever level the caller has set, and a level set later cannot make a fading instance sound again or keep it from its removal.</remarks>
type Trim =
    | LevelHeld of level: float32
    | LevelLine of ramp: Ramp

/// <summary>
/// The gain an instance sounds with as a whole, which the engine owns: a fade that holds at one while the instance sounds and falls on a line to zero while it releases or is stolen (ADR-0015 rule 9), and, only once the caller has set one that is not one, the caller's level beside it.
/// </summary>
/// <remarks>
/// Not a parameter port and not a `ParameterSource`: no event addresses the fade but a release or a steal, so it is a held value or a line and a flow or a layer cannot be put there. The caller's level is a second factor, never folded into the fade. A gain that has never had a level set, or whose level is held at one, is one of the two first cases, which is what every instance had before levels existed, so that it is multiplied exactly as before and allocates what it did. Each block is multiplied by the fade, then by the level, with the kernels of those cases, which allocate nothing.
/// </remarks>
type VoiceGain =
    | Unfaded of value: float32
    | Fading of ramp: Ramp
    | TrimmedUnfaded of trim: Trim * value: float32
    | TrimmedFading of trim: Trim * ramp: Ramp

module VoiceGain =

    /// <summary>
    /// The value of the fade at a clock.
    /// </summary>
    /// <param name="gain">The gain.</param>
    /// <param name="clock">The clock the caller gives.</param>
    /// <returns>The held value, or the line's value rounded once to single precision; the caller's level is not in it.</returns>
    let valueAt gain clock =
        match gain with
        | Unfaded value
        | TrimmedUnfaded(_, value) -> value
        | Fading ramp
        | TrimmedFading(_, ramp) -> float32 (Ramp.valueAt ramp clock)

    /// <summary>
    /// The value of the caller's level at a clock.
    /// </summary>
    /// <param name="gain">The gain.</param>
    /// <param name="clock">The clock the caller gives.</param>
    /// <returns>One when no level has been set, otherwise the held value or the line's value rounded once to single precision.</returns>
    let trimAt gain clock =
        match gain with
        | Unfaded _
        | Fading _ -> 1.0f
        | TrimmedUnfaded(trim, _)
        | TrimmedFading(trim, _) ->
            match trim with
            | LevelHeld level -> level
            | LevelLine ramp -> float32 (Ramp.valueAt ramp clock)

    /// <summary>
    /// A gain from its fade value at a clock to zero after a duration, the caller's level kept.
    /// </summary>
    /// <param name="gain">The gain in force when the fade is asked.</param>
    /// <param name="sample">The clock of the change; it must not be before the clock of the instance's start.</param>
    /// <param name="duration">The samples the line lasts; zero is a jump at the sample exactly.</param>
    /// <returns>The fading gain, or the ramp maker's refusal.</returns>
    let fadeOut gain sample duration =
        let finish = ParameterSource.clampedFinish sample duration * 1L<sample>

        match gain with
        | Unfaded value -> Ramp.create sample (float value) finish 0.0 |> Result.map Fading
        | Fading running -> Ramp.retarget running sample finish 0.0 |> Result.map Fading
        | TrimmedUnfaded(trim, value) -> Ramp.create sample (float value) finish 0.0 |> Result.map (fun line -> TrimmedFading(trim, line))
        | TrimmedFading(trim, running) -> Ramp.retarget running sample finish 0.0 |> Result.map (fun line -> TrimmedFading(trim, line))

    /// <summary>
    /// The same fade with another level of the caller's.
    /// </summary>
    /// <param name="trim">The level.</param>
    /// <param name="gain">The gain.</param>
    /// <returns>The gain with that level; a level held at one gives back the two cases a gain without a level has.</returns>
    let private withTrim trim gain =
        match trim, gain with
        | LevelHeld level, (Unfaded value | TrimmedUnfaded(_, value)) when level = 1.0f -> Unfaded value
        | LevelHeld level, (Fading ramp | TrimmedFading(_, ramp)) when level = 1.0f -> Fading ramp
        | _, (Unfaded value | TrimmedUnfaded(_, value)) -> TrimmedUnfaded(trim, value)
        | _, (Fading ramp | TrimmedFading(_, ramp)) -> TrimmedFading(trim, ramp)

    /// <summary>
    /// The gain with the caller's level held at a value from now.
    /// </summary>
    /// <param name="level">The level, finite and not below zero (checked by the caller of this function).</param>
    /// <param name="gain">The gain.</param>
    /// <returns>The gain.</returns>
    let setTrim level gain = withTrim (LevelHeld level) gain

    /// <summary>
    /// The gain with the caller's level moving on a line from the value it has at a clock to a value after a duration.
    /// </summary>
    /// <param name="gain">The gain in force.</param>
    /// <param name="sample">The clock of the change, which must not be before the clock of the instance's start.</param>
    /// <param name="duration">The samples the line lasts; zero is a jump at the sample exactly.</param>
    /// <param name="level">The level reached, finite and not below zero (checked by the caller of this function).</param>
    /// <returns>The gain, or the ramp maker's refusal.</returns>
    let glideTrim gain sample duration level =
        let finish = ParameterSource.clampedFinish sample duration * 1L<sample>

        let reached = trimAt (setTrim level gain) sample

        Ramp.create sample (float (trimAt gain sample)) finish (float reached)
        |> Result.map (fun line -> withTrim (LevelLine line) gain)
