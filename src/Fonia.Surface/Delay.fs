namespace Fonia

module Delay =

    let dotted =
        { Time = Interval.Beats 0.75<beat>
          Feedback = 0.4
          Wet = 1.0 }

    let quarter =
        { Time = Interval.Beats 1.0<beat>
          Feedback = 0.35
          Wet = 1.0 }

    let slapback =
        { Time = Interval.Seconds 0.12<s>
          Feedback = 0.2
          Wet = 1.0 }

    /// <summary>
    /// Adds an echo after a sound.
    /// </summary>
    /// <param name="settings">The time, the feedback and the wet of the echo.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound.</returns>
    /// <remarks>
    /// With a time in beats the sound needs a tempo to become a patch (`Sound.toPatchAt`).
    /// </remarks>
    /// <example>
    /// <code>
    /// let sound = Synth.saw Port.pitch |> Delay.echo { Delay.dotted with Feedback = 0.45 }
    /// </code>
    /// </example>
    let echo settings sound = Sound.followedBy (Stage.Echoed settings) sound
