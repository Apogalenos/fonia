namespace Fonia

module Reverb =

    let small = { Decay = 0.8<s>; Wet = 1.0 }

    let medium = { Decay = 2.0<s>; Wet = 1.0 }

    let large = { Decay = 4.5<s>; Wet = 1.0 }

    /// <summary>
    /// Adds a hall reverberation after a sound.
    /// </summary>
    /// <param name="settings">The decay and the wet of the hall.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.saw Port.pitch |> Reverb.hall { Reverb.medium with Wet = 0.35 }
    /// </code>
    /// </example>
    let hall settings sound = Sound.followedBy (Stage.Hall settings) sound
