namespace Fonia

/// <summary>
/// The loudness of a note over time: it rises to one, falls to a level it holds, and fades when the note ends.
/// </summary>
/// <remarks>
/// The attack and the decay become the two straight segments of the older envelope (`straight 0 a 0 1`, then `straight a (a+d) 1 sustain`); the level is then held. The release is carried as data and changes nothing in the patch: it takes effect at note-off, as the fade of the engine's release policy, when a sound is declared.
/// </remarks>
type Envelope =
    {
        /// The seconds the level takes to rise from nothing to one.
        Attack: float<s>
        /// The seconds the level takes to fall from one to the sustain level.
        Decay: float<s>
        /// The level held after the decay, from nothing to one.
        Sustain: float
        /// The seconds the sound takes to fade away after note-off; it takes effect at note-off and is not part of the patch.
        Release: float<s>
    }

module Envelope =

    let pad =
        { Attack = 0.8<s>
          Decay = 0.3<s>
          Sustain = 0.8
          Release = 1.0<s> }

    let pluck =
        { Attack = 0.005<s>
          Decay = 0.15<s>
          Sustain = 0.0
          Release = 0.05<s> }

    /// <summary>
    /// The segments of the older envelope that an envelope stands for.
    /// </summary>
    /// <param name="envelope">The envelope.</param>
    /// <returns>Two straight segments: from nothing to one over the attack, then from one to the sustain level over the decay.</returns>
    /// <example>
    /// <code>
    /// let segments = Envelope.pad |> Envelope.segments
    /// </code>
    /// </example>
    let segments envelope =
        let attack = envelope.Attack / 1.0<s>
        let decay = envelope.Decay / 1.0<s>
        [ Fonia.Synth.Synth.straight 0.0 attack 0.0 1.0
          Fonia.Synth.Synth.straight attack (attack + decay) 1.0 envelope.Sustain ]
