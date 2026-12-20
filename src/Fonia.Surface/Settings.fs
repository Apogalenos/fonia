namespace Fonia

/// <summary>
/// A length of time written either in seconds or in beats.
/// </summary>
/// <remarks>
/// A length in beats becomes seconds only when a tempo is known, so a sound that holds one is compiled with `Sound.toPatchAt`.
/// </remarks>
[<RequireQualifiedAccess>]
type Interval =
    | Seconds of float<s>
    | Beats of float<beat>

/// <summary>
/// What an echo is made of.
/// </summary>
/// <remarks>
/// The dry sound is the sound as it enters the echo; the effect is what the older echo gives, which is the input plus its repeats. The output is the dry sound times one less the wet, plus the effect times the wet; a wet of one is the older echo exactly.
/// </remarks>
type EchoSettings =
    {
        /// The time between a sound and its first repeat.
        Time: Interval
        /// The share of each repeat fed back into the next, below one for the repeats to die away.
        Feedback: float
        /// The share of the effect in the output, from nothing to one.
        Wet: float
    }

/// <summary>
/// What a hall reverberation is made of.
/// </summary>
/// <remarks>
/// The dry sound is the sound as it enters the hall; the effect is what the older reverberation gives, whose combs already carry the input through to the output. The output is the dry sound times one less the wet, plus the effect times the wet; a wet of one is the older reverberation exactly.
/// </remarks>
type HallSettings =
    {
        /// The time the tail takes to fall by sixty decibels.
        Decay: float<s>
        /// The share of the effect in the output, from nothing to one.
        Wet: float
    }
