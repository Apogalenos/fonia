module internal Fonia.Instruments.Circuit

/// <summary>The waveform of an oscillator.</summary>
type OscillatorShape =
    | Saw
    | Pulse of duty: float
    | Triangle
    | Sine

/// <summary>One oscillator slot of a voice: the waveform, its tuning, its level, its phase and its place.</summary>
type Oscillator =
    {
        /// The waveform.
        Shape: OscillatorShape
        /// The whole octaves the slot sits above the note, negative for below.
        Octave: int
        /// The semitones the slot sits above the note on top of the octaves, a fifth is seven.
        Semitone: int
        /// The fine tuning in cents from the note.
        DetuneCents: float
        /// The level in the mix, from nothing to one.
        Level: float
        /// The place of this slot's unison copies in the width arrangement, from minus one to one.
        Pan: float
        /// The start phase in turns, nothing for a free-running seeded phase.
        PhaseStart: float option
        /// The depth of the pulse-width modulation as a fraction of the duty, nothing for none.
        PwmDepth: float
        /// The rate of the pulse-width modulation in hertz.
        PwmRate: float
        /// The detuned copies of this slot; one is a single copy.
        Unison: int
        /// The total cents spread across this slot's unison copies.
        UnisonCents: float
    }

/// <summary>The controls of the subtractive voice: oscillator slots, sub and noise, filter, envelopes and effects; the
/// core renders mono and width is a placement of its unison copies.</summary>
type SubtractiveVoice =
    {
        /// The oscillator slots.
        Oscillators: Oscillator list
        /// The octaves the sine sub sits below the note; nothing means no sub.
        SubOctaves: float
        /// The level of the sub in the mix.
        SubLevel: float
        /// The level of white noise in the mix.
        NoiseLevel: float
        /// The width of the placement of the unison copies across the field, from nothing to one; nothing is a mono core.
        StereoSpread: float
        /// The per-note random detune in cents.
        SlopCents: float
        /// The filter cut-off in hertz at middle C.
        Cutoff: float
        /// The filter resonance as a quality factor.
        Resonance: float
        /// The fraction of the note's pitch the cut-off follows.
        KeyTrack: float
        /// The seconds the filter envelope takes to rise.
        FilterEnvAttack: float
        /// The seconds the filter envelope takes to settle to its sustain.
        FilterEnvDecay: float
        /// The fraction of the opening the filter envelope settles at.
        FilterEnvSustain: float
        /// The filter envelope amount in semitones.
        FilterEnvAmount: float
        /// The drive before the filter, one for none.
        Drive: float
        /// The amplifier attack in seconds.
        Attack: float
        /// The amplifier decay in seconds.
        Decay: float
        /// The amplifier sustain level.
        Sustain: float
        /// The amplifier release in seconds.
        Release: float
        /// The vibrato rate in hertz.
        VibratoRate: float
        /// The vibrato depth in cents.
        VibratoCents: float
        /// The seconds before the vibrato enters.
        VibratoDelay: float
        /// The onset pitch drop in cents.
        PitchDropCents: float
        /// The seconds the onset pitch drop falls over.
        PitchDropSeconds: float
        /// The chorus delay depth in seconds.
        ChorusDepth: float
        /// The chorus rate in hertz.
        ChorusRate: float
        /// The chorus mix, from nothing to one.
        ChorusAmount: float
        /// The delay time in seconds.
        DelayTime: float
        /// The delay mix, from nothing to one.
        DelayAmount: float
        /// The reverb mix, from nothing to one.
        ReverbAmount: float
    }

/// <summary>One resonance of a modal voice, as a ratio of the note and its own decay and level.</summary>
type ModalMode =
    {
        /// The mode's frequency as a ratio of the note's fundamental.
        Ratio: float
        /// The seconds the mode takes to fall sixty decibels.
        DecaySeconds: float
        /// The mode's level in the sum.
        Gain: float
    }

/// <summary>The controls of a modal voice: a struck sum of decaying resonant modes.</summary>
type ModalVoice =
    {
        /// The resonances, in their ratios, decays and levels.
        Modes: ModalMode list
        /// The level of the strike noise burst.
        StrikeNoise: float
        /// The seconds the strike noise burst decays over.
        StrikeDecay: float
        /// The low-pass of the strike noise in hertz.
        StrikeBrightness: float
        /// The seconds the strike swells over.
        Attack: float
        /// The soft saturation, one for none.
        Drive: float
    }

/// <summary>The controls of a string voice: a Karplus-Strong delay-line pluck.</summary>
type StringVoice =
    {
        /// The loop damping, near one; lower decays faster.
        Damping: float
        /// The output low-pass in hertz, for warmth.
        Tone: float
        /// The soft saturation, one for none.
        Drive: float
    }

/// <summary>One sine partial of an additive voice, with its level and its own attack.</summary>
type AdditivePartial =
    {
        /// The harmonic number, one for the fundamental.
        Harmonic: int
        /// The level in the sum.
        Level: float
        /// The seconds the partial takes to fade in, so harmonics sweep in one after another.
        FadeInSeconds: float
    }

/// <summary>The controls of an additive voice: per-partial sines with no filter at all.</summary>
type AdditiveVoice =
    {
        /// The partials, each with its level and attack.
        Partials: AdditivePartial list
        /// The vibrato rate in hertz.
        VibratoRate: float
        /// The vibrato depth in cents.
        VibratoDepth: float
        /// The seconds before the vibrato enters.
        VibratoDelay: float
        /// The amplifier attack in seconds.
        Attack: float
        /// The amplifier release in seconds.
        AmpRelease: float
        /// The soft saturation, one for none.
        Drive: float
    }

/// <summary>The controls of a noise texture: filtered noise with a slow movement, no oscillator.</summary>
type NoiseVoice =
    {
        /// The low edge of the breathing band in hertz.
        BandLow: float
        /// The high edge of the breathing band in hertz.
        BandHigh: float
        /// The rate of the band movement in hertz.
        Movement: float
        /// The fraction of the band the movement swings by.
        MovementDepth: float
        /// The high-pass that keeps the texture airy, in hertz.
        LowCut: float
        /// The amplifier attack in seconds.
        Attack: float
        /// The amplifier release in seconds.
        ReleaseSeconds: float
    }

/// <summary>The controls of a percussion voice: a noise burst plus a pitched body.</summary>
type PercussionVoice =
    {
        /// The level of the noise burst.
        BurstLevel: float
        /// The seconds the noise burst decays over.
        NoiseDecay: float
        /// The low-pass of the noise burst in hertz.
        NoiseLowPass: float
        /// The high-pass of the noise burst in hertz, nothing for none.
        NoiseHighPass: float
        /// The waveform of the pitched body.
        ToneShape: OscillatorShape
        /// The body's pitch in hertz, absolute.
        TonePitch: float
        /// The body's onset pitch drop in cents.
        ToneDropCents: float
        /// The seconds the body's pitch drop falls over.
        ToneDropSeconds: float
        /// The seconds the body tone decays over.
        ToneDecay: float
        /// The level of the body tone.
        ToneLevel: float
        /// The soft saturation, one for none.
        Drive: float
        /// The reverb mix over the finished hit, from nothing to one.
        ReverbAmount: float
    }

/// <summary>The controls of a riser: one saw whose pitch and filter sweep upward over the held phrase.</summary>
type RiserVoice =
    {
        /// The semitones the pitch climbs over the sweep.
        RiseSemitones: float
        /// The level of the noise that swells in over the sweep.
        NoiseLevel: float
        /// The cut-off the filter starts from, in hertz.
        FilterStart: float
        /// The cut-off the filter opens to, in hertz.
        FilterEnd: float
        /// The filter resonance as a quality factor.
        Resonance: float
        /// The soft saturation, one for none.
        Drive: float
        /// The reverb mix, from nothing to one.
        ReverbAmount: float
    }

/// <summary>The sound-making mechanism of a preset, with that mechanism's typed controls.</summary>
type Architecture =
    | Subtractive of voice: SubtractiveVoice
    | Modal of voice: ModalVoice
    | StringPluck of voice: StringVoice
    | AdditiveMorph of voice: AdditiveVoice
    | NoiseTexture of voice: NoiseVoice
    | Percussion of voice: PercussionVoice
    | Riser of voice: RiserVoice

/// <summary>One note of a phrase.</summary>
type Key =
    {
        /// The MIDI note number.
        Midi: int
        /// The onset in seconds.
        Onset: float
        /// The held length in seconds before the release.
        Duration: float
        /// The strength from nothing to one.
        Velocity: float
    }
