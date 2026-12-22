module internal Fonia.Instruments.Voice

/// <summary>One struck, plucked or blown note, before anything is rendered.</summary>
type Stroke =
    {
        /// The note number, sixty for middle C.
        Midi: float
        /// The seconds from the start of the phrase.
        Onset: float
        /// The seconds the note is held.
        Held: float
        /// The strength, from nothing to one.
        Strength: float
    }

/// <summary>One resonance: where it sounds, how long it rings and how loud it is.</summary>
type Ring =
    {
        /// The frequency in hertz.
        Hertz: float
        /// The seconds it takes to fall sixty decibels.
        Decay: float
        /// The level at which it starts to ring after a unit blow.
        Level: float
    }

/// <summary>One fixed resonance of a body, which does not move with the note.</summary>
type BodyMode =
    {
        /// The frequency in hertz.
        Centre: float
        /// The quality factor: the centre over the width at half power.
        Quality: float
        /// The gain at the centre, negative to invert.
        Peak: float
    }

/// <summary>A stiff string or a set of unison strings, struck or plucked.</summary>
type StiffString =
    {
        /// The inharmonicity coefficient of a note.
        Stiffness: float -> float
        /// The detuning in cents of each string or each direction of vibration of a note.
        Unison: float -> float list
        /// The gain of a partial: the note, the partial's number and its frequency.
        Spectrum: Stroke -> float -> float -> float
        /// The sixty decibel decay of the first stage: the note number and the partial's frequency.
        PromptDecay: float -> float -> float
        /// How many times longer the second stage lasts.
        AfterRatio: float
        /// The level of the second stage against the first.
        AfterLevel: float
        /// The most partials of a note.
        MostPartials: int
    }

/// <summary>How far chance may move a partial out of its row.</summary>
type Straying =
    | Unbound
    | Reined of above: float * decibels: float

/// <summary>The steel strings of a piano note under a felt hammer.</summary>
type HammeredString =
    {
        /// The inharmonicity coefficient of a note.
        Wire: float -> float
        /// The detuning in cents of each string of a note.
        Tuning: float -> float list
        /// Where the hammer strikes, as a part of the string's length.
        StrikePlace: float -> float
        /// The decibels of a partial from the note, its number and its frequency, before the hammer's place and chance.
        PartialDecibels: Stroke -> float -> float -> float
        /// The decibels by which chance moves each partial.
        Unevenness: float
        /// Whether chance may let a partial stand out of its row or outlast it.
        Straying: Straying
        /// The part of the detuning a partial keeps, from its frequency.
        Spread: float -> float
        /// The decibels a second at which a partial falls, from the note number and its frequency.
        Fall: float -> float -> float
        /// The level of the slow second stage against the first.
        SlowLevel: float
        /// How many times more slowly the second stage falls.
        SlowRatio: float
        /// The seconds the tone takes to come through the bridge, by note number.
        Arrival: float -> float
        /// The level in decibels of the sounds that come from the string stretching, against the partials beside them, by note number.
        Stretching: float -> float
        /// The decibels the arriving wave adds above a partial, from the note and the partial's frequency.
        Crest: Stroke -> float -> float
        /// The seconds the arriving wave takes to fall sixty decibels, from the partial's frequency.
        CrestFall: float -> float
        /// The short damped sounds of the felt, the wood and the key bed under one blow, against the peak of the tone.
        Thud: Stroke -> Ring list
        /// The seconds the felt stays on the strings.
        Felt: Stroke -> float
    }

/// <summary>A tuned wooden or metal bar.</summary>
type TunedBar =
    {
        /// The modes of a note: the ratio to the note, the decay in seconds and the level.
        BarModes: Stroke -> (float * float * float) list
    }

/// <summary>What rings when the instrument is struck or plucked.</summary>
type Vibrator =
    | Strings of string: StiffString
    | Bar of bar: TunedBar
    | Hammered of wires: HammeredString

/// <summary>The moment a noise belongs to.</summary>
type Moment =
    | AtOnset
    | AtRelease

/// <summary>Where a noise goes on its way out.</summary>
type Path =
    | ThroughBody
    | Straight

/// <summary>A short noise that belongs to the gesture: a hammer, a nail, a damper.</summary>
type Knock =
    {
        /// When it sounds.
        Moment: Moment
        /// The seconds after that moment.
        Delay: float
        /// The low and the high edge of its band in hertz.
        Band: Stroke -> float * float
        /// The seconds it takes to rise.
        Rise: float
        /// The seconds it takes to fall sixty decibels.
        Fall: float
        /// Its level in decibels against the peak of the tone.
        Decibels: Stroke -> float
        /// Whether the body colours it.
        Path: Path
    }

/// <summary>An instrument that is struck or plucked and then left to ring.</summary>
type StruckVoice =
    {
        /// What rings.
        Vibrator: Vibrator
        /// The seconds the hammer, mallet or finger stays in contact.
        Contact: Stroke -> float
        /// The seconds after the start at which the vibrator is struck.
        Strike: float
        /// The resonators the tone itself drives and that follow the note, such as a tube.
        Coupled: Stroke -> BodyMode list
        /// The noises of the gesture.
        Knocks: Knock list
        /// The seconds the tone takes to fall sixty decibels once it is damped.
        Damping: float -> float
        /// The decibels between the softest and the loudest blow.
        StruckRange: float
        /// The seconds after which a note is cut in any case.
        Longest: float
    }

/// <summary>The source of a tone that is held.</summary>
type HeldSource =
    | Harmonics of count: int * decibels: (float -> float -> int -> float -> float) * breathiness: (int -> float)
    | BowedSaw of rounding: (float -> float -> float) * roughness: float

/// <summary>A noise that lasts as long as the breath or the bow.</summary>
type Hiss =
    {
        /// The low and the high edge of its band in hertz.
        HissBand: float * float
        /// Its level in decibels against the tone while it is held.
        HissDecibels: float
        /// Its level in decibels against the tone at the very start.
        BurstDecibels: float
        /// The seconds the start takes to fall sixty decibels.
        BurstFall: float
        /// How much it is pulsed by the cycle of the tone, from nothing to one.
        Pulsed: float
    }

/// <summary>The wavering of the pitch that a player adds.</summary>
type Vibrato =
    {
        /// The cycles a second.
        Rate: float
        /// The depth in cents.
        Cents: float
        /// The part of the level that moves with it.
        Swell: float
        /// The seconds of a tone before it begins.
        Wait: float
    }

/// <summary>An instrument that is bowed or blown for as long as it sounds.</summary>
type HeldVoice =
    {
        /// The source of the tone.
        Source: HeldSource
        /// The noises that last.
        Hisses: Hiss list
        /// The seconds the breath or bow is heard before the tone speaks.
        Lead: float
        /// The seconds the tone takes to speak, by note number.
        Speak: float -> float
        /// How much later each higher harmonic speaks, as a part of the first one's time.
        Lateness: float
        /// The cents below the note at which the tone starts.
        Scoop: float
        /// The vibrato.
        Vibrato: Vibrato
        /// The cents by which the pitch drifts.
        Drift: float
        /// The part by which each harmonic wavers on its own.
        Shimmer: float
        /// The seconds the tone takes to fall sixty decibels once the breath or bow stops.
        Stop: float
        /// How far the level dips between two joined tones.
        Dip: float
        /// The decibels between the softest and the loudest playing.
        HeldRange: float
        /// How much the breath or the bow swells and falls again over a gesture, against the loudest playing.
        Arch: float
        /// How far the force overshoots just after the tone speaks, against the loudest playing.
        Blip: float
    }

/// <summary>One tone of a gesture, joined to the next.</summary>
type Tone =
    {
        /// The note number.
        Pitch: float
        /// The seconds it lasts.
        Lasts: float
        /// The seconds the pitch takes to arrive from the tone before.
        Slide: float
        /// The loudness, from nothing to one.
        Loudness: float
    }

/// <summary>One breath or one bow stroke: tones that are joined.</summary>
type Gesture =
    {
        /// The seconds from the start of the phrase.
        Begins: float
        /// The tones.
        Tones: Tone list
    }

/// <summary>What a note becomes: the sound for the body and the sound that goes round it.</summary>
type Rendered =
    {
        /// The seconds from the start of the phrase.
        At: float
        /// The samples the body colours.
        Inner: float[]
        /// The samples the body does not colour.
        Outer: float[]
    }

/// <summary>What stands round the sources of an instrument that is struck, bowed or blown: its body, its free strings and its room.</summary>
type Resonator =
    {
        /// The part of the sound that does not go through the body's resonances.
        Direct: float
        /// The fixed resonances of the body.
        Body: BodyMode list
        /// The strings that ring along with single notes.
        RestingStrings: BodyMode list
        /// The strings that ring along in a phrase.
        OpenStrings: BodyMode list
        /// The level of the room in a phrase.
        Room: float
    }
