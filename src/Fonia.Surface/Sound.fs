namespace Fonia

open System
open Fonia.Kernels

/// <summary>
/// The quality of a filter, as the user writes it: `Q 0.8`.
/// </summary>
/// <remarks>
/// The number is carried as written and checked once, by `Sound.toPatch`, which refuses one that is not positive and finite with every other fault (ADR-0014 rule 11).
/// </remarks>
type Q = Q of float

/// <summary>
/// The shape of an oscillator.
/// </summary>
[<RequireQualifiedAccess>]
type Waveform =
    | Sine
    | Saw
    | Triangle
    | AdditiveSaw
    | AdditivePulse of duty: float
    | AdditiveTriangle

/// <summary>
/// Where a stage reads a quantity from: a port a score can steer, or a fixed quantity written in the line.
/// </summary>
[<RequireQualifiedAccess>]
type Source<[<Measure>] 'u> =
    | Driven of Port<'u>
    | Held of float<'u>

/// <summary>
/// What a sound starts from: an oscillator, or a patch of the older vocabulary lifted whole.
/// </summary>
[<RequireQualifiedAccess>]
type Origin =
    | Oscillator of Waveform * Source<Hz>
    | Lifted of Fonia.Patch.Patch
    | Lasting of patch: Fonia.Patch.Patch * seconds: float<s>

/// <summary>
/// What is done to a sound after it starts.
/// </summary>
[<RequireQualifiedAccess>]
type Stage =
    | Detuned of float<cent> list
    | LowPassed of Source<Hz> * Q
    | Levelled of float
    | Shelved of corner: float<Hz> * gain: float<dB>
    | Enveloped of Envelope
    | Echoed of EchoSettings
    | Hall of HallSettings

/// <summary>
/// A fault of a sound found when it is compiled; every one found is reported.
/// </summary>
[<RequireQualifiedAccess>]
type SoundFault =
    | DetuneEmpty
    | DetuneAfterAnotherStage
    | QualityNotPositive of quality: float
    | TempoMissing
    | TempoNotPositive of tempo: float
    | WetOutsideZeroToOne of wet: float

/// <summary>
/// How long a sound lasts when it is started and never released.
/// </summary>
[<RequireQualifiedAccess>]
type SoundLength =
    | Lasts of float<s>
    | Holds

/// <summary>
/// A sound as data: where it starts and the stages after it, in order. The older functions turn it into a patch.
/// </summary>
/// <remarks>
/// The representation is private: a sound always starts from an origin, and a stage always has a sound to follow.
/// </remarks>
type Sound =
    private
        {
            /// What the sound starts from.
            Origin: Origin
            /// The stages after the origin, the first one first.
            Stages: Stage list
        }

module Sound =

    /// <summary>
    /// Starts a sound from an origin.
    /// </summary>
    /// <param name="origin">What the sound starts from.</param>
    /// <returns>The sound with no stage after its origin.</returns>
    /// <example>
    /// <code>
    /// let sound = Origin.Oscillator(Waveform.Saw, Source.Held 440.0&lt;Hz&gt;) |> Sound.starting
    /// </code>
    /// </example>
    let starting origin = { Origin = origin; Stages = [] }

    /// <summary>
    /// Adds a stage after the last stage of a sound.
    /// </summary>
    /// <param name="stage">The stage.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The sound with the stage added.</returns>
    /// <example>
    /// <code>
    /// let sound = Synth.sawAt 440.0&lt;Hz&gt; |> Sound.followedBy (Stage.Detuned [ 8.0&lt;cent&gt; ])
    /// </code>
    /// </example>
    let followedBy stage sound =
        { sound with Stages = sound.Stages @ [ stage ] }

    /// <summary>
    /// What a sound starts from.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The origin.</returns>
    /// <example>
    /// <code>
    /// let origin = Synth.sawAt 440.0&lt;Hz&gt; |> Sound.origin
    /// </code>
    /// </example>
    let origin sound = sound.Origin

    /// <summary>
    /// The stages of a sound after its origin.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The stages, the first one first.</returns>
    /// <example>
    /// <code>
    /// let stages = Synth.sawAt 440.0&lt;Hz&gt; |> Sound.stages
    /// </code>
    /// </example>
    let stages sound = sound.Stages

    /// <summary>
    /// Lifts a patch of the older vocabulary into a sound that the new stages can follow.
    /// </summary>
    /// <param name="patch">The patch.</param>
    /// <returns>The sound whose compiled patch is the patch given, unchanged.</returns>
    /// <example>
    /// <code>
    /// let sound = Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz 220.0) |> Sound.ofPatch
    /// </code>
    /// </example>
    let ofPatch patch = starting (Origin.Lifted patch)

    /// <summary>
    /// Makes a sound of a patch that falls silent by itself, with the time it lasts.
    /// </summary>
    /// <param name="seconds">The seconds after which the patch is silent.</param>
    /// <param name="patch">The patch, with no input and one output.</param>
    /// <returns>The sound, whose length is the seconds and the ring of the stages after it.</returns>
    /// <example>
    /// <code>
    /// let sound = patch |&gt; Sound.lasting 0.4&lt;s&gt; |&gt; Audio.play
    /// </code>
    /// </example>
    let lasting seconds patch = starting (Origin.Lasting(patch, seconds))

    /// <summary>
    /// The seconds a length in beats lasts at a tempo.
    /// </summary>
    /// <param name="beats">The length in beats.</param>
    /// <param name="tempo">The beats a minute.</param>
    /// <returns>The seconds, as one float64 computation in this order: the beats times sixty, over the tempo.</returns>
    /// <remarks>
    /// Provisional: the exact rational conversion of musical time (ADR-0019 rule 9, P10.S05) replaces it where it is cheap to do so.
    /// </remarks>
    /// <example>
    /// <code>
    /// let seconds = Sound.beatsToSeconds 0.75&lt;beat&gt; 124.0&lt;bpm&gt;
    /// </code>
    /// </example>
    let beatsToSeconds beats tempo =
        (beats / 1.0<beat> * 60.0) / (tempo / 1.0<bpm>) * 1.0<s>

    /// <summary>
    /// The release of a sound: how long it takes to fade away at note-off.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The release of the last envelope of the sound, or none when it has no envelope.</returns>
    /// <remarks>
    /// The release is data: it is not part of the patch, and a score turns it into the engine's release policy when the sound is declared.
    /// </remarks>
    /// <example>
    /// <code>
    /// let release = Synth.saw Port.pitch |> Synth.envelope Envelope.pad |> Sound.release
    /// </code>
    /// </example>
    let release sound =
        sound.Stages
        |> List.choose (fun stage ->
            match stage with
            | Stage.Enveloped envelope -> Some envelope.Release
            | Stage.Detuned _
            | Stage.LowPassed _
            | Stage.Levelled _
            | Stage.Shelved _
            | Stage.Echoed _
            | Stage.Hall _ -> None)
        |> List.tryLast

    let private floorShare = 0.0001

    let private hallLead = 0.1

    /// <summary>
    /// The repeats of an echo that are above the floor.
    /// </summary>
    /// <param name="feedback">The feedback of the echo, which is the level of its first repeat and whose powers are the levels of the next.</param>
    /// <returns>None when the repeats never fall under the floor, otherwise the count of repeats that are not under it, with the first under it, so that the echo rings on that many times its time.</returns>
    let private repeatsAbove feedback =
        match abs feedback with
        | 0.0 -> Some 0.0
        | level when level >= 1.0 -> None
        | level -> Some(ceil (Math.Log floorShare / Math.Log level))

    /// <summary>
    /// The seconds a pair of poles of a corner and a quality takes to ring down to the floor.
    /// </summary>
    /// <param name="corner">The corner in hertz.</param>
    /// <param name="quality">The quality.</param>
    /// <returns>The natural logarithm of the floor's inverse, times the quality, over pi times the corner, or none for a corner or a quality that is not positive, which no sound compiled from has.</returns>
    let private ringOf corner quality =
        match corner > 0.0 && quality > 0.0 with
        | true -> Some(Math.Log(1.0 / floorShare) * quality / (Math.PI * corner))
        | false -> None

    /// <summary>
    /// What a stage does to the end of a sound whose end so far is known or not.
    /// </summary>
    /// <param name="ending">The seconds at which the sound has ended so far, or none when it holds.</param>
    /// <param name="stage">The stage.</param>
    /// <returns>The seconds at which the sound has ended after the stage, or none when it holds.</returns>
    let private endedBy ending stage =
        match stage with
        | Stage.Enveloped { Sustain = 0.0; Attack = attack; Decay = decay } ->
            let closes = (attack + decay) / 1.0<s>
            Some(ending |> Option.fold min closes)
        | Stage.Echoed { Time = Interval.Seconds time; Feedback = feedback } ->
            ending |> Option.bind (fun seconds -> repeatsAbove feedback |> Option.map (fun repeats -> seconds + repeats * time / 1.0<s>))
        | Stage.Echoed { Time = Interval.Beats _ } -> None
        | Stage.Hall { Decay = decay } ->
            ending |> Option.map (fun seconds -> seconds + decay / 1.0<s> * 80.0 / 60.0 + hallLead)
        | Stage.LowPassed(Source.Held corner, Q quality) ->
            ending |> Option.bind (fun seconds -> ringOf (corner / 1.0<Hz>) quality |> Option.map ((+) seconds))
        | Stage.LowPassed(Source.Driven _, _) -> None
        | Stage.Shelved(corner, _) ->
            ending |> Option.bind (fun seconds -> ringOf (corner / 1.0<Hz>) 0.7071 |> Option.map ((+) seconds))
        | Stage.Enveloped _
        | Stage.Detuned _
        | Stage.Levelled _ -> ending

    /// <summary>
    /// How long a sound lasts when it is started and never released.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The seconds after which the sound is silent to within minus eighty decibels of its own level, worked out from the sound as a value, or Holds for a sound that does not end by itself: one with no envelope that ends, one lifted from a patch, one whose echo is in beats or feeds back all it hears.</returns>
    /// <remarks>
    /// An envelope whose sustain is zero ends its signal at its attack and decay, the earliest such envelope ending it; an echo then rings on for the repeats of its time until its feedback to the power of the count is under a ten-thousandth, and a hall for its decay (the time to minus sixty decibels) taken to minus eighty, with a lead of a tenth of a second for its delay lines. The floor is a ten-thousandth of the sound's own level, minus eighty decibels. The wet of an effect is not read, so the length is an upper bound; a low-pass filter and a shelf add the ring of their poles, a low-pass filter whose cut-off is steered by a port holds, and a level and a detune add nothing. No listening is done.
    /// </remarks>
    /// <example>
    /// <code>
    /// let length = Synth.sawNote A4 |> Synth.envelope Envelope.pluck |> Sound.length
    /// </code>
    /// </example>
    let length sound =
        let within known =
            match sound.Stages |> List.fold (fun ending stage -> endedBy ending stage) known with
            | Some seconds -> SoundLength.Lasts(seconds * 1.0<s>)
            | None -> SoundLength.Holds

        match sound.Origin with
        | Origin.Lifted _ -> SoundLength.Holds
        | Origin.Lasting(_, seconds) -> within (Some(seconds / 1.0<s>))
        | Origin.Oscillator _ -> within None

    /// <summary>
    /// The factor a pitch is multiplied by to rise by a number of cents.
    /// </summary>
    /// <param name="cents">The cents, a hundredth of a semitone.</param>
    /// <returns>Two to the power of the cents over twelve hundred, from the engine's power-of-two kernel, so the same bits on every platform.</returns>
    let private ratio cents =
        float (PowerOfTwo.number (float32 (cents / 1.0<cent> / 1200.0)))

    /// <summary>
    /// Tells an offset of nothing from one that moves a pitch.
    /// </summary>
    /// <param name="cents">The offset.</param>
    /// <returns>Unshifted for nothing, and Shifted with the factor otherwise.</returns>
    let private (|Unshifted|Shifted|) cents =
        if cents = 0.0<cent> then Unshifted else Shifted(ratio cents)

    /// <summary>
    /// Matches a quality that a filter cannot have.
    /// </summary>
    /// <param name="quality">The quality.</param>
    /// <returns>The quality when it is not positive or not finite.</returns>
    [<return: Struct>]
    let private (|Unusable|_|) quality =
        if quality > 0.0 && Double.IsFinite quality then ValueNone else ValueSome quality

    /// <summary>
    /// The older oscillator of a waveform at a fixed frequency.
    /// </summary>
    /// <param name="waveform">The shape.</param>
    /// <param name="frequency">The frequency.</param>
    /// <returns>The patch.</returns>
    let private held waveform frequency =
        match waveform with
        | Waveform.Sine -> Fonia.Synth.Synth.sine frequency
        | Waveform.Saw -> Fonia.Synth.Synth.saw frequency
        | Waveform.Triangle -> Fonia.Synth.Synth.triangle frequency
        | Waveform.AdditiveSaw -> Fonia.Synth.Synth.additiveSaw frequency
        | Waveform.AdditiveTriangle -> Fonia.Synth.Synth.additiveTriangle frequency
        | Waveform.AdditivePulse duty -> Fonia.Synth.Synth.additivePulse duty frequency

    /// <summary>
    /// The older oscillator of a waveform whose frequency is a signal.
    /// </summary>
    /// <param name="waveform">The shape.</param>
    /// <param name="pitch">The patch whose output is the frequency of each sample.</param>
    /// <returns>The patch.</returns>
    let private driven waveform pitch =
        match waveform with
        | Waveform.Sine -> Fonia.Synth.Synth.sineAt pitch
        | Waveform.Saw -> Fonia.Synth.Synth.sawAt pitch
        | Waveform.Triangle -> Fonia.Synth.Synth.triangleAt pitch
        | Waveform.AdditiveSaw -> Fonia.Synth.Synth.additiveSawAt pitch
        | Waveform.AdditiveTriangle -> Fonia.Synth.Synth.additiveTriangleAt pitch
        | Waveform.AdditivePulse duty -> Fonia.Synth.Synth.additivePulseAt duty pitch

    /// <summary>
    /// One oscillator of a source raised by a number of cents.
    /// </summary>
    /// <param name="waveform">The shape.</param>
    /// <param name="source">Where its frequency comes from.</param>
    /// <param name="cents">The cents; none is the oscillator as it stands.</param>
    /// <returns>The patch; a fixed frequency is multiplied by the factor, and a port's signal goes through a gain of the factor.</returns>
    let private voice waveform source cents =
        match source, cents with
        | Source.Held frequency, Unshifted -> held waveform frequency
        | Source.Held frequency, Shifted factor -> held waveform (frequency * factor)
        | Source.Driven port, Unshifted -> driven waveform (Port.patch port)
        | Source.Driven port, Shifted factor -> driven waveform (Fonia.Synth.Synth.gain factor (Port.patch port))

    /// <summary>
    /// The oscillators of a source at each offset in cents, added one after the other.
    /// </summary>
    /// <param name="waveform">The shape.</param>
    /// <param name="source">Where the frequency comes from.</param>
    /// <param name="offsets">The offsets, at least one.</param>
    /// <returns>The patch: the first oscillator, each next one added with `Synth.mix`; the sum is not scaled.</returns>
    let private mixed waveform source offsets =
        offsets
        |> List.map (voice waveform source)
        |> List.reduce (fun sum next -> sum |> Fonia.Synth.Synth.mix next)

    /// <summary>
    /// A low-pass filter after a patch, the swept one for a port and the fixed one for a quantity.
    /// </summary>
    /// <param name="source">Where the cut-off comes from.</param>
    /// <param name="quality">The quality.</param>
    /// <param name="patch">The patch filtered.</param>
    /// <returns>The patch.</returns>
    let private lowPass source quality patch =
        match source with
        | Source.Driven port -> Fonia.Effects.StateVariable.sweptLowPass (Port.patch port) quality patch
        | Source.Held frequency -> Fonia.Effects.Filter.lowPass frequency quality patch

    /// <summary>
    /// What a compile has made of a sound so far: an oscillator not yet turned into a patch, or a patch.
    /// </summary>
    type private Building =
        | Oscillating of Waveform * Source<Hz>
        | Built of Fonia.Patch.Patch

    /// <summary>
    /// The state of a compile: what has been built and the faults found, the latest first.
    /// </summary>
    type private Compiled =
        {
            /// What has been built.
            Building: Building
            /// The faults found, the latest first.
            Faults: SoundFault list
        }

    /// <summary>
    /// The patch of what has been built.
    /// </summary>
    /// <param name="building">What has been built.</param>
    /// <returns>The patch; an oscillator not yet turned into one becomes the oscillator as it stands.</returns>
    let private patchOf building =
        match building with
        | Oscillating(waveform, source) -> voice waveform source 0.0<cent>
        | Built patch -> patch

    /// <summary>
    /// Adds a fault to a compile and leaves what was built as it was.
    /// </summary>
    /// <param name="fault">The fault.</param>
    /// <param name="compiled">The compile so far.</param>
    /// <returns>The compile with the fault added.</returns>
    let private refused fault compiled =
        { compiled with Faults = fault :: compiled.Faults }

    /// <summary>
    /// The seconds of a length of time.
    /// </summary>
    /// <param name="tempo">The beats a minute, if one was given.</param>
    /// <param name="interval">The length of time.</param>
    /// <returns>The seconds as a plain number, or the fault: a length in beats with no tempo, or with a tempo that is not positive and finite.</returns>
    let private secondsOf tempo interval =
        match interval, tempo with
        | Interval.Seconds length, _ -> Ok(length / 1.0<s>)
        | Interval.Beats _, None -> Error SoundFault.TempoMissing
        | Interval.Beats _, Some(Unusable number) -> Error(SoundFault.TempoNotPositive number)
        | Interval.Beats beats, Some number -> Ok(beatsToSeconds beats (number * 1.0<bpm>) / 1.0<s>)

    /// <summary>
    /// The wet of an effect, checked.
    /// </summary>
    /// <param name="wet">The share of the effect in the output.</param>
    /// <returns>The wet, or the fault when it is not within nothing and one.</returns>
    let private checkedWet wet =
        if wet >= 0.0 && wet <= 1.0 then Ok wet else Error(SoundFault.WetOutsideZeroToOne wet)

    /// <summary>
    /// The faults among results, in order.
    /// </summary>
    /// <param name="results">The results.</param>
    /// <returns>The error of each one that failed.</returns>
    let private faultsOf results =
        results
        |> List.collect (fun result ->
            match result with
            | Ok _ -> []
            | Error fault -> [ fault ])

    /// <summary>
    /// Blends a dry sound with an effect of it: the dry sound times one less the wet, plus the effect times the wet.
    /// </summary>
    /// <param name="wet">The wet, from nothing to one.</param>
    /// <param name="effect">The effect, a function that appends it after a patch.</param>
    /// <param name="patch">The dry sound.</param>
    /// <returns>The patch; with a wet of one it is the effect after the dry sound and nothing else, so the bits are the older function's.</returns>
    let private blended wet effect patch =
        match wet with
        | 1.0 -> effect patch
        | _ ->
            let dry = Fonia.Synth.Synth.gain (1.0 - wet) Fonia.Patch.Patch.wire
            let wetted = effect Fonia.Patch.Patch.wire |> Fonia.Synth.Synth.gain wet

            Fonia.Patch.Operators.sequence
                patch
                (Fonia.Patch.Operators.merge
                    (Fonia.Patch.Operators.split Fonia.Patch.Patch.wire (Fonia.Patch.Operators.alongside dry wetted))
                    Fonia.Patch.Patch.wire)

    /// <summary>
    /// Builds a patch after what has been built, or refuses.
    /// </summary>
    /// <param name="made">The patch to add, or the faults that stop it.</param>
    /// <param name="compiled">The compile so far.</param>
    /// <returns>The compile with the patch built, or with the faults added and what was built left as it was.</returns>
    let private extended made compiled =
        match made with
        | Ok patch -> { compiled with Building = Built patch }
        | Error faults -> { compiled with Faults = List.rev faults @ compiled.Faults }

    /// <summary>
    /// Applies an echo to a compile.
    /// </summary>
    /// <param name="tempo">The beats a minute, if one was given.</param>
    /// <param name="settings">The echo.</param>
    /// <param name="compiled">The compile so far.</param>
    /// <returns>The compile after the echo, or with every fault of the echo added.</returns>
    let private echoed tempo settings compiled =
        match secondsOf tempo settings.Time, checkedWet settings.Wet with
        | Ok seconds, Ok wet ->
            extended (Ok(blended wet (Fonia.Effects.Echo.echo seconds settings.Feedback) (patchOf compiled.Building))) compiled
        | time, wet -> extended (Error(faultsOf [ time; wet ])) compiled

    /// <summary>
    /// Applies a hall to a compile.
    /// </summary>
    /// <param name="settings">The hall.</param>
    /// <param name="compiled">The compile so far.</param>
    /// <returns>The compile after the hall, or with its fault added.</returns>
    let private hallowed settings compiled =
        match checkedWet settings.Wet with
        | Ok wet ->
            let effect =
                Fonia.Effects.Reverberation.schroeder (Fonia.Effects.Reverberation.settingsOfDecay (settings.Decay / 1.0<s>))

            extended (Ok(blended wet effect (patchOf compiled.Building))) compiled
        | Error fault -> extended (Error [ fault ]) compiled

    /// <summary>
    /// Applies a stage to a compile.
    /// </summary>
    /// <param name="tempo">The beats a minute, if one was given.</param>
    /// <param name="compiled">The compile so far.</param>
    /// <param name="stage">The stage.</param>
    /// <returns>The compile after the stage; a stage with a fault leaves what was built as it was and adds the fault.</returns>
    let private apply tempo compiled stage =
        match compiled.Building, stage with
        | Oscillating _, Stage.Detuned [] -> refused SoundFault.DetuneEmpty compiled
        | Oscillating(waveform, source), Stage.Detuned offsets ->
            { compiled with Building = Built(mixed waveform source offsets) }
        | Built _, Stage.Detuned _ -> refused SoundFault.DetuneAfterAnotherStage compiled
        | _, Stage.LowPassed(_, Q(Unusable quality)) -> refused (SoundFault.QualityNotPositive quality) compiled
        | building, Stage.LowPassed(source, Q quality) ->
            { compiled with Building = Built(lowPass source quality (patchOf building)) }
        | building, Stage.Levelled factor ->
            { compiled with Building = Built(Fonia.Synth.Synth.gain factor (patchOf building)) }
        | building, Stage.Shelved(corner, gain) ->
            { compiled with Building = Built(Fonia.Effects.Filter.highShelf corner (gain / 1.0<dB>) (patchOf building)) }
        | building, Stage.Enveloped envelope ->
            { compiled with Building = Built(Fonia.Synth.Synth.envelope (Envelope.segments envelope) (patchOf building)) }
        | _, Stage.Echoed settings -> echoed tempo settings compiled
        | _, Stage.Hall settings -> hallowed settings compiled

    /// <summary>
    /// Compiles a sound to a patch, given a tempo or none.
    /// </summary>
    /// <param name="tempo">The beats a minute, if one was given.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The patch, or every fault found, in the order of the stages, each once.</returns>
    let private compiledWith tempo sound =
        let start =
            match sound.Origin with
            | Origin.Oscillator(waveform, source) -> Oscillating(waveform, source)
            | Origin.Lifted patch
            | Origin.Lasting(patch, _) -> Built patch

        let finished =
            sound.Stages
            |> List.fold (apply tempo) { Building = start; Faults = [] }

        match List.rev finished.Faults |> List.distinct with
        | [] -> Ok(patchOf finished.Building)
        | faults -> Error faults

    /// <summary>
    /// Compiles a sound to a patch with the older functions, where no length is in beats.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <returns>The patch, or every fault found, in the order of the stages: a length in beats with no tempo is one of them.</returns>
    /// <example>
    /// <code>
    /// let patch = Synth.sawAt 440.0&lt;Hz&gt; |> Sound.toPatch
    /// </code>
    /// </example>
    let toPatch sound = compiledWith None sound

    /// <summary>
    /// Compiles a sound to a patch with the older functions, at a tempo.
    /// </summary>
    /// <param name="tempo">The beats a minute, which must be positive and finite when a length is in beats.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The patch, or every fault found, in the order of the stages.</returns>
    /// <example>
    /// <code>
    /// let patch = Synth.saw Port.pitch |> Delay.echo Delay.dotted |> Sound.toPatchAt 124.0&lt;bpm&gt;
    /// </code>
    /// </example>
    let toPatchAt tempo sound = compiledWith (Some(tempo / 1.0<bpm>)) sound
