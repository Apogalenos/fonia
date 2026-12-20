namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of an additive pluck: harmonics of the note, each quieter than the one below and each dying sooner.
/// </summary>
/// <remarks>
/// The tone is the sum, over the harmonics k from one to `Partials` whose frequency k f is under twenty thousand hertz, of
/// `Rolloff^(k-1) * max(0, 1 - t / (Decay * Damping^(k-1))) * sin(2 pi k f t)` for the note's frequency f. The powers are made by repeated multiplication.
/// The sum is under an envelope that rises straight to one over `Attack` and holds it; `Level` is the last factor. The sound dies by itself when the first harmonic, the longest, has fallen to nothing.
/// </remarks>
type AdditivePluck =
    {
        /// The number of harmonics asked for, counting the note's own frequency as the first.
        Partials: int
        /// The amplitude of each harmonic as a share of the one below it, from nothing to one.
        Rolloff: float
        /// The length of the fall of each harmonic as a share of the one below it, from nothing to one.
        Damping: float
        /// The seconds the sound takes to rise to its level.
        Attack: float<s>
        /// The seconds the first harmonic takes to fall to nothing.
        Decay: float<s>
        /// The factor on the library's normalised level.
        Level: float
    }

module AdditivePluck =

    /// <summary>
    /// The amplitude and the fall of each harmonic, made by repeated multiplication from the first.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>For each harmonic from one to Partials, its amplitude as a share of the first and its fall in seconds.</returns>
    let private falls controls =
        List.scan (fun (amplitude, fall) _ -> amplitude * controls.Rolloff, fall * controls.Damping) (1.0, controls.Decay / 1.0<s>) [ 2 .. controls.Partials ]

    /// <summary>
    /// The harmonics of a tone that lie under twenty thousand hertz, each with its amplitude and its fall.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The harmonics as triples of the multiple of the tone, the amplitude and the fall in seconds.</returns>
    let private voices tone controls =
        falls controls
        |> List.mapi (fun place (amplitude, fall) -> float (place + 1), amplitude, fall)
        |> List.takeWhile (fun (harmonic, _, _) -> harmonic * tone < 20000.0)

    /// <summary>
    /// The patch of one harmonic: a sine at the multiple of the tone under a straight fall from one to nothing over its fall, with a gain of its amplitude.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="harmonic">The multiple of the tone.</param>
    /// <param name="amplitude">The amplitude of the harmonic as a share of the first.</param>
    /// <param name="fall">The seconds the harmonic takes to fall to nothing.</param>
    /// <returns>The patch of the harmonic.</returns>
    let private voice tone (harmonic, amplitude, fall) =
        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (harmonic * tone))
        |> Fonia.Synth.Synth.envelope [ Fonia.Synth.Synth.straight 0.0 fall 1.0 0.0 ]
        |> Fonia.Synth.Synth.gain amplitude

    /// <summary>
    /// The sound of an additive pluck struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which dies by itself.</returns>
    /// <example>
    /// <code>
    /// let sound = Pluck.glimmer |> AdditivePluck.at C4
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note / 1.0<Hz>

        voices tone controls
        |> List.map (voice tone)
        |> List.reduce (fun total next -> total |> Fonia.Synth.Synth.mix next)
        |> Sound.ofPatch
        |> Synth.envelope
            { Envelope.pluck with
                Attack = controls.Attack
                Decay = 0.01<s>
                Sustain = 1.0
                Release = 0.05<s> }
        |> Synth.level controls.Level

    /// <summary>
    /// The patch of one harmonic taken from the pitch port: a sine at the multiple of the written note under a straight fall from one to nothing over its fall, with a gain of its amplitude.
    /// </summary>
    /// <param name="harmonic">The multiple of the note.</param>
    /// <param name="amplitude">The amplitude of the harmonic as a share of the first.</param>
    /// <param name="fall">The seconds the harmonic takes to fall to nothing.</param>
    /// <returns>The patch of the harmonic.</returns>
    let private playedVoice (harmonic, amplitude, fall) =
        Pitch.times harmonic
        |> Pitch.sine
        |> Fonia.Synth.Synth.envelope [ Fonia.Synth.Synth.straight 0.0 fall 1.0 0.0 ]
        |> Fonia.Synth.Synth.gain amplitude

    /// <summary>
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port and the same harmonics and envelopes as `at`.</returns>
    let sound controls =
        falls controls
        |> List.mapi (fun place (amplitude, fall) -> float (place + 1), amplitude, fall)
        |> List.map playedVoice
        |> List.reduce (fun total next -> total |> Fonia.Synth.Synth.mix next)
        |> Sound.ofPatch
        |> Synth.envelope
            { Envelope.pluck with
                Attack = controls.Attack
                Decay = 0.01<s>
                Sustain = 1.0
                Release = 0.05<s> }
        |> Synth.level controls.Level

    /// <summary>
    /// The entry of an additive pluck for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name additivePluck, synthetic, dying after its attack and decay.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "additivePluck"
          Range = range
          Ending = Ending.Dies(controls.Attack + controls.Decay)
          Settles = 0.0<s>
          Tuned = Tuned.Fundamental
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
