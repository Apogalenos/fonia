namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of a drawbar organ made of additive sines: nine levels, each from nothing to eight, one for each of nine harmonics of the note, and a decaying third harmonic.
/// </summary>
/// <remarks>
/// The tone is the sum, over the nine bars, of `level / 8 * sin(2 pi h f t)` for the note's frequency f, with the harmonics h of 1/2, 3/2, 1, 2, 3, 4, 5, 6 and 8 in the order of the fields. The percussion adds
/// `Percussion * sin(2 pi 3 f t)` falling straight to nothing over `PercussionDecay` seconds. The sum is under an envelope that rises straight to one over `Attack` and holds it until the note is
/// released; `Level` is the last factor. Every partial is exact, so the tone has no energy anywhere else.
/// </remarks>
type Drawbar =
    {
        /// The level, from nothing to eight, of the half of the note's frequency.
        Sub: int
        /// The level of three halves of the note's frequency.
        Quint: int
        /// The level of the note's own frequency.
        Unison: int
        /// The level of twice the note's frequency.
        Octave: int
        /// The level of three times the note's frequency.
        Twelfth: int
        /// The level of four times the note's frequency.
        Fifteenth: int
        /// The level of five times the note's frequency.
        Seventeenth: int
        /// The level of six times the note's frequency.
        Nineteenth: int
        /// The level of eight times the note's frequency.
        TwentySecond: int
        /// The loudness of the decaying third harmonic, from nothing to one.
        Percussion: float
        /// The seconds the decaying third harmonic takes to fall to nothing.
        PercussionDecay: float<s>
        /// The seconds the sound takes to rise to its level.
        Attack: float<s>
        /// The seconds the sound takes to fade after the note is released.
        Release: float<s>
        /// The factor on the library's normalised level.
        Level: float
    }

module Drawbar =

    /// <summary>
    /// The bank of additive partials for the bars whose level is not nothing.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The bank of the set bars, or a constant nothing when every bar is nothing.</returns>
    let private additive tone controls =
        let frequency = tone / 1.0<Hz>

        let bars =
            [ 0.5, controls.Sub
              1.5, controls.Quint
              1.0, controls.Unison
              2.0, controls.Octave
              3.0, controls.Twelfth
              4.0, controls.Fifteenth
              5.0, controls.Seventeenth
              6.0, controls.Nineteenth
              8.0, controls.TwentySecond ]

        let partials =
            bars
            |> List.choose (fun (harmonic, level) ->
                match level with
                | 0 -> None
                | _ ->
                    Some(
                        Fonia.Synth.Synth.partial
                            (Fonia.Synth.Synth.hertz (harmonic * frequency))
                            (Fonia.Patch.Loudness.Constant(Fonia.Patch.Real32.ofNumber (float32 (float level / 8.0))))
                            0u
                    ))

        match partials with
        | [] -> Fonia.Synth.Synth.constant 0.0
        | _ -> Fonia.Synth.Synth.bank partials

    /// <summary>
    /// The patch of the decaying third harmonic.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a sine at three times the note under a straight fall from one to nothing over the decay, with a gain of the percussion.</returns>
    let private percussion tone controls =
        let frequency = tone / 1.0<Hz>
        let decay = controls.PercussionDecay / 1.0<s>

        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (3.0 * frequency))
        |> Fonia.Synth.Synth.envelope [ Fonia.Synth.Synth.straight 0.0 decay 1.0 0.0 ]
        |> Fonia.Synth.Synth.gain controls.Percussion

    /// <summary>
    /// The sound of a drawbar organ struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which is held until it is released.</returns>
    /// <example>
    /// <code>
    /// let sound = Organ.drawbar |> Drawbar.at C3
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note

        let patch =
            match controls.Percussion with
            | 0.0 -> additive tone controls
            | _ -> additive tone controls |> Fonia.Synth.Synth.mix (percussion tone controls)

        patch
        |> Sound.ofPatch
        |> Synth.envelope
            { Envelope.pluck with
                Attack = controls.Attack
                Decay = 0.01<s>
                Sustain = 1.0
                Release = controls.Release }
        |> Synth.level controls.Level

    /// <summary>
    /// The sum of the sines for the bars whose level is not nothing, each at a multiple of the pitch port's frequency.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch of the set bars, or a constant nothing when every bar is nothing.</returns>
    let private drivenAdditive controls =
        let bars =
            [ 0.5, controls.Sub
              1.5, controls.Quint
              1.0, controls.Unison
              2.0, controls.Octave
              3.0, controls.Twelfth
              4.0, controls.Fifteenth
              5.0, controls.Seventeenth
              6.0, controls.Nineteenth
              8.0, controls.TwentySecond ]

        let partials =
            bars
            |> List.choose (fun (harmonic, level) ->
                match level with
                | 0 -> None
                | _ ->
                    Some(
                        Pitch.sine (Pitch.times harmonic)
                        |> Fonia.Synth.Synth.gain (float level / 8.0)
                    ))

        partials
        |> List.fold (fun total next -> total |> Fonia.Synth.Synth.mix next) (Fonia.Synth.Synth.constant 0.0)

    /// <summary>
    /// The patch of the decaying third harmonic at three times the pitch port's frequency.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a sine at three times the note under a straight fall from one to nothing over the decay, with a gain of the percussion.</returns>
    let private drivenPercussion controls =
        let decay = controls.PercussionDecay / 1.0<s>

        Pitch.sine (Pitch.times 3.0)
        |> Fonia.Synth.Synth.envelope [ Fonia.Synth.Synth.straight 0.0 decay 1.0 0.0 ]
        |> Fonia.Synth.Synth.gain controls.Percussion

    /// <summary>
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port and plays the same harmonics at the written note.</returns>
    let sound controls =
        let patch =
            match controls.Percussion with
            | 0.0 -> drivenAdditive controls
            | _ -> drivenAdditive controls |> Fonia.Synth.Synth.mix (drivenPercussion controls)

        patch
        |> Sound.ofPatch
        |> Synth.envelope
            { Envelope.pluck with
                Attack = controls.Attack
                Decay = 0.01<s>
                Sustain = 1.0
                Release = controls.Release }
        |> Synth.level controls.Level

    /// <summary>
    /// The entry of a drawbar instrument for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name drawbarAdd, held, measured on its own frequency because its half is a partial.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "drawbarAdd"
          Range = range
          Ending = Ending.Held controls.Release
          Settles = 0.0<s>
          Tuned = Tuned.Carrier
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
