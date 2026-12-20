namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of a sine whose pitch glides to its note: a zap, a laser, a chirp, a falling lead.
/// </summary>
/// <remarks>
/// The frequency of the tone starts `Fall` cents above the note (below it for a negative fall) and moves to the note over
/// `Drop` seconds, straight in pitch (a fixed number of octaves each second), and stays on the note after. The tone is
/// `sin(phi) + Overtone * sin(2 phi)` where phi is the phase that frequency makes, so the overtone is always one octave above the sine.
/// Under it the loudness rises straight to one over `Attack`, falls straight to `Sustain` over `Decay` and holds it until the note is released; a
/// `Sustain` of nothing makes a note that dies by itself. `Level` is the last factor. A variant must keep its highest frequency
/// (the note at the top of its range, raised by the fall, and doubled when there is an overtone) under twenty thousand hertz.
/// </remarks>
type PitchDrop =
    {
        /// The cents above the note at which the pitch starts; below it when negative.
        Fall: float<cent>
        /// The seconds the pitch takes to reach the note.
        Drop: float<s>
        /// The loudness of the sine an octave above, from nothing to one.
        Overtone: float
        /// The seconds the loudness takes to rise to one.
        Attack: float<s>
        /// The seconds the loudness takes to fall from one to the sustain.
        Decay: float<s>
        /// The level held while the note is held, from nothing to one; nothing makes a note that dies.
        Sustain: float
        /// The seconds the sound takes to fade after the note is released.
        Release: float<s>
        /// The factor on the library's normalised level.
        Level: float
    }

module PitchDrop =

    /// <summary>
    /// The factor a frequency is multiplied by to rise by a number of cents.
    /// </summary>
    /// <param name="cents">The cents.</param>
    /// <returns>Two to the power of the cents over twelve hundred, from the engine's power-of-two kernel.</returns>
    let private ratio cents =
        float (Fonia.Kernels.PowerOfTwo.number (float32 (cents / 1.0<cent> / 1200.0)))

    /// <summary>
    /// The patch of a gliding sine at a multiple of the note.
    /// </summary>
    /// <param name="scale">The multiple of the tone's frequency.</param>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a sine at the scaled frequency, starting above the note by the fall and moving straight in pitch to the note over the drop, then holding the note.</returns>
    let private gliding scale tone { PitchDrop.Fall = fall; Drop = dropTime } =
        let drop = dropTime / 1.0<s>
        let note = scale * tone

        let segments =
            [ Fonia.Synth.Synth.exponential 0.0 drop (note * ratio fall) (-(fall / 1.0<cent>) / 1200.0)
              Fonia.Synth.Synth.straight drop (drop + 60.0) note note ]

        Fonia.Synth.Synth.envelope segments (Fonia.Synth.Synth.constant 1.0)
        |> Fonia.Synth.Synth.sineAt

    /// <summary>
    /// The sound of a pitch-drop instrument struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Machine.zap |> PitchDrop.at C4
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note / 1.0<Hz>

        let patch =
            match controls.Overtone with
            | 0.0 -> gliding 1.0 tone controls
            | _ -> gliding 1.0 tone controls |> Fonia.Synth.Synth.mix (gliding 2.0 tone controls |> Fonia.Synth.Synth.gain controls.Overtone)

        patch
        |> Sound.ofPatch
        |> Synth.envelope
            { Envelope.pluck with
                Attack = controls.Attack
                Decay = controls.Decay
                Sustain = controls.Sustain
                Release = controls.Release }
        |> Synth.level controls.Level

    /// <summary>
    /// The highest frequency the tone reaches at a note: the note raised by the fall when the fall is up, doubled when there is an overtone.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The hertz.</returns>
    let highest note controls =
        let tone = Note.frequency Tuning.standard note / 1.0<Hz>
        let raised = tone * float (Fonia.Kernels.PowerOfTwo.number (float32 (max 0.0 (controls.Fall / 1.0<cent>) / 1200.0)))

        match controls.Overtone with
        | 0.0 -> raised
        | _ -> 2.0 * raised

    /// <summary>
    /// The patch of a gliding sine at a multiple of the written note, taken from the pitch port.
    /// </summary>
    /// <param name="scale">The multiple of the note's frequency.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a sine at the scaled frequency, starting above the written note by the fall and moving straight in pitch to the written note over the drop, then holding the written note.</returns>
    let private drivenGliding scale { PitchDrop.Fall = fall; Drop = dropTime } =
        let drop = dropTime / 1.0<s>

        let segments =
            [ Fonia.Synth.Synth.exponential 0.0 drop (ratio fall) (-(fall / 1.0<cent>) / 1200.0)
              Fonia.Synth.Synth.straight drop (drop + 60.0) 1.0 1.0 ]

        Pitch.gliding segments
        |> Fonia.Synth.Synth.gain scale
        |> Pitch.sine

    /// <summary>
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port and plays the same glide and overtone at the written note.</returns>
    let sound controls =
        let patch =
            match controls.Overtone with
            | 0.0 -> drivenGliding 1.0 controls
            | _ -> drivenGliding 1.0 controls |> Fonia.Synth.Synth.mix (drivenGliding 2.0 controls |> Fonia.Synth.Synth.gain controls.Overtone)

        patch
        |> Sound.ofPatch
        |> Synth.envelope
            { Envelope.pluck with
                Attack = controls.Attack
                Decay = controls.Decay
                Sustain = controls.Sustain
                Release = controls.Release }
        |> Synth.level controls.Level

    /// <summary>
    /// The entry of a pitch-drop instrument for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name pitchDrop, synthetic, settled on its note after the drop.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "pitchDrop"
          Range = range
          Ending =
            match controls.Sustain with
            | 0.0 -> Ending.Dies(controls.Attack + controls.Decay)
            | _ -> Ending.Held controls.Release
          Settles = controls.Drop
          Tuned = Tuned.Fundamental
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
