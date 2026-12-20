namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of a sine that falls to its note: a kick, a sub, a blip.
/// </summary>
/// <remarks>
/// The tone is one sine whose frequency starts `Fall` cents above the note and falls to the note, straight in hertz, over
/// `Drop` seconds, and stays on the note after; its loudness rises straight to one over `Attack` and falls straight to
/// nothing over `Decay`. `Snap` adds a short sine at five times the note's frequency that falls to nothing in
/// fifteen milliseconds, as loud as `Snap` times the tone. `Level` is the last factor. No noise is used.
/// </remarks>
type SineDrop =
    {
        /// The cents above the note at which the sine starts.
        Fall: float<cent>
        /// The seconds the sine takes to fall to the note.
        Drop: float<s>
        /// The seconds the loudness takes to rise to one.
        Attack: float<s>
        /// The seconds the loudness takes to fall to nothing.
        Decay: float<s>
        /// The loudness of the short high sine, as a share of the tone's, from nothing to one.
        Snap: float
        /// The factor on the library's normalised level.
        Level: float
    }

module SineDrop =

    /// <summary>
    /// The factor a frequency is multiplied by to rise by a number of cents.
    /// </summary>
    /// <param name="cents">The cents.</param>
    /// <returns>Two to the power of the cents over twelve hundred, from the engine's power-of-two kernel.</returns>
    let private ratio cents =
        float (Fonia.Kernels.PowerOfTwo.number (float32 (cents / 1.0<cent> / 1200.0)))

    /// <summary>
    /// The patch of the falling sine.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a sine that starts above the note and falls straight in hertz to it over the drop, then holds the note.</returns>
    let private falling tone controls =
        let drop = controls.Drop / 1.0<s>
        let note = tone / 1.0<Hz>
        let start = note * ratio controls.Fall

        let segments =
            [ Fonia.Synth.Synth.straight 0.0 drop start note
              Fonia.Synth.Synth.straight drop (drop + 60.0) note note ]

        Fonia.Synth.Synth.envelope segments (Fonia.Synth.Synth.constant 1.0)
        |> Fonia.Synth.Synth.sineAt

    /// <summary>
    /// The patch of the short high sine mixed in at the start.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a sine at five times the note under a straight line that falls to nothing in fifteen milliseconds, with a gain of the snap.</returns>
    let private snap tone controls =
        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (5.0 * (tone / 1.0<Hz>)))
        |> Fonia.Synth.Synth.envelope [ Fonia.Synth.Synth.straight 0.0 0.015 1.0 0.0 ]
        |> Fonia.Synth.Synth.gain controls.Snap

    /// <summary>
    /// The sound of a sine-drop instrument struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which dies by itself after the attack and the decay.</returns>
    /// <example>
    /// <code>
    /// let sound = Bass.sampler |> SineDrop.at A1
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note

        falling tone controls
        |> Fonia.Synth.Synth.mix (snap tone controls)
        |> Sound.ofPatch
        |> Synth.envelope { Envelope.pluck with Attack = controls.Attack; Decay = controls.Decay }
        |> Synth.level controls.Level

    /// <summary>
    /// The sound of a sine-drop instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which dies by itself after the attack and the decay and has the pitch port. The fall in cents and the five-fold sine keep their ratio to the written note.</returns>
    /// <example>
    /// <code>
    /// let sound = Bass.sampler |> SineDrop.sound
    /// </code>
    /// </example>
    let sound controls =
        let drop = controls.Drop / 1.0<s>

        let falling =
            Pitch.gliding
                [ Fonia.Synth.Synth.straight 0.0 drop (ratio controls.Fall) 1.0
                  Fonia.Synth.Synth.straight drop (drop + 60.0) 1.0 1.0 ]
            |> Pitch.sine

        let snap =
            Pitch.times 5.0
            |> Pitch.sine
            |> Fonia.Synth.Synth.envelope [ Fonia.Synth.Synth.straight 0.0 0.015 1.0 0.0 ]
            |> Fonia.Synth.Synth.gain controls.Snap

        falling
        |> Fonia.Synth.Synth.mix snap
        |> Sound.ofPatch
        |> Synth.envelope { Envelope.pluck with Attack = controls.Attack; Decay = controls.Decay }
        |> Synth.level controls.Level

    /// <summary>
    /// The entry of a sine-drop instrument for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name sineDrop, synthetic, dying after its attack and decay.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "sineDrop"
          Range = range
          Ending = Ending.Dies(controls.Attack + controls.Decay)
          Settles = controls.Drop
          Tuned = Tuned.Fundamental
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
