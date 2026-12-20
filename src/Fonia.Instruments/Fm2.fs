namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of two-operator phase modulation: a carrier at the note whose phase a modulator at a ratio of the note moves.
/// </summary>
/// <remarks>
/// The tone is `sin(2 pi f t + index(t) * sin(2 pi r f t))` for the note's frequency f and the ratio r, with the index in
/// radians falling straight from `Index` to `Settled` over `Sweep` seconds and staying there. Under it the loudness rises
/// straight to one over `Attack`, falls straight to `Sustain` over `Decay` and holds it until the note is released; a
/// `Sustain` of nothing makes a note that dies by itself. `Level` is the last factor. No operator feeds back into itself.
/// </remarks>
type Fm2 =
    {
        /// The frequency of the modulator over the frequency of the note; a whole number gives a tone whose partials are whole multiples of the note.
        Ratio: float
        /// The modulation index in radians at the strike.
        Index: float
        /// The modulation index in radians after the sweep.
        Settled: float
        /// The seconds the index takes to fall from `Index` to `Settled`.
        Sweep: float<s>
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

module Fm2 =

    /// <summary>
    /// The patch of the modulating sine: a sine at the ratio times the note whose amplitude is the modulation index in turns.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a sine at the ratio times the note under a straight line in turns from the index to the settled index over the sweep, holding the settled index after.</returns>
    let private modulator tone controls =
        let sweep = controls.Sweep / 1.0<s>
        let start = controls.Index / (2.0 * System.Math.PI)
        let settled = controls.Settled / (2.0 * System.Math.PI)
        let frequency = tone / 1.0<Hz>

        let segments =
            [ Fonia.Synth.Synth.straight 0.0 sweep start settled
              Fonia.Synth.Synth.straight sweep (sweep + 60.0) settled settled ]

        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (controls.Ratio * frequency))
        |> Fonia.Synth.Synth.envelope segments

    /// <summary>
    /// The patch of two-operator phase modulation: the modulating sine moves the phase of a carrier sine at the note.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a carrier sine at the note whose phase the modulator moves by one turn per unit of the modulator's value.</returns>
    let private patch tone controls =
        modulator tone controls
        |> Fonia.Synth.Synth.modulateOperator (Fonia.Synth.Synth.hertz (tone / 1.0<Hz>)) 1.0

    /// <summary>
    /// The sound of a two-operator phase-modulation instrument struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Key.fm |> Fm2.at C3
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note

        patch tone controls
        |> Sound.ofPatch
        |> Synth.envelope
            { Envelope.pluck with
                Attack = controls.Attack
                Decay = controls.Decay
                Sustain = controls.Sustain
                Release = controls.Release }
        |> Synth.level controls.Level

    /// <summary>
    /// Whether the ratio of the modulator is a whole number, so that every partial is a whole multiple of the note.
    /// </summary>
    /// <param name="ratio">The ratio.</param>
    /// <returns>Fundamental for a whole ratio and Carrier for any other.</returns>
    let tuned ratio =
        match ratio = floor ratio with
        | true -> Tuned.Fundamental
        | false -> Tuned.Carrier

    /// <summary>
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port.</returns>
    let sound controls =
        let sweep = controls.Sweep / 1.0<s>
        let start = controls.Index / (2.0 * System.Math.PI)
        let settled = controls.Settled / (2.0 * System.Math.PI)

        let segments =
            [ Fonia.Synth.Synth.straight 0.0 sweep start settled
              Fonia.Synth.Synth.straight sweep (sweep + 60.0) settled settled ]

        let modulator =
            Pitch.times controls.Ratio
            |> Pitch.sine
            |> Fonia.Synth.Synth.envelope segments

        modulator
        |> Fonia.Synth.Synth.modulateOperatorAt (Pitch.signal ()) 1.0
        |> Sound.ofPatch
        |> Synth.envelope
            { Envelope.pluck with
                Attack = controls.Attack
                Decay = controls.Decay
                Sustain = controls.Sustain
                Release = controls.Release }
        |> Synth.level controls.Level

    /// <summary>
    /// The entry of a two-operator instrument for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name fm2, synthetic.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "fm2"
          Range = range
          Ending =
            match controls.Sustain with
            | 0.0 -> Ending.Dies(controls.Attack + controls.Decay)
            | _ -> Ending.Held controls.Release
          Settles = controls.Sweep
          Tuned = tuned controls.Ratio
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
