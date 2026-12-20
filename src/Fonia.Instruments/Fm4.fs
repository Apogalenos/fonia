namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of four-operator phase modulation in a stack: a carrier at the note whose phase a first modulator moves, whose phase a second moves, whose phase a third moves.
/// </summary>
/// <remarks>
/// The tone is `sin(2 pi f t + s(t) IB sin(2 pi rB f t + s(t) IC sin(2 pi rC f t + s(t) ID sin(2 pi rD f t))))` for the note's frequency f, the ratios
/// rB, rC and rD, the indices IB, IC and ID in radians, and the swell `s(t)`, which rises straight from `Swell` to one over `Sweep` seconds and stays at one,
/// so that a brass tone starts dull and brightens. Under it the loudness rises straight to one over `Attack`, falls straight to `Sustain` over `Decay` and holds it
/// until the note is released; a `Sustain` of nothing makes a note that dies by itself. `Level` is the last factor. No operator feeds back into itself.
/// </remarks>
type Fm4 =
    {
        /// The frequency of the first modulator over the note's; the one that moves the carrier.
        RatioB: float
        /// The frequency of the second modulator over the note's.
        RatioC: float
        /// The frequency of the third modulator over the note's.
        RatioD: float
        /// The modulation index in radians that the first modulator puts on the carrier.
        IndexB: float
        /// The modulation index in radians that the second modulator puts on the first.
        IndexC: float
        /// The modulation index in radians that the third modulator puts on the second.
        IndexD: float
        /// The share of every index at the strike, from nothing to one.
        Swell: float
        /// The seconds the indices take to rise from the swell to their full value.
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

module Fm4 =

    /// <summary>
    /// The swell of the indices: a straight rise from the swell to one over the sweep, holding one after.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The segments of the swell envelope.</returns>
    let private swell controls =
        let sweep = controls.Sweep / 1.0<s>

        [ Fonia.Synth.Synth.straight 0.0 sweep controls.Swell 1.0
          Fonia.Synth.Synth.straight sweep (sweep + 60.0) 1.0 1.0 ]

    /// <summary>
    /// Converts a modulation index in radians to turns.
    /// </summary>
    /// <param name="index">The index in radians.</param>
    /// <returns>The index in turns.</returns>
    let private turns index = index / (2.0 * System.Math.PI)

    /// <summary>
    /// The patch of four-operator phase modulation in a stack: each operator moves the phase of the one below it, the last moving the carrier.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: four nested sines, each modulator scaled by the swell and its index in turns, moving a carrier at the note.</returns>
    let private patch tone controls =
        let operatorAt ratio index below =
            below
            |> Fonia.Synth.Synth.modulateOperator (Fonia.Synth.Synth.hertz (ratio * tone)) 1.0
            |> Fonia.Synth.Synth.envelope (swell controls)
            |> Fonia.Synth.Synth.gain (turns index)

        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (controls.RatioD * tone))
        |> Fonia.Synth.Synth.envelope (swell controls)
        |> Fonia.Synth.Synth.gain (turns controls.IndexD)
        |> operatorAt controls.RatioC controls.IndexC
        |> operatorAt controls.RatioB controls.IndexB
        |> Fonia.Synth.Synth.modulateOperator (Fonia.Synth.Synth.hertz tone) 1.0

    /// <summary>
    /// The sound of a four-operator instrument struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Lead.brassy |> Fm4.at C3
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note / 1.0<Hz>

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
    /// Whether every ratio of the modulators is a whole number, so that every partial is a whole multiple of the note.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>Fundamental when all three ratios are whole and Carrier otherwise.</returns>
    let tuned controls =
        match [ controls.RatioB; controls.RatioC; controls.RatioD ] |> List.forall (fun ratio -> ratio = floor ratio) with
        | true -> Tuned.Fundamental
        | false -> Tuned.Carrier

    /// <summary>
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port.</returns>
    let sound controls =
        let operatorAt ratio index below =
            below
            |> Fonia.Synth.Synth.modulateOperatorAt (Pitch.times ratio) 1.0
            |> Fonia.Synth.Synth.envelope (swell controls)
            |> Fonia.Synth.Synth.gain (turns index)

        Pitch.times controls.RatioD
        |> Pitch.sine
        |> Fonia.Synth.Synth.envelope (swell controls)
        |> Fonia.Synth.Synth.gain (turns controls.IndexD)
        |> operatorAt controls.RatioC controls.IndexC
        |> operatorAt controls.RatioB controls.IndexB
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
    /// The entry of a four-operator instrument for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name fm4, synthetic.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "fm4"
          Range = range
          Ending =
            match controls.Sustain with
            | 0.0 -> Ending.Dies(controls.Attack + controls.Decay)
            | _ -> Ending.Held controls.Release
          Settles = controls.Sweep
          Tuned = tuned controls
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
