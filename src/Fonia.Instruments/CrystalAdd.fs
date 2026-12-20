namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of a sine with bell partials: a pure tone at the note, a light vibrato, and three inharmonic partials that ring and fade.
/// </summary>
/// <remarks>
/// The tone is `sin(2 pi f t + I sin(2 pi v t))` for the note's frequency f and the vibrato rate v, with the index
/// `I = f * (2^(Vibrato / 1200) - 1) / v` in radians, so that the frequency swings `Vibrato` cents each way at every note, plus
/// `Bell * max(0, 1 - t / BellDecay) * (sin(2 pi 2.76 f t) + 0.6 sin(2 pi 5.40 f t) + 0.36 sin(2 pi 8.93 f t))`. A `Vibrato` of nothing leaves the plain sine.
/// The sum is under an envelope that rises straight to one over `Attack` and holds it until the note is released; `Level` is the last factor.
/// </remarks>
type CrystalAdd =
    {
        /// The loudness of the bell partials as a share of the sine's, from nothing to one.
        Bell: float
        /// The seconds the bell partials take to fall to nothing.
        BellDecay: float<s>
        /// The cents the frequency swings each way in the vibrato.
        Vibrato: float<cent>
        /// The vibrato's cycles in a second.
        VibratoRate: float<Hz>
        /// The seconds the sound takes to rise to its level.
        Attack: float<s>
        /// The seconds the sound takes to fade after the note is released.
        Release: float<s>
        /// The factor on the library's normalised level.
        Level: float
    }

module CrystalAdd =

    /// <summary>
    /// The patch of the carrier sine with its vibrato.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a plain sine at the note when the vibrato is nothing, and otherwise a sine at the note whose phase a sine at the vibrato rate moves by the index that swings the note by the vibrato cents.</returns>
    let private carrier tone controls =
        let frequency = tone / 1.0<Hz>

        match controls.Vibrato with
        | 0.0<cent> -> Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz frequency)
        | cents ->
            let rate = controls.VibratoRate / 1.0<Hz>
            let index = frequency * (float (Fonia.Kernels.PowerOfTwo.number (float32 (cents / 1.0<cent> / 1200.0))) - 1.0) / rate
            Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz rate)
            |> Fonia.Synth.Synth.gain (index / (2.0 * System.Math.PI))
            |> Fonia.Synth.Synth.modulateOperator (Fonia.Synth.Synth.hertz frequency) 1.0

    /// <summary>
    /// The patch of the bell partials: three inharmonic sines that fade straight to nothing over the bell decay.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: the sum of the three partials under a straight fall from one to nothing over the bell decay, with a gain of the bell's loudness.</returns>
    let private bell tone controls =
        let frequency = tone / 1.0<Hz>
        let decay = controls.BellDecay / 1.0<s>

        let partials =
            [ 2.76, 1.0; 5.40, 0.6; 8.93, 0.36 ]
            |> List.map (fun (ratio, share) ->
                Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (ratio * frequency))
                |> Fonia.Synth.Synth.gain share)
            |> List.reduce (fun summed partial -> summed |> Fonia.Synth.Synth.mix partial)

        partials
        |> Fonia.Synth.Synth.envelope [ Fonia.Synth.Synth.straight 0.0 decay 1.0 0.0 ]
        |> Fonia.Synth.Synth.gain controls.Bell

    /// <summary>
    /// The sound of a sine with bell partials struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which is held until it is released.</returns>
    /// <example>
    /// <code>
    /// let sound = Lead.crystal |> CrystalAdd.at C4
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note

        let patch =
            match controls.Bell with
            | 0.0 -> carrier tone controls
            | _ -> carrier tone controls |> Fonia.Synth.Synth.mix (bell tone controls)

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
    /// The factor a frequency is multiplied by to rise by a number of cents.
    /// </summary>
    /// <param name="cents">The cents.</param>
    /// <returns>Two to the power of the cents over twelve hundred, from the engine's power-of-two kernel.</returns>
    let private ratio cents =
        float (Fonia.Kernels.PowerOfTwo.number (float32 (cents / 1.0<cent> / 1200.0)))

    /// <summary>
    /// The patch of the carrier sine with its vibrato, taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a plain sine at the written note when the vibrato is nothing, and otherwise a sine at the written note whose phase a sine at the vibrato rate moves by the index that swings the note by the vibrato cents.</returns>
    let private drivenCarrier controls =
        match controls.Vibrato with
        | 0.0<cent> -> Pitch.signal () |> Pitch.sine
        | cents ->
            let rate = controls.VibratoRate / 1.0<Hz>
            let index = (ratio cents - 1.0) / rate

            Pitch.signal ()
            |> Fonia.Synth.Synth.ringModulate (Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz rate))
            |> Fonia.Synth.Synth.gain (index / (2.0 * System.Math.PI))
            |> Fonia.Synth.Synth.modulateOperatorAt (Pitch.signal ()) 1.0

    /// <summary>
    /// The patch of the bell partials taken from the pitch port: three inharmonic sines that fade straight to nothing over the bell decay.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: the sum of the three partials under a straight fall from one to nothing over the bell decay, with a gain of the bell's loudness.</returns>
    let private drivenBell controls =
        let decay = controls.BellDecay / 1.0<s>

        [ 2.76, 1.0; 5.40, 0.6; 8.93, 0.36 ]
        |> List.map (fun (multiple, share) ->
            Pitch.times multiple
            |> Pitch.sine
            |> Fonia.Synth.Synth.gain share)
        |> List.reduce (fun summed partial -> summed |> Fonia.Synth.Synth.mix partial)
        |> Fonia.Synth.Synth.envelope [ Fonia.Synth.Synth.straight 0.0 decay 1.0 0.0 ]
        |> Fonia.Synth.Synth.gain controls.Bell

    /// <summary>
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port and plays the same carrier, vibrato and bell partials at the written note.</returns>
    let sound controls =
        let patch =
            match controls.Bell with
            | 0.0 -> drivenCarrier controls
            | _ -> drivenCarrier controls |> Fonia.Synth.Synth.mix (drivenBell controls)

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
    /// The entry of a sine with bell partials for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name crystalAdd, held, measured on its carrier because the bell partials are not whole multiples.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "crystalAdd"
          Range = range
          Ending = Ending.Held controls.Release
          Settles = 0.0<s>
          Tuned = Tuned.Carrier
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
