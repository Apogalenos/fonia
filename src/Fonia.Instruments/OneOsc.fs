namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of a single sine voice: one sine that may slide in from another pitch, with a second and a third harmonic and a slow breathing of those harmonics.
/// </summary>
/// <remarks>
/// The frequency of the voice starts `From` cents from the note and moves to the note over `Glide` seconds, straight in pitch, and stays on the note after.
/// The tone is `sin(phi) + b(t) * (Harm2 * sin(2 phi) + Harm3 * sin(3 phi))` where phi is the phase that frequency makes and
/// `b(t) = 1 + BreathDepth * sin(2 pi Breath t)` is the breathing of the harmonics; a `Breath` of nothing leaves `b` at one. No square, pulse or
/// triangle is made, and no filter: the harmonics are added sines. Under the tone the loudness rises straight to one over `Attack`, falls straight to
/// `Sustain` over `Decay` and holds it until the note is released; a `Sustain` of nothing makes a note that dies by itself. `Level` is the last factor.
/// </remarks>
type OneOsc =
    {
        /// The loudness of the second harmonic as a share of the sine's, from nothing to one.
        Harm2: float
        /// The loudness of the third harmonic as a share of the sine's, from nothing to one.
        Harm3: float
        /// The cycles in a second of the breathing of the harmonics; nothing for no breathing.
        Breath: float<Hz>
        /// How far the breathing swings the harmonics, from nothing to one: at one they fall to nothing and double.
        BreathDepth: float
        /// The cents above the note at which the pitch starts; below it when negative.
        From: float<cent>
        /// The seconds the pitch takes to reach the note.
        Glide: float<s>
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

module OneOsc =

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
    /// <returns>The patch: a sine at the scaled frequency, starting above the note by the offset and moving straight in pitch to the note over the glide, then holding the note.</returns>
    let private gliding scale tone { OneOsc.From = from; Glide = glideTime } =
        let glide = glideTime / 1.0<s>
        let note = scale * tone

        let segments =
            [ Fonia.Synth.Synth.exponential 0.0 glide (note * ratio from) (-(from / 1.0<cent>) / 1200.0)
              Fonia.Synth.Synth.straight glide (glide + 60.0) note note ]

        Fonia.Synth.Synth.envelope segments (Fonia.Synth.Synth.constant 1.0)
        |> Fonia.Synth.Synth.sineAt

    /// <summary>
    /// The patch of the breathing factor of the harmonics: one plus the depth times a sine at the breathing frequency.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch whose value is the factor on the harmonics at each sample.</returns>
    let private breathing { OneOsc.Breath = breath; BreathDepth = depth } =
        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (breath / 1.0<Hz>))
        |> Fonia.Synth.Synth.gain depth
        |> Fonia.Synth.Synth.mix (Fonia.Synth.Synth.constant 1.0)

    /// <summary>
    /// The patch of the second and third harmonics whose share is not nothing, added together.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch of the set harmonics, or None when both shares are nothing.</returns>
    let private overtones tone controls =
        let made =
            [ 2.0, controls.Harm2; 3.0, controls.Harm3 ]
            |> List.filter (fun (_, share) -> share <> 0.0)
            |> List.map (fun (scale, share) -> gliding scale tone controls |> Fonia.Synth.Synth.gain share)

        match made with
        | [] -> None
        | first :: rest -> Some(List.fold (fun total next -> total |> Fonia.Synth.Synth.mix next) first rest)

    /// <summary>
    /// The sound of a single-sine voice struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound.</returns>
    /// <example>
    /// <code>
    /// let sound = Bass.sub |> OneOsc.at C2
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note / 1.0<Hz>

        let patch =
            match overtones tone controls with
            | None -> gliding 1.0 tone controls
            | Some harmonics ->
                let shaped =
                    match controls.Breath, controls.BreathDepth with
                    | 0.0<Hz>, _ | _, 0.0 -> harmonics
                    | _ -> harmonics |> Fonia.Synth.Synth.ringModulate (breathing controls)

                gliding 1.0 tone controls |> Fonia.Synth.Synth.mix shaped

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
    /// The patch of a gliding sine at a multiple of the note, with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="scale">The multiple of the written note's frequency.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: a sine whose frequency starts above the written note by the offset and moves straight in pitch to the multiple over the glide, then holds it.</returns>
    let private drivenGliding scale { OneOsc.From = from; Glide = glideTime } =
        let glide = glideTime / 1.0<s>

        let segments =
            [ Fonia.Synth.Synth.exponential 0.0 glide (scale * ratio from) (-(from / 1.0<cent>) / 1200.0)
              Fonia.Synth.Synth.straight glide (glide + 60.0) scale scale ]

        Pitch.gliding segments
        |> Pitch.sine

    /// <summary>
    /// The patch of the second and third harmonics whose share is not nothing, added together, with their frequencies taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch of the set harmonics, or None when both shares are nothing.</returns>
    let private drivenOvertones controls =
        let made =
            [ 2.0, controls.Harm2; 3.0, controls.Harm3 ]
            |> List.filter (fun (_, share) -> share <> 0.0)
            |> List.map (fun (scale, share) -> drivenGliding scale controls |> Fonia.Synth.Synth.gain share)

        match made with
        | [] -> None
        | first :: rest -> Some(List.fold (fun total next -> total |> Fonia.Synth.Synth.mix next) first rest)

    /// <summary>
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port.</returns>
    let sound controls =
        let patch =
            match drivenOvertones controls with
            | None -> drivenGliding 1.0 controls
            | Some harmonics ->
                let shaped =
                    match controls.Breath, controls.BreathDepth with
                    | 0.0<Hz>, _ | _, 0.0 -> harmonics
                    | _ -> harmonics |> Fonia.Synth.Synth.ringModulate (breathing controls)

                drivenGliding 1.0 controls |> Fonia.Synth.Synth.mix shaped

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
    /// The entry of a single-sine voice for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name oneOsc, synthetic, settled on its note after the glide.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "oneOsc"
          Range = range
          Ending =
            match controls.Sustain with
            | 0.0 -> Ending.Dies(controls.Attack + controls.Decay)
            | _ -> Ending.Held controls.Release
          Settles = controls.Glide
          Tuned = Tuned.Fundamental
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
