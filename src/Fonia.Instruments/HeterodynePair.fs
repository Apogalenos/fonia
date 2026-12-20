namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of a heterodyne pair: two oscillators whose phases differ by the phase of the tone, as in a theremin, with a hand that wavers and slides in.
/// </summary>
/// <remarks>
/// A fixed oscillator at 512 hertz and a variable one at 512 hertz plus the frequency of the tone, which starts `From` cents from the note and moves to it over `Glide` seconds, straight in pitch,
/// and wavers `Vibrato` cents each way `VibratoRate` times a second. The tone is the difference of the two phases, by the product-to-sum identity `cos(a - b) = cos a cos b + sin a sin b`, with no
/// filter, so nothing is left at the fixed frequency, at the sum or at zero. With `delta` the phase the frequency of the tone makes, the sound is
/// `cos(delta) + Second * cos(2 delta) + Third * cos(3 delta)`, each harmonic being a pair of its own whose variable oscillator is as many times above the fixed one. Under the tone the loudness rises
/// straight to one over `Attack` and holds it until the note is released; `Level` is the last factor.
/// </remarks>
type HeterodynePair =
    {
        /// The loudness of the second harmonic as a share of the tone's, from nothing to one.
        Second: float
        /// The loudness of the third harmonic as a share of the tone's, from nothing to one.
        Third: float
        /// The cents the frequency swings each way in the waver.
        Vibrato: float<cent>
        /// The waver's cycles in a second.
        VibratoRate: float<Hz>
        /// The cents above the note at which the pitch starts; below it when negative.
        From: float<cent>
        /// The seconds the pitch takes to reach the note.
        Glide: float<s>
        /// The seconds the sound takes to rise to its level.
        Attack: float<s>
        /// The seconds the sound takes to fade after the note is released.
        Release: float<s>
        /// The factor on the library's normalised level.
        Level: float
    }

module HeterodynePair =

    let private reference = 512.0

    /// <summary>
    /// The factor a frequency is multiplied by to rise by a number of cents.
    /// </summary>
    /// <param name="cents">The cents.</param>
    /// <returns>Two to the power of the cents over twelve hundred, from the engine's power-of-two kernel.</returns>
    let private ratio cents =
        float (Fonia.Kernels.PowerOfTwo.number (float32 (cents / 1.0<cent> / 1200.0)))

    /// <summary>
    /// The patch of the tone's frequency before the waver: the note moved by the start's cents and gliding straight in pitch to the note, then holding the note.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch whose value is the frequency of the tone in hertz at each sample, before the waver.</returns>
    let private slide tone { HeterodynePair.From = from; Glide = glideTime } =
        let glide = glideTime / 1.0<s>

        let segments =
            [ Fonia.Synth.Synth.exponential 0.0 glide (tone * ratio from) (-(from / 1.0<cent>) / 1200.0)
              Fonia.Synth.Synth.straight glide (glide + 60.0) tone tone ]

        Fonia.Synth.Synth.envelope segments (Fonia.Synth.Synth.constant 1.0)

    /// <summary>
    /// The patch of the waver: the note's frequency scaled by the swing of the vibrato in cents, as a sine at the vibrato's rate.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch whose value is the frequency swing of the waver in hertz at each sample.</returns>
    let private waver tone { HeterodynePair.Vibrato = vibrato; VibratoRate = rate } =
        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (rate / 1.0<Hz>))
        |> Fonia.Synth.Synth.gain (tone * (ratio vibrato - 1.0))

    /// <summary>
    /// The patch of one harmonic of the tone as the difference of the phases of a variable oscillator and the fixed one.
    /// </summary>
    /// <param name="multiple">The harmonic's multiple of the tone's frequency.</param>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: the cosine of the harmonic's phase, made by the product-to-sum identity from the two oscillators.</returns>
    let private pair multiple tone controls =
        let pitch =
            slide tone controls
            |> Fonia.Synth.Synth.mix (waver tone controls)
            |> Fonia.Synth.Synth.gain multiple
            |> Fonia.Synth.Synth.mix (Fonia.Synth.Synth.constant reference)

        let variable quarter =
            Fonia.Synth.Synth.constant quarter
            |> Fonia.Synth.Synth.modulateOperatorAt pitch 1.0

        let fixedOne quarter =
            Fonia.Synth.Synth.constant quarter
            |> Fonia.Synth.Synth.modulateOperator (Fonia.Synth.Synth.hertz reference) 1.0

        variable 0.25
        |> Fonia.Synth.Synth.ringModulate (fixedOne 0.25)
        |> Fonia.Synth.Synth.mix (variable 0.0 |> Fonia.Synth.Synth.ringModulate (fixedOne 0.0))

    /// <summary>
    /// The sound of a heterodyne pair struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which is held until it is released.</returns>
    /// <example>
    /// <code>
    /// let sound = Early.theremin |> HeterodynePair.at C4
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note / 1.0<Hz>

        let patch =
            [ 2.0, controls.Second; 3.0, controls.Third ]
            |> List.filter (fun (_, share) -> share <> 0.0)
            |> List.map (fun (multiple, share) ->
                pair multiple tone controls |> Fonia.Synth.Synth.gain share)
            |> List.fold (fun total next -> total |> Fonia.Synth.Synth.mix next) (pair 1.0 tone controls)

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
    /// The patch of the tone's frequency before the waver, taken from the pitch port: the note moved by the start's cents and gliding straight in pitch to the note, then holding the note.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch whose value is the frequency of the tone in hertz at each sample, before the waver.</returns>
    let private drivenSlide controls =
        let glide = controls.Glide / 1.0<s>

        let segments =
            [ Fonia.Synth.Synth.exponential 0.0 glide (ratio controls.From) (-(controls.From / 1.0<cent>) / 1200.0)
              Fonia.Synth.Synth.straight glide (glide + 60.0) 1.0 1.0 ]

        Pitch.gliding segments

    /// <summary>
    /// The patch of the waver: the pitch port's frequency scaled by the swing of the vibrato in cents, as a sine at the vibrato's rate.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch whose value is the frequency swing of the waver in hertz at each sample.</returns>
    let private drivenWaver controls =
        Fonia.Synth.Synth.sine (Fonia.Synth.Synth.hertz (controls.VibratoRate / 1.0<Hz>))
        |> Fonia.Synth.Synth.ringModulate (Pitch.times (ratio controls.Vibrato - 1.0))

    /// <summary>
    /// The patch of one harmonic of the tone as the difference of the phases of a variable oscillator driven by the pitch port and the fixed one.
    /// </summary>
    /// <param name="multiple">The harmonic's multiple of the tone's frequency.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch: the cosine of the harmonic's phase, made by the product-to-sum identity from the two oscillators.</returns>
    let private drivenPair multiple controls =
        let pitch =
            drivenSlide controls
            |> Fonia.Synth.Synth.mix (drivenWaver controls)
            |> Fonia.Synth.Synth.gain multiple
            |> Fonia.Synth.Synth.mix (Fonia.Synth.Synth.constant reference)

        let variable quarter =
            Fonia.Synth.Synth.constant quarter
            |> Fonia.Synth.Synth.modulateOperatorAt pitch 1.0

        let fixedOne quarter =
            Fonia.Synth.Synth.constant quarter
            |> Fonia.Synth.Synth.modulateOperator (Fonia.Synth.Synth.hertz reference) 1.0

        variable 0.25
        |> Fonia.Synth.Synth.ringModulate (fixedOne 0.25)
        |> Fonia.Synth.Synth.mix (variable 0.0 |> Fonia.Synth.Synth.ringModulate (fixedOne 0.0))

    /// <summary>
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port and plays the same harmonics at the written note.</returns>
    let sound controls =
        let patch =
            [ 2.0, controls.Second; 3.0, controls.Third ]
            |> List.filter (fun (_, share) -> share <> 0.0)
            |> List.map (fun (multiple, share) ->
                drivenPair multiple controls |> Fonia.Synth.Synth.gain share)
            |> List.fold (fun total next -> total |> Fonia.Synth.Synth.mix next) (drivenPair 1.0 controls)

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
    /// The entry of a heterodyne pair for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name heterodynePair, held, settled on its note after the glide.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "heterodynePair"
          Range = range
          Ending = Ending.Held controls.Release
          Settles = controls.Glide
          Tuned = Tuned.Fundamental
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
