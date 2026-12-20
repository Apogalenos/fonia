namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of a chorus of sines: the note's own sine and pairs of sines a few hertz above and below it, which beat slowly against it, an optional sine an octave above, and a slow swaying of the level.
/// </summary>
/// <remarks>
/// With `Voices` an odd number the voices are the note's own and `(Voices - 1) / 2` pairs, the pair `j` at `Spread * j / pairs` hertz above and the same below the note, each a sine
/// of `Side` times the note's own loudness. A sine at twice the note's frequency, `Upper` times as loud as the note's own, and one at three times, `Twelfth` times as loud, are added. The sum is multiplied by
/// `1 - SwayDepth * (1 - cos(2 pi Sway t)) / 2`, so it starts at its largest and a `Sway` of nothing leaves it as it is. Under it the loudness rises straight to one over `Attack` and holds it until
/// the note is released; `Level` is the last factor. The voices are symmetric about the note and the sides are quiet: when the sides together (`2 * pairs * Side`) are under one the
/// sum is the note's own sine under a level that never changes sign, so its pitch is exactly the note's and it beats at the offsets in hertz, the same at every note.
/// </remarks>
type SineChorus =
    {
        /// The hertz between the note and the outermost voices.
        Spread: float<Hz>
        /// The number of voices, odd: the note's own and pairs about it.
        Voices: int
        /// The loudness of each voice but the note's own as a share of the note's own, from nothing to one.
        Side: float
        /// The loudness of the sine an octave above as a share of the note's own, from nothing to one.
        Upper: float
        /// The loudness of the sine a twelfth above, three times the note's frequency, as a share of the note's own, from nothing to one.
        Twelfth: float
        /// The cycles in a second of the swaying of the level; nothing for no swaying.
        Sway: float<Hz>
        /// How far the swaying moves the level, from nothing to one.
        SwayDepth: float
        /// The seconds the sound takes to rise to its level.
        Attack: float<s>
        /// The seconds the sound takes to fade after the note is released.
        Release: float<s>
        /// The factor on the library's normalised level.
        Level: float
    }

module SineChorus =

    /// <summary>
    /// The offset in hertz and the loudness of each voice: the note's own at one and the pairs about it, spread evenly out to the spread, at the side loudness.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The offset in hertz and the amplitude of each voice.</returns>
    let private voices controls =
        let pairs = (controls.Voices - 1) / 2

        [ for place in -pairs .. pairs ->
              float place * (controls.Spread / 1.0<Hz>) / float (max 1 pairs),
              match place with
              | 0 -> 1.0
              | _ -> controls.Side ]

    /// <summary>
    /// A partial of the additive bank at a frequency and an amplitude.
    /// </summary>
    /// <param name="frequency">The frequency in hertz.</param>
    /// <param name="amplitude">The amplitude.</param>
    /// <returns>The partial, starting at phase zero.</returns>
    let private partialOf frequency amplitude =
        Fonia.Synth.Synth.partial
            (Fonia.Synth.Synth.hertz frequency)
            (Fonia.Patch.Loudness.Constant(Fonia.Patch.Real32.ofNumber (float32 amplitude)))
            0u

    /// <summary>
    /// The bank of the voices about the note and the optional upper sines.
    /// </summary>
    /// <param name="tone">The frequency of the note in hertz.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The bank of the partials.</returns>
    let private bank tone controls =
        let sides = voices controls |> List.map (fun (offset, amplitude) -> partialOf (tone + offset) amplitude)
        let upper =
            [ 2.0, controls.Upper; 3.0, controls.Twelfth ]
            |> List.filter (fun (_, share) -> share <> 0.0)
            |> List.map (fun (multiple, share) -> partialOf (multiple * tone) share)

        Fonia.Synth.Synth.bank (sides @ upper)

    /// <summary>
    /// The patch of the swaying of the level: it starts at one and falls by the depth and comes back, as one less the depth times a half of one less the cosine.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The swaying patch.</returns>
    let private swaying controls =
        Fonia.Synth.Synth.constant 0.25
        |> Fonia.Synth.Synth.modulateOperator (Fonia.Synth.Synth.hertz (controls.Sway / 1.0<Hz>)) 1.0
        |> Fonia.Synth.Synth.gain (controls.SwayDepth / 2.0)
        |> Fonia.Synth.Synth.mix (Fonia.Synth.Synth.constant (1.0 - controls.SwayDepth / 2.0))

    /// <summary>
    /// The sound of a chorus of sines struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which is held until it is released.</returns>
    /// <example>
    /// <code>
    /// let sound = Pad.polar |> SineChorus.at C3
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note / 1.0<Hz>

        let patch =
            match controls.Sway, controls.SwayDepth with
            | 0.0<Hz>, _ | _, 0.0 -> bank tone controls
            | _ -> bank tone controls |> Fonia.Synth.Synth.ringModulate (swaying controls)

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
    /// The sum of the sines for the voices about the pitch port's frequency and the optional upper sines.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The patch of the voices and upper sines.</returns>
    let private drivenBank controls =
        let sides =
            voices controls
            |> List.map (fun (offset, amplitude) ->
                Pitch.sine (Pitch.plus offset)
                |> Fonia.Synth.Synth.gain amplitude)

        let upper =
            [ 2.0, controls.Upper; 3.0, controls.Twelfth ]
            |> List.filter (fun (_, share) -> share <> 0.0)
            |> List.map (fun (multiple, share) ->
                Pitch.sine (Pitch.times multiple)
                |> Fonia.Synth.Synth.gain share)

        (sides @ upper)
        |> List.fold (fun total next -> total |> Fonia.Synth.Synth.mix next) (Fonia.Synth.Synth.constant 0.0)

    /// <summary>
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port and plays the same voices about the written note.</returns>
    let sound controls =
        let patch =
            match controls.Sway, controls.SwayDepth with
            | 0.0<Hz>, _ | _, 0.0 -> drivenBank controls
            | _ -> drivenBank controls |> Fonia.Synth.Synth.ringModulate (swaying controls)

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
    /// The entry of a chorus of sines for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name sineChorus, held, measured on its carrier because the voices beat against it.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "sineChorus"
          Range = range
          Ending = Ending.Held controls.Release
          Settles = 0.0<s>
          Tuned = Tuned.Carrier
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
