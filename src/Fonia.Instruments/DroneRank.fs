namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of a held drone of organ ranks made of additive sines: the note's own rank, ranks an octave below, a fifth above and an octave above it, each of several harmonics, the upper octave rank a few hertz off so that it beats, and a quiet seeded wind.
/// </summary>
/// <remarks>
/// A rank is a note frequency `m f` and a level; its harmonic `k` for `k` from one to `Harmonics` is a sine at `k m f` of `Taper` to the power `k - 1` times the rank's level, left out when its frequency is not under twelve thousand hertz.
/// The note's own rank is at `m = 1` and level one, `Below` is at `m = 1/2`, `Fifth` at `m = 3/2` and `Above` at `m = 2` with `Beat` hertz added to its frequency before the harmonics are taken, so its harmonic `k` is at `k (2 f + Beat)`
/// and beats against the note's own harmonic `2 k` at `k Beat` hertz. The wind is the seeded noise of the engine run through a one-pole low pass at fifteen hundred hertz, `Wind` times as loud as its own gain. The sum is under an envelope that
/// rises straight to one over `Attack` and holds it until the note is released; `Level` is the last factor.
/// </remarks>
type DroneRank =
    {
        /// The hertz added to the frequency of the upper octave rank.
        Beat: float<Hz>
        /// The loudness of the rank an octave below the note, from nothing to one.
        Below: float
        /// The loudness of the rank a fifth above the note, from nothing to one.
        Fifth: float
        /// The loudness of the rank an octave above the note, from nothing to one.
        Above: float
        /// The harmonics of each rank, at least one.
        Harmonics: int
        /// The factor by which each harmonic is quieter than the one below it.
        Taper: float
        /// The loudness of the wind as a gain on the filtered noise, from nothing to one.
        Wind: float
        /// The seconds the sound takes to rise to its level.
        Attack: float<s>
        /// The seconds the sound takes to fade after the note is released.
        Release: float<s>
        /// The factor on the library's normalised level.
        Level: float
    }

module DroneRank =

    /// <summary>
    /// The sound of a drone of ranks struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which is held until it is released.</returns>
    /// <example>
    /// <code>
    /// let sound = Organ.droneRank |> DroneRank.at C2
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note / 1.0<Hz>

        let ranks =
            [ 0.5, 0.0, controls.Below
              1.0, 0.0, 1.0
              1.5, 0.0, controls.Fifth
              2.0, controls.Beat / 1.0<Hz>, controls.Above ]

        let partials =
            ranks
            |> List.collect (fun (multiple, added, loudness) ->
                Ranks.partials (multiple * tone + added) loudness controls.Taper controls.Harmonics)

        let tonePatch = Ranks.sum partials

        let patch =
            match controls.Wind with
            | 0.0 -> tonePatch
            | wind -> tonePatch |> Fonia.Synth.Synth.mix (Ranks.wind 7UL wind)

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
    /// The sound of the instrument that a phrase plays: the same tone with its frequency taken from the pitch port.
    /// </summary>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which has the pitch port.</returns>
    let sound controls =
        let tonePatch =
            [ 0.5, 0.0, controls.Below
              1.0, 0.0, 1.0
              1.5, 0.0, controls.Fifth
              2.0, controls.Beat / 1.0<Hz>, controls.Above ]
            |> List.map (fun (multiple, added, loudness) -> Ranks.driven multiple added loudness controls.Taper 1.0 controls.Harmonics 0.0)
            |> Ranks.together

        let patch =
            match controls.Wind with
            | 0.0 -> tonePatch
            | wind -> tonePatch |> Fonia.Synth.Synth.mix (Ranks.wind 7UL wind)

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
    /// The entry of a drone of ranks for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name droneRank, held, measured on its carrier because the rank below has a half of the note's frequency.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "droneRank"
          Range = range
          Ending = Ending.Held controls.Release
          Settles = 0.0<s>
          Tuned = Tuned.Carrier
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
