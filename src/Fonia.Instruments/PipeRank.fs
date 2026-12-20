namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// The controls of a stop of organ pipe ranks made of additive sines: ranks at a half, one, two, four times the note and a mixture at three and six times it, each of several harmonics voiced by a taper and a hollowness, a swell box that opens the upper harmonics, and a quiet seeded wind.
/// </summary>
/// <remarks>
/// A rank is a multiple `m` of the note's frequency `f` and a loudness `L`: `Bourdon` is at `m = 1/2`, `Foundation` at 1, `Principal` at 2, `Piccolo` at 4, and `Mixture` stands for two ranks at 3 and 6 each of that loudness. Its harmonic `k`, `k` from one to `Harmonics`,
/// is a sine at `k m f` of `L * Taper^(k-1)`, times `Hollow` when `k` is even, left out when its frequency is not under twelve thousand hertz or its amplitude is exactly nothing. When `Opening` is not nothing every harmonic from the third up
/// is further multiplied by a factor that rises straight from nothing at the strike to one at `Opening` seconds and stays there, the box of the swell opening. The wind is the seeded noise of the engine through a one-pole low pass at fifteen hundred hertz, with a gain of `Wind`.
/// The sum is under an envelope that rises straight to one over `Attack` and holds it until the note is released; `Level` is the last factor.
/// </remarks>
type PipeRank =
    {
        /// The loudness of the rank an octave below the note, from nothing to one.
        Bourdon: float
        /// The loudness of the rank at the note's own frequency, from nothing to one.
        Foundation: float
        /// The loudness of the rank an octave above the note, from nothing to one.
        Principal: float
        /// The loudness of the rank two octaves above the note, from nothing to one.
        Piccolo: float
        /// The loudness of each of the two mixture ranks, at three and six times the note, from nothing to one.
        Mixture: float
        /// The harmonics of each rank, at least one.
        Harmonics: int
        /// The factor by which each harmonic is quieter than the one below it.
        Taper: float
        /// The factor on the even harmonics, from nothing, for odd harmonics only, to one.
        Hollow: float
        /// The seconds the swell box takes to open the harmonics from the third up; nothing for a box that is open.
        Opening: float<s>
        /// The loudness of the wind as a gain on the filtered noise, from nothing to one.
        Wind: float
        /// The seconds the sound takes to rise to its level.
        Attack: float<s>
        /// The seconds the sound takes to fade after the note is released.
        Release: float<s>
        /// The factor on the library's normalised level.
        Level: float
    }

module PipeRank =

    /// <summary>
    /// The sound of a stop of pipe ranks struck at a note.
    /// </summary>
    /// <param name="note">The note, in the standard tuning.</param>
    /// <param name="controls">The controls.</param>
    /// <returns>The sound, which is held until it is released.</returns>
    /// <example>
    /// <code>
    /// let sound = Organ.pipe |> PipeRank.at C3
    /// </code>
    /// </example>
    let at note controls =
        let tone = Note.frequency Tuning.standard note / 1.0<Hz>

        let ranks =
            [ 0.5, controls.Bourdon
              1.0, controls.Foundation
              2.0, controls.Principal
              4.0, controls.Piccolo
              3.0, controls.Mixture
              6.0, controls.Mixture ]

        let partials =
            ranks
            |> List.collect (fun (multiple, loudness) ->
                Ranks.voiced (multiple * tone) loudness controls.Taper controls.Hollow controls.Harmonics (controls.Opening / 1.0<s>))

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
            [ 0.5, controls.Bourdon
              1.0, controls.Foundation
              2.0, controls.Principal
              4.0, controls.Piccolo
              3.0, controls.Mixture
              6.0, controls.Mixture ]
            |> List.map (fun (multiple, loudness) ->
                Ranks.driven multiple 0.0 loudness controls.Taper controls.Hollow controls.Harmonics (controls.Opening / 1.0<s>))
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
    /// The entry of a stop of pipe ranks for the list of every instrument.
    /// </summary>
    /// <param name="category">The category it belongs to.</param>
    /// <param name="name">Its name in the category's module.</param>
    /// <param name="range">The notes it is meant for.</param>
    /// <param name="controls">Its controls.</param>
    /// <returns>The entry: a model of the name pipeRank, held, measured on its carrier because the rank below has a half of the note's frequency.</returns>
    let entry category name range controls =
        { Category = category
          Name = name
          Model = "pipeRank"
          Range = range
          Ending = Ending.Held controls.Release
          Settles = 0.0<s>
          Tuned = Tuned.Carrier
          Label = Label.Synthetic
          SoundAt = fun note -> at note controls
          Played = sound controls }
