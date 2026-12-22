namespace Fonia

open System
open Fonia.Music
open Fonia.Patch
open Fonia.Primitives
open Fonia.Wav
open Fonia.Instruments.Voice
open Fonia.Instruments.Signal

/// <summary>
/// One note of a phrase: what is played, when, for how long and how.
/// </summary>
type Played =
    internal
        {
            /// The note.
            Pitch: Note
            /// The time from the start of the phrase.
            Onset: float<s>
            /// The time it is held.
            Lasting: float<s>
            /// The strength from nought to one, or the instrument's own.
            Force: float voption
            /// The time a bowed or blown tone takes to slide from the note before, when it is joined to it.
            Slide: float<s> voption
        }

module Played =

    /// <summary>
    /// A note of a phrase.
    /// </summary>
    /// <param name="onset">The time from the start of the phrase.</param>
    /// <param name="pitch">The note.</param>
    /// <param name="lasting">The time it is held.</param>
    /// <returns>The note of the phrase, at the instrument's own strength.</returns>
    /// <example><code>Played.at 0.5&lt;s&gt; C4 1.0&lt;s&gt;</code></example>
    let at onset pitch lasting =
        { Pitch = pitch
          Onset = onset
          Lasting = lasting
          Force = ValueNone
          Slide = ValueNone }

    /// <summary>
    /// Sets how strongly the note is played.
    /// </summary>
    /// <param name="force">The strength from nought to one.</param>
    /// <param name="played">The note of the phrase.</param>
    /// <returns>The note at that strength.</returns>
    let strength force played = { played with Force = ValueSome force }

    /// <summary>
    /// Plays the note softly.
    /// </summary>
    /// <param name="played">The note of the phrase.</param>
    /// <returns>The note played softly.</returns>
    let softly played = strength 0.3 played

    /// <summary>
    /// Plays the note firmly.
    /// </summary>
    /// <param name="played">The note of the phrase.</param>
    /// <returns>The note played firmly.</returns>
    let firmly played = strength 0.95 played

    /// <summary>
    /// Joins the note to the one before it in the list, in one breath or one stroke of the bow.
    /// </summary>
    /// <param name="slide">The time the pitch takes to arrive.</param>
    /// <param name="played">The note of the phrase.</param>
    /// <returns>The joined note.</returns>
    /// <remarks>Only the flute, the clarinet and the cello join notes. A joined note starts when the one before ends, so its onset is not read.</remarks>
    let joined slide played = { played with Played.Slide = ValueSome slide }

/// <summary>
/// An instrument: an immutable value that turns notes into a sound.
/// </summary>
[<NoEquality; NoComparison>]
type Instrument =
    internal
        {
            /// The name in words.
            Title: string
            /// The lowest note number.
            Lowest: int
            /// The highest note number.
            Highest: int
            /// The note of a hit or a held sound.
            Home: int
            /// The length of a hit.
            HomeSeconds: float
            /// The strength of a note that states none.
            Touch: float
            /// The times the sustaining pedal is down, for a piano with a pedal.
            Pedals: struct (float * float) list
            /// The channels at 48 kHz from whether the note is alone, the pedals and the strokes with their slides.
            Perform: bool -> struct (float * float) list -> (Stroke * float voption) list -> float array array
        }

module Instrument =

    /// <summary>
    /// A value kept within bounds, with a stated value for what is not a number.
    /// </summary>
    /// <param name="low">The lowest.</param>
    /// <param name="high">The highest.</param>
    /// <param name="otherwise">The value for what is not a number.</param>
    /// <param name="value">The value.</param>
    /// <returns>The kept value.</returns>
    let private within low high otherwise value =
        match Double.IsNaN value with
        | true -> otherwise
        | false -> min high (max low value)

    /// <summary>
    /// The note of the same name inside the instrument's range.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <param name="number">The note number.</param>
    /// <returns>The number, moved by whole octaves until it lies in the range.</returns>
    let private folded instrument number =
        match number with
        | low when low < instrument.Lowest -> low + 12 * ((instrument.Lowest - low + 11) / 12)
        | high when high > instrument.Highest -> high - 12 * ((high - instrument.Highest + 11) / 12)
        | inside -> inside

    /// <summary>
    /// The stroke and slide of a note of a phrase.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <param name="played">The note of the phrase.</param>
    /// <returns>The stroke, inside the instrument's range, with its slide.</returns>
    let private struckOf instrument played =
        let (Note.Number number) = played.Pitch

        { Midi = float (folded instrument number)
          Onset = within 0.0 600.0 0.0 (played.Onset / 1.0<s>)
          Held = within 0.005 60.0 0.005 (played.Lasting / 1.0<s>)
          Strength = within 0.0 1.0 instrument.Touch (ValueOption.defaultValue instrument.Touch played.Force) },
        played.Slide |> ValueOption.map (fun slide -> within 0.0 2.0 0.0 (slide / 1.0<s>))

    /// <summary>
    /// The channels of a performance.
    /// </summary>
    /// <param name="alone">Whether it is a single note heard alone.</param>
    /// <param name="notes">The notes.</param>
    /// <param name="instrument">The instrument.</param>
    /// <returns>One channel, or two for a sound that spreads to both sides.</returns>
    let private channelsOf alone notes instrument =
        instrument.Perform alone instrument.Pedals (notes |> List.map (struckOf instrument))
        |> Array.map (Array.map float32)

    /// <summary>
    /// The sound of a performance: its one channel, or the mean of its two.
    /// </summary>
    /// <param name="alone">Whether it is a single note heard alone.</param>
    /// <param name="notes">The notes.</param>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The sound.</returns>
    let private soundOf alone notes instrument =
        let samples =
            match channelsOf alone notes instrument with
            | [| one |] -> one
            | [| left; right |] -> Array.map2 (fun near far -> float32 ((float near + float far) / 2.0)) left right
            | _ -> [||]

        Patch.sampleSource (Clip.ofSamples acceptedSoundsRate samples)
        |> Sound.lasting (float (Array.length samples) / sampleRate * 1.0<s>)

    /// <summary>
    /// One note on an instrument.
    /// </summary>
    /// <param name="pitch">The note.</param>
    /// <param name="lasting">The time it is held.</param>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The sound, which plays, takes effects and is written like any other.</returns>
    /// <remarks>A note outside the range of the instrument is played as the nearest note of the same name inside it.</remarks>
    /// <example><code>Acoustic.acousticGrandPiano |&gt; Instrument.note C4 2.0&lt;s&gt; |&gt; Audio.play</code></example>
    let note pitch lasting instrument = soundOf true [ Played.at 0.0<s> pitch lasting ] instrument

    /// <summary>
    /// A phrase on an instrument, whose notes sound together on one instrument.
    /// </summary>
    /// <param name="notes">The notes of the phrase.</param>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The sound of the whole phrase.</returns>
    /// <remarks>The nylon guitar, the marimba, the flute, the clarinet and the cello play a phrase in a small room.</remarks>
    let phrase notes instrument = soundOf false notes instrument

    /// <summary>
    /// The instrument's own note held for a stated time, for a sound that asks for no pitch.
    /// </summary>
    /// <param name="lasting">The time it is held.</param>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The sound.</returns>
    /// <example><code>Synths.air |&gt; Instrument.hold 3.0&lt;s&gt; |&gt; Audio.play</code></example>
    let hold lasting instrument =
        soundOf
            true
            [ Played.at 0.0<s> (Note.ofNumber instrument.Home |> Result.defaultWith (fun _ -> failwith "a home note outside the range")) lasting ]
            instrument

    /// <summary>
    /// One hit of the instrument's own length, for a drum or an effect.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The sound.</returns>
    /// <example><code>Synths.snare |&gt; Instrument.hit |&gt; Audio.play</code></example>
    let hit instrument = hold (instrument.HomeSeconds * 1.0<s>) instrument

    /// <summary>
    /// A phrase as a recording, with both channels of a sound that spreads to both sides.
    /// </summary>
    /// <param name="notes">The notes of the phrase.</param>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The recording, to be written to a file.</returns>
    let recording notes instrument =
        Recording.create acceptedSoundsRate (channelsOf false notes instrument)
        |> Result.defaultWith (fun _ -> failwith "an instrument gave samples that are no recording")

    /// <summary>
    /// Sets the strength of every note that states none.
    /// </summary>
    /// <param name="force">The strength from nought to one.</param>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The instrument played at that strength.</returns>
    let strength force instrument =
        { instrument with Instrument.Touch = within 0.0 1.0 instrument.Touch force }

    /// <summary>
    /// Plays the instrument softly.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The instrument played softly.</returns>
    let softly instrument = strength 0.3 instrument

    /// <summary>
    /// Plays the instrument firmly.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The instrument played firmly.</returns>
    let firmly instrument = strength 0.95 instrument

    /// <summary>
    /// Holds the sustaining pedal down between two times of a phrase.
    /// </summary>
    /// <param name="down">The time it goes down.</param>
    /// <param name="up">The time it comes up.</param>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The instrument with that pedalling.</returns>
    /// <remarks>Only the two Acoustic Grand Pianos have a pedal.</remarks>
    let pedal down up instrument =
        { instrument with
            Pedals = instrument.Pedals @ [ struct (within 0.0 600.0 0.0 (down / 1.0<s>), within 0.0 600.0 0.0 (up / 1.0<s>)) ] }

    /// <summary>
    /// The name of an instrument in words.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The name.</returns>
    let name instrument = instrument.Title

    /// <summary>
    /// The lowest and the highest note an instrument plays.
    /// </summary>
    /// <param name="instrument">The instrument.</param>
    /// <returns>The two notes.</returns>
    let range instrument =
        let made number =
            Note.ofNumber number |> Result.defaultWith (fun _ -> failwith "a range outside the notes")

        made instrument.Lowest, made instrument.Highest
