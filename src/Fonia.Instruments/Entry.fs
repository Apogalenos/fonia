namespace Fonia.Instruments

open Fonia
open Fonia.Music

/// <summary>
/// How much the ear is asked to believe the instrument: the plan's three labels.
/// </summary>
[<RequireQualifiedAccess>]
type Label =
    | Synthetic
    | Physical
    | Sketch

/// <summary>
/// How a note of an instrument ends.
/// </summary>
[<RequireQualifiedAccess>]
type Ending =
    | Dies of float<s>
    | Held of release: float<s>

/// <summary>
/// What the pitch of a note is measured on: the period of the whole tone, or the frequency of its carrier when the tone has partials that are not whole multiples of it.
/// </summary>
[<RequireQualifiedAccess>]
type Tuned =
    | Fundamental
    | Carrier

/// <summary>
/// The notes an instrument is meant to be played at.
/// </summary>
type Range =
    {
        /// The lowest note.
        Lowest: Note
        /// The note the library measures and the phrase starts on.
        Home: Note
        /// The highest note.
        Highest: Note
    }

/// <summary>
/// One instrument as data: where it is, what it is, how far it goes and the sound it makes at a note.
/// </summary>
type Entry =
    {
        /// The category of the table.
        Category: Category
        /// The name in the category's module.
        Name: string
        /// The name of the model that makes the sound, as the table gives it.
        Model: string
        /// The notes it is meant for.
        Range: Range
        /// How a note ends, and for a note that dies the seconds it lasts at most.
        Ending: Ending
        /// The seconds after the strike at which the pitch has settled on the note and stays, none for a pitch that never moves.
        Settles: float<s>
        /// What the pitch is measured on.
        Tuned: Tuned
        /// How much the ear is asked to believe it.
        Label: Label
        /// The sound of the instrument struck at a note of the standard tuning.
        SoundAt: Note -> Sound
        /// The same instrument as a sound that carries the pitch port, which a phrase lends the written note to.
        Played: Sound
    }

module Entry =

    /// <summary>
    /// The name of an entry as a user writes it, the category and the instrument.
    /// </summary>
    /// <param name="entry">The entry.</param>
    /// <returns>The two names joined by a dot.</returns>
    /// <example>
    /// <code>
    /// let name = Entry.fullName { Category = Category.Bass; Name = "sub"; Model = "oneOsc"; Range = { Lowest = C1; Home = C2; Highest = C4 }; Ending = Ending.Held 0.5<s>; Settles = 0.0<s>; Tuned = Tuned.Fundamental; Label = Label.Synthetic; SoundAt = fun note -> Synth.sineNote note }
    /// </code>
    /// </example>
    let fullName entry = $"{Category.name entry.Category}.{entry.Name}"
