namespace Fonia.Music

open System
open Fonia

/// <summary>
/// The letter of a note, with a black key taking the letter of the natural below it.
/// </summary>
/// <remarks>
/// The union needs its qualifier (<c>Letter.A</c>), so that the letters A to G never enter the scope of a user who opens the namespace.
/// </remarks>
[<RequireQualifiedAccess>]
type Letter =
    | A
    | B
    | C
    | D
    | E
    | F
    | G

/// <summary>
/// Why a number is not a note: the number asked for, which is a note only from 0 to 127.
/// </summary>
type NoteFault = NoteOutOfRange of requested: int64

/// <summary>
/// Why a reference is not a tuning: the reference given, which must lie from 1 to 100 000 hertz.
/// </summary>
type TuningFault = ReferenceRefused of reference: float<Hz>

/// <summary>
/// A note: one key of the 128 of the MIDI range, C-1 (0) to G9 (127), with middle C as C4 (60) and concert A as A4 (69).
/// </summary>
/// <remarks>
/// The representation is private and <c>Note.ofNumber</c> is the one maker that checks the range, so a function that takes a
/// note never checks it again. The named values (<c>A4</c>, <c>Cs5</c>, <c>Bb2</c>) are made without a check because their
/// names are generated from numbers in range. A sharp and the flat of the same key are one value: <c>Cs4 = Db4</c>.
/// A name is a value and not a pattern: <c>match note with | A4 -> ...</c> binds a new variable called A4 and matches every
/// note. To test a note against a value write <c>match note with | Is A4 -> ... | _ -> ...</c>, or <c>when note = A4</c>.
/// </remarks>
type Note = private Note of number: int

/// <summary>
/// A tuning: equal temperament, twelve equal semitones to the octave, at a stated frequency for concert A (A4).
/// </summary>
type Tuning = private Tuning of reference: float<Hz>

module Tuning =

    /// <summary>
    /// The reference of a tuning, to match on.
    /// </summary>
    /// <param name="reference">The tuning, taken apart.</param>
    /// <returns>The frequency of A4.</returns>
    let (|Reference|) (Tuning reference) = reference

    /// <summary>
    /// Equal temperament at a stated frequency for A4, from 1 to 100 000 hertz (so that every note's frequency is a normal float64).
    /// </summary>
    /// <param name="reference">The frequency of A4.</param>
    /// <returns>The tuning, or the refusal that carries the reference.</returns>
    /// <example><code>Tuning.equal 432.0&lt;Hz&gt;</code></example>
    let equal reference =
        match reference >= 1.0<Hz> && reference <= 100000.0<Hz> with
        | true -> Ok(Tuning reference)
        | false -> Error(ReferenceRefused reference)

    let standard = Tuning 440.0<Hz>

module Note =

    /// <summary>
    /// The number of a note, to match on.
    /// </summary>
    /// <param name="number">The note, taken apart.</param>
    /// <returns>The number from 0 to 127.</returns>
    let (|Number|) (Note number) = number

    /// <summary>
    /// A note from a number that the caller knows to be in range: for the generated named values only.
    /// </summary>
    /// <param name="number">The number from 0 to 127.</param>
    /// <returns>The note.</returns>
    let internal unchecked number = Note number

    /// <summary>
    /// The note, or the refusal that carries the number, of a requested number from 0 to 127.
    /// </summary>
    /// <param name="requested">The number as a 64-bit integer.</param>
    /// <returns>The note or the fault.</returns>
    let private within requested =
        match requested >= 0L && requested <= 127L with
        | true -> Ok(Note(int requested))
        | false -> Error(NoteOutOfRange requested)

    /// <summary>
    /// The one maker of a note from a number, which checks the range 0 to 127.
    /// </summary>
    /// <param name="number">The MIDI note number.</param>
    /// <returns>The note, or the fault that carries the number.</returns>
    /// <example><code>Note.ofNumber 69 = Ok A4</code></example>
    let ofNumber number = within (int64 number)

    /// <summary>
    /// A note moved by a number of semitones, up when positive.
    /// </summary>
    /// <param name="semitones">The semitones.</param>
    /// <param name="number">The note, taken apart.</param>
    /// <returns>The note, or the refusal of a result outside the range.</returns>
    /// <remarks>
    /// A result out of range is refused and never clipped, so that a transposition is never silently another one. By n and
    /// then by m is by n plus m whenever the note between stays in range; a step out and back is a refusal.
    /// </remarks>
    /// <example><code>A4 |> Note.transpose 3 = Ok C5</code></example>
    let transpose semitones (Number number) = within (int64 number + int64 semitones)

    /// <summary>
    /// A note moved by a number of octaves, up when positive.
    /// </summary>
    /// <param name="octaves">The octaves.</param>
    /// <param name="number">The note, taken apart.</param>
    /// <returns>The note, or the refusal of a result outside the range.</returns>
    /// <example><code>A4 |> Note.shiftOctaves 1 = Ok A5</code></example>
    let shiftOctaves octaves (Number number) = within (int64 number + 12L * int64 octaves)

    let private ratios =
        [| 1.0
           1.0594630943592953
           1.122462048309373
           1.189207115002721
           1.2599210498948732
           1.3348398541700344
           1.4142135623730951
           1.4983070768766815
           1.5874010519681996
           1.681792830507429
           1.7817974362806785
           1.887748625363387 |]

    /// <summary>
    /// Two to a small whole power, exactly, built from its bits.
    /// </summary>
    /// <param name="exponent">The exponent, from -1022 to 1023.</param>
    /// <returns>The power.</returns>
    let private powerOfTwo exponent =
        BitConverter.Int64BitsToDouble(int64 (1023 + exponent) <<< 52)

    /// <summary>
    /// The frequency of a note: the reference times the nearest float64 of 2^(j/12), j the semitones above the A of its octave
    /// (a table of twelve), times two to the octave, which is exact.
    /// </summary>
    /// <param name="reference">The tuning, taken apart.</param>
    /// <param name="number">The note, taken apart.</param>
    /// <returns>The frequency in hertz.</returns>
    /// <remarks>
    /// The same bits on every platform (three IEEE operations, no library function). The relative error against the exact
    /// frequency is at most 2^-52 + 2^-106: the table's rounding and the product's, each at most 2^-53; the A notes are exact.
    /// </remarks>
    /// <example><code>A4 |> Note.frequency Tuning.standard = 440.0&lt;Hz&gt;</code></example>
    let frequency (Tuning.Reference reference) (Number number) =
        let steps = number - 69
        let pitch = (steps % 12 + 12) % 12
        reference * ratios[pitch] * powerOfTwo ((steps - pitch) / 12)

[<AutoOpen>]
module NotePatterns =

    /// <summary>
    /// The octave of a note, middle C (C4) beginning octave 4; the lowest notes are in octave -1.
    /// </summary>
    /// <param name="number">The note, taken apart.</param>
    /// <returns>The octave, from -1 to 9.</returns>
    /// <example><code>match A2 with Octave octave when octave &lt; 3 -> "low" | _ -> "high"</code></example>
    let (|Octave|) (Note.Number number) = number / 12 - 1

    /// <summary>
    /// Whether a note is one of the five black keys of its octave, however it was written: <c>Cs4</c> and <c>Db4</c> are both raised.
    /// </summary>
    /// <param name="number">The note, taken apart.</param>
    /// <returns>True for a black key.</returns>
    /// <example><code>match Cs5 with Raised -> 2400.0&lt;Hz&gt; | _ -> 1600.0&lt;Hz&gt;</code></example>
    let (|Raised|_|) (Note.Number number) =
        match number % 12 with
        | 1
        | 3
        | 6
        | 8
        | 10 -> true
        | _ -> false

    /// <summary>
    /// The letter of the natural at or below a note, so a black key has the letter of its sharp name.
    /// </summary>
    /// <param name="number">The note, taken apart.</param>
    /// <returns>The letter.</returns>
    /// <example><code>match Bb2 with Letter Letter.A -> "A or B flat" | _ -> "other"</code></example>
    let (|Letter|) (Note.Number number) =
        match number % 12 with
        | 0
        | 1 -> Letter.C
        | 2
        | 3 -> Letter.D
        | 4 -> Letter.E
        | 5
        | 6 -> Letter.F
        | 7
        | 8 -> Letter.G
        | 9
        | 10 -> Letter.A
        | _ -> Letter.B

    /// <summary>
    /// Whether a note is a wanted one: the way to match a note by value, since a name written as a pattern is a new variable.
    /// </summary>
    /// <param name="wanted">The note to match.</param>
    /// <param name="note">The note matched.</param>
    /// <returns>True when they are the same note.</returns>
    /// <example><code>match C4 with Is C4 -> "middle C" | _ -> "another"</code></example>
    let (|Is|_|) wanted note = wanted = note
