namespace Fonia.Instruments

open Fonia
open Fonia.Music

module Pitch =

    /// <summary>
    /// The frequency of the note, in hertz, as a signal: the port named pitch that a phrase lends a value to at each note.
    /// </summary>
    /// <returns>The patch with no input and one output, whose value is the written note's frequency and is concert A when nothing is lent.</returns>
    let signal () =
        Port.pitch |> Port.patch

    /// <summary>
    /// The pitch signal times a factor: a frequency that stays in the same ratio to the written note.
    /// </summary>
    /// <param name="factor">The multiple of the note's frequency.</param>
    /// <returns>The patch of the multiplied frequency.</returns>
    let times factor =
        signal () |> Fonia.Synth.Synth.gain factor

    /// <summary>
    /// The pitch signal moved by a fixed number of hertz: a frequency that stays the same distance from the written note at every note.
    /// </summary>
    /// <param name="hertz">The hertz added, above or below.</param>
    /// <returns>The patch of the offset frequency.</returns>
    let plus hertz =
        signal () |> Fonia.Synth.Synth.mix (Fonia.Synth.Synth.constant hertz)

    /// <summary>
    /// The pitch signal times a ratio that changes with time: a glide, a fall or a rise that keeps its size in cents at every note.
    /// </summary>
    /// <param name="segments">The segments of the ratio over time, each made by `Fonia.Synth.Synth.straight` or `exponential` with the ratio as its value.</param>
    /// <returns>The patch of the moving frequency.</returns>
    let gliding segments =
        signal ()
        |> Fonia.Synth.Synth.ringModulate (Fonia.Synth.Synth.envelope segments (Fonia.Synth.Synth.constant 1.0))

    /// <summary>
    /// A sine whose frequency is a signal.
    /// </summary>
    /// <param name="frequency">The patch whose output is the frequency in hertz of each sample.</param>
    /// <returns>The sine patch.</returns>
    let sine frequency =
        Fonia.Synth.Synth.sineAt frequency
