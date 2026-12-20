namespace Fonia.Instruments

open Fonia.Music

module Audition =

    let steps = [ 0; 4; 7; 12; 7; 4; 2; 0 ]

    let spacing = 0.5

    let lastNote = 1.0

    /// <summary>
    /// The notes of the phrase in the range of an instrument.
    /// </summary>
    /// <param name="range">The range.</param>
    /// <returns>The eight notes, the first on the home note, with the seconds each starts at and sounds for.</returns>
    let notes range =
        steps
        |> List.mapi (fun index step ->
            let start = float index * spacing
            let sounding = if index = List.length steps - 1 then lastNote else spacing
            Note.transpose step range.Home |> Result.defaultValue range.Home, start, sounding)
