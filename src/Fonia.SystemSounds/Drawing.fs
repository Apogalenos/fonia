namespace Fonia

open Fonia.Patch
open Fonia.Primitives

/// <summary>
/// What a part of a drawn sound is made of.
/// </summary>
type internal Voice =
    | Tone of hertz: float
    | Glide of path: (float * float) list
    | Breath of lowHertz: float * highHertz: float

/// <summary>
/// One part of a drawn sound.
/// </summary>
type internal Part =
    {
        /// What sounds: a steady sine, a sine along a path of seconds and hertz, or noise between two frequencies.
        Voice: Voice
        /// The seconds and the decibels its level passes through; it is silent before the first and after the last.
        Course: (float * float) list
    }

module internal Drawing =

    let private edge = 0.002
    let private decibelsPerOctave = 6.020599913279624

    /// <summary>
    /// The gain of a level in decibels.
    /// </summary>
    /// <param name="decibels">The level.</param>
    /// <returns>The gain, one for nothing.</returns>
    let private gainOf decibels = 10.0 ** (decibels / 20.0)

    /// <summary>
    /// The end of a part: the end of its course and a short fall to silence.
    /// </summary>
    /// <param name="part">The part.</param>
    /// <returns>The seconds.</returns>
    let private endOf part = fst (List.last part.Course) + edge

    /// <summary>
    /// The level of a part over time: straight lines in decibels between the points of its course.
    /// </summary>
    /// <param name="course">The seconds and the decibels.</param>
    /// <returns>The segments, silent before the course and after it.</returns>
    let private levelsOf course =
        let start, first = List.head course
        let stop, last = List.last course
        let rise = max 0.0 (start - edge)

        [ Fonia.Synth.Synth.straight 0.0 rise 0.0 0.0
          Fonia.Synth.Synth.straight rise start 0.0 (gainOf first) ]
        @ (course
           |> List.pairwise
           |> List.map (fun ((from, before), (until, after)) ->
               Fonia.Synth.Synth.exponential from until (gainOf before) ((after - before) / decibelsPerOctave)))
        @ [ Fonia.Synth.Synth.straight stop (stop + edge) (gainOf last) 0.0 ]

    /// <summary>
    /// A sine along a path, its phase at rest until the path begins.
    /// </summary>
    /// <param name="path">The seconds and the hertz, a time given twice being a jump.</param>
    /// <returns>The patch.</returns>
    let private gliding path =
        [ Fonia.Synth.Synth.straight 0.0 (fst (List.head path)) 0.0 0.0 ]
        @ (path
           |> List.pairwise
           |> List.filter (fun ((from, _), (until, _)) -> until > from)
           |> List.map (fun ((from, before), (until, after)) -> Fonia.Synth.Synth.straight from until before after))
        |> List.filter (fun segment -> segment.EndTime > segment.StartTime)
        |> Patch.envelope
        |> Fonia.Synth.Synth.sineAt

    /// <summary>
    /// The patch of one part.
    /// </summary>
    /// <param name="index">The place of the part in its sound, which gives its noise a stream of its own.</param>
    /// <param name="part">The part.</param>
    /// <returns>The patch, with no input and one output.</returns>
    let private partPatch index part =
        let source =
            match part.Voice with
            | Tone hertz -> gliding [ fst (List.head part.Course), hertz; endOf part, hertz ]
            | Glide path -> gliding path
            | Breath(low, high) ->
                Fonia.Synth.Synth.noiseStream 3UL (uint64 index)
                |> Fonia.Effects.Filter.lowPass (Fonia.Synth.Synth.hertz high) 0.7
                |> Fonia.Effects.Filter.lowPass (Fonia.Synth.Synth.hertz high) 0.7
                |> Fonia.Effects.Filter.highPass (Fonia.Synth.Synth.hertz low) 0.7
                |> Fonia.Effects.Filter.highPass (Fonia.Synth.Synth.hertz low) 0.7

        source |> Fonia.Synth.Synth.envelope (levelsOf part.Course)

    /// <summary>
    /// The patch of several parts sounding together.
    /// </summary>
    /// <param name="parts">The parts, at least one.</param>
    /// <returns>The patch, with no input and one output.</returns>
    let patch parts =
        parts
        |> List.mapi partPatch
        |> List.reduce (fun sum next -> sum |> Fonia.Synth.Synth.mix next)

    /// <summary>
    /// The seconds several parts last together.
    /// </summary>
    /// <param name="parts">The parts, at least one.</param>
    /// <returns>The end of the last of them.</returns>
    let length parts = parts |> List.map endOf |> List.max

    /// <summary>
    /// The sound of several parts, which ends by itself.
    /// </summary>
    /// <param name="parts">The parts, at least one.</param>
    /// <returns>The sound.</returns>
    let sound parts = patch parts |> Sound.lasting (length parts * 1.0<s>)
