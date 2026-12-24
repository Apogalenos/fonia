namespace Fonia

open Fonia.Instruments.Signal
open Fonia.Instruments.Voice
open Fonia.Instruments.Performing
open Fonia.Instruments.Grand
open Fonia.Instruments.Electric
open Fonia.Instruments.Timbres
open Fonia.Instruments.Guitar
open Fonia.Instruments.Hands
open Fonia.Instruments.Drumkit
open Fonia.Instruments.Fingerstyle

module Acoustic =

    /// <summary>
    /// The samples at the level of the accepted sound, held below full scale, with soft ends.
    /// </summary>
    /// <param name="level">The gain of the accepted phrase.</param>
    /// <param name="samples">The samples.</param>
    /// <returns>The one channel.</returns>
    let private levelled level samples =
        let gain = min level (0.89 / peakOf samples)
        let count = Array.length samples

        [| samples |> Array.mapi (fun index x -> x * gain * smooth (float index / 48.0) * smooth (float (count - index) / 4800.0)) |]

    /// <summary>
    /// The gestures of a list of notes: a joined note continues the gesture before it.
    /// </summary>
    /// <param name="notes">The strokes with their slides.</param>
    /// <returns>The gestures, in order.</returns>
    let private gesturesOf notes =
        notes
        |> List.fold
            (fun made (struck, slide) ->
                let next = tone struck.Midi struck.Held (ValueOption.defaultValue 0.0 slide) struck.Strength

                match slide, made with
                | ValueSome _, latest :: earlier -> { latest with Tones = latest.Tones @ [ next ] } :: earlier
                | ValueSome _, []
                | ValueNone, _ -> { Begins = struck.Onset; Tones = [ { next with Slide = 0.0 } ] } :: made)
            []
        |> List.rev

    /// <summary>
    /// The strings and frets a hand takes for a list of notes.
    /// </summary>
    /// <param name="strokes">The strokes.</param>
    /// <returns>The plucks, in the order of the strokes.</returns>
    /// <remarks>Notes are placed in the order of their onsets, on a string that is silent when there is one, at the lowest fret.</remarks>
    let private fingered strokes =
        let opens = steelSet |> List.map _.Open

        let place (busy, chosen) (index, { Midi = midi; Onset = onset; Held = held; Strength = strength }) =
            let on, fret, _ =
                opens
                |> List.mapi (fun on note -> on, int (midi - note), struct (Map.tryFind on busy |> Option.exists (fun until -> until > onset), int (midi - note)))
                |> List.filter (fun (_, fret, _) -> fret >= 0 && fret <= 19)
                |> List.minBy (fun (_, _, rank) -> rank)

            Map.add on (onset + held) busy,
            Map.add index { On = on; Fret = fret; Onset = onset; Lasts = held; Force = strength } chosen

        strokes
        |> List.indexed
        |> List.sortBy (fun (_, { Stroke.Onset = onset }) -> onset)
        |> List.fold place (Map.empty, Map.empty)
        |> snd
        |> Map.toList
        |> List.map snd

    /// <summary>
    /// The steel guitar's channel for a score.
    /// </summary>
    /// <param name="squeaks">The slides of a hand: the second and the string.</param>
    /// <param name="score">The plucks and the strings kept quiet.</param>
    /// <returns>The one channel at its level.</returns>
    let internal guitarPlayed squeaks score =
        match score.Notes with
        | [] -> [| [||] |]
        | _ -> playedAlive alive squeaks 0.2 score |> placedIn 0.10 |> levelled 17.00008637053112

    /// <summary>
    /// A struck or plucked instrument with a body.
    /// </summary>
    /// <param name="level">The gain of the accepted phrase.</param>
    /// <param name="resonator">The body, strings and room.</param>
    /// <param name="voice">What is struck.</param>
    /// <param name="alone">Whether it is a single note heard alone.</param>
    /// <param name="notes">The strokes with their slides.</param>
    /// <returns>The performance of notes.</returns>
    let private plucked level resonator voice alone _ notes =
        performed resonator alone (struckNote voice) (notes |> List.map fst) |> levelled level

    /// <summary>
    /// A bowed or blown instrument with a body.
    /// </summary>
    /// <param name="level">The gain of the accepted phrase.</param>
    /// <param name="resonator">The body, strings and room.</param>
    /// <param name="voice">What is bowed or blown.</param>
    /// <param name="alone">Whether it is a single note heard alone.</param>
    /// <param name="notes">The strokes with their slides.</param>
    /// <returns>The performance of notes.</returns>
    let private sustained level resonator voice alone _ notes =
        performed resonator alone (heldGesture voice) (gesturesOf notes) |> levelled level

    /// <summary>
    /// A grand piano with its pedal and its surroundings.
    /// </summary>
    /// <param name="level">The gain of the accepted phrase.</param>
    /// <param name="wires">The strings and hammers.</param>
    /// <param name="surroundings">The body and the space.</param>
    /// <param name="pedals">The times the pedal is down.</param>
    /// <param name="notes">The strokes with their slides.</param>
    /// <returns>The performance of notes.</returns>
    let private grand level wires surroundings _ pedals notes =
        match notes with
        | [] -> [| [||] |]
        | _ ->
            let down = pedals |> List.map (fun struct (down, up) -> { Down = down; Up = up })

            grandPiano { pianoVoice with Vibrator = Hammered wires } surroundings down (List.map fst notes)
            |> levelled level

    /// <summary>
    /// The grand piano whose wood is heard note by note.
    /// </summary>
    /// <param name="level">The gain of the accepted phrase.</param>
    /// <param name="pedals">The times the pedal is down.</param>
    /// <param name="notes">The strokes with their slides.</param>
    /// <returns>The one channel.</returns>
    let private shaded level _ pedals notes =
        match notes with
        | [] -> [| [||] |]
        | _ ->
            let down = pedals |> List.map (fun struct (down, up) -> { Down = down; Up = up })

            shadedGrandPiano down (List.map fst notes) |> levelled level

    /// <summary>
    /// An instrument made from the whole row of its notes at once.
    /// </summary>
    /// <param name="level">The gain of the accepted phrase.</param>
    /// <param name="sounds">The samples of a row of notes.</param>
    /// <param name="notes">The strokes with their slides.</param>
    /// <returns>The performance of notes.</returns>
    let private rowed level sounds _ _ notes =
        match notes with
        | [] -> [| [||] |]
        | _ -> sounds (List.map fst notes) |> levelled level

    /// <summary>
    /// The electric bass: the plucked synth bass for its depth, and over it a string under a finger.
    /// </summary>
    /// <param name="notes">The strokes with their slides.</param>
    /// <returns>The one channel.</returns>
    /// <remarks>The lowest string is an E, so the string plays the four notes under it an octave higher.</remarks>
    let private basslined _ _ notes =
        match notes with
        | [] -> [| [||] |]
        | _ ->
            let strokes = notes |> List.map fst
            let deep = strokes |> List.map (fun stroke -> { stroke with Strength = min 1.0 (stroke.Strength / 0.77) }, ValueNone)

            let finger =
                strokes
                |> List.map (fun stroke -> { stroke with Midi = (match stroke.Midi < 28.0 with | true -> stroke.Midi + 12.0 | false -> stroke.Midi) })
                |> fingerLine fingeredBass
                |> highPass 150.0
                |> highPass 150.0
                |> louder 0.5

            Synths.pluckedBass.Perform false [] deep |> Array.map (together finger >> louder -0.3999) |> belowFullScale

    /// <summary>
    /// An acoustic instrument at middle C.
    /// </summary>
    /// <param name="title">The name in words.</param>
    /// <param name="lowest">The lowest note number.</param>
    /// <param name="highest">The highest note number.</param>
    /// <param name="perform">The performance of notes.</param>
    /// <returns>The instrument.</returns>
    let private instrument title lowest highest perform =
        { Title = title
          Lowest = lowest
          Highest = highest
          Home = 60
          HomeSeconds = 1.0
          Touch = 0.7
          Pedals = []
          Perform = perform }

    let acousticGrandPiano =
        instrument "Acoustic Grand Piano" 21 108 (shaded 0.4897088535674443)

    let acousticGrandPianoDark =
        instrument "Acoustic Grand Piano (dark)" 21 108 (grand 0.4205891082562957 heavierWires calmerAround)

    let brightAcousticPiano =
        instrument "Bright Acoustic Piano" 21 108 (rowed 1.1125854260032528 brightAcousticPiano)

    let electricGrandPiano =
        instrument "Electric Grand Piano" 21 108 (rowed 0.7860060179224889 electricGrandPiano)

    let electricPiano1 = instrument "Electric Piano 1" 28 103 (rowed 1.0353008752801147 electricPiano1)

    let marimba = instrument "Marimba" 36 96 (plucked 0.38916722340259063 marimbaBody marimbaVoice)

    let acousticGuitarNylon =
        instrument "Acoustic Guitar (nylon)" 40 83 (plucked 1.2379431436116233 nylonBody nylonVoice)

    let acousticGuitarSteel =
        instrument "Acoustic Guitar (steel)" 40 83 (fun _ _ notes -> guitarPlayed [] { Notes = fingered (List.map fst notes); Quiet = [] })

    let electricBassFinger =
        { instrument "Electric Bass (finger)" 24 63 basslined with
            Home = 33
            Touch = 0.77 }

    let cello = instrument "Cello" 36 81 (sustained 0.3241972690628266 celloBody celloVoice)

    let clarinet = instrument "Clarinet" 50 91 (sustained 0.3296392849205707 clarinetBody clarinetVoice)

    let flute = instrument "Flute" 59 96 (sustained 0.26836020248264664 fluteBody fluteVoice)

    let all =
        [ acousticGrandPiano
          acousticGrandPianoDark
          brightAcousticPiano
          electricGrandPiano
          electricPiano1
          marimba
          acousticGuitarNylon
          acousticGuitarSteel
          electricBassFinger
          cello
          clarinet
          flute ]
