module Fonia.Phrase.Tests.NumberingTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support

/// <summary>
/// The tempo every phrase of this file is given.
/// </summary>
/// <param name="phrase">The phrase.</param>
/// <returns>The phrase with a tempo of 120 beats a minute.</returns>
let private paced phrase = Phrase.tempo 120.0<bpm> phrase

/// <summary>
/// Instances are numbered by where their notes start, in the order of the engine's events, and notes that start together by the order they are written.
/// </summary>
[<Fact>]
let ``instances are numbered from one by start and then by the order written`` () =
    let phrase =
        Phrase.together
            [ Phrase.shift 1.0<beat> (Phrase.note bell A4 1.0<beat>)
              Phrase.note bell C5 1.0<beat>
              Phrase.note bell E5 1.0<beat> ]
        |> paced

    same [ 1L, 1L; 1L, 2L; 1L, 3L ] (eventsOf phrase |> startsOf)
    same [ 24000L, 1L; 24000L, 2L; 48000L, 3L ] (eventsOf phrase |> releasesOf)

/// <summary>
/// Definitions are numbered by the first start of their sound, not by the place the sound is written.
/// </summary>
[<Fact>]
let ``definitions are numbered by the first start of each sound`` () =
    let phrase =
        Phrase.together
            [ Phrase.shift 2.0<beat> (Phrase.note organ A4 1.0<beat>)
              Phrase.note bell A4 1.0<beat> ]
        |> paced

    same [ 1L, 1L; 2L, 2L ] (eventsOf phrase |> startsOf)
    same [ 1L; 2L ] (compiledOf phrase |> definitionNumbers)

/// <summary>
/// Two sounds that are equal as values share one definition, and two that differ in a stage do not.
/// </summary>
[<Fact>]
let ``a sound equal to another is declared once and a sound that differs is declared again`` () =
    let again = Synth.sine Port.pitch |> Synth.envelope Envelope.pluck
    let slower = Synth.sine Port.pitch |> Synth.envelope { Envelope.pluck with Decay = 0.3<s> }

    let phrase =
        Phrase.after
            [ Phrase.note bell A4 1.0<beat>
              Phrase.note again A4 1.0<beat>
              Phrase.note slower A4 1.0<beat> ]
        |> paced

    same [ 1L, 1L; 1L, 2L; 2L, 3L ] (eventsOf phrase |> startsOf)
    same 2 (compiledOf phrase |> _.Sounds |> List.length)

/// <summary>
/// The copies of a repeat are numbered one after another.
/// </summary>
[<Fact>]
let ``the copies of a repeat are numbered one after another`` () =
    let phrase = Phrase.notes bell [ A4, 1.0<beat>; C5, 1.0<beat> ] |> Phrase.repeat 3 |> paced
    same [ for number in 1L .. 6L -> 1L, number ] (eventsOf phrase |> startsOf)

/// <summary>
/// The numbering does not depend on the tempo nor on the rate, and compiling twice gives the same value.
/// </summary>
[<Fact>]
let ``the numbering is the same at another tempo and at another rate and compiling twice gives the same events`` () =
    let phrase =
        Phrase.together
            [ Phrase.notes organ [ A3, 1.0<beat>; C4, 0.5<beat>; E4, 0.5<beat> ]
              Phrase.at [ 0.5<beat>, Phrase.hit bell C1 ] ]

    let numbering tempo rate =
        Score.compile rate (Phrase.tempo tempo phrase)
        |> Result.defaultWith (fun faults -> failwithf "%A" faults)
        |> fun compiled -> startsOf compiled.Events, definitionNumbers compiled

    same (numbering 120.0<bpm> 48000<Hz>) (numbering 90.5<bpm> 44100<Hz>)
    same (Score.compile 48000<Hz> (paced phrase)) (Score.compile 48000<Hz> (paced phrase))
    same [ 1L, 1L; 2L, 2L; 1L, 3L; 1L, 4L ] (fst (numbering 120.0<bpm> 48000<Hz>))

/// <summary>
/// At one sample the releases of instances that began earlier come first, then the starts, then the releases of notes that begin and end there.
/// </summary>
[<Fact>]
let ``at one sample the earlier releases come first, then the starts, then the releases of notes that end where they begin`` () =
    let phrase =
        Phrase.after [ Phrase.note bell A4 1.0<beat>; Phrase.note bell C5 0.0<beat>; Phrase.note bell E5 1.0<beat> ]
        |> paced

    let order =
        eventsOf phrase
        |> List.map (fun { Fonia.Engine.Timed.When = moment; What = what } ->
            match moment, what with
            | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.StartInstance(_, Fonia.Engine.InstanceId instance, _)) ->
                at / 1L<Fonia.Primitives.sample>, "start", instance
            | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.ReleaseInstance(Fonia.Engine.InstanceId instance)) ->
                at / 1L<Fonia.Primitives.sample>, "release", instance
            | Fonia.Engine.OnClock _, Fonia.Engine.Direct _
            | Fonia.Engine.OnClock _, Fonia.Engine.RampOver _
            | Fonia.Engine.OnClock _, Fonia.Engine.PlacedStart _
            | Fonia.Engine.OnClock _, Fonia.Engine.PlaceMove _
            | Fonia.Engine.OnClock _, Fonia.Engine.PlaceGlide _
            | Fonia.Engine.InSeconds _, _ -> failwith "an event not on the clock")

    same
        [ 0L, "start", 1L
          24000L, "release", 1L
          24000L, "start", 2L
          24000L, "start", 3L
          24000L, "release", 2L
          48000L, "release", 3L ]
        order

/// <summary>
/// A setting of the pitch port replaces the pitch the note gives.
/// </summary>
[<Fact>]
let ``a setting of the pitch port replaces the pitch of the note`` () =
    let phrase = Phrase.note plain A4 1.0<beat> |> Phrase.setting Port.pitch 220.0<Hz> |> paced

    same
        [ startedAt 0 1 1 [ "pitch", 220.0 ]; releasedAt 24000 1 ]
        (eventsOf phrase)
