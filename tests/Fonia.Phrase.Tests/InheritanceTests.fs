module Fonia.Phrase.Tests.InheritanceTests

open Xunit
open Fonia
open Fonia.Music
open Fonia.Phrase.Tests.Support

module Old = Fonia.Engine.Score

let private vibrato = Layer.named "vibrato"

let private key = { Fonia.Engine.DefinitionKey.Id = Fonia.Engine.DefinitionId 1L; Fonia.Engine.DefinitionKey.Version = 1 }

/// <summary>
/// The typed port of the engine for a name in hertz, declared for the first definition.
/// </summary>
/// <param name="name">The name of the port.</param>
/// <returns>The port.</returns>
let private hertzPort name = Fonia.Engine.Port.hertz key name

/// <summary>
/// An event written by hand at a sample.
/// </summary>
/// <param name="sample">The sample.</param>
/// <param name="event">The event.</param>
/// <returns>The timed event.</returns>
let private handAt sample event = Old.at (sample * 1L<Fonia.Primitives.sample>) event

/// <summary>
/// The arguments of a note at its pitch, written by hand with the older vocabulary.
/// </summary>
/// <param name="note">The note.</param>
/// <returns>The one setting, pitch in hertz.</returns>
let private pitched note =
    [ "pitch", Note.frequency Tuning.standard note / 1.0<Hz> ]

/// <summary>
/// The bend of twelve cents of a sine of five hertz, as the older vocabulary writes it for an instance.
/// </summary>
/// <param name="instance">The instance.</param>
/// <returns>The event.</returns>
let private bendOf instance =
    let cents = Fonia.Flow.Flow.scale 12.0<cent> (Fonia.Flow.Flow.sine 5.0<Hz>)

    match Fonia.Flow.Flow.ratioIn 1200.0<cent> cents with
    | Ok ratio -> Old.sendRatio (hertzPort "pitch") instance (Fonia.Engine.LayerName "vibrato") ratio
    | Error fault -> failwithf "the octave of twelve hundred cents was refused: %A" fault

/// <summary>
/// The removal of the vibrato as the older vocabulary writes it for an instance.
/// </summary>
/// <param name="instance">The instance.</param>
/// <returns>The event.</returns>
let private removalOf instance =
    Old.removeModulation (hertzPort "pitch") instance (Fonia.Engine.LayerName "vibrato")

/// <summary>
/// The flow events of a compiled phrase, with the sample and the instance of each.
/// </summary>
/// <param name="phrase">The phrase, with its tempo.</param>
/// <returns>The sample, the instance, the layer and the expression of each.</returns>
let private flowsOf phrase =
    eventsOf phrase
    |> List.choose (fun { When = moment; What = what } ->
        match moment, what with
        | Fonia.Engine.OnClock at, Fonia.Engine.Direct(Fonia.Engine.SendFlow(Fonia.Engine.InstanceId instance, _, layer, expression, _, _)) ->
            Some(at / 1L<Fonia.Primitives.sample>, instance, layer, expression)
        | _ -> None)

/// <summary>
/// The value of an expression at a sample after the one it starts at, as the flow library evaluates it at 48000 hertz.
/// </summary>
/// <param name="expression">The expression.</param>
/// <param name="sample">The sample counted from the start of the flow.</param>
/// <returns>The value.</returns>
let private valueOf expression sample =
    match Fonia.Primitives.SampleRate.create 48000 |> Result.mapError (sprintf "%A") |> Result.bind (fun hertz -> Fonia.Flow.Plan.compile hertz expression |> Result.mapError (sprintf "%A")) with
    | Ok plan -> float (Fonia.Flow.Evaluation.valueAt plan (Fonia.Flow.Evaluation.scratch plan 1) 0L sample)
    | Error text -> failwith text

/// <summary>
/// A layer stands: a note that begins after the bend inherits it at its own start, one that begins at the removal inherits it and has it removed in the same sample, and one that begins after the removal gets nothing.
/// </summary>
[<Fact>]
let ``a layer stands until it is taken away and later notes inherit it at their starts`` () =
    let phrase =
        [ A4, 1.0<beat>; C5, 1.0<beat>; E5, 1.0<beat>; D5, 1.0<beat>; G5, 1.0<beat> ]
        |> Phrase.notes organ
        |> Phrase.steer
            [ 1.0<beat>, Steer.bend Port.pitch vibrato (Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>)
              3.0<beat>, Steer.unmodulate Port.pitch vibrato ]
        |> Phrase.tempo 120.0<bpm>

    same
        [ startedAt 0 1 1 (pitched A4)
          releasedAt 24000 1
          startedAt 24000 1 2 (pitched C5)
          handAt 24000 (bendOf 2)
          releasedAt 48000 2
          startedAt 48000 1 3 (pitched E5)
          handAt 48000 (bendOf 3)
          releasedAt 72000 3
          startedAt 72000 1 4 (pitched D5)
          handAt 72000 (bendOf 4)
          handAt 72000 (removalOf 4)
          releasedAt 96000 4
          startedAt 96000 1 5 (pitched G5)
          releasedAt 120000 5 ]
        (eventsOf phrase)

/// <summary>
/// A removal that no note holds or would inherit stays a fault, and a note that starts on an act's beat gets the act once.
/// </summary>
[<Fact>]
let ``a removal nobody holds is a fault and a note on the act's beat gets the act once`` () =
    let part = [ A4, 1.0<beat>; C5, 1.0<beat> ] |> Phrase.notes organ

    let removed =
        part
        |> Phrase.steer [ 1.0<beat>, Steer.unmodulate Port.pitch vibrato ]
        |> Phrase.tempo 120.0<bpm>

    same [ PhraseFault.UnmodulateOfNothing(1.0<beat>, "pitch", vibrato) ] (match Score.compile rate removed with Error faults -> faults | Ok _ -> [])

    let once =
        part
        |> Phrase.steer [ 1.0<beat>, Steer.set Port.cutoff 800.0<Hz> ]
        |> Phrase.tempo 120.0<bpm>

    same [ 24000L, 2L ] (flowsOf once |> List.map (fun (at, instance, _, _) -> at, instance))

/// <summary>
/// Two notes that overlap do not share the modulator's phase: each has its own sine from its own start. Worked by hand: a sine of five hertz is at its crest 0.05 seconds after the flow starts, 2400 samples, and at its trough at 0.15; the first note, started at sample zero, is at 0.55 seconds when the second, started at 24000, is 0.05 seconds in.
/// </summary>
[<Fact>]
let ``two overlapping notes each have their own phase of the modulator`` () =
    let phrase =
        Phrase.together [ Phrase.note organ A4 2.0<beat>; Phrase.note organ C5 2.0<beat> |> Phrase.shift 1.0<beat> ]
        |> Phrase.steer [ 0.0<beat>, Steer.bend Port.pitch vibrato (Flow.sine 5.0<Hz> |> Flow.scale 12.0<cent>) ]
        |> Phrase.tempo 120.0<bpm>

    match flowsOf phrase with
    | [ firstAt, 1L, _, first; secondAt, 2L, _, second ] ->
        same (0L, 24000L) (firstAt, secondAt)
        same first (match second with Fonia.Flow.Expression.TwoToThe(_, _) -> first | other -> other)
        let ofCents expression = match expression with Fonia.Flow.Expression.TwoToThe(cents, _) -> cents | other -> other
        let atSecond = 24000L + 2400L
        let crest = valueOf (ofCents second) 2400L
        let trough = valueOf (ofCents first) atSecond
        same true (abs (crest - 12.0) < 1e-3)
        same true (abs (trough + 12.0) < 1e-3)
    | other -> Assert.Fail $"unexpected flows: %A{other}"

/// <summary>
/// The act of a move of the cut-off from a thousand to four thousand hertz over four beats with an ease.
/// </summary>
/// <param name="ease">The ease of the move.</param>
/// <returns>The act.</returns>
let private cutoffMove ease =
    Steer.towards Port.cutoff (Flow.between 1000.0<Hz> 4000.0<Hz> |> Flow.lastingBeats 4.0<beat> |> Flow.ease ease)

let private fiveNotes =
    [ A4, 1.0<beat>; C5, 1.0<beat>; E5, 1.0<beat>; D5, 1.0<beat>; G5, 1.0<beat> ]
    |> Phrase.notes organ

/// <summary>
/// A move that begins at a given value reaches a later note as the original curve's value at its start, moved to the aim over what remains: for a straight ease this is the original curve's tail, within four units in the last place of 4000, 0.002 hertz; a note that starts at or after the end gets a plain set to the aim.
/// </summary>
/// <remarks>
/// The bound: every value is below 4096, where a single-precision number is a multiple of 2^-12 = 0.000244 hertz apart at most 0.000488; the original value is one rounded evaluation and the tail another, so four steps, 0.002, cover both.
/// </remarks>
[<Fact>]
let ``a straight move reaches a later note as the tail of the original curve`` () =
    let phrase = fiveNotes |> Phrase.steer [ 0.0<beat>, cutoffMove Ease.linear ] |> Phrase.tempo 120.0<bpm>
    let flows = flowsOf phrase
    same [ 0L; 24000L; 48000L; 72000L; 96000L ] (flows |> List.map (fun (at, _, _, _) -> at))

    let original =
        let _, _, _, expression = List.head flows
        expression

    let _, _, _, inherited = flows[2]
    same (Fonia.Flow.Flow.expression (Fonia.Flow.Flow.between 2500.0<Hz> 4000.0<Hz> 1.0<s> Fonia.Flow.Ease.linear)) inherited

    for offset in [ 0L; 1L; 12000L; 24000L; 47999L; 48000L ] do
        same true (abs (valueOf original (48000L + offset) - valueOf inherited offset) <= 0.002)

    let _, _, _, atTheEnd = flows[4]
    same (Fonia.Flow.Flow.expression (Fonia.Flow.Flow.constant 4000.0<Hz>)) atTheEnd

/// <summary>
/// A smooth move reaches a later note as a new smooth move from the original value at its start over what remains, which is not the tail of the original curve: a note that starts midway through eases in again. By hand: the original at 1 second is 2500 hertz, and at 1.5 seconds smooth 0.75 is 0.84375, 1000 plus 3000 times that, 3531.25; the later note, from 2500 to 4000 over one second smooth, is at 2500 plus 1500 times 0.5, 3250 hertz, half a second in.
/// </summary>
[<Fact>]
let ``a smooth move reaches a later note as a new smooth move over what remains`` () =
    let phrase = fiveNotes |> Phrase.steer [ 0.0<beat>, cutoffMove Ease.smooth ] |> Phrase.tempo 120.0<bpm>
    let flows = flowsOf phrase
    let _, _, _, original = List.head flows
    let _, _, _, inherited = flows[2]
    same (Fonia.Flow.Flow.expression (Fonia.Flow.Flow.between 2500.0<Hz> 4000.0<Hz> 1.0<s> Fonia.Flow.Ease.smooth)) inherited
    same true (abs (valueOf original 72000L - 3531.25) <= 0.002)
    same true (abs (valueOf inherited 24000L - 3250.0) <= 0.002)
    same true (abs (valueOf original 48000L - 2500.0) <= 0.002)
    same true (abs (valueOf inherited 0L - 2500.0) <= 0.002)

/// <summary>
/// A move from where the parameter is reaches a later note as a move from its own value to the same aim arriving at the same end beat: the length is the exact seconds remaining.
/// </summary>
[<Fact>]
let ``a move from now reaches a later note over the exact time that remains`` () =
    let move = Steer.towards Port.cutoff (Flow.towards 4000.0<Hz> |> Flow.lastingBeats 4.0<beat> |> Flow.ease Ease.smooth)
    let phrase = fiveNotes |> Phrase.steer [ 0.0<beat>, move ] |> Phrase.tempo 120.0<bpm>
    let flows = flowsOf phrase
    let _, _, _, inherited = flows[3]
    same (Fonia.Flow.Flow.expression (Fonia.Flow.Flow.fromNow 4000.0<Hz> 0.5<s> Fonia.Flow.Ease.smooth)) inherited

/// <summary>
/// A note that starts later inherits the base the last act of its port set, and an act that replaces another of the same port and layer replaces what is inherited.
/// </summary>
[<Fact>]
let ``the last act of a port is the one a later note inherits`` () =
    let phrase =
        fiveNotes
        |> Phrase.steer
            [ 0.0<beat>, Steer.set Port.cutoff 800.0<Hz>
              1.0<beat>, Steer.set Port.cutoff 900.0<Hz> ]
        |> Phrase.tempo 120.0<bpm>

    same
        [ 0L, 1L, 800.0; 24000L, 2L, 900.0; 48000L, 3L, 900.0; 72000L, 4L, 900.0; 96000L, 5L, 900.0 ]
        (flowsOf phrase
         |> List.map (fun (at, instance, _, expression) -> at, instance, valueOf expression 0L))
