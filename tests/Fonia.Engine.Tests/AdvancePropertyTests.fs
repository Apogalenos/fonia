module Fonia.Engine.Tests.AdvancePropertyTests

open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

let private total = 8000

/// <summary>
/// What an engine holds apart from the events not yet applied: an event delivered after the last sound call is still pending in the first run and is not in the journal.
/// </summary>
/// <param name="engine">The engine.</param>
/// <returns>The clock, the version each definition starts with and the instances.</returns>
let private withoutPending engine =
    let clock, _, current, instances = factsOf engine
    clock, current, instances

let private anyTimed =
    gen {
        let! time = Gen.choose (0, 7000)
        let! identity = Gen.choose (1, 4)
        let! kind = Gen.choose (0, 11)
        let! pitch = Gen.elements [ 220.0; 330.0; 440.5; 880.25 ]
        let! level = Gen.elements [ 0.25; 0.5; 1.0 ]
        let! length = Gen.choose (0, 2500)

        let event =
            match kind with
            | 0
            | 1 -> Score.start 1 identity [ "pitch", pitch; "level", level ]
            | 2 -> Score.start 3 identity [ "level", level ]
            | 3 -> Score.set identity "pitch" pitch
            | 4 -> Score.ramp identity "pitch" pitch (int64 length * 1L<sample>)
            | 5 -> Score.ramp identity "level" level (int64 length * 1L<sample>)
            | 6
            | 7 -> Score.release identity
            | 8 -> Score.replace 1 2
            | 9 -> Score.set identity "pitch" 30000.0
            | 10 -> Score.set identity "detune" 1.0
            | _ -> Score.start 99 identity []

        return Score.at (int64 time * 1L<sample>) event
    }

let private anyScore = Gen.listOf anyTimed |> Gen.map (List.truncate 14)

let private anyLengths =
    Gen.listOf (Gen.choose (0, total))
    |> Gen.map (fun points ->
        let sorted = 0 :: (points |> List.truncate 5 |> List.sort) @ [ total ]
        sorted |> List.pairwise |> List.map (fun (before, after) -> after - before))

let private anyCase = Gen.zip3 anyScore anyLengths (Gen.choose (1, 3))

/// <summary>
/// The engine and buffers of a generated case.
/// </summary>
/// <param name="voices">The capacity.</param>
/// <returns>The engine and the buffers.</returns>
let private fresh voices =
    let engine = engineOf voices 200
    engine, lentFor total engine

/// <summary>
/// Any cut of the calls of a score whose events are all delivered first gives the same samples, the same journal and the same final engine.
/// </summary>
[<Property(MaxTest = 120)>]
let ``any cut of the calls gives the same samples journal and final engine`` () =
    Prop.forAll (Arb.fromGen anyCase) (fun (timed, lengths, voices) ->
        let engine, lent = fresh voices
        let events = ScoreSupport.scheduled timed
        let whole = play lent engine (deliveredFirst events [ total ])
        let cut = play lent engine (deliveredFirst events lengths)

        patternsOf whole.Heard = patternsOf cut.Heard
        && whole.Recorded = cut.Recorded
        && factsOf whole.Ended = factsOf cut.Ended
        && futureOf lent whole.Ended = futureOf lent cut.Ended)

/// <summary>
/// Replaying the journal of a score, whatever the calls it was delivered between, gives the same samples and the same journal with each requested sample the effective one.
/// </summary>
[<Property(MaxTest = 120)>]
let ``replay from the journal gives the same bits however the events were delivered`` () =
    let deliveredBetween = Gen.zip anyCase (Gen.listOf (Gen.choose (0, 6)))

    Prop.forAll (Arb.fromGen deliveredBetween) (fun ((timed, lengths, voices), slots) ->
        let engine, lent = fresh voices
        let events = ScoreSupport.scheduled timed
        let slotOf index = (List.tryItem index slots |> Option.defaultValue 0) % List.length lengths

        let commands =
            lengths
            |> List.mapi (fun call length ->
                (events |> List.indexed |> List.filter (fun (index, _) -> slotOf index = call) |> List.map (snd >> Deliver))
                @ [ Advance(int64 length * 1L<sample>) ])
            |> List.concat

        let first = play lent engine commands
        let replayed = Journal.replay { Entries = first.Recorded } |> Pending.toList
        let again = play lent engine (deliveredFirst replayed [ total ])

        patternsOf first.Heard = patternsOf again.Heard
        && List.map (lineOf false) first.Recorded = List.map (lineOf true) again.Recorded
        && withoutPending first.Ended = withoutPending again.Ended)

/// <summary>
/// An engine kept in the middle continues to the same end however often it is continued, and the call leaves the engine it was given as it was.
/// </summary>
[<Property(MaxTest = 120)>]
let ``an engine kept in the middle continues to the same end and is not changed by a call`` () =
    Prop.forAll (Arb.fromGen (Gen.zip anyCase (Gen.choose (0, total)))) (fun ((timed, _, voices), middle) ->
        let engine, lent = fresh voices
        let events = ScoreSupport.scheduled timed
        let whole = play lent engine (deliveredFirst events [ total ])
        let half = play lent engine (deliveredFirst events [ middle ])
        let kept = factsOf half.Ended
        let keptFuture = futureOf lent half.Ended
        let rest = total - middle
        let again = play lent half.Ended [ Advance(int64 rest * 1L<sample>) ]
        let twice = play lent half.Ended [ Advance(int64 rest * 1L<sample>) ]

        patternsOf (Array.append half.Heard again.Heard) = patternsOf whole.Heard
        && patternsOf again.Heard = patternsOf twice.Heard
        && factsOf again.Ended = factsOf whole.Ended
        && kept = factsOf half.Ended
        && keptFuture = futureOf lent half.Ended)

/// <summary>
/// The generator reaches every reason of refusal, a steal, a releasing instance and a replace.
/// </summary>
[<Fact>]
let ``the generator reaches every reason a steal a release and a replace`` () =
    let cases = Gen.sample 200 anyCase |> List.ofArray

    let played =
        cases
        |> List.map (fun (timed, _, voices) ->
            let engine, lent = fresh voices
            play lent engine (deliveredFirst (ScoreSupport.scheduled timed) [ total ]))

    let entries = played |> List.collect _.Recorded

    let reasons =
        entries
        |> List.choose (fun entry ->
            match entry with
            | Refused(_, reason) -> Some reason
            | Applied _ -> None
            | Stole(_, _) -> None
            | Admitted _ -> None
            | AdmissionRefused _ -> None
            | Withdrew(_, _) -> None)
        |> List.distinct

    for reason in [ Reason.UnknownInstance; Reason.UnknownParameter; Reason.OutOfRange; Reason.DuplicateIdentity; Reason.UnknownDefinition; Reason.NotSounding ] do
        same true (List.contains reason reasons)

    same true (entries |> List.exists (fun entry -> match entry with Stole(_, _) -> true | Applied _ -> false | Refused(_, _) -> false | Admitted _ -> false | AdmissionRefused _ -> false | Withdrew _ -> false))
    same true (entries |> List.exists (fun entry -> match entry with Applied landed -> (match landed.Effective.Event with ReplaceDefinition _ -> true | StartInstance _ -> false | SetParameter _ -> false | RampParameter _ -> false | ReleaseInstance _ -> false | StartPlaced _ -> false | SetPlace _ -> false | RampPlace _ -> false | SendFlow _ -> false | DeclareBus _ -> false | RemoveModulation _ -> false | RouteInstance _ -> false | RemoveBus _ -> false | WithdrawPending _ -> false | SetLevel _ -> false | RampLevel _ -> false) | Refused(_, _) -> false | Stole(_, _) -> false | Admitted _ -> false | AdmissionRefused _ -> false | Withdrew _ -> false))
