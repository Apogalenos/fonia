module Fonia.Engine.Tests.PlacedScoreTests

open System
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// The script of a placed score, the engine it names and buffers for all of it.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The script, the engine and the buffers.</returns>
let private scriptOf name =
    let script = read keyOfLabel name
    same 48000 script.ScriptRate
    let engine = engineForScript script
    script, engine, lentFor (totalOf script) engine

/// <summary>
/// Checks the samples of a placed score: the stored bed, one channel, bit for bit.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <param name="heard">The samples the engine gave.</param>
let private checkSamples name heard = sameSamples (storedSamplesOf name) heard

/// <summary>
/// A stored placed score gives its frames bit for bit and its journal entry for entry.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
[<InlineData("placed-onechannel")>]
let ``a stored placed score gives its frames bit for bit and its journal entry for entry`` name =
    let script, engine, lent = scriptOf name
    let played = play lent engine script.ScriptCommands
    same (totalOf script) (Array.length played.Heard)
    checkSamples name played.Heard
    same (storedJournalOf name |> List.map byName) (played.Recorded |> List.map (lineOf true >> byName))

/// <summary>
/// Any cut of the calls of a placed score gives the stored frames, journal and final engine.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
[<InlineData("placed-onechannel")>]
let ``any cut of the calls of a placed score gives the stored frames, journal and final engine`` name =
    let script, engine, lent = scriptOf name
    let total = totalOf script
    let events = delivered script
    let whole = play lent engine (deliveredFirst events [ total ])
    checkSamples name whole.Heard
    same (storedJournalOf name |> List.map byName) (whole.Recorded |> List.map (lineOf true >> byName))

    let cuts =
        [ [ total ]
          [ 1; total - 1 ]
          [ total / 3; 0; total - total / 3 ]
          [ 63; 64; 65; total - 192 ]
          List.replicate (total / 4096) 4096 @ [ total % 4096 ]
          List.replicate total 1 |> List.truncate 300 |> fun ones -> ones @ [ total - 300 ] ]

    for lengths in cuts do
        let cut = play lent engine (deliveredFirst events lengths)
        sameSamples whole.Heard cut.Heard
        same (storedJournalOf name |> List.map byName) (cut.Recorded |> List.map (lineOf true >> byName))
        same (factsOf whole.Ended) (factsOf cut.Ended)
        same (futureOf lent whole.Ended) (futureOf lent cut.Ended)

/// <summary>
/// Replaying the journal of a placed score gives its frames and its journal.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("placed-chord")>]
[<InlineData("placed-glide")>]
[<InlineData("placed-steals")>]
[<InlineData("placed-onechannel")>]
let ``replaying the journal of a placed score gives its frames and its journal`` name =
    let script, engine, lent = scriptOf name
    let first = play lent engine script.ScriptCommands
    checkSamples name first.Heard
    let events = Journal.replay { Entries = first.Recorded } |> Pending.toList
    let total = totalOf script

    for lengths in [ [ total ]; [ 4096; total - 4096 ]; [ 1; total - 1 ] ] do
        let again = play lent engine (deliveredFirst events lengths)
        sameSamples first.Heard again.Heard
        same (storedJournalOf name |> List.map byName) (again.Recorded |> List.map (lineOf true >> byName))
        same (first.Recorded |> List.map (lineOf false)) (again.Recorded |> List.map (lineOf true))

/// <summary>
/// The instance an event is about, when it is about one.
/// </summary>
/// <param name="event">The event.</param>
/// <returns>The instance, or nothing for a replacement of a definition.</returns>
let private instanceOf event =
    match event with
    | StartInstance(_, instance, _) -> Some instance
    | StartPlaced(_, instance, _, _) -> Some instance
    | SetParameter(instance, _, _) -> Some instance
    | RampParameter(instance, _, _, _) -> Some instance
    | SetPlace(instance, _) -> Some instance
    | RampPlace(instance, _, _) -> Some instance
    | ReleaseInstance instance -> Some instance
    | SendFlow(instance, _, _, _, _, _) -> Some instance
    | RouteInstance(instance, _) -> Some instance
    | DeclareBus(_, _, _) -> None
    | RemoveBus _ -> None
    | RemoveModulation(instance, _, _) -> Some instance
    | WithdrawPending _ -> None
    | SetLevel(_, _) -> None
    | RampLevel(_, _, _) -> None
    | ReplaceDefinition(_, _) -> None

/// <summary>
/// An event as the same event of an instance with no place.
/// </summary>
/// <param name="event">The event.</param>
/// <returns>The event; a start with a place starts with none.</returns>
let private unplaced event =
    match event with
    | StartPlaced(definition, instance, arguments, _) -> StartInstance(definition, instance, arguments)
    | StartInstance(_, _, _) -> event
    | SetParameter(_, _, _) -> event
    | RampParameter(_, _, _, _) -> event
    | SetPlace(_, _) -> event
    | RampPlace(_, _, _) -> event
    | ReleaseInstance _ -> event
    | SendFlow(_, _, _, _, _, _) -> event
    | RouteInstance(_, _) -> event
    | DeclareBus(_, _, _) -> event
    | RemoveBus _ -> event
    | RemoveModulation(_, _, _) -> event
    | WithdrawPending _ -> event
    | SetLevel(_, _) -> event
    | RampLevel(_, _, _) -> event
    | ReplaceDefinition(_, _) -> event

/// <summary>
/// The place a start gives, when it gives one.
/// </summary>
/// <param name="event">The event.</param>
/// <returns>The place.</returns>
let private startPlace event =
    match event with
    | StartPlaced(_, _, _, place) -> Some place
    | StartInstance(_, _, _) -> None
    | SetParameter(_, _, _) -> None
    | RampParameter(_, _, _, _) -> None
    | SetPlace(_, _) -> None
    | RampPlace(_, _, _) -> None
    | ReleaseInstance _ -> None
    | SendFlow(_, _, _, _, _, _) -> None
    | RouteInstance(_, _) -> None
    | DeclareBus(_, _, _) -> None
    | RemoveBus _ -> None
    | RemoveModulation(_, _, _) -> None
    | WithdrawPending _ -> None
    | SetLevel(_, _) -> None
    | RampLevel(_, _, _) -> None
    | ReplaceDefinition(_, _) -> None

/// <summary>
/// One instance of a script rendered alone in an engine of one channel.
/// </summary>
/// <param name="script">The script.</param>
/// <param name="identity">The number of the instance.</param>
/// <returns>Its samples, the sample it starts at and the place it started at.</returns>
let private singleRender script identity =
    let mine =
        delivered script
        |> List.filter (fun scheduled -> instanceOf scheduled.Event = Some(InstanceId identity))

    let engine = engineOf 8 480
    let total = totalOf script
    let lent = lentFor total engine
    let mono = mine |> List.map (fun scheduled -> { scheduled with Event = unplaced scheduled.Event })
    let played = play lent engine (deliveredFirst mono [ total ])
    played.Heard, (List.head mine).At / 1L<sample>, startPlace (List.head mine).Event

/// <summary>
/// The placed chord's bed is the single render of its one unplaced instance, with the placed instances left out of the bed and their journal entries applied.
/// </summary>
[<Fact>]
let ``the placed chord is the stored single renders scaled by the gains of the scalar laws and summed in the order of the mix`` () =
    let script, engine, lent = scriptOf "placed-chord"
    let played = play lent engine script.ScriptCommands
    let unplacedSamples, _, _ = singleRender script 4L
    sameSamples unplacedSamples played.Heard
    same (storedJournalOf "placed-chord" |> List.map byName) (played.Recorded |> List.map (lineOf true >> byName))

/// <summary>
/// A stored score of one channel in an engine that delivers voices with no place gives the stored samples of the one channel.
/// </summary>
/// <param name="name">The name of the case.</param>
[<Theory>]
[<InlineData("chord")>]
[<InlineData("ramps")>]
[<InlineData("steals")>]
[<InlineData("replace")>]
[<InlineData("late-w1")>]
[<InlineData("late-w2")>]
[<InlineData("late-w3")>]
[<InlineData("refusals")>]
[<InlineData("echo-release")>]
let ``a stored score of one channel in an engine of two with no place is the same samples in both channels`` name =
    let script = read keyOfLabel name

    let engine =
        match Engine.createDelivering WithVoices 48000 script.ScriptCapacity (ScoreSupport.secondsAt48000 (int (script.ScriptFade / 1L<sample>))) (definitions ()) with
        | Ok made -> made
        | Error refused -> failwith $"the engine of the test was refused: %A{refused}"

    let played = play (lentFor (totalOf script) engine) engine script.ScriptCommands
    sameSamples (storedSamplesOf name) played.Heard
