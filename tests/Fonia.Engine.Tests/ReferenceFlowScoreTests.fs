module Fonia.Engine.Tests.ReferenceFlowScoreTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.ReferenceDefinitions

/// <summary>
/// The commands of a stored script and the engine it starts from, with the buffers lent for its longest call.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The script, the engine and the buffers.</returns>
let private scriptOf name =
    let script = read keyOfLabel name
    same 48000 script.ScriptRate
    let engine = engineOf script.ScriptCapacity (int (script.ScriptFade / 1L<sample>))

    script, engine, lentFor (totalOf script) engine

/// <summary>
/// Each stored flow score, delivered and advanced as its script says, gives its stored samples bit for bit and its stored journal entry for entry, and at any cut of its calls the same samples, journal and final engine.
/// </summary>
/// <param name="name">The name of the score.</param>
[<Theory>]
[<InlineData("flow-layers")>]
[<InlineData("flow-legs")>]
[<InlineData("flow-edges")>]
let ``a stored flow score gives its samples and journal at any cut of its calls`` name =
    let script, engine, lent = scriptOf name
    let total = totalOf script
    let events = delivered script
    let whole = play lent engine script.ScriptCommands
    sameSamples (storedSamplesOf name) whole.Heard
    same (storedJournalOf name |> List.map byName) (whole.Recorded |> List.map (lineOf true >> byName))

    let cuts =
        [ [ 1; total - 1 ]
          [ total / 3; 0; total - total / 3 ]
          [ 1000; 0; total - 1000 ]
          List.replicate (total / 4096) 4096 @ [ total % 4096 ]
          List.replicate 300 1 @ [ total - 300 ] ]

    for lengths in cuts do
        let cut = play lent engine (deliveredFirst events lengths)
        sameSamples whole.Heard cut.Heard
        same (whole.Recorded |> List.map (lineOf true)) (cut.Recorded |> List.map (lineOf true))
        same (factsOf whole.Ended) (factsOf cut.Ended)
        same (futureOf lent whole.Ended) (futureOf lent cut.Ended)

/// <summary>
/// Replaying the journal of a stored flow score, every entry delivered at its effective sample, gives its samples and its journal: what the journal carries of a flow is the filled expression, so the replay does not look at the parameter's value.
/// </summary>
/// <param name="name">The name of the score.</param>
[<Theory>]
[<InlineData("flow-layers")>]
[<InlineData("flow-legs")>]
[<InlineData("flow-edges")>]
let ``replaying the journal of a stored flow score gives its samples and its journal`` name =
    let script, engine, lent = scriptOf name
    let first = play lent engine script.ScriptCommands
    let events = Journal.replay { Entries = first.Recorded } |> Pending.toList
    let total = totalOf script

    for lengths in [ [ total ]; [ 1000; 1000; total - 2000 ]; [ 1; total - 1 ] ] do
        let again = play lent engine (deliveredFirst events lengths)
        sameSamples (storedSamplesOf name) again.Heard
        same (first.Recorded |> List.map (lineOf false)) (again.Recorded |> List.map (lineOf true))

/// <summary>
/// A stored flow score written with the surface and rendered by the one function: the scores whose flows name ports of the definition render to the stored samples and journal; the one that holds wrong ports is refused whole, with a typed refusal for each, before anything plays.
/// </summary>
[<Fact>]
let ``flow scores rendered by the one function give the stored samples and journal, a wrong port is refused before anything plays`` () =
    for name in [ "flow-legs"; "flow-edges" ] do
        let script = read keyOfLabel name

        match
            Score.render
                script.ScriptRate
                script.ScriptCapacity
                (float (script.ScriptFade / 1L<sample>) / 48000.0)
                4096
                (written ())
                (WrittenScores.allByName |> Map.find name)
                (totalOf script)
        with
        | Error fault -> Assert.Fail $"the score was not rendered: %A{fault}"
        | Ok(samples, journal) ->
            sameSamples (storedSamplesOf name) samples
            same (storedJournalOf name |> List.map byName) (journal.Entries |> List.map (lineOf true >> byName))

    let layers = read keyOfLabel "flow-layers"

    match
        Score.render
            layers.ScriptRate
            layers.ScriptCapacity
            (float (layers.ScriptFade / 1L<sample>) / 48000.0)
            4096
            (written ())
            (WrittenScores.allByName |> Map.find "flow-layers")
            (totalOf layers)
    with
    | Error(EventsRefused refusals) ->
        let sequences =
            refusals
            |> List.map (fun refusal ->
                match refusal with
                | PortRefused(PortUnitDiffers(sequence, _, _, _)) -> sequence, "unit"
                | PortRefused(PortNotDeclared(sequence, _, _)) -> sequence, "port"
                | PortRefused(RevisionNotGiven(sequence, _)) -> sequence, "missing"
                | PortRefused(RevisionNotThatOfInstance(sequence, _, _, _)) -> sequence, "differs"
                | PortRefused(FlowHasNoPlan(sequence, _, _)) -> sequence, "plan"
                | TimeRefused _
                | PlaceRefused _ -> 0L, "other")

        same [ 11L, "unit"; 12L, "port"; 13L, "missing"; 14L, "differs"; 16L, "unit" ] sequences
    | other -> Assert.Fail $"every wrong flow was expected refused before the render: %A{other}"

    let accepted = WrittenScores.flowLayers |> List.indexed |> List.filter (fun (index, _) -> index < 10 || index = 16) |> List.map snd

    match
        Score.render layers.ScriptRate layers.ScriptCapacity (float (layers.ScriptFade / 1L<sample>) / 48000.0) 4096 (written ()) accepted (totalOf layers)
    with
    | Ok(samples, _) -> sameSamples (storedSamplesOf "flow-layers") samples
    | Error fault -> Assert.Fail $"the accepted flows were not rendered: %A{fault}"
