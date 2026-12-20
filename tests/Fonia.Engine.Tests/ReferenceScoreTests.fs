module Fonia.Engine.Tests.ReferenceScoreTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

let private allNames =
    [ "chord"; "ramps"; "steals"; "replace"; "late-w1"; "late-w2"; "late-w3"; "refusals"; "echo-release" ]

let private onTimeNames = [ "chord"; "ramps"; "steals"; "replace"; "late-w1"; "refusals"; "echo-release" ]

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
/// Each stored score, delivered and advanced as its script says, gives its stored samples bit for bit and its stored journal entry for entry.
/// </summary>
/// <param name="name">The name of the score.</param>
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
let ``a stored score gives its samples bit for bit and its journal entry for entry`` name =
    let script, engine, lent = scriptOf name
    let played = play lent engine script.ScriptCommands
    sameSamples (storedSamplesOf name) played.Heard
    same (storedJournalOf name |> List.map byName) (played.Recorded |> List.map (lineOf true >> byName))

/// <summary>
/// A score whose events are all on time gives the stored samples and journal at any cut of its calls, and leaves the same engine.
/// </summary>
/// <param name="name">The name of the score.</param>
[<Theory>]
[<InlineData("chord")>]
[<InlineData("ramps")>]
[<InlineData("steals")>]
[<InlineData("replace")>]
[<InlineData("late-w1")>]
[<InlineData("refusals")>]
[<InlineData("echo-release")>]
let ``any cut of the calls of an on-time score gives the stored samples, journal and final engine`` name =
    let script, engine, lent = scriptOf name
    let total = totalOf script
    let events = delivered script
    let whole = play lent engine (deliveredFirst events [ total ])
    sameSamples (storedSamplesOf name) whole.Heard
    same (storedJournalOf name |> List.map byName) (whole.Recorded |> List.map (lineOf true >> byName))

    let cuts =
        [ [ 1; total - 1 ]
          [ total / 3; 0; total - total / 3 ]
          [ 5000; 0; total - 5000 ]
          List.replicate (total / 4096) 4096 @ [ total % 4096 ]
          List.replicate total 1 |> List.truncate 300 |> fun ones -> ones @ [ total - 300 ] ]

    for lengths in cuts do
        let cut = play lent engine (deliveredFirst events lengths)
        sameSamples whole.Heard cut.Heard
        same (whole.Recorded |> List.map (lineOf true)) (cut.Recorded |> List.map (lineOf true))
        same (factsOf whole.Ended) (factsOf cut.Ended)
        same (futureOf lent whole.Ended) (futureOf lent cut.Ended)

/// <summary>
/// Replaying a journal, every entry delivered at its effective sample to an engine made as the first one, gives the same samples and the same journal with each requested sample as the effective one.
/// </summary>
/// <param name="name">The name of the score.</param>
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
let ``replaying the journal of a stored score gives its samples and its journal`` name =
    let script, engine, lent = scriptOf name
    let first = play lent engine script.ScriptCommands
    let events = Journal.replay { Entries = first.Recorded } |> Pending.toList
    let total = totalOf script

    for lengths in [ [ total ]; [ 4096; 4096; total - 8192 ]; [ 1; total - 1 ] ] do
        let again = play lent engine (deliveredFirst events lengths)
        sameSamples (storedSamplesOf name) again.Heard
        same (first.Recorded |> List.map (lineOf false)) (again.Recorded |> List.map (lineOf true))

/// <summary>
/// The three renderings of the late score differ from each other, and each journal records its own effective samples.
/// </summary>
[<Fact>]
let ``the late score delivered three ways gives three different sounds and records its effective samples`` () =
    let heard =
        [ "late-w1"; "late-w2"; "late-w3" ] |> List.map (fun name -> patternsOf (storedSamplesOf name))

    same 3 (List.distinct heard |> List.length)

    let effective name =
        let script, engine, lent = scriptOf name
        let played = play lent engine script.ScriptCommands

        played.Recorded
        |> List.choose (fun entry ->
            match entry with
            | Applied landed -> Some(landed.Effective.Sequence, landed.Requested / 1L<sample>, landed.Effective.At / 1L<sample>)
            | Refused(_, _) -> None
            | Stole(_, _) -> None
            | Admitted _ -> None
            | AdmissionRefused _ -> None
            | Withdrew(_, _) -> None)

    same [ 1L, 0L, 0L; 2L, 2500L, 2500L; 3L, 3000L, 4096L; 4L, 5000L, 5000L; 5L, 7000L, 8192L; 6L, 8000L, 8192L ] (effective "late-w2")
    same [ 1L, 0L, 0L; 2L, 2500L, 2500L; 3L, 3000L, 3000L; 4L, 5000L, 5001L; 5L, 7000L, 7000L; 6L, 8000L, 8001L ] (effective "late-w3")
