module Fonia.Engine.Tests.RatioStoredScoreTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.ReferenceDefinitions

/// <summary>
/// The commands of a stored script and the engine it starts from, with the buffers lent for its longest call.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The script, the engine and the buffers.</returns>
let private scriptOf name =
    let script = readStem keyOfLabel name
    same 48000 script.ScriptRate
    let engine = engineOf script.ScriptCapacity (int (script.ScriptFade / 1L<sample>))

    script, engine, lentFor (totalOf script) engine

/// <summary>
/// The lengths of calls that cut a stretch at the sample before each event and at the event's own sample, so that every event is delivered at the first sample of a call and at the last of the call before.
/// </summary>
/// <param name="total">The samples.</param>
/// <param name="events">The scheduled events.</param>
/// <returns>The lengths, which add up to the total.</returns>
let private aroundEvents total events =
    let samples = events |> List.map (fun scheduled -> int (scheduled.At / 1L<sample>))
    let points = samples |> List.collect (fun at -> [ at - 1; at ]) |> List.filter (fun at -> at > 0 && at < total) |> List.distinct |> List.sort
    List.pairwise (0 :: points @ [ total ]) |> List.map (fun (before, after) -> after - before)

/// <summary>
/// Each stored score of the ratios, delivered and advanced as its script says, gives the samples and the journal the oracle's Python stored, bit for bit and entry for entry, and at any cut of its calls the same samples, journal and final engine.
/// </summary>
/// <param name="name">The name of the score.</param>
[<Theory>]
[<InlineData("ratio-bend")>]
[<InlineData("ratio-mix")>]
[<InlineData("ratio-refusals")>]
let ``a stored ratio score gives its samples and journal at any cut of its calls`` name =
    let script, engine, lent = scriptOf name
    let total = totalOf script
    let events = delivered script
    let whole = play lent engine script.ScriptCommands
    sameSamples (storedSamplesIn name) whole.Heard
    same (storedJournalIn name |> List.map byName) (whole.Recorded |> List.map (lineOf true >> byName))

    let cuts =
        [ [ 1; total - 1 ]
          [ total / 3; 0; total - total / 3 ]
          [ 1000; 0; total - 1000 ]
          aroundEvents total events
          List.replicate (total / 4096) 4096 @ [ total % 4096 ]
          List.replicate 300 1 @ [ total - 300 ] ]

    for lengths in cuts do
        let cut = play lent engine (deliveredFirst events lengths)
        sameSamples whole.Heard cut.Heard
        same (whole.Recorded |> List.map (lineOf true)) (cut.Recorded |> List.map (lineOf true))
        same (factsOf whole.Ended) (factsOf cut.Ended)
        same (futureOf lent whole.Ended) (futureOf lent cut.Ended)

/// <summary>
/// Replaying the journal of a stored ratio score, every entry delivered at its effective sample, gives its samples and its journal: what the journal carries of a flow is the filled expression, so the replay does not look at the parameter's value.
/// </summary>
/// <param name="name">The name of the score.</param>
[<Theory>]
[<InlineData("ratio-bend")>]
[<InlineData("ratio-mix")>]
[<InlineData("ratio-refusals")>]
let ``replaying the journal of a stored ratio score gives its samples and its journal`` name =
    let script, engine, lent = scriptOf name
    let first = play lent engine script.ScriptCommands
    let events = Journal.replay { Entries = first.Recorded } |> Pending.toList
    let total = totalOf script

    for lengths in [ [ total ]; [ 1000; 1000; total - 2000 ]; [ 1; total - 1 ] ] do
        let again = play lent engine (deliveredFirst events lengths)
        sameSamples (storedSamplesIn name) again.Heard
        same (first.Recorded |> List.map (lineOf false)) (again.Recorded |> List.map (lineOf true))

/// <summary>
/// The refusals of the stored scores are, in order, the reasons that were derived by hand: every refusal of the layers' kinds, of the unit of a ratio, of a removal and of a flow with nothing proven, once or twice, and every other event of the three scores is applied.
/// </summary>
[<Fact>]
let ``the stored ratio scores refuse for the reasons derived by hand and apply the rest`` () =
    let refusalsOf name =
        let script, engine, lent = scriptOf name
        let played = play lent engine script.ScriptCommands

        let reasons =
            played.Recorded
            |> List.choose (fun entry ->
                match entry with
                | Refused(_, reason) -> Some reason
                | Applied _ -> None
                | Stole _ -> None
                | Admitted _ -> None
                | AdmissionRefused _ -> None
                | Withdrew(_, _) -> None)

        let applied =
            played.Recorded
            |> List.sumBy (fun entry ->
                match entry with
                | Applied _ -> 1
                | Refused(_, _) -> 0
                | Stole _ -> 0
                | Admitted _ -> 0
                | AdmissionRefused _ -> 0
                | Withdrew(_, _) -> 0)

        reasons, applied

    same ([], 10) (refusalsOf "ratio-bend")
    same ([ Reason.LayerKindDiffers; Reason.LayerKindDiffers; Reason.UnknownLayer ], 13) (refusalsOf "ratio-mix")

    same
        ([ Reason.LayerKindDiffers
           Reason.LayerKindDiffers
           Reason.WrongUnit
           Reason.WrongUnit
           Reason.WrongUnit
           Reason.UnknownLayer
           Reason.UnknownParameter
           Reason.UnknownInstance
           Reason.OutOfRange
           Reason.UnknownLayer
           Reason.UnknownLayer ],
         9)
        (refusalsOf "ratio-refusals")
