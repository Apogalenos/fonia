module Fonia.Engine.Tests.BusStoredScoreTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.BusSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader

/// <summary>
/// Each stored score of the buses, delivered and advanced as its script says, gives the samples and the journal the oracle's Python stored, bit for bit and entry for entry, and gives them at every cut of the calls.
/// </summary>
/// <param name="name">The name of the score.</param>
[<Theory>]
[<InlineData("bus-echo")>]
[<InlineData("bus-chain")>]
[<InlineData("bus-refusals")>]
let ``a stored bus score gives the samples and the journal of the oracle at every cut`` name =
    let script = readStem keyOfLabel name
    let engine, lent = engineForBusScript script
    let total = totalOf script
    let events = delivered script
    let whole = play lent engine (deliveredFirst events [ total ])

    sameSamples (storedSamplesIn name) whole.Heard
    same (storedJournalIn name |> List.map byName) (whole.Recorded |> List.map (lineOf true >> byName))

    let cuts =
        [ [ 1; total - 1 ]
          [ total / 3; 0; total - total / 3 ]
          [ 2999; 1; total - 3000 ]
          List.replicate (total / 4096) 4096 @ [ total % 4096 ]
          List.replicate 300 1 @ [ total - 300 ] ]

    for lengths in cuts do
        let cut = play lent engine (deliveredFirst events lengths)
        sameSamples whole.Heard cut.Heard
        same (whole.Recorded |> List.map (lineOf true)) (cut.Recorded |> List.map (lineOf true))

/// <summary>
/// Replaying the journal of each stored bus score, every entry delivered at its effective sample to an engine made as the first one, gives the same samples and the same journal.
/// </summary>
/// <param name="name">The name of the score.</param>
[<Theory>]
[<InlineData("bus-echo")>]
[<InlineData("bus-chain")>]
[<InlineData("bus-refusals")>]
let ``replaying the journal of a stored bus score gives its samples and its journal`` name =
    let script = readStem keyOfLabel name
    let engine, lent = engineForBusScript script
    let first = play lent engine script.ScriptCommands
    let events = Journal.replay { Entries = first.Recorded } |> Pending.toList
    let total = totalOf script

    for lengths in [ [ total ]; [ 4096; total - 4096 ]; [ 1; total - 1 ] ] do
        let again = play lent engine (deliveredFirst events lengths)
        sameSamples (storedSamplesIn name) again.Heard
        same (first.Recorded |> List.map (lineOf false)) (again.Recorded |> List.map (lineOf true))

/// <summary>
/// The refusals of the stored refusal score are, in order, the reasons the specification lists, one of each.
/// </summary>
[<Fact>]
let ``the stored refusal score refuses for every reason of the buses`` () =
    let script = readStem keyOfLabel "bus-refusals"
    let engine, lent = engineForBusScript script
    let played = play lent engine script.ScriptCommands

    let reasons =
        played.Recorded
        |> List.choose (function
            | Refused(_, reason) -> Some reason
            | Applied _ -> None
            | Stole _ -> None
            | Admitted _ -> None
            | AdmissionRefused _ -> None
            | Withdrew(_, _) -> None)

    same
        [ Reason.UnknownDefinition
          Reason.NotABusEffect
          Reason.UnknownBus
          Reason.UnknownBus
          Reason.DuplicateBus
          Reason.BusesFull
          Reason.UnknownInstance
          Reason.RoutedPlaced
          Reason.UnknownBus
          Reason.UnknownBus
          Reason.BusInUse
          Reason.BusNotSounding
          Reason.BusNotSounding
          Reason.NotDrivable
          Reason.NotDrivable ]
        reasons
