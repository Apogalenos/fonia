module Fonia.Engine.Tests.JournalTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport

let private r1 = release 1L
let private r2 = release 2L
let private r3 = release 3L

/// <summary>
/// The cuts of a span over hand-built events.
/// </summary>
/// <param name="first">The first sample.</param>
/// <param name="count">The number of samples.</param>
/// <param name="events">The events.</param>
/// <returns>The cuts.</returns>
let private cutsOf first count events = events |> Pending.ofList |> Pending.cut (span first count)

/// <summary>
/// A journal of nothing has no entry, and the journal of a span with no event has none either.
/// </summary>
[<Fact>]
let ``a journal of nothing has no entry`` () =
    same [] (Journal.applied Journal.empty)
    same [] (Journal.ofCuts (cutsOf 10L 5L [ ev 15L 1L r1 ])).Entries

/// <summary>
/// A late event is recorded with its effective sample, not the one it was scheduled for.
/// </summary>
[<Fact>]
let ``a late event is recorded at its effective sample`` () =
    let journal = Journal.ofCuts (cutsOf 10L 5L [ ev 3L 7L r1 ])
    same [ Applied(late 3L (ev 10L 7L r1)) ] journal.Entries
    let inTime = Journal.ofCuts (cutsOf 10L 5L [ ev 12L 7L r1 ])
    same [ Applied(onTime (ev 12L 7L r1)) ] inTime.Entries

/// <summary>
/// The entries follow the stretches, and what stays pending is not recorded.
/// </summary>
[<Fact>]
let ``the entries follow the stretches and what stays pending is not recorded`` () =
    let journal = Journal.ofCuts (cutsOf 10L 5L [ ev 20L 4L r3; ev 15L 3L r3; ev 12L 2L r2; ev 4L 1L r1 ])
    same [ Applied(late 4L (ev 10L 1L r1)); Applied(onTime (ev 12L 2L r2)) ] journal.Entries

/// <summary>
/// Refusals are entries with the event and the reason, after the entries that came before.
/// </summary>
[<Fact>]
let ``a refusal is an entry with the event and its reason`` () =
    let journal =
        Journal.ofCuts (cutsOf 10L 5L [ ev 11L 1L r1 ])
        |> Journal.add (Refused(onTime (ev 12L 2L r2), "no such instance"))
        |> Journal.add (Applied(onTime (ev 13L 3L r3)))

    same [ Applied(onTime (ev 11L 1L r1)); Refused(onTime (ev 12L 2L r2), "no such instance"); Applied(onTime (ev 13L 3L r3)) ] journal.Entries
    same [ ev 11L 1L r1; ev 13L 3L r3 ] (Journal.applied journal)

/// <summary>
/// Joining journals keeps the order, has the empty journal as its unit and is associative.
/// </summary>
[<Fact>]
let ``joining journals keeps their order`` () =
    let one = Journal.ofCuts (cutsOf 10L 5L [ ev 11L 1L r1 ])
    let two = Journal.add (Refused(onTime (ev 12L 2L r2), "late")) Journal.empty
    let three = Journal.add (Applied(onTime (ev 20L 3L r3))) Journal.empty
    same [ Applied(onTime (ev 11L 1L r1)); Refused(onTime (ev 12L 2L r2), "late") ] (Journal.join one two).Entries
    same one (Journal.join one Journal.empty)
    same one (Journal.join Journal.empty one)
    same (Journal.join (Journal.join one two) three) (Journal.join one (Journal.join two three))

/// <summary>
/// Replay feeds back what was applied and what was refused at the recorded effective samples.
/// </summary>
[<Fact>]
let ``replay feeds back the applied and the refused events at their recorded samples`` () =
    let journal =
        Journal.ofCuts (cutsOf 10L 5L [ ev 3L 7L r1; ev 12L 2L r2 ])
        |> Journal.add (Refused(onTime (ev 14L 9L r3), "no such instance"))

    same [ ev 10L 7L r1; ev 12L 2L r2; ev 14L 9L r3 ] (Pending.toList (Journal.replay journal))

/// <summary>
/// A journal replayed over the same span gives the same stretches, with the late event where it took effect and nothing left over.
/// </summary>
[<Fact>]
let ``replaying a journal over its span gives the same cuts`` () =
    let original = cutsOf 10L 5L [ ev 3L 7L r1; ev 12L 2L r2; ev 12L 1L r3; ev 15L 4L r3 ]
    let replayed = Pending.cut (span 10L 5L) (Journal.replay (Journal.ofCuts original))
    same (effectiveOf original.Stretches) (effectiveOf replayed.Stretches)
    same [] (Pending.toList replayed.Remaining)

/// <summary>
/// A steal is an entry of its own: it keeps its place, is listed by Journal.steals, and is neither an applied event nor fed back by replay.
/// </summary>
[<Fact>]
let ``a steal is an entry that replay does not feed back`` () =
    let stolen =
        { StolenAt = 12L<sample>
          Victim = InstanceId 1L
          Replacement = InstanceId 2L
          RemovedAt = 16L<sample> }

    let journal =
        Journal.ofCuts (cutsOf 10L 5L [ ev 12L 2L r2 ])
        |> Journal.add (Stole(2L, stolen))
        |> Journal.add (Refused(onTime (ev 13L 3L r3), "no such instance"))

    same [ Applied(onTime (ev 12L 2L r2)); Stole(2L, stolen); Refused(onTime (ev 13L 3L r3), "no such instance") ] journal.Entries
    same [ (2L, stolen) ] (Journal.steals journal)
    same [ ev 12L 2L r2 ] (Journal.applied journal)
    same [ ev 12L 2L r2; ev 13L 3L r3 ] (Pending.toList (Journal.replay journal))
    same [] (Journal.steals Journal.empty)
