module Fonia.Engine.Tests.PendingPropertyTests

open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport

/// <summary>
/// The pending events and the cuts of a generated span.
/// </summary>
/// <param name="first">The first sample.</param>
/// <param name="count">The number of samples.</param>
/// <param name="events">The events.</param>
/// <returns>The cuts.</returns>
let private cutsOf first count events =
    events |> Pending.ofList |> Pending.cut (span first count)

/// <summary>
/// The events applied by cuts, in order.
/// </summary>
/// <param name="cuts">The cuts.</param>
/// <returns>Every applied event, stretch by stretch.</returns>
let private appliedOf cuts =
    cuts.Stretches |> List.collect (fun one -> one.Applied |> List.map _.Effective)

/// <summary>
/// A generator and a test body over a span and a list of events.
/// </summary>
/// <param name="check">The check of one case.</param>
/// <returns>The property.</returns>
let private overCalls check =
    Prop.forAll (Arb.fromGen (Gen.zip anySpan anyScheduledList)) (fun ((first, count), events) -> check first count events)

/// <summary>
/// The generator reaches late events, the first and the last sample, one past it, ties of key and spans of no samples.
/// </summary>
[<Fact>]
let ``the generator reaches every edge of a cut`` () =
    let cases = Gen.sample 3000 (Gen.zip anySpan anyScheduledList) |> Array.toList
    let events = cases |> List.collect (fun ((first, count), events) -> events |> List.map (fun scheduled -> first, count, scheduled))
    let reaches check = events |> List.exists check
    same true (reaches (fun (first, _, scheduled) -> scheduled.At < first * 1L<sample>))
    same true (reaches (fun (first, _, scheduled) -> scheduled.At = first * 1L<sample>))
    same true (reaches (fun (first, count, scheduled) -> count > 0L && scheduled.At = (first + count - 1L) * 1L<sample>))
    same true (reaches (fun (first, count, scheduled) -> scheduled.At = (first + count) * 1L<sample>))
    same true (reaches (fun (first, count, scheduled) -> scheduled.At > (first + count) * 1L<sample>))
    same true (cases |> List.exists (fun ((_, count), _) -> count = 0L))
    same true (cases |> List.exists (fun (_, events) -> events |> List.exists (fun one -> events |> List.exists (fun other -> one <> other && one.At = other.At && one.Sequence = other.Sequence))))

/// <summary>
/// Any order of insertion gives the same pending events.
/// </summary>
[<Property(MaxTest = 500)>]
let ``the content of the pending events does not depend on the order of insertion`` () =
    let shuffled = anyScheduledList |> Gen.bind (fun events -> Gen.shuffle events |> Gen.map (fun mixed -> events, List.ofArray mixed))
    Prop.forAll (Arb.fromGen shuffled) (fun (events, mixed) -> Pending.ofList events = Pending.ofList mixed && Pending.toList (Pending.ofList events) = Pending.toList (Pending.ofList mixed))

/// <summary>
/// The pending events come out in order, every one of them.
/// </summary>
[<Property(MaxTest = 500)>]
let ``the pending events come out sorted and none is dropped`` () =
    Prop.forAll (Arb.fromGen anyScheduledList) (fun events ->
        Pending.toList (Pending.ofList events) = List.sort events)

/// <summary>
/// The stretches follow one another from the first sample and cover the span exactly once, none of them empty.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``the stretches cover the span exactly once in order with none empty`` () =
    overCalls (fun first count events ->
        let stretches = (cutsOf first count events).Stretches
        let lengths = stretches |> List.map _.Length
        let starts = stretches |> List.map _.From
        let expectedStarts = lengths |> List.scan (fun at length -> at + length) (first * 1L<sample>) |> List.take (List.length lengths)

        List.sum lengths = count * 1L<sample>
        && List.forall (fun length -> length > 0L<sample>) lengths
        && (count = 0L) = List.isEmpty stretches
        && starts = expectedStarts)

/// <summary>
/// Every applied event is at the start of the stretch that holds it, and the stretches after the first hold some.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``every applied event takes effect at the first sample of its stretch and every cut holds an event`` () =
    overCalls (fun first count events ->
        let stretches = (cutsOf first count events).Stretches

        stretches |> List.forall (fun one -> one.Applied |> List.forall (fun landed -> landed.Effective.At = one.From))
        && stretches |> List.skip (min 1 (List.length stretches)) |> List.forall (fun one -> not (List.isEmpty one.Applied)))

/// <summary>
/// Every event is applied once, late or in place, or stays pending: the span's end is the only line between them.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``every event is applied exactly once or stays pending`` () =
    overCalls (fun first count events ->
        let cuts = cutsOf first count events
        let all = Pending.toList (Pending.ofList events)
        let ending = (first + count) * 1L<sample>
        let early = all |> List.filter (fun scheduled -> scheduled.At < ending && count > 0L)
        let key scheduled = scheduled.Sequence, scheduled.Event

        let applied = appliedOf cuts
        let kept = Pending.toList cuts.Remaining
        let effective = early |> List.map (fun scheduled -> { scheduled with At = max scheduled.At (first * 1L<sample>) })

        List.sort (List.map key applied) = List.sort (List.map key effective)
        && List.sort applied = List.sort effective
        && kept = (all |> List.filter (fun scheduled -> not (List.contains scheduled early)))
        && List.length applied + List.length kept = List.length all)

/// <summary>
/// The events applied over a span are in order by effective sample, then sequence number, then content.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``the applied events are in order of effective sample and sequence number`` () =
    overCalls (fun first count events ->
        let applied = appliedOf (cutsOf first count events)
        applied = List.sort applied)

/// <summary>
/// A span of no samples changes nothing.
/// </summary>
[<Property(MaxTest = 500)>]
let ``a span of no samples applies nothing and leaves the pending events as they were`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (Gen.choose (0, 30) |> Gen.map int64) anyScheduledList)) (fun (first, events) ->
        let cuts = cutsOf first 0L events
        List.isEmpty cuts.Stretches && cuts.Remaining = Pending.ofList events)

/// <summary>
/// With no late event, cutting a span in two calls applies the same events at the same effective samples, and leaves the same events.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``cutting a span in two calls gives the same applied events when no event is late`` () =
    let calls =
        anyCallWithNoLateEvent
        |> Gen.bind (fun (first, count, events) -> Gen.choose (0, int count) |> Gen.map (fun cut -> first, count, int64 cut, events))

    Prop.forAll (Arb.fromGen calls) (fun (first, count, cut, events) ->
        let whole = cutsOf first count events
        let head = cutsOf first cut events
        let tail = Pending.cut (span (first + cut) (count - cut)) head.Remaining

        appliedOf whole = appliedOf head @ appliedOf tail
        && whole.Remaining = tail.Remaining
        && (List.map _.Length whole.Stretches |> List.sum) = (List.map _.Length (head.Stretches @ tail.Stretches) |> List.sum))

/// <summary>
/// Replaying the journal of a call over its span gives the same stretches and leaves nothing.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``replaying the journal of a call over its span gives the same cuts`` () =
    overCalls (fun first count events ->
        let original = cutsOf first count events
        let replayed = Pending.cut (span first count) (Journal.replay (Journal.ofCuts original))

        effectiveOf replayed.Stretches = effectiveOf original.Stretches && Pending.count replayed.Remaining = 0)

/// <summary>
/// A journal replayed over a split span gives the same applied events as the original, call by call.
/// </summary>
[<Property(MaxTest = 500)>]
let ``the journals of two calls joined replay over the whole span to the same applied events`` () =
    let calls =
        anySpan
        |> Gen.bind (fun (first, count) -> Gen.zip (Gen.choose (0, int count) |> Gen.map int64) anyScheduledList |> Gen.map (fun (cut, events) -> first, count, cut, events))

    Prop.forAll (Arb.fromGen calls) (fun (first, count, cut, events) ->
        let head = cutsOf first cut events
        let tail = Pending.cut (span (first + cut) (count - cut)) head.Remaining
        let journal = Journal.join (Journal.ofCuts head) (Journal.ofCuts tail)
        let replayed = Pending.cut (span first count) (Journal.replay journal)

        appliedOf replayed = Journal.applied journal)

/// <summary>
/// An applied event shows the sample asked for and the sample it took effect at: equal when it was on time, the asked one earlier when it was late.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``an applied event shows the sample asked for before the effective one exactly when it was late`` () =
    overCalls (fun first count events ->
        let firstSample = first * 1L<sample>
        let landed = (cutsOf first count events).Stretches |> List.collect _.Applied

        landed
        |> List.forall (fun one ->
            one.Effective.At = max one.Requested firstSample
            && (one.Requested < one.Effective.At) = (one.Requested < firstSample)
            && one.Requested <= one.Effective.At))

/// <summary>
/// The generator reaches both a late event and an event on time in one span.
/// </summary>
[<Fact>]
let ``the generator reaches late events and events on time`` () =
    let landed =
        Gen.sample 2000 (Gen.zip anySpan anyScheduledList)
        |> Array.toList
        |> List.collect (fun ((first, count), events) -> (cutsOf first count events).Stretches |> List.collect _.Applied)

    Assert.True(landed |> List.exists (fun one -> one.Requested < one.Effective.At))
    Assert.True(landed |> List.exists (fun one -> one.Requested = one.Effective.At))
