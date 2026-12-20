namespace Fonia.Engine

open Fonia.Primitives

/// <summary>
/// Why a span of samples is refused.
/// </summary>
type SpanRefused =
    | NegativeFirst of first: int64<sample>
    | NegativeCount of count: int64<sample>
    | PastTheLastSample of first: int64<sample> * count: int64<sample>

/// <summary>
/// A run of samples, from a first sample, of a count that may be zero.
/// </summary>
/// <remarks>Made only by Span.create, so that the first sample and the count are not negative and the end fits.</remarks>
type Span =
    private
        {
            /// <summary>The first sample.</summary>
            SpanFirst: int64<sample>
            /// <summary>The number of samples.</summary>
            SpanCount: int64<sample>
        }

module Span =

    /// <summary>
    /// Makes a span.
    /// </summary>
    /// <param name="first">The first sample, not negative.</param>
    /// <param name="count">The number of samples, not negative; zero is a span of no samples.</param>
    /// <returns>The span, or why it is refused (the sample after the last one must be a sample too).</returns>
    let create first count =
        match first < 0L<sample>, count < 0L<sample>, count > System.Int64.MaxValue * 1L<sample> - first with
        | true, _, _ -> Error(NegativeFirst first)
        | false, true, _ -> Error(NegativeCount count)
        | false, false, true -> Error(PastTheLastSample(first, count))
        | false, false, false -> Ok { SpanFirst = first; SpanCount = count }

    /// <summary>
    /// The first sample of a span.
    /// </summary>
    /// <param name="span">The span.</param>
    /// <returns>The first sample.</returns>
    let first span = span.SpanFirst

    /// <summary>
    /// The number of samples of a span.
    /// </summary>
    /// <param name="span">The span.</param>
    /// <returns>The count.</returns>
    let count span = span.SpanCount

    /// <summary>
    /// The sample after the last one of a span.
    /// </summary>
    /// <param name="span">The span.</param>
    /// <returns>The first sample plus the count.</returns>
    let endExclusive span = span.SpanFirst + span.SpanCount

/// <summary>
/// The events not yet applied, as a value whose content does not depend on the order they were put in.
/// </summary>
/// <remarks>
/// Equal by content, because the events are kept sorted in their total order. Nothing is dropped: an event put in twice
/// is there twice, so that what a call applies and what a journal records are the same events. Two events with the
/// same sample and sequence number but different content are ordered by their content, so that no order of insertion
/// can show. A sequence number is meant to be unique; the engine, which knows the events it has applied, is where a
/// repeated one is refused with a typed reason.
/// </remarks>
type Pending<'definition> =
    private
        {
            /// <summary>The events in their total order.</summary>
            Held: Scheduled<'definition> list
        }

/// <summary>
/// An event as it was applied: the sample the caller asked for and the event stamped with the sample it took effect at.
/// </summary>
/// <remarks>The fields are in the order of the total order of applied events: effective event first, then the sample asked for. The requested sample is never after the effective one.</remarks>
type Landed<'definition> =
    {
        /// <summary>The event with its sequence number, stamped with its effective sample.</summary>
        Effective: Scheduled<'definition>
        /// <summary>The sample the caller scheduled the event for; before the effective sample when the event was late.</summary>
        Requested: int64<sample>
    }

/// <summary>
/// One run between two cuts: the events applied at its first sample, then its samples.
/// </summary>
type Stretch<'definition> =
    {
        /// <summary>The first sample of the stretch.</summary>
        From: int64<sample>
        /// <summary>The number of samples of the stretch, never zero.</summary>
        Length: int64<sample>
        /// <summary>The events applied at the first sample before it is rendered, in order, each with the sample it was asked for and its effective one.</summary>
        Applied: Landed<'definition> list
    }

/// <summary>
/// A span cut at the effective sample of every event inside it.
/// </summary>
type Cuts<'definition> =
    {
        /// <summary>The stretches in order; they follow one another and cover the span exactly once.</summary>
        Stretches: Stretch<'definition> list
        /// <summary>The events that were not due: at or after the end of the span.</summary>
        Remaining: Pending<'definition>
    }

/// <summary>
/// What a withdrawal that a call applied dropped from the pending events.
/// </summary>
type Withdrawal<'definition> =
    {
        /// <summary>The withdrawal as it was applied, with its effective sample.</summary>
        By: Scheduled<'definition>
        /// <summary>The events it dropped, as they were scheduled, in their order: those of the call and those that stayed pending.</summary>
        Dropped: Scheduled<'definition> list
    }

module Pending =

    let empty = { Held = [] }

    /// <summary>
    /// Splits sorted events at a sample: the events before it and the events from it on.
    /// </summary>
    /// <param name="limit">The sample; an event scheduled for it is not taken.</param>
    /// <param name="taken">The events taken so far, latest first.</param>
    /// <param name="held">The events in their total order.</param>
    /// <returns>The events before the limit in their order, and the rest, which is a tail of the events given and is not copied.</returns>
    [<TailCall>]
    let rec private splitBefore limit taken held =
        match held with
        | scheduled :: rest when scheduled.At < limit -> splitBefore limit (scheduled :: taken) rest
        | _ -> List.rev taken, held

    /// <summary>
    /// Puts a sorted batch among sorted events, keeping the total order.
    /// </summary>
    /// <param name="made">The events already placed, latest first.</param>
    /// <param name="batch">The batch in its total order.</param>
    /// <param name="held">The held events in their total order.</param>
    /// <returns>The merged events in their total order; an event of the batch comes before a held event that compares equal to it.</returns>
    /// <remarks>The tail of the held events after the last event of the batch is shared with the result, not copied.</remarks>
    [<TailCall>]
    let rec private merged made batch held =
        match batch, held with
        | [], _ -> List.fold (fun tail scheduled -> scheduled :: tail) held made
        | _, [] -> List.fold (fun tail scheduled -> scheduled :: tail) batch made
        | newcomer :: otherNewcomers, resident :: otherResidents ->
            match compare newcomer resident <= 0 with
            | true -> merged (newcomer :: made) otherNewcomers held
            | false -> merged (resident :: made) batch otherResidents

    /// <summary>
    /// Puts an event in.
    /// </summary>
    /// <param name="scheduled">The event with its sample and sequence number.</param>
    /// <param name="pending">The pending events.</param>
    /// <returns>The pending events with it.</returns>
    let insert scheduled pending =
        { Held = merged [] [ scheduled ] pending.Held }

    /// <summary>
    /// Puts in every event of a list at once, in any order.
    /// </summary>
    /// <param name="events">The events.</param>
    /// <param name="pending">The pending events.</param>
    /// <returns>The pending events with them, as if each had been put in by itself in the order of the list.</returns>
    /// <remarks>The batch is sorted once and merged with the held events in one walk, so a batch costs its own sort and one pass over the events it lands among, not a sort of everything for each event.</remarks>
    let insertAll events pending =
        match events with
        | [] -> pending
        | _ -> { Held = merged [] (events |> List.rev |> List.sort) pending.Held }

    /// <summary>
    /// Puts in every event of a list, in any order.
    /// </summary>
    /// <param name="events">The events.</param>
    /// <returns>The pending events.</returns>
    let ofList events = insertAll events empty

    /// <summary>
    /// The events in their order: by sample, then sequence number, then content.
    /// </summary>
    /// <param name="pending">The pending events.</param>
    /// <returns>The events.</returns>
    let toList pending = pending.Held

    /// <summary>
    /// How many events are pending.
    /// </summary>
    /// <param name="pending">The pending events.</param>
    /// <returns>The count.</returns>
    let count pending = List.length pending.Held

    /// <summary>
    /// Takes every event scheduled before a sample.
    /// </summary>
    /// <param name="limit">The sample; an event scheduled for it is not taken.</param>
    /// <param name="pending">The pending events.</param>
    /// <returns>The events taken, in order, and the events left.</returns>
    let takeBefore limit pending =
        let taken, left = splitBefore limit [] pending.Held
        taken, { Held = left }

    /// <summary>
    /// Makes the stretches of a span from the events it applies, in their order.
    /// </summary>
    /// <param name="first">The first sample of the span.</param>
    /// <param name="ending">The sample after the last of the span.</param>
    /// <param name="applied">The events applied, each with the sample it was asked for and its effective one, in the order of their effective samples and sequence numbers.</param>
    /// <returns>The stretches; one stretch of the whole span when nothing is applied.</returns>
    let private stretchesOf first ending applied =
        let groups = applied |> List.groupBy _.Effective.At

        let leading =
            match groups with
            | [] -> [ { From = first; Length = ending - first; Applied = [] } ]
            | (at, _) :: _ when at > first -> [ { From = first; Length = at - first; Applied = [] } ]
            | _ -> []

        let following =
            groups
            @ [ ending, [] ]
            |> List.pairwise
            |> List.map (fun ((from, events), (next, _)) ->
                { From = from
                  Length = next - from
                  Applied = events })

        leading @ following

    /// <summary>
    /// The events a call applies as they are applied: each with the sample it takes effect at, in their order.
    /// </summary>
    /// <param name="first">The first sample of the call.</param>
    /// <param name="due">The events scheduled before the end of the call.</param>
    /// <returns>The events, an event scheduled before the first sample taking it, in the order of effective sample, sequence number and content.</returns>
    let private landedOf first due =
        due
        |> List.map (fun scheduled -> { Effective = { scheduled with At = max scheduled.At first }; Requested = scheduled.At })
        |> List.sort

    /// <summary>
    /// Cuts a span of at least one sample whose due events are already split from the others.
    /// </summary>
    /// <param name="span">The span.</param>
    /// <param name="pending">The pending events.</param>
    /// <param name="applied">The events scheduled before the end of the span, in their order.</param>
    /// <param name="remaining">The events scheduled at or after it, the tail of the pending events.</param>
    /// <returns>The cuts.</returns>
    let private cutSplit span pending applied remaining =
        let first = Span.first span
        let ending = Span.endExclusive span

        match applied with
        | [] ->
            { Stretches = [ { From = first; Length = ending - first; Applied = [] } ]
              Remaining = pending }
        | _ ->
            { Stretches = stretchesOf first ending (landedOf first applied)
              Remaining = { Held = remaining } }

    /// <summary>
    /// Cuts a span at the effective sample of every event inside it.
    /// </summary>
    /// <param name="span">The span. An event scheduled before its first sample is late and takes that sample; one
    /// scheduled inside it takes its own; one scheduled at or after its end stays pending. A span of no samples
    /// applies nothing and leaves every event pending.</param>
    /// <param name="pending">The pending events.</param>
    /// <returns>The stretches, with the events applied at the first sample of each, ordered by effective sample then
    /// sequence number then content; and the events left.</returns>
    /// <remarks>The events are in their total order, so those due are a prefix: they are walked and copied, and the events left are the tail of the list, shared, so a cut costs by the events due and not by the events held.</remarks>
    let cut span pending =
        if Span.count span = 0L<sample> then
            { Stretches = []; Remaining = pending }
        else
            let applied, remaining = splitBefore (Span.endExclusive span) [] pending.Held
            cutSplit span pending applied remaining

    /// <summary>
    /// The first withdrawal in force that names an event.
    /// </summary>
    /// <param name="forced">The targets withdrawn so far, each with the withdrawal that first named it.</param>
    /// <param name="scheduled">The event.</param>
    /// <returns>The withdrawal that drops the event, or nothing when none does.</returns>
    let private droppedBy forced scheduled =
        Targeting.named scheduled.Event |> List.tryPick (fun target -> Map.tryFind target forced)

    /// <summary>
    /// Goes through the events applied in their order, dropping each that a withdrawal before it names.
    /// </summary>
    /// <param name="forced">The targets withdrawn so far, each with the withdrawal that first named it.</param>
    /// <param name="kept">The events kept so far, latest first.</param>
    /// <param name="gone">The events dropped so far with the withdrawal of each, latest first.</param>
    /// <param name="withdrawals">The withdrawals met so far, latest first.</param>
    /// <param name="applied">The events still to go through, in order.</param>
    /// <returns>The targets withdrawn, the events kept and the events dropped with their withdrawals, in order, and the withdrawals met, in order.</returns>
    [<TailCall>]
    let rec private sieved forced kept gone withdrawals applied =
        match applied with
        | [] -> forced, List.rev kept, List.rev gone, List.rev withdrawals
        | landed :: rest ->
            match droppedBy forced landed.Effective, landed.Effective.Event with
            | Some by, _ ->
                sieved forced kept ((by, { landed.Effective with At = landed.Requested }) :: gone) withdrawals rest
            | None, WithdrawPending targets ->
                let grown = targets |> Set.fold (fun held target -> if Map.containsKey target held then held else Map.add target landed.Effective held) forced
                sieved grown (landed :: kept) gone (landed.Effective :: withdrawals) rest
            | None, _ -> sieved forced (landed :: kept) gone withdrawals rest

    /// <summary>
    /// Cuts a span whose due events include a withdrawal.
    /// </summary>
    /// <param name="span">The span.</param>
    /// <param name="due">The events scheduled before the end of the span.</param>
    /// <param name="remaining">The events scheduled at or after it.</param>
    /// <returns>The cuts without the events the withdrawals drop, and what each withdrawal dropped.</returns>
    let private withdrawn span due remaining =
        let first = Span.first span
        let ending = Span.endExclusive span
        let forced, kept, gone, met = sieved Map.empty [] [] [] (landedOf first due)

        let stay, alsoGone =
            remaining
            |> List.fold
                (fun (stayed, taken) scheduled ->
                    match droppedBy forced scheduled with
                    | Some by -> stayed, (by, scheduled) :: taken
                    | None -> scheduled :: stayed, taken)
                ([], [])

        let dropped = gone @ List.rev alsoGone

        let reports =
            met
            |> List.map (fun by ->
                { By = by
                  Dropped = dropped |> List.filter (fun (name, _) -> name = by) |> List.map snd })

        struct ({ Stretches = stretchesOf first ending kept; Remaining = { Held = List.rev stay } }, reports)

    /// <summary>
    /// Cuts a span as cut does and applies the withdrawals among the events it applies.
    /// </summary>
    /// <param name="span">The span, as for cut.</param>
    /// <param name="pending">The pending events.</param>
    /// <returns>The cuts, in which an event that a withdrawal before it in the total order names is neither applied nor left, and for each withdrawal applied the events it dropped.</returns>
    /// <remarks>
    /// A withdrawal is an event in the total order: it drops the events that sort after it and name one of its targets, among those the call applies after it and among those that stay pending, so that the result does not depend on where a span is cut into calls. An event sorted before it, or entered after it was applied, is not dropped. With no withdrawal among the events applied the cuts are those of cut, with the same allocation.
    /// </remarks>
    let cutWithdrawing span pending =
        match Span.count span = 0L<sample> with
        | true -> struct ({ Stretches = []; Remaining = pending }, [])
        | false ->
            let due, remaining = splitBefore (Span.endExclusive span) [] pending.Held

            match due |> List.exists _.Event.IsWithdrawPending with
            | false -> struct (cutSplit span pending due remaining, [])
            | true -> withdrawn span due remaining
