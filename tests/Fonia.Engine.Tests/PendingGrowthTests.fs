[<Xunit.Collection("allocation")>]
module Fonia.Engine.Tests.PendingGrowthTests

open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Tests.Allocation
open Fonia.Engine.Tests.EventSupport

/// <summary>
/// The pending events as the engine kept them before the store was made linear: every event put in by itself, the whole list sorted again each time.
/// </summary>
/// <param name="events">The events, in the order they are put in.</param>
/// <returns>The events in their total order.</returns>
let private oneByOne events =
    events |> List.fold (fun held scheduled -> scheduled :: held |> List.sort) []

/// <summary>
/// The cut of a sorted list as it was made before: a partition of the whole list at the end of the span.
/// </summary>
/// <param name="first">The first sample of the span.</param>
/// <param name="count">The number of samples.</param>
/// <param name="held">The pending events in their total order.</param>
/// <returns>The events applied with the samples they were asked for and took effect at, grouped by effective sample, and the events left.</returns>
let private partitioned first count held =
    let ending = (first + count) * 1L<sample>
    let start = first * 1L<sample>
    let applied, remaining = held |> List.partition (fun scheduled -> scheduled.At < ending)

    let groups =
        applied
        |> List.map (fun scheduled -> { Effective = { scheduled with At = max scheduled.At start }; Requested = scheduled.At })
        |> List.sort
        |> List.groupBy _.Effective.At

    groups, remaining

/// <summary>
/// The events applied and the events left of a cut made by the store.
/// </summary>
/// <param name="first">The first sample of the span.</param>
/// <param name="count">The number of samples.</param>
/// <param name="events">The events.</param>
/// <returns>The same pair as the reference cut gives.</returns>
let private cutByStore first count events =
    let cuts = events |> Pending.ofList |> Pending.cut (span first count)

    let groups =
        cuts.Stretches
        |> List.filter (fun one -> not (List.isEmpty one.Applied))
        |> List.map (fun one -> one.From, one.Applied)

    groups, Pending.toList cuts.Remaining

/// <summary>
/// Events at distinct samples far from a call, a number of them.
/// </summary>
/// <param name="from">The first sample.</param>
/// <param name="count">How many.</param>
/// <returns>The events, in order.</returns>
let private spread from count =
    [ for index in 0 .. count - 1 -> ev (from + int64 index * 7L) (int64 index + 1L) (release (int64 index % 4L)) ]

/// <summary>
/// Putting in a batch at once gives the value that putting in each event by itself and sorting again gave.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``a batch put in at once equals the events put in one by one with a sort each time`` () =
    let cases = Gen.zip anyScheduledList anyScheduledList
    Prop.forAll (Arb.fromGen cases) (fun (held, batch) ->
        let store = Pending.ofList held
        Pending.toList (Pending.insertAll batch store) = oneByOne (held @ batch)
        && Pending.insertAll batch store = Pending.ofList (held @ batch))

/// <summary>
/// A cut gives the events applied and the events left that a partition of the whole list gave, for every span the generator reaches.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``a cut equals the partition of the whole list`` () =
    Prop.forAll (Arb.fromGen (Gen.zip anySpan anyScheduledList)) (fun ((first, count), events) ->
        let expectedGroups, expectedLeft = partitioned first count (oneByOne events)
        let groups, left = cutByStore first count events
        match count with
        | 0L -> groups = [] && left = oneByOne events
        | _ -> groups = expectedGroups && left = expectedLeft)

/// <summary>
/// Putting in nothing changes nothing, and putting a batch into an empty store is the batch in order.
/// </summary>
[<Fact>]
let ``putting in nothing changes nothing and a batch into an empty store is the batch in order`` () =
    let held = Pending.ofList [ ev 5L 1L (release 1L); ev 2L 2L (release 2L) ]
    same held (Pending.insertAll [] held)
    same Pending.empty (Pending.insertAll [] Pending.empty)
    same [ ev 2L 2L (release 2L); ev 5L 1L (release 1L) ] (Pending.toList (Pending.insertAll [ ev 5L 1L (release 1L); ev 2L 2L (release 2L) ] Pending.empty))

/// <summary>
/// A batch whose events sit before, among and after those held, with ties of sample and of sequence number, lands in the total order, and an event put in twice is there twice.
/// </summary>
[<Fact>]
let ``a batch before among and after the held events lands in the total order with duplicates kept`` () =
    let held = Pending.ofList [ ev 5L 1L (release 1L); ev 9L 1L (release 2L); ev 9L 2L (release 3L) ]
    let batch = [ ev 12L 1L (release 4L); ev 9L 1L (release 2L); ev 1L 1L (release 5L); ev 9L 1L (release 1L); ev 5L 1L (release 1L) ]

    same
        [ ev 1L 1L (release 5L)
          ev 5L 1L (release 1L)
          ev 5L 1L (release 1L)
          ev 9L 1L (release 1L)
          ev 9L 1L (release 2L)
          ev 9L 1L (release 2L)
          ev 9L 2L (release 3L)
          ev 12L 1L (release 4L) ]
        (Pending.toList (Pending.insertAll batch held))

/// <summary>
/// Cutting at the sample of the first held event, one before it and at the last, with the late events of one span, matches the partition.
/// </summary>
[<Fact>]
let ``cuts at the edges of the held events match the partition`` () =
    let events = [ ev 3L 5L (release 1L); ev 1L 9L (release 2L); ev 3L 1L (release 3L); ev 8L 1L (release 4L); ev 8L 1L (release 1L) ]

    for first, count in [ 0L, 0L; 0L, 1L; 0L, 3L; 1L, 2L; 2L, 1L; 3L, 5L; 3L, 6L; 8L, 1L; 9L, 4L; 20L, 5L ] do
        let expectedGroups, expectedLeft = partitioned first count (oneByOne events)
        let groups, left = cutByStore first count events

        match count with
        | 0L ->
            same [] groups
            same (oneByOne events) left
        | _ ->
            same expectedGroups groups
            same expectedLeft left

/// <summary>
/// Entering a batch allocates by the batch and the events held, not by their product.
/// </summary>
/// <remarks>
/// A batch of two thousand events into two thousand held: put in one by one with a sort each time the engine allocated about 130 kilobytes for each event, which is a few hundred megabytes. The bound is two hundred bytes for each event of the two together, the cost of copying the list once, sorting the batch and a few cells.
/// </remarks>
[<Fact>]
let ``entering a batch allocates by the batch and the held events and not by their product`` () =
    let held = Pending.ofList (spread 100000L 2000)
    let batch = spread 100003L 2000 |> List.rev
    let made = bytesOf (fun () -> Pending.insertAll batch held |> ignore)
    Assert.True(made < 200L * 4000L, $"entering 2000 events among 2000 held allocated {made} bytes")

/// <summary>
/// A cut with no event due allocates the same bytes whatever number of events are held.
/// </summary>
[<Fact>]
let ``a cut with nothing due allocates the same bytes for ten held events and for ten thousand`` () =
    let small = Pending.ofList (spread 100000L 10)
    let large = Pending.ofList (spread 100000L 10000)
    let now = span 0L 1024L
    let bytesFor held = bytesOf (fun () -> Pending.cut now held |> ignore)
    same (bytesFor small) (bytesFor large)
    Assert.True(bytesFor large <= 200L, $"a cut with nothing due allocated {bytesFor large} bytes")

/// <summary>
/// A cut with a few events due allocates by those events and not by the ones left.
/// </summary>
[<Fact>]
let ``a cut with ten events due allocates the same bytes for ten held events and for ten thousand left behind`` () =
    let due = spread 0L 10
    let small = Pending.ofList due
    let large = Pending.ofList (due @ spread 100000L 10000)
    let now = span 0L 1024L
    let bytesFor held = bytesOf (fun () -> Pending.cut now held |> ignore)
    same (bytesFor small) (bytesFor large)

/// <summary>
/// Two events that compare equal and differ in the sign of a zero stay in the order the one-by-one store gave: a later arrival before an earlier one, a batch before the events held.
/// </summary>
[<Fact>]
let ``events that compare equal keep the order of the one by one store down to the sign of a zero`` () =
    let setting value = ev 4L 1L (SetParameter(InstanceId 1L, ParameterName "a", value))
    let signs events = events |> List.map (fun scheduled -> match scheduled.Event with | SetParameter(_, _, value) -> System.Single.IsNegative value | _ -> false)
    let positive, negative = setting 0.0f, setting -0.0f

    for arrivals in [ [ positive; negative ]; [ negative; positive ]; [ positive; negative; positive ] ] do
        same (signs (oneByOne arrivals)) (signs (Pending.toList (Pending.ofList arrivals)))
        same (signs (oneByOne (negative :: arrivals))) (signs (Pending.toList (Pending.insertAll arrivals (Pending.ofList [ negative ]))))
