module Fonia.Engine.Tests.PendingCutsTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport

/// <summary>
/// A span is made from a first sample and a count that may be zero, and refused when either is negative or the end does not fit.
/// </summary>
[<Fact>]
let ``a span is refused when the first sample or the count is negative or the end does not fit`` () =
    let made first count = Span.create first count |> Result.map (fun made -> Span.first made, Span.count made, Span.endExclusive made)
    same (Ok(0L<sample>, 0L<sample>, 0L<sample>)) (made 0L<sample> 0L<sample>)
    same (Ok(10L<sample>, 5L<sample>, 15L<sample>)) (made 10L<sample> 5L<sample>)
    same (Ok(10L<sample>, 0L<sample>, 10L<sample>)) (made 10L<sample> 0L<sample>)
    same (Error(NegativeFirst -1L<sample>)) (made -1L<sample> 5L<sample>)
    same (Error(NegativeCount -1L<sample>)) (made 10L<sample> -1L<sample>)
    let last = System.Int64.MaxValue * 1L<sample>
    same (Ok(last - 3L<sample>, 3L<sample>, last)) (made (last - 3L<sample>) 3L<sample>)
    same (Error(PastTheLastSample(last - 3L<sample>, 4L<sample>))) (made (last - 3L<sample>) 4L<sample>)

let private r1 = release 1L
let private r2 = release 2L
let private r3 = release 3L

/// <summary>
/// With no event the span is one stretch with nothing applied.
/// </summary>
[<Fact>]
let ``a span with no event is one stretch with nothing applied`` () =
    same ([ stretch 10L 5L [] ], []) (cutOf 10L 5L [])

/// <summary>
/// An event at the first sample is applied before the only stretch.
/// </summary>
[<Fact>]
let ``an event at the first sample is applied before the only stretch`` () =
    same ([ stretch 10L 5L [ ev 10L 1L r1 ] ], []) (cutOf 10L 5L [ ev 10L 1L r1 ])

/// <summary>
/// An event at the last sample cuts the span so that one sample follows it.
/// </summary>
[<Fact>]
let ``an event at the last sample leaves one sample after the cut`` () =
    same ([ stretch 10L 4L []; stretch 14L 1L [ ev 14L 1L r1 ] ], []) (cutOf 10L 5L [ ev 14L 1L r1 ])

/// <summary>
/// An event one past the last sample, and any event further on, stays pending with its own sample.
/// </summary>
[<Fact>]
let ``an event one past the last sample or later stays pending unchanged`` () =
    same ([ stretch 10L 5L [] ], [ ev 15L 1L r1 ]) (cutOf 10L 5L [ ev 15L 1L r1 ])
    same ([ stretch 10L 5L [] ], [ ev 16L 1L r1; ev 1000L 2L r2 ]) (cutOf 10L 5L [ ev 1000L 2L r2; ev 16L 1L r1 ])

/// <summary>
/// An event before the span is late: it takes the first sample, whatever its own was.
/// </summary>
[<Fact>]
let ``a late event takes the first sample of the span`` () =
    same ([ stretchOf 10L 5L [ late 3L (ev 10L 7L r1) ] ], []) (cutOf 10L 5L [ ev 3L 7L r1 ])
    same ([ stretchOf 10L 5L [ late 9L (ev 10L 7L r1) ] ], []) (cutOf 10L 5L [ ev 9L 7L r1 ])
    same ([ stretchOf 10L 5L [ late -3L (ev 10L 7L r1) ] ], []) (cutOf 10L 5L [ ev -3L 7L r1 ])

/// <summary>
/// Late events are applied in sequence order, not in the order of the samples they were scheduled for.
/// </summary>
[<Fact>]
let ``late events are applied in sequence order and not in the order of their own samples`` () =
    let inOrder = [ late 4L (ev 10L 3L r2); late 0L (ev 10L 9L r1) ]
    same ([ stretchOf 10L 5L inOrder ], []) (cutOf 10L 5L [ ev 0L 9L r1; ev 4L 3L r2 ])
    same ([ stretchOf 10L 5L inOrder ], []) (cutOf 10L 5L [ ev 4L 3L r2; ev 0L 9L r1 ])

/// <summary>
/// A late event and an event at the first sample share the cut and are ordered by sequence number.
/// </summary>
[<Fact>]
let ``a late event and an event at the first sample are ordered by sequence number`` () =
    same
        ([ stretchOf 10L 5L [ onTime (ev 10L 2L r2); late 2L (ev 10L 5L r1) ] ], [])
        (cutOf 10L 5L [ ev 2L 5L r1; ev 10L 2L r2 ])

    same
        ([ stretchOf 10L 5L [ late 2L (ev 10L 1L r1); onTime (ev 10L 2L r2) ] ], [])
        (cutOf 10L 5L [ ev 2L 1L r1; ev 10L 2L r2 ])

/// <summary>
/// Two late events of one sequence number are ordered by content, not by the samples they were scheduled for.
/// </summary>
[<Fact>]
let ``a tie of sequence number among late events is broken by content`` () =
    let tied = [ late 4L (ev 10L 5L r1); late 2L (ev 10L 5L r2) ]
    same ([ stretchOf 10L 5L tied ], []) (cutOf 10L 5L [ ev 2L 5L r2; ev 4L 5L r1 ])
    same ([ stretchOf 10L 5L tied ], []) (cutOf 10L 5L [ ev 4L 5L r1; ev 2L 5L r2 ])

/// <summary>
/// Many events at one sample make one cut and are applied in sequence order.
/// </summary>
[<Fact>]
let ``many events at one sample make one cut in sequence order`` () =
    let inOrder = [ ev 12L 1L r1; ev 12L 2L r2; ev 12L 3L r3 ]
    same ([ stretch 10L 2L []; stretch 12L 3L inOrder ], []) (cutOf 10L 5L [ ev 12L 3L r3; ev 12L 1L r1; ev 12L 2L r2 ])

/// <summary>
/// Events at different samples make a stretch each.
/// </summary>
[<Fact>]
let ``events at different samples make a stretch each`` () =
    same
        ([ stretch 10L 2L []; stretch 12L 1L [ ev 12L 2L r1 ]; stretch 13L 2L [ ev 13L 1L r2 ] ], [])
        (cutOf 10L 5L [ ev 13L 1L r2; ev 12L 2L r1 ])

    same
        ([ stretch 10L 2L [ ev 10L 1L r1 ]; stretch 12L 3L [ ev 12L 2L r2 ] ], [])
        (cutOf 10L 5L [ ev 12L 2L r2; ev 10L 1L r1 ])

/// <summary>
/// One call holds late, inside and later events at once.
/// </summary>
[<Fact>]
let ``late and inside and past events of one span are each dealt with`` () =
    same
        ([ stretchOf 10L 2L [ late 4L (ev 10L 1L r1) ]; stretch 12L 3L [ ev 12L 2L r2 ] ], [ ev 15L 3L r3; ev 20L 4L r3 ])
        (cutOf 10L 5L [ ev 20L 4L r3; ev 15L 3L r3; ev 12L 2L r2; ev 4L 1L r1 ])

/// <summary>
/// A span of one sample takes the event at that sample and leaves the one after it.
/// </summary>
[<Fact>]
let ``a span of one sample takes the event at it and leaves the next`` () =
    same ([ stretch 10L 1L [ ev 10L 1L r1 ] ], [ ev 11L 2L r2 ]) (cutOf 10L 1L [ ev 11L 2L r2; ev 10L 1L r1 ])

/// <summary>
/// A span from the sample zero works like any other.
/// </summary>
[<Fact>]
let ``a span from sample zero cuts at its events`` () =
    same ([ stretch 0L 2L [ ev 0L 1L r1 ]; stretch 2L 3L [ ev 2L 2L r2 ] ], []) (cutOf 0L 5L [ ev 2L 2L r2; ev 0L 1L r1 ])

/// <summary>
/// A span of no samples applies nothing and leaves every event pending as it was, late or not.
/// </summary>
[<Fact>]
let ``a span of no samples applies nothing and leaves every event pending`` () =
    let events = [ ev 3L 1L r1; ev 10L 2L r2; ev 12L 3L r3 ]
    same ([], events) (cutOf 10L 0L events)
    same ([], []) (cutOf 10L 0L [])
    same ([], [ ev 0L 1L r1 ]) (cutOf 0L 0L [ ev 0L 1L r1 ])

/// <summary>
/// The events left at the end of a span are the pending events of the next one.
/// </summary>
[<Fact>]
let ``the events left by one span are applied by the next`` () =
    let first = Pending.ofList [ ev 12L 1L r1; ev 17L 2L r2 ] |> Pending.cut (span 10L 5L)
    same [ stretch 10L 2L []; stretch 12L 3L [ ev 12L 1L r1 ] ] first.Stretches
    let second = Pending.cut (span 15L 5L) first.Remaining
    same [ stretch 15L 2L []; stretch 17L 3L [ ev 17L 2L r2 ] ] second.Stretches
    same [] (Pending.toList second.Remaining)
