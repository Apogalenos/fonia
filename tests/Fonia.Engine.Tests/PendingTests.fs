module Fonia.Engine.Tests.PendingTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport

let private a = ev 9L 1L (release 1L)
let private b = ev 1L 2L (release 2L)
let private c = ev 5L 3L (release 3L)
let private d = ev 5L 1L (release 4L)

/// <summary>
/// No event is pending in an empty value.
/// </summary>
[<Fact>]
let ``nothing is pending in an empty value`` () =
    same 0 (Pending.count Pending.empty)
    same [] (Pending.toList Pending.empty)

/// <summary>
/// The events come out in order by sample then sequence number, whatever order they went in.
/// </summary>
[<Fact>]
let ``the events come out in their order whatever order they went in`` () =
    same [ b; d; c; a ] (Pending.toList (Pending.ofList [ a; b; c; d ]))
    same [ b; d; c; a ] (Pending.toList (Pending.ofList [ d; c; b; a ]))
    same 4 (Pending.count (Pending.ofList [ c; a; d; b ]))

/// <summary>
/// Every order of insertion of three events gives the same value.
/// </summary>
[<Fact>]
let ``all six orders of insertion of three events give one value`` () =
    let orders = [ [ a; b; c ]; [ a; c; b ]; [ b; a; c ]; [ b; c; a ]; [ c; a; b ]; [ c; b; a ] ]
    let values = orders |> List.map (List.fold (fun pending scheduled -> Pending.insert scheduled pending) Pending.empty)
    values |> List.iter (same (List.head values))

/// <summary>
/// Nothing is dropped: an event put in twice is there twice, and two events of one key but different content are ordered by content.
/// </summary>
[<Fact>]
let ``a repeated event is kept and a tie of key keeps both events in order of content`` () =
    let once = Pending.ofList [ a; b ]
    same [ b; a; a ] (Pending.toList (Pending.insert a once))
    same (Pending.ofList [ a; b; a ]) (Pending.insert a once)
    let low = ev 5L 1L (release 1L)
    let high = ev 5L 1L (release 2L)
    same [ low; high ] (Pending.toList (Pending.ofList [ high; low ]))
    same [ low; high ] (Pending.toList (Pending.ofList [ low; high ]))

/// <summary>
/// Taking the events before a sample takes those scheduled earlier and leaves the one scheduled for it.
/// </summary>
[<Fact>]
let ``taking the events before a sample leaves the events scheduled for it`` () =
    let pending = Pending.ofList [ a; b; c; d ]
    let take limit =
        let taken, left = Pending.takeBefore (limit * 1L<sample>) pending
        taken, Pending.toList left

    same ([], [ b; d; c; a ]) (take 1L)
    same ([ b ], [ d; c; a ]) (take 2L)
    same ([ b ], [ d; c; a ]) (take 5L)
    same ([ b; d; c ], [ a ]) (take 6L)
    same ([ b; d; c ], [ a ]) (take 9L)
    same ([ b; d; c; a ], []) (take 10L)
    same ([], [ b; d; c; a ]) (take -4L)

/// <summary>
/// Taking from an empty value takes nothing.
/// </summary>
[<Fact>]
let ``taking from an empty value takes nothing`` () =
    let taken, left = Pending.takeBefore 100L<sample> Pending.empty
    same [] taken
    same Pending.empty left
