module Fonia.Engine.Tests.VoiceTableTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.VoiceSupport

/// <summary>
/// A steal of a test, in plain numbers.
/// </summary>
/// <param name="at">The sample of the start.</param>
/// <param name="victim">The identity number of the victim.</param>
/// <param name="replacement">The identity number of the instance that stole.</param>
/// <param name="removed">The sample the victim is removed at.</param>
/// <returns>The steal.</returns>
let private steal at victim replacement removed =
    { StolenAt = sample at
      Victim = InstanceId victim
      Replacement = InstanceId replacement
      RemovedAt = sample removed }

/// <summary>
/// A start that must be refused or must steal, as the table's answer.
/// </summary>
/// <param name="table">The table.</param>
/// <param name="identity">The identity number.</param>
/// <param name="at">The sample.</param>
/// <returns>The answer of the table.</returns>
let private startedAnswer table (identity, at) = VoiceTable.start (instance identity at) table

/// <summary>
/// A capacity below one is refused, and one is the least.
/// </summary>
[<Fact>]
let ``a capacity below one is refused`` () =
    same (Error(CapacityBelowOne 0)) (Capacity.create 0)
    same (Error(CapacityBelowOne -3)) (Capacity.create -3)
    same (Ok 1) (Capacity.create 1 |> Result.map Capacity.voices)
    same (Ok 16) (Capacity.create 16 |> Result.map Capacity.voices)

/// <summary>
/// An empty table has every slot free and answers every function without an instance.
/// </summary>
[<Fact>]
let ``an empty table has every slot free and no instance`` () =
    let table = emptyTable 3 4
    same 3 (Capacity.voices (VoiceTable.capacity table))
    same 6 (VoiceTable.slotCount table)
    same 0 (VoiceTable.count table)
    same [] (VoiceTable.instances table)
    same [ None; None; None; None; None; None ] (slotNumbers table)
    same None (VoiceTable.find (InstanceId 7L) table |> Option.map _.Identity)
    same None (VoiceTable.slotOf (InstanceId 7L) table)
    same (Error(UnknownInstance(InstanceId 7L))) (VoiceTable.release (InstanceId 7L) (sample 3L) (fade 5L) table)
    let after, removed = VoiceTable.removeDue (sample 100L) table
    same table after
    same [] removed

/// <summary>
/// The first start takes the first slot and steals nothing.
/// </summary>
[<Fact>]
let ``the first start takes the first slot and steals nothing`` () =
    let answer = startedAnswer (emptyTable 2 4) (5L, 10L)
    let table = fst (Result.defaultWith (fun _ -> failwith "refused") answer)
    same (Ok None) (answer |> Result.map snd)
    same [ (5L, 10L, Sounding) ] (facts table)
    same [ Some 5L; None; None; None ] (slotNumbers table)
    same (Some 0) (VoiceTable.slotOf (InstanceId 5L) table)
    same 1 (VoiceTable.count table)

/// <summary>
/// A start takes the lowest free slot, and the order of mixing is by start sample and identity, whatever the slots hold.
/// </summary>
[<Fact>]
let ``a start takes the lowest free slot and the order of mixing is not the slot order`` () =
    let table = startedAll (emptyTable 4 4) [ (10L, 0L); (11L, 1L); (12L, 2L) ]
    let table = released table (11L, 5L, 1L)
    let table, removed = VoiceTable.removeDue (sample 6L) table
    same [ 11L ] (removed |> List.map (fun one -> numberOf one.Identity))
    same [ Some 10L; None; Some 12L; None; None; None; None; None ] (slotNumbers table)
    let table = started table (13L, 7L)
    same (Some 1) (VoiceTable.slotOf (InstanceId 13L) table)
    same [ (10L, 0L, Sounding); (12L, 2L, Sounding); (13L, 7L, Sounding) ] (facts table)
    let table = started table (9L, 7L)
    same [ (10L, 0L, Sounding); (12L, 2L, Sounding); (9L, 7L, Sounding); (13L, 7L, Sounding) ] (facts table)

/// <summary>
/// The order of mixing is the same whatever the order the instances are started in.
/// </summary>
[<Fact>]
let ``the order of mixing does not depend on the history of insertion`` () =
    let starts = [ (3L, 5L); (1L, 5L); (2L, 4L) ]
    let expected = [ (2L, 4L, Sounding); (1L, 5L, Sounding); (3L, 5L, Sounding) ]
    same expected (facts (startedAll (emptyTable 4 4) starts))
    same expected (facts (startedAll (emptyTable 4 4) (List.rev starts)))
    same expected (facts (startedAll (emptyTable 4 4) [ (1L, 5L); (2L, 4L); (3L, 5L) ]))

/// <summary>
/// An identity already held is refused whatever its phase, and the table is the same.
/// </summary>
[<Fact>]
let ``a duplicate identity is refused and the table is unchanged`` () =
    let table = startedAll (emptyTable 1 4) [ (5L, 0L); (6L, 3L) ]
    same (Error(DuplicateInstance(InstanceId 6L))) (startedAnswer table (6L, 9L) |> Result.map snd)
    same (Error(DuplicateInstance(InstanceId 5L))) (startedAnswer table (5L, 9L) |> Result.map snd)
    let sounding = startedAll (emptyTable 2 4) [ (5L, 0L) ]
    same (Error(DuplicateInstance(InstanceId 5L))) (startedAnswer sounding (5L, 0L) |> Result.map snd)

/// <summary>
/// An instance handed over in another phase is entered as sounding.
/// </summary>
[<Fact>]
let ``an instance handed over is entered as sounding`` () =
    let handed = { instance 5L 0L with Life = Stolen(sample 9L) }
    let table = VoiceTable.start handed (emptyTable 2 4) |> Result.map (fst >> facts)
    same (Ok [ (5L, 0L, Sounding) ]) table

/// <summary>
/// A release moves a sounding instance to releasing with the removal sample the policy gives; a second release and the release of a stolen instance are refused.
/// </summary>
[<Fact>]
let ``a release gives the removal sample and a second release is refused`` () =
    let table = startedAll (emptyTable 1 4) [ (5L, 10L) ]
    let table = released table (5L, 20L, 5L)
    same [ (5L, 10L, Releasing(sample 25L)) ] (facts table)
    same (Error(NotSounding(InstanceId 5L))) (VoiceTable.release (InstanceId 5L) (sample 22L) (fade 1L) table)
    same (Error(UnknownInstance(InstanceId 6L))) (VoiceTable.release (InstanceId 6L) (sample 22L) (fade 1L) table)
    let answer = startedAnswer table (6L, 21L)
    let stolen = fst (Result.defaultWith (fun _ -> failwith "refused") answer)
    same (Ok(Some(steal 21L 5L 6L 25L))) (answer |> Result.map snd)
    same (Error(NotSounding(InstanceId 5L))) (VoiceTable.release (InstanceId 5L) (sample 22L) (fade 1L) stolen)

/// <summary>
/// An instance is removed at its removal sample and not before; what is removed comes back in the order of mixing.
/// </summary>
[<Fact>]
let ``an instance is due at its removal sample and not one sample before`` () =
    let table = startedAll (emptyTable 3 4) [ (1L, 0L); (2L, 1L); (3L, 2L) ]
    let table = released (released table (1L, 5L, 5L)) (3L, 5L, 5L)
    let early, none = VoiceTable.removeDue (sample 9L) table
    same table early
    same [] none
    let due, removed = VoiceTable.removeDue (sample 10L) table
    same [ 1L; 3L ] (removed |> List.map (fun one -> numberOf one.Identity))
    same [ (2L, 1L, Sounding) ] (facts due)
    same [ None; Some 2L; None; None; None; None ] (slotNumbers due)
    same (None) (VoiceTable.find (InstanceId 1L) due |> Option.map _.Identity)

/// <summary>
/// With one voice a start steals the only instance, which fades in its slot while the new one takes the other; with no slot free the start is refused until the victim is removed.
/// </summary>
[<Fact>]
let ``with a capacity of one a steal fades the victim beside its replacement`` () =
    let table = startedAll (emptyTable 1 4) [ (1L, 0L) ]
    let answer = startedAnswer table (2L, 5L)
    let stolen = fst (Result.defaultWith (fun _ -> failwith "refused") answer)
    same (Ok(Some(steal 5L 1L 2L 9L))) (answer |> Result.map snd)
    same [ (1L, 0L, Stolen(sample 9L)); (2L, 5L, Sounding) ] (facts stolen)
    same [ Some 1L; Some 2L ] (slotNumbers stolen)
    same (Error(GhostsFull(InstanceId 3L))) (startedAnswer stolen (3L, 6L) |> Result.map snd)
    same (Error(GhostsFull(InstanceId 3L))) (startedAnswer stolen (3L, 8L) |> Result.map snd)
    let later, removed = VoiceTable.removeDue (sample 9L) stolen
    same [ 1L ] (removed |> List.map (fun one -> numberOf one.Identity))
    same [ None; Some 2L ] (slotNumbers later)
    let answer = startedAnswer later (3L, 10L)
    same (Ok(Some(steal 10L 2L 3L 14L))) (answer |> Result.map snd)
    same (Some 0) (answer |> Result.toOption |> Option.bind (fun (next, _) -> VoiceTable.slotOf (InstanceId 3L) next))

/// <summary>
/// A burst of starts at one sample may steal an instance started at that sample: the victim is the oldest by start sample then identity, whatever the sample of the new start.
/// </summary>
[<Fact>]
let ``an instance started at the same sample may be stolen`` () =
    let table = startedAll (emptyTable 2 4) [ (2L, 5L); (1L, 5L) ]
    same (Ok(Some(steal 5L 1L 3L 9L))) (startedAnswer table (3L, 5L) |> Result.map snd)
    let one = startedAll (emptyTable 1 4) [ (1L, 0L) ]
    same (Ok(Some(steal 0L 1L 2L 4L))) (startedAnswer one (2L, 0L) |> Result.map snd)

/// <summary>
/// With every voice sounding the oldest start is the victim.
/// </summary>
[<Fact>]
let ``the victim among sounding instances is the one that started first`` () =
    let table = startedAll (emptyTable 3 4) [ (1L, 5L); (2L, 3L); (3L, 9L) ]
    let answer = startedAnswer table (4L, 20L)
    same (Ok(Some(steal 20L 2L 4L 24L))) (answer |> Result.map snd)
    let next = fst (Result.defaultWith (fun _ -> failwith "refused") answer)
    same [ (2L, 3L, Stolen(sample 24L)); (1L, 5L, Sounding); (3L, 9L, Sounding); (4L, 20L, Sounding) ] (facts next)

/// <summary>
/// Sounding instances that started at the same sample are told apart by identity, the least first.
/// </summary>
[<Fact>]
let ``a tie of start sample among sounding instances is broken by identity`` () =
    let table = startedAll (emptyTable 3 4) [ (7L, 4L); (2L, 4L); (5L, 6L) ]
    same (Ok(Some(steal 20L 2L 9L 24L))) (startedAnswer table (9L, 20L) |> Result.map snd)

/// <summary>
/// An instance already releasing is stolen before an older one that is sounding.
/// </summary>
[<Fact>]
let ``a releasing instance is stolen before an older sounding one`` () =
    let table = startedAll (emptyTable 3 4) [ (1L, 0L); (2L, 1L); (3L, 9L) ]
    let table = released table (3L, 12L, 100L)
    same (Ok(Some(steal 20L 3L 4L 112L))) (startedAnswer table (4L, 20L) |> Result.map snd)

/// <summary>
/// Among several releasing instances the oldest start is the victim, while an older sounding one is left.
/// </summary>
[<Fact>]
let ``among releasing instances the oldest start is the victim`` () =
    let table = startedAll (emptyTable 3 4) [ (4L, 8L); (5L, 2L); (6L, 0L) ]
    let table = released (released table (4L, 9L, 100L)) (5L, 10L, 100L)
    same (Ok(Some(steal 20L 5L 7L 110L))) (startedAnswer table (7L, 20L) |> Result.map snd)

/// <summary>
/// Releasing instances that started at the same sample are told apart by identity, the least first, and a sounding one older than both is left.
/// </summary>
[<Fact>]
let ``a tie of start sample among releasing instances is broken by identity`` () =
    let table = startedAll (emptyTable 3 4) [ (9L, 3L); (6L, 3L); (1L, 0L) ]
    let table = released (released table (9L, 5L, 100L)) (6L, 5L, 100L)
    same (Ok(Some(steal 20L 6L 7L 105L))) (startedAnswer table (7L, 20L) |> Result.map snd)

/// <summary>
/// An instance already stolen is never the victim again, however old, and a second steal makes its own fade.
/// </summary>
[<Fact>]
let ``a stolen instance is not stolen again`` () =
    let table = startedAll (emptyTable 2 4) [ (1L, 0L); (2L, 1L) ]
    let table = started table (3L, 5L)
    same [ (1L, 0L, Stolen(sample 9L)); (2L, 1L, Sounding); (3L, 5L, Sounding) ] (facts table)
    let answer = startedAnswer table (4L, 6L)
    same (Ok(Some(steal 6L 2L 4L 10L))) (answer |> Result.map snd)
    let next = fst (Result.defaultWith (fun _ -> failwith "refused") answer)
    same [ (1L, 0L, Stolen(sample 9L)); (2L, 1L, Stolen(sample 10L)); (3L, 5L, Sounding); (4L, 6L, Sounding) ] (facts next)
    same (Error(GhostsFull(InstanceId 5L))) (startedAnswer next (5L, 7L) |> Result.map snd)

/// <summary>
/// A stolen releasing instance keeps the removal sample of its own release: it is already fading and gets no second fade.
/// </summary>
[<Fact>]
let ``a stolen releasing instance keeps its own removal sample`` () =
    let table = released (startedAll (emptyTable 1 4) [ (1L, 0L) ]) (1L, 2L, 100L)
    same [ (1L, 0L, Releasing(sample 102L)) ] (facts table)
    let answer = startedAnswer table (2L, 3L)
    same (Ok(Some(steal 3L 1L 2L 102L))) (answer |> Result.map snd)
    let next = fst (Result.defaultWith (fun _ -> failwith "refused") answer)
    same [ (1L, 0L, Stolen(sample 102L)); (2L, 3L, Sounding) ] (facts next)

/// <summary>
/// A refused start, a release and a removal leave the table they were given as it was.
/// </summary>
[<Fact>]
let ``an operation leaves the table it was given as it was`` () =
    let table = startedAll (emptyTable 2 4) [ (1L, 0L); (2L, 1L) ]
    let before = VoiceTable.slots table
    let _ = VoiceTable.start (instance 3L 5L) table
    let _ = VoiceTable.release (InstanceId 1L) (sample 6L) (fade 3L) table
    let _ = VoiceTable.removeDue (sample 100L) table
    same before (VoiceTable.slots table)
    same [ (1L, 0L, Sounding); (2L, 1L, Sounding) ] (facts table)
