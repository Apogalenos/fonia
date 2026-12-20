module Fonia.Engine.Tests.WithdrawAdvanceTests

open Xunit
open Fonia.Engine
open Fonia.Primitives
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

let private total = 16000

let private withdrawal = ev 5000L 4L (WithdrawPending(Set.ofList [ TargetInstance(InstanceId 2L) ]))

let private others =
    [ ev 0L 1L (Score.start 1 1 [ "pitch", 440.0 ])
      ev 0L 2L (Score.start 1 2 [ "pitch", 550.0 ])
      ev 2000L 3L (Score.set 2 "pitch" 600.0)
      ev 6000L 5L (Score.ramp 2 "pitch" 900.0 2000L<sample>)
      ev 7000L 6L (Score.set 1 "pitch" 500.0)
      ev 9000L 7L (Score.release 2)
      ev 12000L 8L (Score.release 1) ]

let private withIt = withdrawal :: others |> List.sort

let private without =
    others |> List.filter (fun scheduled -> scheduled.Sequence <> 5L && scheduled.Sequence <> 7L)

/// <summary>
/// The lengths of calls of one size that make up the span.
/// </summary>
/// <param name="size">The size.</param>
/// <returns>The lengths, the last the remainder.</returns>
let private callsOf size =
    List.replicate (total / size) size @ (if total % size = 0 then [] else [ total % size ])

/// <summary>
/// The piece played through calls of the given lengths.
/// </summary>
/// <param name="events">The events, all delivered before the first call.</param>
/// <param name="lengths">The lengths of the calls.</param>
/// <returns>What was heard, recorded, and the engine at the end.</returns>
let private playedIn events lengths =
    let engine = engineOf 8 480
    play (lentFor total engine) engine (deliveredFirst events lengths)

/// <summary>
/// The entries of a run as lines, without the withdrawal's own two.
/// </summary>
/// <param name="run">The run.</param>
/// <returns>The lines.</returns>
let private linesWithout run =
    run.Recorded
    |> List.filter (fun entry ->
        match entry with
        | Applied landed -> not landed.Effective.Event.IsWithdrawPending
        | Withdrew(_, _) -> false
        | Refused(_, _) -> true
        | Stole(_, _) -> true
        | Admitted _ -> true
        | AdmissionRefused _ -> true)
    |> List.map (lineOf true)

/// <summary>
/// A part withdrawn on a boundary leaves exactly the events before it: the piece with the withdrawal renders the bits, and records the entries, of the piece written without the later events of its target, whatever the length of the calls, and not the bits of the piece with those events.
/// </summary>
/// <param name="size">The length of the calls.</param>
[<Theory>]
[<InlineData(16000)>]
[<InlineData(4096)>]
[<InlineData(128)>]
[<InlineData(7)>]
[<InlineData(1)>]
let ``a withdrawn target leaves exactly the events before the withdrawal at every call length`` size =
    let reference = playedIn without [ total ]
    let made = playedIn withIt (callsOf size)
    sameSamples reference.Heard made.Heard
    same (linesWithout reference) (linesWithout made)

    let kept = playedIn (withdrawal :: others |> List.filter (fun scheduled -> not scheduled.Event.IsWithdrawPending)) [ total ]
    same false (reference.Heard = kept.Heard)

/// <summary>
/// The journal records the withdrawal as applied, then what it dropped, the same for every length of call; and a voice sounding at the withdrawal keeps sounding because only pending events go.
/// </summary>
[<Fact>]
let ``the journal says what was dropped and the sounding voice keeps sounding`` () =
    let dropped = withIt |> List.filter (fun scheduled -> scheduled.Sequence = 5L || scheduled.Sequence = 7L)

    for size in [ 16000; 1000; 7 ] do
        let made = playedIn withIt (callsOf size)
        same [ 4L, dropped ] (Journal.withdrawals { Entries = made.Recorded })

        let at = made.Recorded |> List.findIndex (function Withdrew(_, _) -> true | _ -> false)
        same true (match List.item (at - 1) made.Recorded with Applied landed -> landed.Effective.Event.IsWithdrawPending | _ -> false)

        let stillSounding = VoiceTable.find (InstanceId 2L) (Engine.table made.Ended)
        same true (match stillSounding with Some one -> one.Life = Sounding | None -> false)

    let released = playedIn (withdrawal :: others |> List.filter (fun scheduled -> not scheduled.Event.IsWithdrawPending)) [ total ]
    same true (VoiceTable.find (InstanceId 2L) (Engine.table released.Ended) |> Option.forall (fun one -> one.Life <> Sounding))

/// <summary>
/// An event for the target entered after the withdrawal was applied is a new event and is applied; one entered before it, for a later sample, is dropped.
/// </summary>
[<Fact>]
let ``an event entered after the withdrawal is applied is not dropped`` () =
    let engine = engineOf 8 480
    let lent = lentFor total engine

    let commands =
        (withdrawal :: others |> List.sort |> List.map Deliver)
        @ [ Advance 5500L<sample>
            Deliver(ev 6500L 20L (Score.set 2 "pitch" 700.0))
            Advance 10500L<sample> ]

    let made = play lent engine commands

    let sequences =
        made.Recorded |> List.choose (function Applied landed -> Some landed.Effective.Sequence | _ -> None)

    same true (List.contains 20L sequences)
    same false (List.contains 5L sequences)
    same false (List.contains 7L sequences)
