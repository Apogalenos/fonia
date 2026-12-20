module Fonia.Device.Tests.MailboxTests

open System
open System.Diagnostics
open System.Threading
open System.Threading.Tasks
open Xunit
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport

/// <summary>
/// An empty mailbox gives nothing and stays open; items come out in the order they went in, and a take empties it.
/// </summary>
[<Fact>]
let ``a mailbox gives back what was posted in the order it was posted, once`` () =
    let box = Mailbox.make ()
    same [] (Mailbox.takeAll box)
    same true (Mailbox.post 1 box)
    same true (Mailbox.post 2 box)
    same true (Mailbox.post 3 box)
    same [ 1; 2; 3 ] (Mailbox.takeAll box)
    same [] (Mailbox.takeAll box)
    same true (Mailbox.post 4 box)
    same [ 4 ] (Mailbox.takeAll box)

/// <summary>
/// Shutting gives the items left once, then nothing; a post to a shut mailbox leaves nothing and says so, and a take from it is empty.
/// </summary>
[<Fact>]
let ``a shut mailbox gives its leftovers once and refuses every later post`` () =
    let box = Mailbox.make ()
    Mailbox.post "a" box |> ignore
    Mailbox.post "b" box |> ignore
    same (Some [ "a"; "b" ]) (Mailbox.shut box)
    same None (Mailbox.shut box)
    same false (Mailbox.post "c" box)
    same [] (Mailbox.takeAll box)
    same None (Mailbox.shut box)

/// <summary>
/// A mailbox shut while empty gives an empty list the first time, which is not the same as nothing.
/// </summary>
[<Fact>]
let ``shutting an empty mailbox gives an empty list the first time and nothing the second`` () =
    let box = Mailbox.make ()
    same (Some []) (Mailbox.shut box)
    same None (Mailbox.shut box)

/// <summary>
/// Several senders on real threads post numbered items while one taker takes: every item is taken exactly once, and each sender's items come out in the order that sender posted them.
/// </summary>
/// <param name="senders">How many sending threads.</param>
/// <param name="each">How many items each sends.</param>
[<Theory>]
[<InlineData(2, 100000)>]
[<InlineData(4, 50000)>]
[<InlineData(8, 20000)>]
let ``senders racing lose nothing, repeat nothing and keep each sender's order`` senders each =
    let box = Mailbox.make ()
    let gate = new ManualResetEventSlim(false)

    let work =
        [ for sender in 0 .. senders - 1 ->
              Task.Factory.StartNew(
                  Func<unit>(fun () ->
                      gate.Wait(TimeSpan.FromSeconds 60.0) |> ignore

                      for number in 0 .. each - 1 do
                          Mailbox.post (sender, number) box |> ignore),
                  TaskCreationOptions.LongRunning
              ) ]

    let taken = ResizeArray<int * int>()
    gate.Set()

    let clock = Stopwatch.StartNew()

    while not (work |> List.forall _.IsCompleted) && clock.Elapsed < TimeSpan.FromSeconds 60.0 do
        taken.AddRange(Mailbox.takeAll box)

    work |> List.iter (fun task -> Assert.True(task.Wait(TimeSpan.FromSeconds 60.0), "a sending task did not end within a minute"))
    taken.AddRange(Mailbox.takeAll box)
    same (senders * each) taken.Count

    for sender in 0 .. senders - 1 do
        let mine = taken |> Seq.filter (fun (who, _) -> who = sender) |> Seq.map snd |> List.ofSeq
        same [ 0 .. each - 1 ] mine

/// <summary>
/// A sender racing the shut: every post that said true is in what the shut returned or in an earlier take; every post that said false is in neither.
/// </summary>
[<Fact>]
let ``a post that said it was left is found and one that said it was not is not`` () =
    for _ in 1..200 do
        let box = Mailbox.make ()
        let accepted = ResizeArray<int>()
        let gate = new ManualResetEventSlim(false)

        let sender =
            Task.Factory.StartNew(
                Func<unit>(fun () ->
                    gate.Wait(TimeSpan.FromSeconds 60.0) |> ignore

                    for number in 0..500 do
                        if Mailbox.post number box then
                            accepted.Add number),
                TaskCreationOptions.LongRunning
            )

        gate.Set()
        let early = Mailbox.takeAll box
        let late = Mailbox.shut box |> Option.defaultValue []
        Assert.True(sender.Wait(TimeSpan.FromSeconds 60.0), "the sender task did not end within a minute")
        same (List.ofSeq accepted) (early @ late)
