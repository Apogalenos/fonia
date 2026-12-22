module Fonia.Device.Tests.FollowingTests

open System
open System.Threading
open Xunit
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport

/// <summary>
/// A pause that says to go on a number of times, then to end.
/// </summary>
/// <param name="times">The times it says to go on.</param>
/// <returns>The pause.</returns>
let private going times =
    let left = ref times

    fun () ->
        let more = left.Value > 0
        left.Value <- left.Value - 1
        more

/// <summary>
/// A reading that answers each of the values in turn.
/// </summary>
/// <param name="values">The values, in order.</param>
/// <returns>The reading.</returns>
let private reading values =
    let left = ref values

    fun () ->
        let now = List.head left.Value
        left.Value <- List.tail left.Value
        now

/// <summary>
/// Each value that differs from the one before is told once, and a value that does not differ is not told.
/// </summary>
[<Fact>]
let ``a change is told once and a repeat is not told`` () =
    let told = ref []
    Following.watch (going 5) (reading [ 1; 2; 2; 3; 1 ]) (fun now -> told.Value <- now :: told.Value) 1
    same [ 2; 3; 1 ] (List.rev told.Value)

/// <summary>
/// The follower tells a change on its own thread and nothing after it has been stopped.
/// </summary>
[<Fact>]
let ``a follower tells a change and nothing after the stop`` () =
    let current = ref 1
    let told = new ManualResetEventSlim()
    let values = ref []

    let describe () = Volatile.Read(&current.contents)

    match
        Following.every 5 describe (fun now ->
            values.Value <- now :: values.Value
            told.Set())
    with
    | Error fault -> failwith $"%A{fault}"
    | Ok stop ->
        Volatile.Write(&current.contents, 2)
        Assert.True(told.Wait(TimeSpan.FromSeconds 30.0), "the change was not told")
        stop ()
        Volatile.Write(&current.contents, 3)
        Thread.Sleep 100
        same [ 2 ] values.Value
