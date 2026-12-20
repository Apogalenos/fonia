[<Xunit.Collection("allocation")>]
module Fonia.Tests.AllocationTests

open System
open Xunit
open Fonia.Tests.Allocation

let private arrayBytes = 24L + 4L * 1000L

/// <summary>
/// An action that makes a thousand-element array on the calls the rule names and keeps it, so that nothing can leave it out.
/// </summary>
/// <param name="allocatesOn">Whether the call of this number (the first call is number one, the unread warm-up) allocates.</param>
/// <returns>The action.</returns>
let private allocatingOn allocatesOn =
    let calls = ref 0
    let kept = Array.zeroCreate<float32[]> 1

    fun () ->
        calls.Value <- calls.Value + 1

        match allocatesOn calls.Value with
        | true -> kept[0] <- Array.zeroCreate<float32> 1000
        | false -> ()

/// <summary>
/// An action that allocates the same bytes on every call is reported at those bytes: every one of the three readings carries them.
/// </summary>
[<Fact>]
let ``an action that allocates on every call is reported at what it allocates`` () =
    Assert.Equal(arrayBytes, bytesOf (allocatingOn (fun _ -> true)))

/// <summary>
/// An action that allocates only on every call after the warm-up (the three that are read) is reported at what it allocates.
/// </summary>
[<Fact>]
let ``an action that allocates on every read call is reported at what it allocates`` () =
    Assert.Equal(arrayBytes, bytesOf (allocatingOn (fun call -> call > 1)))

/// <summary>
/// An action that allocates only on its first call is reported at zero, because the warm-up pays it before any reading: a first-call allocation is not covered by the tests that go through the rule.
/// </summary>
[<Fact>]
let ``an action that allocates only on its first call is reported at zero`` () =
    Assert.Equal(0L, bytesOf (allocatingOn (fun call -> call = 1)))

/// <summary>
/// An action that allocates on one of the three read calls, which is what a stray charge to the thread looks like, is reported at zero, whichever of the three it is.
/// </summary>
[<Fact>]
let ``an action that allocates on one of the three read calls is reported at zero`` () =
    for stray in [ 2; 3; 4 ] do
        Assert.Equal(0L, bytesOf (allocatingOn (fun call -> call = stray)))

/// <summary>
/// An action that allocates on two of the three read calls is reported at zero: the rule keeps the least of three, so only an allocation in all three is reported.
/// </summary>
[<Fact>]
let ``an action that allocates on two of the three read calls is reported at zero`` () =
    for spared in [ 2; 3; 4 ] do
        Assert.Equal(0L, bytesOf (allocatingOn (fun call -> call > 1 && call <> spared)))

/// <summary>
/// A stray charge on top of a real allocation does not move the figure: the reading without it is the least.
/// </summary>
[<Fact>]
let ``a stray charge on one reading does not move what every call allocates`` () =
    let calls = ref 0
    let kept = Array.zeroCreate<float32[]> 1

    let action () =
        calls.Value <- calls.Value + 1
        kept[0] <- Array.zeroCreate<float32> 1000

        match calls.Value with
        | 3 -> kept[0] <- Array.zeroCreate<float32> 1000
        | _ -> ()

    Assert.Equal(arrayBytes, bytesOf action)

/// <summary>
/// The runs of a window are all counted: ten runs of an action that allocates an array each are reported at ten arrays.
/// </summary>
[<Fact>]
let ``the runs of a window are counted together`` () =
    Assert.Equal(10L * arrayBytes, bytesOverRuns 10 (allocatingOn (fun _ -> true)))

/// <summary>
/// What a preparation allocates is not read: only the run it returns is, and the preparation is made again for every reading.
/// </summary>
[<Fact>]
let ``the preparation of a run is made for each reading and is not counted`` () =
    let prepared = ref 0
    let kept = Array.zeroCreate<float32[]> 1

    let prepare () =
        prepared.Value <- prepared.Value + 1
        let own = Array.zeroCreate<float32> 100000
        fun () -> kept[0] <- own

    Assert.Equal(0L, leastBytesOf prepare)
    Assert.Equal(4, prepared.Value)

/// <summary>
/// A run that allocates and is prepared afresh each time is reported at what it allocates.
/// </summary>
[<Fact>]
let ``a prepared run that allocates is reported at what it allocates`` () =
    let kept = Array.zeroCreate<float32[]> 1

    let prepare () =
        let size = 1000
        fun () -> kept[0] <- Array.zeroCreate<float32> size

    Assert.Equal(arrayBytes, leastBytesOf prepare)

/// <summary>
/// An action that does nothing is reported at zero, the cost of the reading itself.
/// </summary>
[<Fact>]
let ``an action that does nothing is reported at zero`` () =
    Assert.Equal(0L, bytesOfNothing ())

/// <summary>
/// The host of the allocation tests collects garbage non-concurrently: a background collection's work is otherwise charged to the thread's counter inside a window (PITFALLS T-028), which the least of three readings forgives only when it is not in all of them.
/// </summary>
[<Fact>]
let ``the test host collects garbage non-concurrently`` () =
    Assert.Equal("false", (string (AppContext.GetData "System.GC.Concurrent")).ToLowerInvariant())
