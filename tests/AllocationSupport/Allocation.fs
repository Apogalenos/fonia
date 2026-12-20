module Fonia.Tests.Allocation

open System

/// <summary>
/// The bytes the current thread allocates while a run goes once.
/// </summary>
/// <param name="run">The run, already prepared.</param>
/// <returns>The bytes the thread's counter moved by.</returns>
let private reading run =
    let before = GC.GetAllocatedBytesForCurrentThread()
    run ()
    GC.GetAllocatedBytesForCurrentThread() - before

/// <summary>
/// The bytes a run allocates, taken as the least of three consecutive readings, each of a freshly prepared run, after one
/// prepared run that is not read.
/// </summary>
/// <param name="prepare">What makes one run: everything the run needs is made here, outside any reading, and the run it returns is the window that is read.</param>
/// <returns>The least of the three readings.</returns>
/// <remarks>
/// The rule of the allocation tests (18 December 2026): a real allocation of a run is made by every run and shows in all three readings; a stray charge to the thread's counter within one window (PITFALLS T-028) shows in some and not in the others, so the least of the three is the run's own. The unread run first pays what is paid once (compilation, type loading, a lazily made table), so no reading carries it. An allocation made only by the first run is therefore NOT covered by a test that goes through this function; the tests of first-call cost, if one is wanted, read the counter on their own and say so. An allocation made by some of the runs and not by others is not reported either, unless all three readings carry it.
/// The rule has a complement in the host: every test project that holds an allocation test imports Allocation.props, which switches concurrent garbage collection off for the host (the guard's check Allocation hosts asks for it). The two remedies do different things. The least of three removes a stray charge whatever makes it, but only when the charge is not in all three readings. Collecting non-concurrently removes the largest known maker of a stray charge, the work or bookkeeping of a background collection that the thread's counter is charged with when the collection overlaps a window (every window read exact with it off, in 150,000 windows of a scratch process, 34,495 of them overlapping collections; with it on, 3,310 read high). Neither replaces the other: the second changes the host's collector only, no library project and no expectation.
/// </remarks>
let leastBytesOf prepare =
    prepare () ()
    let first = reading (prepare ())
    let second = reading (prepare ())
    let third = reading (prepare ())
    min first (min second third)

/// <summary>
/// The bytes an action allocates when it runs once, as the least of three readings after one warm-up run.
/// </summary>
/// <param name="action">The action.</param>
/// <returns>The least of the three readings.</returns>
let bytesOf action = leastBytesOf (fun () -> action)

/// <summary>
/// The bytes an action allocates over a number of runs together, as the least of three readings of the whole, after one warm-up of the whole.
/// </summary>
/// <param name="runs">How many runs of the action make one reading.</param>
/// <param name="action">The action.</param>
/// <returns>The least of the three readings.</returns>
let bytesOverRuns runs action =
    bytesOf (fun () ->
        for _ in 1..runs do
            action ())

/// <summary>
/// The bytes the reading itself costs when the run does nothing, as the least of three readings.
/// </summary>
/// <returns>The bytes of an empty reading.</returns>
let bytesOfNothing () = bytesOf ignore
