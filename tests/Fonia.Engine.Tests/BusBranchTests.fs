module Fonia.Engine.Tests.BusBranchTests

open System
open System.Threading
open System.Threading.Tasks
open Xunit
open Fonia.Engine
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Render
open Fonia.Engine.Tests.BusSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.FrozenOracleTests
open Fonia.Engine.Tests.ScriptReader

let private prefixLength = 9000

let private stepLength = 300

let private afterLength = 31000

let private total = prefixLength + stepLength + afterLength

/// <summary>
/// The workload of the bus tests: three buses (two delivering to the main mix, one to the other), four voices routed and not, a release and the removals that are refused and allowed.
/// </summary>
/// <returns>The written events.</returns>
let private workload () =
    [ Score.at 0L<sample> (Score.declareBus "outer" reverbBusId Main)
      Score.at 0L<sample> (Score.declareBus "inner" echoBusId (Bus(BusName "outer")))
      Score.at 0L<sample> (Score.declareBus "hall" echoverbBusId Main) ]
    @ startedInto 0L voiceId 1 "inner"
    @ startedInto 777L secondVoiceId 2 "hall"
    @ [ Score.at 4097L<sample> (Score.start voiceId 3 []) ]
    @ startedInto 9000L voiceId 4 "outer"
    @ [ Score.at 6000L<sample> (Score.release 1)
        Score.at 7000L<sample> (Score.removeBus "inner")
        Score.at 12000L<sample> (Score.removeBus "outer")
        Score.at 14000L<sample> (Score.release 2)
        Score.at 15000L<sample> (Score.removeBus "hall")
        Score.at 16000L<sample> (Score.release 4)
        Score.at 17000L<sample> (Score.removeBus "outer") ]

/// <summary>
/// An engine with the workload entered, and buffers for calls of a length.
/// </summary>
/// <param name="callLength">The longest call.</param>
/// <returns>The engine at sample zero and the buffers.</returns>
let private started callLength =
    let engine = busEngineOf MixedOnly 4 3
    Engine.enter (scheduled (workload ())) engine, lentOf callLength engine

/// <summary>
/// The words of the state of each bus in the order of declaration: its name's length, its clock, its cells and its rings.
/// </summary>
/// <param name="engine">The engine.</param>
/// <returns>The words of each bus.</returns>
let private busWordsOf engine =
    Engine.buses engine
    |> List.map (fun one ->
        let state = Sounding.state one.BusSounding
        let clock = State.clock state / 1L<sample>
        let cells = State.cells state |> List.map (fun (Phase.Phase steps) -> steps)

        let rings =
            State.rings state
            |> List.collect (fun ring -> uint32 (DelayRing.capacity ring) :: (DelayRing.contents ring |> Array.map BitConverter.SingleToUInt32Bits |> List.ofArray))

        uint32 clock :: uint32 (clock >>> 32) :: cells @ rings |> Array.ofList)

/// <summary>
/// The hash of the state of each instance and of each bus.
/// </summary>
/// <param name="engine">The engine.</param>
/// <returns>The hashes.</returns>
let private statesOf engine =
    stateHashesOf engine, busWordsOf engine |> List.map hashOfWords

/// <summary>
/// An engine moved through calls of the given lengths from an offset.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine.</param>
/// <param name="output">The array written.</param>
/// <param name="first">The offset of the first call's samples.</param>
/// <param name="counts">The lengths of the calls.</param>
/// <returns>The engine after the last call.</returns>
let private through lent engine output first counts = advanceThrough lent engine output first counts

/// <summary>
/// The text of a journal entry, in which two entries are the same when they say the same.
/// </summary>
/// <param name="entry">The entry.</param>
/// <returns>The text.</returns>
let private entryText entry =
    match entry with
    | Applied landed -> "applied " + describe (fun _ -> "") landed.Effective
    | Refused(landed, reason) -> $"refused {reasonText reason} " + describe (fun _ -> "") landed.Effective
    | Stole(sequence, steal) -> $"stole {sequence} {steal.Victim} {steal.RemovedAt}"
    | Admitted keys -> $"admitted {keys.Length}"
    | AdmissionRefused key -> $"admission-refused {key.Id}"
    | Withdrew(sequence, dropped) -> $"withdrew {sequence} {List.length dropped}"

/// <summary>
/// An engine played through calls of one length to the end of the workload.
/// </summary>
/// <param name="engine">The engine at sample zero with its events entered.</param>
/// <param name="callLength">The length of each call.</param>
/// <returns>The samples, the entries of every call and the engine at the end.</returns>
let private playedAll engine callLength =
    let lent = lentOf callLength engine
    let output = Array.zeroCreate<float32> total

    let step (running, offset, entries) count =
        let next, recorded = calledOnce lent output offset count running
        next, offset + count, entries @ recorded

    let ended, _, entries = cutsOf callLength total |> List.fold step (engine, 0, [])
    output, entries, ended

/// <summary>
/// The workload played in calls of one length: the samples, the text of the journal and the states at the end.
/// </summary>
/// <param name="callLength">The length of each call.</param>
/// <returns>The samples as bit patterns, the journal's text and the states.</returns>
let private playedThrough callLength =
    let engine, _ = started callLength
    let output, entries, ended = playedAll engine callLength
    patternsOf output, entries |> List.map entryText, statesOf ended

/// <summary>
/// The workload gives the same samples, the same journal and the same states at every length of call, and the bus's events are applied or refused as the workload says.
/// </summary>
/// <param name="callLength">The length of each call.</param>
[<Theory>]
[<InlineData(1)>]
[<InlineData(81)>]
[<InlineData(83)>]
[<InlineData(127)>]
[<InlineData(1000)>]
[<InlineData(4096)>]
let ``the workload with buses gives the same bits and journal at any length of call`` callLength =
    let wantedSamples, wantedJournal, wantedStates = playedThrough 4096
    let samples, journal, states = playedThrough callLength

    same wantedSamples samples
    same wantedJournal journal
    same wantedStates states
    same true (wantedSamples |> Array.exists (fun pattern -> pattern <> 0u))

    let refused = wantedJournal |> List.filter (fun line -> line.StartsWith "refused")
    same 1 (List.length refused)
    same true (refused |> List.forall (fun line -> line.StartsWith "refused bus-in-use deliver remove-bus"))

/// <summary>
/// A journal replayed on a fresh engine gives the same samples and the same journal, the refused events included.
/// </summary>
[<Fact>]
let ``a journal of the workload replayed on a fresh engine gives the same samples and journal`` () =
    let engine, _ = started 4096
    let output, recorded, ended = playedAll engine 4096
    same true (Engine.clock ended = int64 total * 1L<sample>)

    let events =
        recorded
        |> List.choose (function
            | Applied landed -> Some landed.Effective
            | Refused(landed, _) -> Some landed.Effective
            | Stole _ -> None
            | Admitted _ -> None
            | AdmissionRefused _ -> None
            | Withdrew(_, _) -> None)

    let replayed, again, _ = playedAll (Engine.enter events (busEngineOf MixedOnly 4 3)) 4096

    same (patternsOf output) (patternsOf replayed)
    same (recorded |> List.map entryText) (again |> List.map entryText)

/// <summary>
/// An engine with buses advanced twice from one state, both results kept, continues from each as a fresh engine given the same events does, whatever the buffers were used for between.
/// </summary>
[<Fact>]
let ``an engine with buses advanced twice from one state continues from each result as a fresh engine does`` () =
    let engine, lent = started 4096
    let branchPoint = through lent engine (Array.zeroCreate<float32> prefixLength) 0 (cutsOf 700 prefixLength)
    let before = statesOf branchPoint
    let firstStep = Array.zeroCreate<float32> stepLength
    let secondStep = Array.zeroCreate<float32> stepLength
    let first = through lent branchPoint firstStep 0 [ stepLength ]
    let second = through lent branchPoint secondStep 0 [ stepLength ]
    same (patternsOf firstStep) (patternsOf secondStep)
    same (statesOf first) (statesOf second)

    let fresh, freshLent = started 4096
    let freshOutput = Array.zeroCreate<float32> total
    through freshLent fresh freshOutput 0 (cutsOf 700 prefixLength @ [ stepLength ] @ cutsOf 1000 afterLength) |> ignore
    let wanted = patternsOf freshOutput[prefixLength + stepLength ..]

    let continued from counts =
        let output = Array.zeroCreate<float32> afterLength
        let ended = through lent from output 0 counts
        patternsOf output, statesOf ended

    let fromFirst, endFirst = continued first (cutsOf 77 afterLength)
    let fromSecond, endSecond = continued second (cutsOf 130 afterLength)
    same wanted fromFirst
    same wanted fromSecond
    same endFirst endSecond

    through lent branchPoint (Array.zeroCreate<float32> 500) 0 [ 500 ] |> ignore
    let fromFirstAgain, _ = continued first (cutsOf 513 afterLength)
    same wanted fromFirstAgain
    same before (statesOf branchPoint)
    same true (wanted |> Array.exists (fun pattern -> pattern <> 0u))

/// <summary>
/// Two engines with buses made from one state and advanced on two threads at once, each with buffers of its own, give the bits that one of them gives alone.
/// </summary>
/// <remarks>
/// The threads start together at a barrier with a wait of thirty seconds, the two tasks are waited for at most 120 seconds, and the round is repeated forty times.
/// </remarks>
[<Fact>]
let ``two engines with buses made from one state and advanced on two threads at once give the bits of one advanced alone`` () =
    let engine, lent = started 4096
    let branchPoint = through lent engine (Array.zeroCreate<float32> prefixLength) 0 (cutsOf 700 prefixLength)

    let alone counts threadLent =
        let output = Array.zeroCreate<float32> afterLength
        through threadLent branchPoint output 0 counts |> ignore
        patternsOf output

    let sequential = alone (cutsOf 64 afterLength) lent
    let leftLent = lentOf 4096 engine
    let rightLent = lentOf 4096 engine

    let round () =
        use barrier = new Barrier(2)

        let work threadLent counts =
            Task.Run(fun () ->
                match barrier.SignalAndWait(TimeSpan.FromSeconds 30.0) with
                | false -> None
                | true -> Some(alone counts threadLent))

        let left = work leftLent (cutsOf 64 afterLength)
        let right = work rightLent (cutsOf 97 afterLength)

        match Task.WaitAll([| left :> Task; right :> Task |], TimeSpan.FromSeconds 120.0) with
        | false -> "a thread did not finish"
        | true ->
            match left.Result, right.Result with
            | Some one, Some other when one = sequential && other = sequential -> ""
            | Some _, Some _ -> "the two threads did not both give the samples of the run alone"
            | _ -> "a thread did not reach the barrier"

    same [] ([ for _ in 1..40 -> round () ] |> List.filter (fun text -> text <> ""))
