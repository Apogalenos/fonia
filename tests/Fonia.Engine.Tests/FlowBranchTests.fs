module Fonia.Engine.Tests.FlowBranchTests

open System
open System.Threading
open System.Threading.Tasks
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Flow
open Fonia.Engine
open Fonia.Synth
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// The ports a sound hands out.
/// </summary>
type Voice =
    {
        /// The pitch, in hertz.
        Pitch: Port<hertz>
        /// The level, with no unit.
        Level: Port<1>
    }

let private sound =
    Score.declare
        7
        3
        0.05
        (Synth.sineAt (Synth.parameter "pitch" Frequency 440.0) |> Synth.ringModulate (Synth.parameter "level" Level 1.0))
        (fun key -> { Pitch = Port.hertz key "pitch"; Level = Port.dimensionless key "level" })

let private ports = snd sound

let private prefixLength = 6000

let private stepLength = 300

let private afterLength = 6000

let private written =
    [ Score.atSecond 0.0 (Score.start 7 5 [])
      Score.atSecond 0.05 (Score.start 7 6 [])
      Score.sendFlow ports.Pitch 5 Base (Flow.fromNow (hertz 660.0) (seconds 0.05) Ease.smooth) |> Score.atSecond 0.01
      Score.sendFlow ports.Pitch 5 (Modulation(LayerName "vibrato")) (Flow.sine (hertz 6.0) |> Flow.scale (hertz 4.0)) |> Score.atSecond 0.02
      Score.sendFlow ports.Pitch 5 (Modulation(LayerName "drift")) (Flow.sine (hertz 0.7) |> Flow.scale (hertz 9.0)) |> Score.atSecond 0.03
      Score.sendFlow ports.Level 5 Base (Flow.fromNow 0.5 (seconds 0.02) Ease.linear) |> Score.atSecond 0.04
      Score.sendFlow ports.Pitch 6 Base (Flow.fromNow (hertz 330.0) (seconds 0.2) Ease.smooth) |> Score.atSecond 0.06
      Score.sendFlow ports.Pitch 6 (Modulation(LayerName "vibrato")) (Flow.sine (hertz 5.0) |> Flow.scale (hertz 3.0)) |> Score.atSecond 0.07
      Score.sendFlow ports.Level 6 (Modulation(LayerName "tremolo")) (Flow.sine (hertz 7.0) |> Flow.scale 0.1) |> Score.atSecond 0.08
      Score.sendFlow ports.Pitch 5 (Modulation(LayerName "drift")) (Flow.sine (hertz 1.1) |> Flow.scale (hertz 5.0)) |> Score.atSecond 0.15
      Score.sendFlow ports.Pitch 6 Base (Flow.fromNow (hertz 550.0) (seconds 0.1) Ease.linear) |> Score.atSecond 0.2
      Score.atSecond 0.25 (Score.release 5) ]

/// <summary>
/// The value of a result that the test knows must be made.
/// </summary>
/// <param name="what">What was being made.</param>
/// <param name="result">The result.</param>
/// <returns>The value.</returns>
let private ok what result =
    match result with
    | Ok found -> found
    | Error fault -> failwith $"{what}: %A{fault}"

/// <summary>
/// An engine with the written events entered, and buffers for calls of a length.
/// </summary>
/// <param name="callLength">The longest call.</param>
/// <returns>The engine at sample zero and the buffers.</returns>
let private started callLength =
    let engine = Score.definitions 48000 [ fst sound ] |> ok "definitions" |> Engine.create 48000 4 0.01 |> ok "engine"
    let scheduled = Score.scheduleChecked engine written |> ok "schedule"
    Engine.enter scheduled engine, (Lent.make callLength 1 engine |> ok "lent")

/// <summary>
/// The lengths of the calls that cover a number of samples.
/// </summary>
/// <param name="callLength">The longest call.</param>
/// <param name="total">The samples.</param>
/// <returns>Full calls, then the remainder.</returns>
let private cuts callLength total = [ for start in 0..callLength .. total - 1 -> min callLength (total - start) ]

/// <summary>
/// An engine moved through calls of the given lengths, writing the mix from an offset.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine.</param>
/// <param name="output">The array written.</param>
/// <param name="first">The offset of the first call's samples.</param>
/// <param name="counts">The lengths of the calls.</param>
/// <returns>The engine after the last call.</returns>
let private through lent engine output first counts =
    counts
    |> List.fold
        (fun (before, offset) count ->
            let next, _ = calledOnce lent output offset count before
            next, offset + count)
        (engine, first)
    |> fst

/// <summary>
/// An engine on its way through calls: the engine, the array it writes, where its next call writes and the lengths of the calls left.
/// </summary>
type private Run =
    {
        /// The engine after the calls so far.
        RunEngine: Engine
        /// The array written.
        RunOutput: float32[]
        /// Where the next call's first sample goes.
        RunOffset: int
        /// The lengths of the calls left.
        RunCounts: int list
    }

/// <summary>
/// A run after one call of its own, or the run itself when no call is left.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="run">The run.</param>
/// <returns>The run after its next call.</returns>
let private turn lent run =
    match run.RunCounts with
    | [] -> run
    | count :: rest ->
        let moved, _ = calledOnce lent run.RunOutput run.RunOffset count run.RunEngine
        { run with RunEngine = moved; RunOffset = run.RunOffset + count; RunCounts = rest }

/// <summary>
/// Two runs moved one call of the first and one call of the second in turn, so that anything a call leaves behind is there for the other's next call.
/// </summary>
/// <param name="lent">The buffers both are called with.</param>
/// <param name="left">The first run.</param>
/// <param name="right">The second run.</param>
/// <returns>The two runs after their last calls.</returns>
let rec private alternate lent left right =
    match left.RunCounts, right.RunCounts with
    | [], [] -> left, right
    | _ -> alternate lent (turn lent left) (turn lent right)

/// <summary>
/// A run from an engine.
/// </summary>
/// <param name="engine">The engine.</param>
/// <param name="counts">The lengths of its calls.</param>
/// <returns>The run, with an output of the samples the calls cover.</returns>
let private runOf engine counts =
    { RunEngine = engine
      RunOutput = Array.zeroCreate<float32> (List.sum counts)
      RunOffset = 0
      RunCounts = counts }

/// <summary>
/// The bit patterns of samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The patterns.</returns>
let private bits samples = Array.map BitConverter.SingleToUInt32Bits samples

/// <summary>
/// A run moved through all its calls.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="run">The run.</param>
/// <returns>The run after its last call.</returns>
let rec private finished lent run =
    match run.RunCounts with
    | [] -> run
    | _ -> finished lent (turn lent run)

/// <summary>
/// The samples of a fresh engine given the same events, called through the prefix, one step and the rest.
/// </summary>
/// <returns>The patterns of the step and of the rest.</returns>
let private freshSamples () =
    let engine, lent = started 4096
    let output = Array.zeroCreate<float32> (prefixLength + stepLength + afterLength)
    through lent engine output 0 (cuts 700 prefixLength @ [ stepLength ] @ cuts 1000 afterLength) |> ignore
    bits output[prefixLength .. prefixLength + stepLength - 1], bits output[prefixLength + stepLength ..]

/// <summary>
/// An engine with flows in force on its ports, advanced twice from one state with both results kept, continues from each result and from the original again as a fresh engine fed the same events does, bit for bit, though the calls of the continuations are taken in turn with calls of other lengths.
/// </summary>
/// <remarks>
/// The engine is a value that may be kept and continued from twice. Anything a flow's evaluation carried in storage that two continuations reach would be overwritten between a write and a read by the call of the other, and the samples would differ. The lengths of the calls differ (77, 130, 200 and 513), so that the two continuations are never at the same clock. The expected samples come from a fresh engine, not from the engines under test.
/// </remarks>
[<Fact>]
let ``an engine with flows advanced twice from one state continues from each result and from the original as a fresh engine does`` () =
    let engine, lent = started 4096
    let branchPoint = through lent engine (Array.zeroCreate<float32> prefixLength) 0 (cuts 700 prefixLength)
    let firstStep = Array.zeroCreate<float32> stepLength
    let secondStep = Array.zeroCreate<float32> stepLength
    let first = through lent branchPoint firstStep 0 [ stepLength ]
    let second = through lent branchPoint secondStep 0 [ stepLength ]
    let wantedStep, wanted = freshSamples ()
    same wantedStep (bits firstStep)
    same wantedStep (bits secondStep)

    let fromFirst, fromSecond = alternate lent (runOf first (cuts 77 afterLength)) (runOf second (cuts 130 afterLength))
    same wanted (bits fromFirst.RunOutput)
    same wanted (bits fromSecond.RunOutput)

    let thirdStep = Array.zeroCreate<float32> stepLength
    let third = through lent branchPoint thirdStep 0 [ stepLength ]
    same wantedStep (bits thirdStep)

    let fromThird, fromFirstAgain = alternate lent (runOf third (cuts 200 afterLength)) (runOf first (cuts 513 afterLength))
    same wanted (bits fromThird.RunOutput)
    same wanted (bits fromFirstAgain.RunOutput)
    same true (wanted |> Array.exists (fun pattern -> pattern <> 0u))

/// <summary>
/// Two engines made from one state and advanced on two threads at once give the bits that the same two give one after the other.
/// </summary>
/// <remarks>
/// Each thread has buffers of its own, as a caller who advances two engines at once must; what the two engines have in common is the state they were made from. The threads start together at a barrier, for forty rounds, and every wait is bounded: a thread that does not arrive, or a pair that does not finish, is an assertion that fails, never a test that hangs.
/// </remarks>
[<Fact>]
let ``two engines made from one state and advanced on two threads at once give the bits of the same two advanced one after the other`` () =
    let engine, lent = started 4096
    let branchPoint = through lent engine (Array.zeroCreate<float32> prefixLength) 0 (cuts 700 prefixLength)
    let _, wanted = freshSamples ()
    let afterStep = through lent branchPoint (Array.zeroCreate<float32> stepLength) 0 [ stepLength ]
    let sequential = bits (finished lent (runOf afterStep (cuts 64 afterLength))).RunOutput
    same wanted sequential

    let leftLent = Lent.make 4096 1 engine |> ok "lent"
    let rightLent = Lent.make 4096 1 engine |> ok "lent"

    let round () =
        use barrier = new Barrier(2)

        let work threadLent counts =
            Task.Run(fun () ->
                match barrier.SignalAndWait(TimeSpan.FromSeconds 30.0) with
                | false -> None
                | true -> Some(bits (finished threadLent (runOf afterStep counts)).RunOutput))

        let left = work leftLent (cuts 64 afterLength)
        let right = work rightLent (cuts 97 afterLength)

        match Task.WaitAll([| left :> Task; right :> Task |], TimeSpan.FromSeconds 120.0) with
        | false -> "a thread did not finish"
        | true ->
            match left.Result, right.Result with
            | Some one, Some other when one = sequential && other = sequential -> ""
            | Some _, Some _ -> "the two threads did not both give the samples of the sequential run"
            | _ -> "a thread did not reach the barrier"

    let failures = [ for _ in 1..40 -> round () ] |> List.filter (fun text -> text <> "")
    same [] failures

/// <summary>
/// A tree of distinct moves, as many leaves as given, joined by sums.
/// </summary>
/// <param name="first">The index of the first leaf.</param>
/// <param name="count">The number of leaves, at least one.</param>
/// <returns>The flow, of `2 * count - 1` nodes.</returns>
let rec private moves first count =
    match count with
    | 1 -> Move(Number.ofFloat (float first), Number.ofFloat (float first + 0.5), Number.ofFloat 1.0, Ease.linear)
    | _ -> Add(moves first (count / 2), moves (first + count / 2) (count - count / 2))

/// <summary>
/// A flow of 256 nodes, the most a plan may have, as the source of a port is evaluated by the engine in the lent store, equals the plain evaluator in a scratch of its own, bit for bit, at a clock before, inside and after its start and with the store used by a flow of another shape between.
/// </summary>
[<Fact>]
let ``a plan of the greatest size is filled by the engine from the lent store as the plain evaluator fills it`` () =
    let expression = Clamp(Number.ofFloat -1e9, Number.ofFloat 1e9, moves 0 128)
    let plan = Plan.compile (SampleRate.create 48000 |> ok "rate") expression |> ok "plan"
    same 256 (Plan.nodeCount plan)
    let store = ParameterSource.flowStore ()
    let source = ParameterSource.Flow { FlowPlan = plan; FlowStart = 100L<sample> }
    let other = Plan.compile (SampleRate.create 48000 |> ok "rate") (Sine(Constant(Number.ofFloat 5.0), Number.ofFloat 1.0)) |> ok "plan"

    for clock in [ 0L; 90L; 100L; 3000L ] do
        let block = Array.zeroCreate<float32> 600
        let expected = Array.zeroCreate<float32> 600
        ParameterSource.fillBlock (ParameterSource.Flow { FlowPlan = other; FlowStart = 0L<sample> }) store (clock * 1L<sample>) block 0 300
        ParameterSource.fillBlock source store (clock * 1L<sample>) block 0 600
        Evaluation.fill plan (Evaluation.scratch plan 256) 100L clock 0 600 expected
        same (bits expected) (bits block)
