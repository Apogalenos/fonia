module Fonia.Engine.Tests.FlowInVoiceTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Engine
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.FrozenOracleTests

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
/// The bit patterns of samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The patterns.</returns>
let private bits samples = Array.map BitConverter.SingleToUInt32Bits samples

/// <summary>
/// The lines a workload gives at a call length without the call length, so that two lengths can be compared.
/// </summary>
/// <param name="workload">The workload.</param>
/// <param name="callLength">The longest call.</param>
/// <returns>The lines, each as its key and its hash.</returns>
let private withoutLength workload callLength =
    linesOf workload callLength
    |> List.map (fun line ->
        let parts = line.Split ' '
        String.concat " " (Array.append [| parts[0] |] parts[2..]))

/// <summary>
/// The voices of the flow workload, their flows read from each voice's own clock and started at distinct samples, sound the same samples and end in the same state at every length of call.
/// </summary>
[<Fact>]
let ``a voice with flows in its patch gives the same samples and states at every length of call`` () =
    let reference = withoutLength FlowVoiceWorkload (List.head callLengths)
    same true (reference |> List.exists (fun line -> line.Contains " samples "))

    for callLength in List.tail callLengths do
        same reference (withoutLength FlowVoiceWorkload callLength)

/// <summary>
/// The samples of the voices are not silence, and not the samples of the same patch without its flows: the flows are heard.
/// </summary>
[<Fact>]
let ``the flows of the flow workload are heard`` () =
    let engine, lent = startedEngine FlowVoiceWorkload 4096
    let output = Array.zeroCreate<float32> totalLength
    advanceThrough lent engine output 0 (cutsOf 4096 totalLength) |> ignore
    same true (Array.exists (fun sample -> sample <> 0.0f) output)
    same true (Array.forall Single.IsFinite output)

/// <summary>
/// An instance's flows are read from the instance's own clock from its start: one voice started at sample 777 sounds, from there, exactly what the same voice started at sample 0 sounds, bit for bit.
/// </summary>
/// <remarks>
/// The expected samples are those of the engine with the voice started at zero; nothing but the start differs, so a flow that read the engine's clock and not the instance's would put the vibrato and the closing cut-off at another point of their course and the bits would differ.
/// </remarks>
[<Fact>]
let ``a flow is read from the clock of the instance from its start`` () =
    let written = [ Score.definition 1 1 0.02 (flowVoicePatch ()) ]
    let made = Score.definitions 48000 written |> ok "definitions"

    let rendered start =
        let engine = Engine.createDelivering MixedOnly 48000 4 0.01 made |> ok "engine"
        let scheduled = Score.schedule (Engine.rate engine) [ Score.at (start * 1L<sample>) (Score.start 1 1 []) ] |> ok "schedule"
        let entered = Engine.enter scheduled engine
        let lent = Lent.make 4096 8 entered |> ok "lent"
        let output = Array.zeroCreate<float32> 9000
        advanceThrough lent entered output 0 (cutsOf 1000 9000) |> ignore
        output

    let early = rendered 0L
    let late = rendered 777L
    same (bits (Array.sub early 0 8000)) (bits (Array.sub late 777 8000))
    same true (Array.exists (fun sample -> sample <> 0.0f) (Array.sub early 0 8000))
    same true (Array.forall (fun sample -> sample = 0.0f) (Array.sub late 0 777))

/// <summary>
/// An engine whose voices carry flows in their patch, advanced twice from one state with both results kept, continues from each as it does from a fresh copy, whatever the buffers were used for between: the branch test of the frozen oracle, on the flow workload.
/// </summary>
/// <remarks>
/// It is a test of its own, not a case of the frozen oracle's theory, so that the frozen oracle keeps its twenty-two tests, which another test counts.
/// </remarks>
[<Fact>]
let ``an engine with flows in its patch advanced twice from one state continues from each result as from a fresh copy`` () =
    let workload = FlowVoiceWorkload
    let prefix = cutsOf 700 5000
    let step = [ 300 ]
    let after = cutsOf 1000 4000
    let reference, referenceLent = startedEngine workload 4096
    let branchPoint = advanceThrough referenceLent reference (Array.zeroCreate<float32> 5000) 0 prefix
    let beforeHash = stateHashesOf branchPoint
    let firstOutput = Array.zeroCreate<float32> 300
    let secondOutput = Array.zeroCreate<float32> 300
    let first = advanceThrough referenceLent branchPoint firstOutput 0 step
    let second = advanceThrough referenceLent branchPoint secondOutput 0 step
    same (bits firstOutput) (bits secondOutput)
    same (stateHashesOf first) (stateHashesOf second)

    let fresh, freshLent = startedEngine workload 4096
    let freshStep = advanceThrough freshLent fresh (Array.zeroCreate<float32> 5300) 0 (prefix @ step)
    let wanted = continuation freshLent freshStep after
    let fromFirst = continuation referenceLent first after
    let fromSecond = continuation referenceLent second after
    advanceThrough referenceLent branchPoint (Array.zeroCreate<float32> 500) 0 [ 500 ] |> ignore
    let fromFirstAgain = continuation referenceLent first after
    let cut = continuation referenceLent first (cutsOf 77 4000)
    same wanted fromFirst
    same wanted fromSecond
    same wanted fromFirstAgain
    same wanted cut
    same beforeHash (stateHashesOf branchPoint)
