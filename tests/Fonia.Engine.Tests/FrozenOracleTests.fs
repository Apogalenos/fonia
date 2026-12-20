module Fonia.Engine.Tests.FrozenOracleTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Effects
open Fonia.Synth
open Fonia.Kernels
open Fonia.Place
open Fonia.Primitives
open Fonia.Render
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// The workloads of the contest, at the small size of a test.
/// </summary>
type Workload =
    | SineWorkload
    | SawWorkload
    | FmWorkload
    | EchoverbWorkload
    | StaggeredWorkload
    | PlacedWorkload
    | PlacedChangeWorkload
    | FlowVoiceWorkload

/// <summary>
/// The name a workload has in the stored file and in the names of the tests.
/// </summary>
/// <param name="workload">The workload.</param>
/// <returns>The name.</returns>
let nameOf workload =
    match workload with
    | SineWorkload -> "sine"
    | SawWorkload -> "saw"
    | FmWorkload -> "fm"
    | EchoverbWorkload -> "echoverb"
    | StaggeredWorkload -> "sine-staggered"
    | PlacedWorkload -> "placed"
    | PlacedChangeWorkload -> "placed-change"
    | FlowVoiceWorkload -> "flow-voice"

let workloads =
    [ SineWorkload; SawWorkload; FmWorkload; EchoverbWorkload; StaggeredWorkload; PlacedWorkload; PlacedChangeWorkload; FlowVoiceWorkload ]

/// <summary>
/// The workload that has a name.
/// </summary>
/// <param name="name">The name.</param>
/// <returns>The workload.</returns>
let workloadNamed name = workloads |> List.find (fun workload -> nameOf workload = name)

let callLengths = [ 1; 64; 127; 128; 129; 4096 ]

let totalLength = 16000

let changeFrame = 9001L

let changeFrames = 200

let private pitches = [ 110.0; 155.0; 220.0; 311.0 ]

/// <summary>
/// The bit patterns of a block of samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The patterns.</returns>
let private bits samples = Array.map BitConverter.SingleToUInt32Bits samples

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
/// The text of the SHA-256 of a run of words, each written as four bytes, least significant first.
/// </summary>
/// <param name="words">The words.</param>
/// <returns>The hash in lower-case hexadecimal.</returns>
let hashOfWords words =
    let bytes = Array.zeroCreate<byte> (4 * Array.length words)
    words |> Array.iteri (fun index word -> System.Buffers.Binary.BinaryPrimitives.WriteUInt32LittleEndian(Span<byte>(bytes, 4 * index, 4), word))
    (Convert.ToHexString(SHA256.HashData bytes)).ToLowerInvariant()

/// <summary>
/// The patch of the voice of the flow workload: a saw whose pitch is a port plus a vibrato that is a flow written into the patch, through a filter whose cut-off is a flow that closes, so that each voice carries flows read from its own clock.
/// </summary>
/// <returns>The patch.</returns>
let flowVoicePatch () =
    let pitch = Synth.parameter "pitch" Frequency 220.0
    let vibrato = Fonia.Flow.Flow.scale (Fonia.Flow.Units.hertz 6.0) (Fonia.Flow.Flow.sine (Fonia.Flow.Units.hertz 5.5))
    let cutOff = Fonia.Flow.Flow.between (Fonia.Flow.Units.hertz 4000.0) (Fonia.Flow.Units.hertz 300.0) (Fonia.Flow.Units.seconds 0.3) Fonia.Flow.Ease.smooth

    Synth.sawAt (pitch |> Synth.mix (Synth.flow vibrato))
    |> StateVariable.sweptLowPass (Synth.flow cutOff) 3.0
    |> Synth.gain 0.25

/// <summary>
/// The patch of a workload's voice, as the contest writes it.
/// </summary>
/// <param name="workload">The workload.</param>
/// <returns>The patch.</returns>
let private patchOf workload =
    let pitch = Synth.parameter "pitch" Frequency 220.0
    let modulator = Synth.parameter "modpitch" Frequency 440.0

    let adsr =
        [ Synth.straight 0.0 0.01 0.0 1.0
          Synth.straight 0.01 0.11 1.0 0.7
          Synth.straight 0.11 0.2 0.7 0.7
          Synth.straight 0.2 0.3 0.7 0.0 ]

    let saw = Synth.sawAt pitch |> Filter.lowPass (Synth.hertz 1200.0) 3.0 |> Synth.envelope adsr |> Synth.gain 0.25

    match workload with
    | SineWorkload
    | StaggeredWorkload
    | PlacedWorkload
    | PlacedChangeWorkload -> Synth.sineAt pitch |> Synth.gain 0.25
    | SawWorkload -> saw
    | FmWorkload -> Synth.sineAt modulator |> Synth.modulateOperatorAt pitch 0.5 |> Synth.gain 0.25
    | EchoverbWorkload -> saw |> Echo.echo 0.3 0.4 |> Reverberation.schroeder (Reverberation.settingsOfDecay 2.0)
    | FlowVoiceWorkload -> flowVoicePatch ()

/// <summary>
/// The arguments a voice of a workload starts with.
/// </summary>
/// <param name="workload">The workload.</param>
/// <param name="pitch">The voice's pitch in hertz.</param>
/// <returns>The names and values.</returns>
let private argumentsOf workload pitch =
    match workload with
    | FmWorkload -> [ "pitch", pitch; "modpitch", 2.0 * pitch ]
    | SineWorkload
    | SawWorkload
    | EchoverbWorkload
    | StaggeredWorkload
    | PlacedWorkload
    | PlacedChangeWorkload
    | FlowVoiceWorkload -> [ "pitch", pitch ]

let private journeys =
    [ (3.0, 0.0, 0.0), (-1.5, 0.0, 2.598)
      (-2.0, 0.0, -2.0), (2.0, 0.0, -2.0)
      (0.5, 1.0, -2.0), (-0.5, -1.0, 2.0)
      (-1.0, 0.0, 0.0), (1.0, 0.0, 0.0) ]

/// <summary>
/// A point of the world from its three coordinates.
/// </summary>
/// <param name="x">The first coordinate.</param>
/// <param name="y">The second.</param>
/// <param name="z">The third.</param>
/// <returns>The point.</returns>
let private pointOf (x, y, z) = Point.create x y z |> ok "point"

/// <summary>
/// The written events of a workload: the voices start, some at distinct samples, and a few events cut the calls where no call ends.
/// </summary>
/// <param name="workload">The workload.</param>
/// <returns>The written events.</returns>
let private eventsOf workload =
    let moments =
        match workload with
        | StaggeredWorkload
        | FlowVoiceWorkload -> [ 0L; 777L; 4097L; 4096L ]
        | SineWorkload
        | SawWorkload
        | FmWorkload
        | EchoverbWorkload
        | PlacedWorkload
        | PlacedChangeWorkload -> [ 0L; 0L; 0L; 0L ]

    match workload with
    | PlacedWorkload
    | PlacedChangeWorkload ->
        [ for index in 0..3 do
              let origin, target = journeys[index]
              let identity = InstanceId(int64 (index + 1))
              let arguments = argumentsOf workload pitches[index] |> List.map (fun (name, value) -> ParameterName name, float32 value) |> Map.ofList
              Score.at 0L<sample> (StartPlaced(DefinitionId 1L, identity, arguments, pointOf origin))
              Score.at 0L<sample> (RampPlace(identity, pointOf target, int64 totalLength * 1L<sample>))

          Score.at 7001L<sample> (RampPlace(InstanceId 2L, pointOf (0.0, 0.0, 3.0), 3000L<sample>))
          Score.at 11111L<sample> (SetPlace(InstanceId 1L, pointOf (1.0, 0.0, -1.0)))
          Score.at 12001L<sample> (Score.release 4) ]
    | SineWorkload
    | SawWorkload
    | FmWorkload
    | EchoverbWorkload
    | StaggeredWorkload
    | FlowVoiceWorkload ->
        [ for index in 0..3 -> Score.at (moments[index] * 1L<sample>) (Score.start 1 (index + 1) (argumentsOf workload pitches[index])) ]
        @ [ Score.at 3001L<sample> (Score.set 2 "pitch" 200.0)
            Score.at 7777L<sample> (Score.ramp 3 "pitch" 330.0 2000L<sample>)
            Score.at 9001L<sample> (Score.release 4) ]

/// <summary>
/// An engine of a workload with its events entered, and buffers for calls of a length.
/// </summary>
/// <param name="workload">The workload.</param>
/// <param name="callLength">The longest call.</param>
/// <returns>The engine at sample zero and the buffers.</returns>
let startedEngine workload callLength =
    let written = [ Score.definition 1 1 0.02 (patchOf workload) ]
    let made = Score.definitions 48000 written |> ok "definitions"

    let delivering =
        match workload with
        | PlacedWorkload
        | PlacedChangeWorkload -> WithVoices
        | SineWorkload
        | SawWorkload
        | FmWorkload
        | EchoverbWorkload
        | StaggeredWorkload
        | FlowVoiceWorkload -> MixedOnly

    let engine = Engine.createDelivering delivering 48000 4 0.01 made |> ok "engine"
    let scheduled = Score.schedule (Engine.rate engine) (eventsOf workload) |> ok "schedule"
    (Engine.enter scheduled engine, (Lent.make callLength 8 engine |> ok "lent"))

/// <summary>
/// The lengths of the calls that cover a number of samples.
/// </summary>
/// <param name="callLength">The longest call.</param>
/// <param name="total">The samples.</param>
/// <returns>Full calls, then the remainder.</returns>
let cutsOf callLength total = [ for start in 0..callLength .. total - 1 -> min callLength (total - start) ]

/// <summary>
/// Calls an engine through a list of lengths, writing the mix to the output from an offset.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine.</param>
/// <param name="output">The array the mix is written to.</param>
/// <param name="first">The offset of the first call's samples.</param>
/// <param name="counts">The lengths of the calls.</param>
/// <returns>The engine after the last call.</returns>
let advanceThrough lent engine output first counts =
    counts
    |> List.fold
        (fun (before, offset) count ->
            let next, _ = calledOnce lent output offset count before
            Lent.clearStores lent
            next, offset + count)
        (engine, first)
    |> fst

/// <summary>
/// The words of an engine's state: for each instance in mixing order its identity, its clock, its cells and, for each ring, its capacity and its logical contents.
/// </summary>
/// <param name="engine">The engine.</param>
/// <returns>The words of each instance.</returns>
let stateWordsOf engine =
    VoiceTable.instances (Engine.table engine)
    |> List.map (fun one ->
        let (InstanceId number) = one.Identity
        let state = Sounding.state one.State
        let clock = State.clock state / 1L<sample>
        let cells = State.cells state |> List.map (fun (Phase.Phase steps) -> steps)

        let rings =
            State.rings state
            |> List.collect (fun ring -> uint32 (DelayRing.capacity ring) :: (DelayRing.contents ring |> Array.map BitConverter.SingleToUInt32Bits |> List.ofArray))

        number, uint32 clock :: uint32 (clock >>> 32) :: cells @ rings |> Array.ofList)

/// <summary>
/// The hash of each instance's state.
/// </summary>
/// <param name="engine">The engine.</param>
/// <returns>The identity and the hash of each instance, in mixing order.</returns>
let stateHashesOf engine =
    stateWordsOf engine |> List.map (fun (number, words) -> number, hashOfWords words)

/// <summary>
/// The listener's trajectory: a head that moves a little and comes back, over a number of frames.
/// </summary>
/// <param name="count">The frames.</param>
/// <returns>The trajectory.</returns>
let private movingListener count =
    let clock = TrackerClock.create "frozen-samples" 48000L |> ok "clock"
    let anchor ticks sample = ClockAnchor.create ticks sample |> ok "anchor"
    let map = ClockMap.fromAnchors clock MapSpan.standard [ anchor 0L 0L; anchor 48000L 48000L ] |> ok "map"

    let sampleAt ticks position =
        { SamplePose = { Position = pointOf position; Orientation = Quaternion.create 1.0 0.0 0.0 0.0 |> ok "orientation" }
          SampleClock = clock
          SampleTicks = ticks
          SampleKind = Measured
          SampleLinear = None
          SampleAngular = None }

    let history = PoseHistory.create clock [ sampleAt 0L (0.0, 0.0, 0.0); sampleAt 24000L (0.5, 0.0, -0.25); sampleAt 48000L (0.0, 0.0, 0.0) ] |> ok "history"
    Trajectory.over Horizon.standard map history 0L count |> ok "trajectory"

/// <summary>
/// Renders the placed workload: the engine's calls, each followed by the loudspeaker renderer over the stores the call published, with a change of layout at a frame when asked.
/// </summary>
/// <param name="withChange">Whether the layout changes at the change frame.</param>
/// <param name="callLength">The longest call.</param>
/// <returns>The interleaved output, the engine after the last call and the frame the loudspeaker renderer expects next.</returns>
let placedRun withChange callLength =
    let engine0, lent = startedEngine PlacedWorkload callLength
    let layout = StandardLayout.sevenPointOneWindows |> ok "layout"
    let other = StandardLayout.sevenPointOneCoreAudio |> ok "other layout"

    let arrangementOf found =
        match found with
        | Loudspeakers arrangement -> arrangement
        | Headphones -> failwith "headphones"

    let channels = Layout.channelCount layout
    let model = InverseAttenuation.create 1.0f<metre> 1.0f |> ok "model" |> InverseModel
    let listening = movingListener (int64 totalLength + int64 callLength)
    let result = Array.zeroCreate<float32> (totalLength * channels)
    let scratch = Array.zeroCreate<float32> callLength
    let mutable engine = engine0
    let speaker = ref (SpeakerRenderer.start model (arrangementOf layout))
    let mutable changed = not withChange

    let renderWindow store offset count =
        let frame = int (DryStore.first store) + offset

        match SpeakerRenderer.renderWindow speaker.Value store offset count listening (Span<float32>(result, frame * channels, count * channels)) with
        | Rendered next -> speaker.Value <- next
        | Refused fault -> failwith $"speaker: %A{fault}"

    for count in cutsOf callLength totalLength do
        let moved, _ = Advance.advance lent count (Memory<float32>(scratch, 0, count)) engine |> ok "advance"
        engine <- moved

        for store in Lent.stores lent do
            let frames = DryStore.frames store
            let first = DryStore.first store

            if frames > 0 then
                if not changed && first + int64 frames > changeFrame then
                    let cut = int (max 0L (changeFrame - first))
                    renderWindow store 0 cut
                    speaker.Value <- SpeakerRenderer.change speaker.Value (arrangementOf other) changeFrames |> ok "change"
                    changed <- true
                    renderWindow store cut (frames - cut)
                else
                    renderWindow store 0 frames

        Lent.clearStores lent

    result, engine, SpeakerRenderer.next speaker.Value

/// <summary>
/// The stored lines a workload gives at a length of call: the hash of its samples and of each surviving instance's state (and, placed, the frame the renderer expects next).
/// </summary>
/// <param name="workload">The workload.</param>
/// <param name="callLength">The longest call.</param>
/// <returns>The lines, each of the workload, the call length, the key and the hash.</returns>
let linesOf workload callLength =
    let name = nameOf workload

    let samples, engine, extra =
        match workload with
        | PlacedWorkload
        | PlacedChangeWorkload ->
            let output, ended, next = placedRun (workload = PlacedChangeWorkload) callLength

            let followed =
                match next with
                | ValueSome frame -> [ $"{name} {callLength} next-frame {frame}" ]
                | ValueNone -> [ $"{name} {callLength} next-frame none" ]

            output, ended, followed
        | SineWorkload
        | SawWorkload
        | FmWorkload
        | EchoverbWorkload
        | StaggeredWorkload
        | FlowVoiceWorkload ->
            let started, lent = startedEngine workload callLength
            let output = Array.zeroCreate<float32> totalLength
            let ended = advanceThrough lent started output 0 (cutsOf callLength totalLength)
            output, ended, []

    [ $"{name} {callLength} samples {hashOfWords (bits samples)}" ]
    @ (stateHashesOf engine |> List.map (fun (number, hash) -> $"{name} {callLength} state-{number} {hash}"))
    @ extra

let private storedPath = Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", "frozen-oracle.txt")

/// <summary>
/// Every line of the stored file.
/// </summary>
/// <returns>The lines that are not empty.</returns>
let private storedLines () = File.ReadAllLines storedPath |> List.ofArray |> List.filter (fun line -> line <> "")

/// <summary>
/// The lines the stored file holds for a workload.
/// </summary>
/// <param name="workload">The workload.</param>
/// <returns>The lines.</returns>
let storedFor workload =
    storedLines () |> List.filter (fun line -> line.StartsWith(nameOf workload + " "))

/// <summary>
/// Every workload at every call length renders the samples and ends in the state that was stored from the code of 17 December 2026, hash for hash.
/// </summary>
/// <param name="name">The name of the workload.</param>
[<Theory>]
[<InlineData("sine")>]
[<InlineData("saw")>]
[<InlineData("fm")>]
[<InlineData("echoverb")>]
[<InlineData("sine-staggered")>]
[<InlineData("placed")>]
[<InlineData("placed-change")>]
let ``a workload at every call length gives the stored samples and the stored state hashes`` name =
    let workload = workloadNamed name
    let stored = storedFor workload
    same true (not (List.isEmpty stored))

    for callLength in callLengths do
        let found = linesOf workload callLength
        let expected = stored |> List.filter (fun line -> line.StartsWith $"{name} {callLength} ")
        same expected found

/// <summary>
/// The samples of a workload are the same at every length of call.
/// </summary>
/// <param name="name">The name of the workload.</param>
[<Theory>]
[<InlineData("sine")>]
[<InlineData("saw")>]
[<InlineData("fm")>]
[<InlineData("echoverb")>]
[<InlineData("sine-staggered")>]
[<InlineData("placed")>]
[<InlineData("placed-change")>]
let ``the stored samples of a workload are the same at every length of call`` name =
    let workload = workloadNamed name

    let hashes =
        storedFor workload
        |> List.filter (fun line -> line.Contains " samples ")
        |> List.map (fun line -> (line.Split ' ')[3])
        |> List.distinct

    same 1 (List.length hashes)
    same (List.length callLengths) (storedFor workload |> List.filter (fun line -> line.Contains " samples ") |> List.length)

/// <summary>
/// Writes the stored file when FONIA_FREEZE_TO names one; does nothing otherwise.
/// </summary>
[<Fact>]
let ``the stored file is written only when FONIA_FREEZE_TO names the file`` () =
    match Environment.GetEnvironmentVariable "FONIA_FREEZE_TO" with
    | null
    | "" -> ()
    | target ->
        let lines = [ for workload in workloads do for callLength in callLengths -> linesOf workload callLength ] |> List.concat
        File.WriteAllLines(target, lines)

/// <summary>
/// The samples and the state hashes of a continuation: the mix of a run of calls from an engine and the engine after it.
/// </summary>
/// <param name="lent">The buffers.</param>
/// <param name="engine">The engine to continue.</param>
/// <param name="counts">The lengths of the calls.</param>
/// <returns>The hash of the samples and the state hashes after.</returns>
let continuation lent engine counts =
    let output = Array.zeroCreate<float32> (List.sum counts)
    let ended = advanceThrough lent engine output 0 counts
    hashOfWords (bits output), stateHashesOf ended

/// <summary>
/// An engine advanced twice from one state, both results kept, continues from each as it does from a fresh copy, whatever the buffers were used for between.
/// </summary>
/// <param name="name">The name of the workload.</param>
[<Theory>]
[<InlineData("sine")>]
[<InlineData("saw")>]
[<InlineData("fm")>]
[<InlineData("echoverb")>]
[<InlineData("sine-staggered")>]
[<InlineData("placed")>]
let ``an engine advanced twice from one state continues from each result as from a fresh copy`` name =
    let workload = workloadNamed name
    let prefix = cutsOf 700 5000
    let step = [ 300 ]
    let after = cutsOf 1000 4000
    let reference, referenceLent = startedEngine workload 4096

    let branchPoint =
        let scratch = Array.zeroCreate<float32> 5000
        advanceThrough referenceLent reference scratch 0 prefix

    let beforeHash = stateHashesOf branchPoint
    let firstOutput = Array.zeroCreate<float32> 300
    let secondOutput = Array.zeroCreate<float32> 300
    let first = advanceThrough referenceLent branchPoint firstOutput 0 step
    let second = advanceThrough referenceLent branchPoint secondOutput 0 step
    same (bits firstOutput) (bits secondOutput)
    same (stateHashesOf first) (stateHashesOf second)

    let fresh, freshLent = startedEngine workload 4096
    let freshScratch = Array.zeroCreate<float32> 5300
    let freshStep = advanceThrough freshLent fresh freshScratch 0 (prefix @ step)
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
    same (stateHashesOf first) (stateHashesOf second)

/// <summary>
/// The placed workloads sound in the seven loudspeakers that are not the low-frequency channel, with no number that is not finite, and the change of layout changes what is heard.
/// </summary>
[<Fact>]
let ``the placed workloads sound in seven channels and the change of layout is heard`` () =
    let plain, _, _ = placedRun false 4096
    let changed, _, _ = placedRun true 4096
    same true (Array.forall Single.IsFinite plain && Array.forall Single.IsFinite changed)

    let heardIn channel =
        plain |> Array.indexed |> Array.exists (fun (index, sample) -> index % 8 = channel && sample <> 0.0f)

    same 7 ([ 0..7 ] |> List.filter heardIn |> List.length)
    same true (bits plain <> bits changed)
    same true (bits (Array.sub plain 0 (int changeFrame * 8)) = bits (Array.sub changed 0 (int changeFrame * 8)))
