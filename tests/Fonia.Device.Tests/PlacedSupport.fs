module Fonia.Device.Tests.PlacedSupport

open System
open System.Threading
open Fonia.Engine
open Fonia.Place
open Fonia.Output
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport

/// <summary>
/// The model of the distance gain the placed tests use: inverse, a reference of one metre and a rolloff of one.
/// </summary>
/// <returns>The model.</returns>
let inverseModel () =
    match InverseAttenuation.create 1.0f<metre> 1.0f with
    | Ok found -> InverseModel found
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The five layouts of the stored references, by channel count.
/// </summary>
/// <returns>The names and the layouts: one, two, four, 5.1 and 7.1 channels.</returns>
let fiveLayouts () =
    [ "mono", layoutOf StandardLayout.mono
      "stereo", layoutOf StandardLayout.stereo
      "quadraphonic", layoutOf StandardLayout.quadraphonic
      "five-one", layoutOf StandardLayout.fivePointOne
      "seven-one", layoutOf StandardLayout.sevenPointOneCoreAudio ]

/// <summary>
/// The arrangement of a layout of loudspeakers.
/// </summary>
/// <param name="layout">The layout.</param>
/// <returns>The arrangement.</returns>
let arrangementIn layout =
    match layout with
    | Loudspeakers arrangement -> arrangement
    | Headphones -> failwith "headphones, not loudspeakers"

/// <summary>
/// A listener who stays at the origin facing forward for the first seconds of a stream.
/// </summary>
/// <param name="count">The frames the trajectory covers.</param>
/// <returns>The trajectory.</returns>
let stillListener count =
    let clock = match TrackerClock.create "test-samples" 48000L with | Ok found -> found | Error fault -> failwith $"refused: %A{fault}"

    let anchor ticks sample =
        match ClockAnchor.create ticks sample with
        | Ok found -> found
        | Error fault -> failwith $"refused: %A{fault}"

    let map =
        match ClockMap.fromAnchors clock MapSpan.standard [ anchor 0L 0L; anchor 48000L 48000L ] with
        | Ok found -> found
        | Error fault -> failwith $"refused: %A{fault}"

    let point = match Point.create 0.0 0.0 0.0 with | Ok found -> found | Error fault -> failwith $"refused: %A{fault}"
    let facing = match Quaternion.create 1.0 0.0 0.0 0.0 with | Ok found -> found | Error fault -> failwith $"refused: %A{fault}"

    let sample =
        { SamplePose = { Position = point; Orientation = facing }
          SampleClock = clock
          SampleTicks = 0L
          SampleKind = Measured
          SampleLinear = None
          SampleAngular = None }

    match PoseHistory.create clock [ sample ] with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok history ->
        match Trajectory.over Horizon.standard map history 0L count with
        | Ok trajectory -> trajectory
        | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The head the placed tests use, made by hand with the numbers the player states as its defaults: a radius of 0.0875 metres, 343 metres a second, a far ear lowered by half, a slew of one thirty-second, at 48000 hertz.
/// </summary>
/// <returns>The setting.</returns>
let handHead () =
    match HeadModel.create 0.0875 343.0 48000.0, EarFilter.headShadow 0.5f with
    | Ok head, Ok ears ->
        { SettingHead = head
          SettingEars = ears
          SettingAttenuation = inverseModel ()
          SettingSlew = 0.03125f }
    | Error fault, _ -> failwith $"refused: %A{fault}"
    | _, Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The blocks an engine publishes over all its frames, or its output as the bed of one block when it delivers only the mix, with the engine's output.
/// </summary>
/// <param name="engine">The engine with every event entered.</param>
/// <param name="total">The frames to render.</param>
/// <returns>The stores in order.</returns>
let publishedStores engine total =
    let lent = match Lent.make total 4096 engine with | Ok made -> made | Error fault -> failwith $"refused: %A{fault}"
    let output = Array.zeroCreate<float32> total

    match Advance.advance lent total (Memory<float32>(output)) engine with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok _ ->
        match Engine.delivery engine with
        | WithVoices -> Lent.stores lent |> Array.filter (fun store -> DryStore.frames store > 0)
        | MixedOnly ->
            let store = match DryStore.make (VoiceTable.slotCount (Engine.table engine)) total with | Ok made -> made | Error fault -> failwith $"refused: %A{fault}"
            DryStore.start 0L total store |> ignore
            Span<float32>(output).CopyTo(DryStore.bedToWrite store)
            [| store |]

/// <summary>
/// A value that is made or the test fails.
/// </summary>
/// <param name="result">The result.</param>
/// <returns>The value.</returns>
let made result =
    match result with
    | Ok value -> value
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The tracker's clock the placed tests use: ticks are samples at 48000 a second.
/// </summary>
/// <returns>The clock.</returns>
let trackerClock () = made (TrackerClock.create "test-samples" 48000L)

/// <summary>
/// The anchors that tie the tracker's ticks to the samples one for one.
/// </summary>
/// <returns>Two anchors a second apart.</returns>
let identityAnchors () = [ made (ClockAnchor.create 0L 0L); made (ClockAnchor.create 48000L 48000L) ]

/// <summary>
/// A pose at the origin turned about the vertical axis, measured at a tick, with no velocity.
/// </summary>
/// <param name="ticks">The tracker's ticks, which are samples.</param>
/// <param name="degrees">The turn to the left in degrees.</param>
/// <returns>The sample.</returns>
let yawPose ticks degrees =
    let half = degrees * Math.PI / 360.0

    { SamplePose =
        { Position = made (Point.create 0.0 0.0 0.0)
          Orientation = made (Quaternion.create (cos half) 0.0 (sin half) 0.0) }
      SampleClock = trackerClock ()
      SampleTicks = ticks
      SampleKind = Measured
      SampleLinear = None
      SampleAngular = None }

/// <summary>
/// The listener a player is started with: the given poses, ticks that are samples, a horizon of 0.05 seconds and room for everything a test does.
/// </summary>
/// <param name="poses">The poses at the start.</param>
/// <returns>The settings.</returns>
let listenerWith poses =
    { ListenerClock = trackerClock ()
      ListenerSpan = MapSpan.standard
      ListenerHorizonSeconds = 0.05
      ListenerPoses = poses
      ListenerAnchors = identityAnchors ()
      ListenerKeep = 64
      ListenerKeepVersions = 100000
      ListenerRecord = 100000 }

/// <summary>
/// A listener at the origin facing forward, for good.
/// </summary>
/// <returns>The settings.</returns>
let stillSettings () = listenerWith [ yawPose 0L 0.0 ]

/// <summary>
/// What a stage shares with the host: the latest trajectory of a listener who stays at the origin facing forward, a count of frames played from zero, an empty record of the versions used, and a layout that has never been asked to change.
/// </summary>
/// <returns>The links.</returns>
let stillLinks () =
    let plan =
        { PlanClock = trackerClock ()
          PlanSpan = MapSpan.standard
          PlanHorizon = Horizon.standard
          PlanWindow = 4000000L
          PlanKeep = 64
          PlanKeepVersions = 100 }

    { LinkListener = LatestValue.make (made (Listener.start plan [ yawPose 0L 0.0 ] (identityAnchors ()) 0L))
      LinkPlayed = PlayedFrames.make 0L
      LinkUse = UseRecord.make 100000
      LinkLayout = LatestValue.make (LayoutRequest.none ())
      LinkProgress = LayoutProgress.make 8 }

/// <summary>
/// One trajectory over the first frames made by hand from all the poses at once, as the offline oracle's listener.
/// </summary>
/// <param name="poses">The poses.</param>
/// <param name="count">The frames.</param>
/// <returns>The trajectory.</returns>
let wholeTrajectory poses count =
    let map = made (ClockMap.fromAnchors (trackerClock ()) MapSpan.standard (identityAnchors ()))
    let history = made (PoseHistory.create (trackerClock ()) poses)
    made (Trajectory.over Horizon.standard map history 0L count)

/// <summary>
/// The offline composition of the two halves: the engine's published blocks, or its output as the bed when it delivers only the mix, pushed through the loudspeaker renderer by a plain loop.
/// </summary>
/// <param name="engine">The engine with every event entered.</param>
/// <param name="total">The frames to render.</param>
/// <param name="arrangement">The arrangement of the layout.</param>
/// <param name="listening">The listener's trajectory over all the frames.</param>
/// <returns>The interleaved samples of all the frames.</returns>
let offlineSpeakers engine total arrangement listening =
    let channels = match arrangement with | Arrangement.Channels each -> List.length each
    let result = Array.zeroCreate<float32> (total * channels)

    publishedStores engine total
    |> Array.fold
        (fun (state, written) store ->
            let frames = DryStore.frames store

            match SpeakerRenderer.renderStore state store listening (Span<float32>(result, written * channels, frames * channels)) with
            | Rendered next -> next, written + frames
            | Refused fault -> failwith $"the offline composition was refused: %A{fault}")
        (SpeakerRenderer.start (inverseModel ()) arrangement, 0)
    |> ignore

    result

/// <summary>
/// The offline composition of the two halves for headphones: the engine's published blocks, or its output as the bed, pushed through the head renderer's whole-store entry by a plain loop with two state stores used in turn.
/// </summary>
/// <param name="engine">The engine with every event entered.</param>
/// <param name="total">The frames to render.</param>
/// <param name="head">The head setting.</param>
/// <param name="listening">The listener's trajectory over all the frames.</param>
/// <returns>The interleaved samples of all the frames, left then right.</returns>
let offlineHeadphones engine total head listening =
    let stores = publishedStores engine total
    let slots = VoiceTable.slotCount (Engine.table engine)
    let state = match HeadRenderer.start head slots with | Ok started -> started | Error fault -> failwith $"refused: %A{fault}"
    let first = HeadStateStore.ofState state
    let largest = stores |> Array.map DryStore.frames |> Array.max
    let workspace = match HeadRenderer.workspaceFor first largest with | Ok made -> made | Error fault -> failwith $"refused: %A{fault}"
    let left = Array.zeroCreate<float32> total
    let right = Array.zeroCreate<float32> total

    stores
    |> Array.fold
        (fun (before, after, written) store ->
            let frames = DryStore.frames store

            match HeadRenderer.renderStore before after store listening workspace (Span<float32>(left, written, frames)) (Span<float32>(right, written, frames)) with
            | Ok() -> after, before, written + frames
            | Error fault -> failwith $"the offline composition was refused: %A{fault}")
        (first, HeadStateStore.spare first, 0)
    |> ignore

    Array.init (total * 2) (fun index -> if index % 2 = 0 then left[index / 2] else right[index / 2])

/// <summary>
/// The offline composition for headphones of what the callbacks played, each run of frames by the version of the trajectory it used, as the record says, by a plain loop over the published stores with two state stores used in turn.
/// </summary>
/// <param name="engine">The engine with every event entered.</param>
/// <param name="total">The frames to render.</param>
/// <param name="head">The head setting.</param>
/// <param name="runs">For each callback the sample position of its first frame, its real frames and the version it used, in order.</param>
/// <returns>The interleaved samples of the first total frames, left then right.</returns>
let offlineHeadphonesReplay engine total head runs =
    let stores = publishedStores engine total
    let slots = VoiceTable.slotCount (Engine.table engine)
    let first = HeadStateStore.ofState (made (HeadRenderer.start head slots))
    let workspace = made (HeadRenderer.workspaceFor first (stores |> Array.map DryStore.frames |> Array.max))
    let left = Array.zeroCreate<float32> total
    let right = Array.zeroCreate<float32> total

    let rec run (before, after) sample remaining version =
        match remaining <= 0 || sample >= int64 total with
        | true -> before, after
        | false ->
            let store = stores |> Array.find (fun held -> DryStore.first held <= sample && sample < DryStore.first held + int64 (DryStore.frames held))
            let offset = int (sample - DryStore.first store)
            let struct (trajectory, take) = Listener.choose version sample (min remaining (DryStore.frames store - offset))

            match trajectory with
            | ValueNone -> failwith "the record's version does not cover a frame the device played"
            | ValueSome covering ->
                match HeadRenderer.renderWindow before after store offset take covering workspace (Span<float32>(left, int sample, take)) (Span<float32>(right, int sample, take)) with
                | Error fault -> failwith $"the replay was refused: %A{fault}"
                | Ok() -> run (after, before) (sample + int64 take) (remaining - take) version

    runs
    |> List.fold (fun states (sample, frames, version) -> run states sample frames version) (first, HeadStateStore.spare first)
    |> ignore

    Array.init (total * 2) (fun index -> if index % 2 = 0 then left[index / 2] else right[index / 2])

/// <summary>
/// What a simulated device was given of real sound, as floats, whatever its channels: the first frames of each block it asked for, as many as the source said were real.
/// </summary>
/// <param name="channels">The channels it was granted.</param>
/// <param name="heard">What the device recorded.</param>
/// <returns>The samples in the order they were played, without the silence the stage made after the real frames.</returns>
let receivedChannels channels heard =
    let all = Array.init (heard.HeardBytes.Length / 4) (fun index -> BitConverter.ToSingle(heard.HeardBytes, 4 * index))
    let starts = List.scan (+) 0 (List.map (fun asked -> asked * channels) heard.BlocksAsked) |> List.truncate (List.length heard.BlocksAsked)

    List.zip3 starts heard.BlocksAsked heard.FramesProvided
    |> List.collect (fun (start, _, given) -> [ for index in start .. start + given * channels - 1 -> all[index] ])
    |> Array.ofList

/// <summary>
/// A simulated device of some channels that asks for blocks of the given sizes on a thread of its own.
/// </summary>
/// <param name="channels">The channels it is granted.</param>
/// <param name="blocks">The sizes of the blocks it asks for, in frames.</param>
/// <returns>The simulation.</returns>
let deviceOfChannels channels blocks =
    opened
        { scriptOf blocks with
            Offer = { destination with ChannelsOffered = max 2 channels }
            Driving = OnOwnThread }
        (requestOf FloatingPoint32 channels DitherNone)

/// <summary>
/// Asks a source again for the frames of a block it could not give, until the block holds only real frames or a bound of tries is spent: a device whose block is whole whatever the render thread's speed.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="channels">The samples of a frame.</param>
/// <param name="target">The block lent.</param>
/// <param name="filled">The frames of real sound so far.</param>
/// <param name="tries">The calls made.</param>
/// <returns>The real frames of the block.</returns>
[<TailCall>]
let rec patientFill (source: IFrameSource) channels (target: Span<float32>) filled tries =
    match filled >= target.Length / channels || tries > 20000000 with
    | true -> filled
    | false ->
        let given = source.Fill(target.Slice(filled * channels))

        match given with
        | 0 -> Thread.Yield() |> ignore
        | _ -> ()

        patientFill source channels target (filled + given) (tries + 1)

/// <summary>
/// A source that fills each block whole by asking the source it wraps again where that one underran.
/// </summary>
/// <param name="channels">The samples of a frame.</param>
/// <param name="inner">The source wrapped.</param>
/// <returns>The source.</returns>
let patientSource channels inner =
    { new IFrameSource with
        /// <summary>Fills the block whole.</summary>
        /// <param name="target">The block lent.</param>
        /// <returns>The real frames.</returns>
        member _.Fill target = patientFill inner channels target 0 0 }

/// <summary>
/// A device that starts another with a source made from the one it is given.
/// </summary>
/// <param name="device">The device wrapped.</param>
/// <param name="wrap">Makes the source the wrapped device is started with from the source given.</param>
/// <returns>The device.</returns>
let deviceWrapping (device: IDevice) wrap =
    { new IDevice with
        /// <summary>What the device offers.</summary>
        member _.Offered = device.Offered
        /// <summary>What it was granted.</summary>
        member _.Granted = device.Granted
        /// <summary>Its state.</summary>
        member _.State() = device.State()
        /// <summary>Stops it.</summary>
        /// <returns>The result.</returns>
        member _.Stop() = device.Stop()
        /// <summary>Starts it with the wrapped source.</summary>
        /// <param name="source">The source.</param>
        /// <returns>The result.</returns>
        member _.Start source = device.Start(wrap source)
        /// <summary>Its events.</summary>
        /// <returns>The events.</returns>
        member _.TakeEvents() = device.TakeEvents()
        /// <summary>What the device holds of the sound it was handed.</summary>
        /// <returns>The reading.</returns>
        member _.Ahead() = device.Ahead()
        /// <summary>The platform's means to run a thread ahead of others.</summary>
        /// <param name="frames">The frames of a turn.</param>
        /// <returns>The means.</returns>
        member _.Urgency frames = device.Urgency frames
        /// <summary>Its latency.</summary>
        /// <returns>The answer.</returns>
        member _.Latency() = device.Latency() }

let placedQueueBlocks = 4

let placedLargestBlock = 256

/// <summary>
/// A device of two channels that the test drives: it keeps the source it is started with and the test pulls from it.
/// </summary>
/// <returns>The device and a function that gives the source once started.</returns>
let drivenStereoDevice () =
    let held = ref None
    let simulation = deviceOfChannels 2 []

    let device =
        { new IDevice with
            /// <summary>What the device offers.</summary>
            member _.Offered = simulation.Device.Offered
            /// <summary>What it was granted.</summary>
            member _.Granted = simulation.Device.Granted
            /// <summary>Its state.</summary>
            member _.State() = if held.Value.IsSome then Started else Stopped

            /// <summary>Keeps the source.</summary>
            /// <param name="source">The source.</param>
            /// <returns>The result.</returns>
            member _.Start source =
                match held.Value with
                | Some _ -> Error AlreadyStarted
                | None ->
                    held.Value <- Some source
                    Ok()

            /// <summary>Lets the source go.</summary>
            /// <returns>The result.</returns>
            member _.Stop() =
                match held.Value with
                | None -> Error NotStarted
                | Some _ ->
                    held.Value <- None
                    Ok()

            /// <summary>The events: none.</summary>
            /// <returns>An empty list.</returns>
            member _.TakeEvents() = []

            /// <summary>What the device holds of the sound it was handed.</summary>
            /// <returns>The reading.</returns>
            member _.Ahead() = PlaysAsAsked
            /// <summary>The platform's means to run a thread ahead of others.</summary>
            /// <param name="frames">The frames of a turn.</param>
            /// <returns>The means.</returns>
            member _.Urgency _ = Urgency.none
            /// <summary>The latency: not reported.</summary>
            /// <returns>That it is not reported.</returns>
            member _.Latency() = LatencyNotReported }

    device, (fun () -> held.Value)

/// <summary>
/// The settings of a player of headphones over a score, with a listener that does not move.
/// </summary>
/// <returns>The settings.</returns>
let placedHeadphones () =
    { PlacedLayout = Headphones
      QueueBlocks = placedQueueBlocks
      PlacedLargest = placedLargestBlock
      TurnBlocks = 8
      PlacedAdmissible = 16
      PlacedModel = inverseModel ()
      PlacedHead = handHead ()
      PlacedListener = stillSettings () }
