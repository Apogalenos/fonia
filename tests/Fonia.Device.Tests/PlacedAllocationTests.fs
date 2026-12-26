[<Xunit.Collection("allocation")>]
module Fonia.Device.Tests.PlacedAllocationTests

open System
open Xunit
open Fonia.Engine
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlacedSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport
open Fonia.Engine.Tests.PublishedSupport
open Fonia.Tests.Allocation

/// <summary>
/// A queue of the placed chord filled by the queued loop, and the stage over it that a maker builds.
/// </summary>
/// <param name="stageOf">What makes the stage from the queue's reader end and the number of slots.</param>
/// <param name="channels">The channels of the device.</param>
/// <returns>The frame source over the stage, its count of underruns, the number of frames in the queue and its count of refusals.</returns>
let filledWith stageOf channels =
    let script = read keyOfLabel "placed-chord"
    let engine = Engine.enter (delivered script) (engineForScript script)
    let lent = lentWith 256 8 engine
    let slots = VoiceTable.slotCount (Engine.table engine)
    let writer, reader = match BlockQueue.make 64 slots 256 with | Ok ends -> ends | Error fault -> failwith $"refused: %A{fault}"
    let bedStore = match DryStore.make slots 256 with | Ok made -> made | Error fault -> failwith $"refused: %A{fault}"
    let block = Memory<float32>(Array.zeroCreate<float32> 256)

    let rec fill engine frames =
        match BlockQueue.free writer with
        | 0 -> frames
        | _ ->
            match RenderLoop.turnQueued lent bedStore 256 block writer [] engine with
            | Ok made -> fill made.Next (frames + made.Written)
            | Error fault -> failwith $"a turn was refused: %A{fault}"

    let frames = fill engine 0
    let made = QueueSource.make (stageOf reader slots) channels
    made.Source, made.Underruns, frames, made.Refusals

/// <summary>
/// A queue of the placed chord and the loudspeaker stage over it, for a layout.
/// </summary>
/// <param name="layout">The layout.</param>
/// <returns>The frame source over the stage, its count of underruns and the number of frames in the queue.</returns>
let private filledStage layout =
    let stageOf reader _ =
        SpeakerStage.make reader (SpeakerRenderer.start (inverseModel ()) (arrangementIn layout)) (stillLinks ())

    filledWith stageOf (Layout.channelCount layout)

/// <summary>
/// A queue of the placed chord and the head stage over it.
/// </summary>
/// <returns>The frame source over the stage, its count of underruns and the number of frames in the queue.</returns>
let private filledHeadStage () =
    let stageOf reader slots =
        match HeadStage.make reader (handHead ()) slots 256 (stillLinks ()) with
        | Ok stage -> stage
        | Error fault -> failwith $"refused: %A{fault}"

    filledWith stageOf 2

/// <summary>
/// Drains a frame source with blocks of an awkward size until the queue has run dry and a few blocks beyond it, so that the underrun path is walked too.
/// </summary>
/// <param name="source">The frame source over the stage.</param>
/// <param name="target">The block lent, of 37 frames, made by the caller.</param>
/// <param name="frames">The frames the queue holds.</param>
/// <returns>Unit.</returns>
let drained (source: IFrameSource) target frames =
    let rec go remaining =
        match remaining < -3 * 37 with
        | true -> ()
        | false ->
            source.Fill(Span<float32>(target, 0, Array.length target)) |> ignore
            go (remaining - 37)

    go frames

/// <summary>
/// A stage that plays a filled queue to its end and past it, with blocks of 37 frames that are cut across the queue's blocks, allocates no byte on the calling thread once the path has been run: the figure written before the run is zero, counted from the source (a window is a point read of the store, the walk is a struct, the renderer returns a struct).
/// </summary>
[<Fact>]
let ``the loudspeaker stage allocates nothing while it plays a queue to its end and past it`` () =
    let layout = snd (List.item 3 (fiveLayouts ()))
    let channels = Layout.channelCount layout
    let target = Array.zeroCreate<float32> (37 * channels)
    let frames = ref 0
    let underruns = ref (fun () -> 0)

    let bytes =
        leastBytesOf (fun () ->
            let measured, countOfUnderruns, held, _ = filledStage layout
            frames.Value <- held
            underruns.Value <- countOfUnderruns
            fun () -> drained measured target held)

    same 0L bytes
    Assert.True(frames.Value > 1000, "the queue held too little")
    Assert.True(underruns.Value () > 0, "the underrun path was not walked")

/// <summary>
/// The head stage that plays a filled queue to its end and past it, with blocks of 37 frames cut across the queue's blocks, allocates no byte on the calling thread once the path has been run: the figure written before the run is zero, counted from the source (the two state stores and the workspace are made at the start, the interleave writes into the lent block).
/// </summary>
[<Fact>]
let ``the head stage allocates nothing while it plays a queue to its end and past it`` () =
    let target = Array.zeroCreate<float32> (37 * 2)
    let frames = ref 0
    let underruns = ref (fun () -> 0)

    let bytes =
        leastBytesOf (fun () ->
            let measured, countOfUnderruns, held, _ = filledHeadStage ()
            frames.Value <- held
            underruns.Value <- countOfUnderruns
            fun () -> drained measured target held)

    same 0L bytes
    Assert.True(frames.Value > 1000, "the queue held too little")
    Assert.True(underruns.Value () > 0, "the underrun path was not walked")

/// <summary>
/// The head stage given a filled queue plays sound: the first block it renders is not silence, so that the allocation figure above is not that of a stage that renders nothing.
/// </summary>
[<Fact>]
let ``the head stage renders sound from a filled queue`` () =
    let source, _, _, _ = filledHeadStage ()
    let target = Array.zeroCreate<float32> (2 * 3000)
    let filled = source.Fill(Span<float32>(target))
    Assert.True(filled > 0, "no real frames")
    Assert.True(Array.exists (fun sample -> sample <> 0.0f) target, "the block is silence")

/// <summary>
/// The links of a stage whose listener's version covers a hundred frames and then holds a head that still turns, so that every window after them is refused.
/// </summary>
/// <returns>The links.</returns>
let private refusingLinks () =
    let plan =
        { PlanClock = trackerClock ()
          PlanSpan = MapSpan.standard
          PlanHorizon = Horizon.standard
          PlanWindow = 100L
          PlanKeep = 8
          PlanKeepVersions = 8 }

    let spinning = { yawPose 0L 0.0 with SampleAngular = Some(made (Velocity.angular 0.0 1.0 0.0)) }
    { stillLinks () with LinkListener = LatestValue.make (made (Listener.start plan [ spinning ] (identityAnchors ()) 0L)) }

/// <summary>
/// A loudspeaker stage and a head stage over the placed chord whose windows are refused one after the other and resumed each time allocate no byte on the calling thread once the path has been run, counted from the source: the figure written before the run is zero, the refusals are counted, the resume is a struct copy and the head's is a fill of arrays made with its store.
/// </summary>
[<Fact>]
let ``stages that resume after refused windows allocate nothing`` () =
    let speakers reader _ =
        SpeakerStage.make reader (SpeakerRenderer.start (inverseModel ()) (arrangementIn (snd (List.item 1 (fiveLayouts ()))))) (refusingLinks ())

    let heads reader slots =
        match HeadStage.make reader (handHead ()) slots 256 (refusingLinks ()) with
        | Ok stage -> stage
        | Error fault -> failwith $"refused: %A{fault}"

    let target = Array.zeroCreate<float32> (37 * 2)

    let measure stageOf =
        let refusals = ref (fun () -> 0)

        let bytes =
            leastBytesOf (fun () ->
                let measured, _, frames, countOfRefusals = filledWith stageOf 2
                refusals.Value <- countOfRefusals
                fun () -> drained measured target frames)

        Assert.True(refusals.Value () > 3, "the refusal path was not walked")
        bytes

    same 0L (measure speakers)
    same 0L (measure heads)

/// <summary>
/// A turn that finds the queue full does not go through the events that are due: a waiting thread asks again every millisecond, and the notes waiting to begin cost it nothing.
/// </summary>
[<Fact>]
let ``a turn with a full queue costs no more when notes are due than when none is`` () =
    let script = read keyOfLabel "placed-chord"
    let idle = engineForScript script
    let due = Engine.enter (delivered script) idle
    let lent = lentWith 256 8 idle
    let slots = VoiceTable.slotCount (Engine.table idle)
    let writer, _ = match BlockQueue.make 1 slots 256 with | Ok ends -> ends | Error fault -> failwith $"refused: %A{fault}"
    let bedStore = match DryStore.make slots 256 with | Ok made -> made | Error fault -> failwith $"refused: %A{fault}"
    let block = Memory<float32>(Array.zeroCreate<float32> 256)
    let turn engine = RenderLoop.turnQueued lent bedStore 256 block writer [] engine

    match turn idle with
    | Ok made -> same 1 made.Published
    | Error fault -> failwith $"a turn was refused: %A{fault}"

    let costOf engine = bytesOf (fun () -> turn engine |> ignore)
    costOf idle |> ignore
    costOf due |> ignore
    same (costOf idle) (costOf due)
