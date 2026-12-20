module Fonia.Device.Tests.ProtocolFaultTests

open System
open Xunit
open Fonia.Engine
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Device.Tests.PlacedSupport
open Fonia.Device.Tests.PlacedAllocationTests
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// A window renderer that accepts every change and, when the stage asks whether the layout is settled at the end of a callback, lets the host act first: the host's thread placed exactly between the stage's two notes of its progress.
/// </summary>
[<Struct; NoEquality; NoComparison>]
type private HostInTheCallback =
    {
        /// <summary>What the host does at that moment.</summary>
        WhenAsked: unit -> unit
    }

    interface IWindowRenderer<HostInTheCallback> with
        /// <summary>Refuses: the queue of the test is empty and this is never called.</summary>
        member _.Window(_, _, _, _, _) = ValueNone

        /// <summary>Resumes as itself.</summary>
        /// <param name="fade">The frames of the entry.</param>
        /// <returns>The renderer itself.</returns>
        member renderer.Resume _ = renderer

        /// <summary>Accepts the change.</summary>
        /// <param name="arrangement">The arrangement asked for.</param>
        /// <param name="fade">The frames of the fade.</param>
        /// <returns>The renderer itself.</returns>
        member renderer.Change(_, _) = ValueSome renderer

        /// <summary>Lets the host act, then says a crossing is in progress.</summary>
        member renderer.Settled =
            renderer.WhenAsked()
            false

/// <summary>
/// A request that the stage has dealt with in this callback, whose crossing the stage notes only at the callback's end, is already a request in progress when the host asks in the middle of the callback: the host is told the layout is occupied, as it is before and after the callback.
/// </summary>
[<Fact>]
let ``a request asked in the middle of the callback that dealt with the previous one is refused`` () =
    let _, reader = match BlockQueue.make 1 4 256 with | Ok ends -> ends | Error fault -> failwith $"refused: %A{fault}"
    let arrangement = arrangementIn (snd (List.item 3 (fiveLayouts ())))

    let links =
        { stillLinks () with
            LinkLayout =
                LatestValue.make
                    { RequestNumber = 1
                      RequestArrangement = ValueSome arrangement
                      RequestFade = 40 } }

    let answers = ref []

    let host () =
        answers.Value <- LayoutProgress.occupied links.LinkProgress (LatestValue.read links.LinkLayout) :: answers.Value

    let stage = PlacedStage.make reader { WhenAsked = host } links
    Assert.True(LayoutProgress.occupied links.LinkProgress (LatestValue.read links.LinkLayout), "a request nobody dealt with is not occupied")
    let target = Array.zeroCreate<float32> (2 * 64)
    (stage :> IBlockStage<_>).Run(Span<float32>(target), 2) |> ignore
    same [ true ] answers.Value
    Assert.True(LayoutProgress.occupied links.LinkProgress (LatestValue.read links.LinkLayout), "a crossing in progress is not occupied after the callback")

/// <summary>
/// The plan of a version whose window is a number of frames.
/// </summary>
/// <param name="window">The frames of the window.</param>
/// <returns>The plan.</returns>
let private planOf window =
    { PlanClock = trackerClock ()
      PlanSpan = MapSpan.standard
      PlanHorizon = Horizon.standard
      PlanWindow = window
      PlanKeep = 8
      PlanKeepVersions = 8 }

/// <summary>
/// The cell of a listener whose head turns for ever and whose version covers only the first hundred frames, and the links that share it.
/// </summary>
/// <returns>The cell and the links.</returns>
let private spinningLinks () =
    let spinning = { yawPose 0L 0.0 with SampleAngular = Some(made (Velocity.angular 0.0 1.0 0.0)) }
    let cell = LatestValue.make (made (Listener.start (planOf 100L) [ spinning ] (identityAnchors ()) 0L))
    cell, { stillLinks () with LinkListener = cell }

/// <summary>
/// The host publishes a version that covers every frame from where the device has played to.
/// </summary>
/// <param name="cell">The listener's cell.</param>
/// <param name="played">The frame the device has played to.</param>
let private covered cell played =
    made (LatestValue.update cell (fun _ -> Listener.start (planOf 4000000L) [ yawPose 0L 0.0 ] (identityAnchors ()) played)) |> ignore

/// <summary>
/// The blocks the placed chord publishes, and a queue holding them all.
/// </summary>
/// <returns>The blocks, and the reader end of a queue that holds copies of them.</returns>
let private chordQueue () =
    let script = read keyOfLabel "placed-chord"
    let engine = Engine.enter (delivered script) (engineForScript script)
    let stores = publishedStores engine (totalOf script)
    let first = Array.head stores
    let writer, reader = made (BlockQueue.make (Array.length stores) (DryStore.slotCount first) (DryStore.capacity first))
    stores |> Array.iter (fun store -> Assert.True(BlockQueue.tryPublish writer store, "a block was not published"))
    Assert.True(DryStore.frames first > 100 && Array.length stores > 2, "the chord's blocks are too short for the test")
    stores, reader

/// <summary>
/// The first sample where two arrays differ in their bits.
/// </summary>
/// <param name="first">The first array.</param>
/// <param name="second">The second array.</param>
/// <returns>The index, or nothing.</returns>
let private firstDifference first second =
    Seq.tryFind (fun index -> BitConverter.SingleToUInt32Bits(Array.item index first) <> BitConverter.SingleToUInt32Bits(Array.item index second)) (seq { 0 .. Array.length first - 1 })

/// <summary>
/// The loudspeaker renderer's output for a number of frames from the first frame of a block, in windows, across the blocks after it.
/// </summary>
/// <param name="state">The state before.</param>
/// <param name="stores">The blocks.</param>
/// <param name="index">The block to begin with.</param>
/// <param name="channels">The samples of a frame.</param>
/// <param name="frames">The frames to render.</param>
/// <returns>The interleaved samples.</returns>
let private speakersFrom state stores index channels frames =
    let result = Array.zeroCreate<float32> (frames * channels)
    let listening = wholeTrajectory [ yawPose 0L 0.0 ] 4000000L

    let rec go state index written =
        match written >= frames with
        | true -> ()
        | false ->
            let store = Array.item index stores
            let take = min (frames - written) (DryStore.frames store)

            match SpeakerRenderer.renderWindow state store 0 take listening (Span<float32>(result, written * channels, take * channels)) with
            | Rendered next -> go next (index + 1) (written + take)
            | Refused fault -> failwith $"the offline composition was refused: %A{fault}"

    go state index 0
    result

/// <summary>
/// After a window the version did not cover, a loudspeaker stage gives up the block, then, once the host publishes a version that covers the frames after it, renders the next block entering from silence: the first sample is zero, the samples of the entry equal the offline composition of the resumed renderer bit for bit, and after the entry they equal the renderer that never stopped, bit for bit.
/// </summary>
[<Fact>]
let ``a loudspeaker stage resumes after a refused window by the fade from silence`` () =
    let stores, reader = chordQueue ()
    let cell, links = spinningLinks ()
    let model = inverseModel ()
    let arrangement = arrangementIn (snd (List.item 1 (fiveLayouts ())))
    let channels = 2
    let source = QueueSource.make (SpeakerStage.make reader (SpeakerRenderer.start model arrangement) links) channels
    let first = Array.zeroCreate<float32> (channels * 400)
    same 100 (source.Source.Fill(Span<float32>(first)))
    same 1 (source.Refusals ())
    Assert.True(Array.forall (fun sample -> sample = 0.0f) first[channels * 100 ..], "sound after the refused window")
    covered cell (PlayedFrames.read links.LinkPlayed)
    let frames = 900
    let heard = Array.zeroCreate<float32> (channels * frames)
    same frames (source.Source.Fill(Span<float32>(heard)))
    same 1 (source.Refusals ())
    Assert.True(heard[0] = 0.0f && heard[1] = 0.0f, "the first sample after the refusal is not zero")
    let resumed = speakersFrom (SpeakerRenderer.resume (SpeakerRenderer.start model arrangement) (Walk.resumeFade ())) stores 1 channels frames
    same None (firstDifference heard resumed)
    let settled = Walk.resumeFade () * channels
    let steady = speakersFrom (SpeakerRenderer.start model arrangement) stores 1 channels frames
    same None (firstDifference heard[settled ..] steady[settled ..])
    Assert.True((firstDifference heard[.. settled - 1] steady[.. settled - 1]).IsSome, "the entry changed nothing: the test shows nothing")
    Assert.True(Array.exists (fun sample -> sample <> 0.0f) heard[settled ..], "silence after the entry")

/// <summary>
/// Windows refused one after the other are silence throughout, each counted once, and the one fade in comes when the first window the version covers is rendered: the entry starts at that window's first frame, whatever the refusals before it.
/// </summary>
[<Fact>]
let ``several refused windows in a row are silence, one count each, then one fade in`` () =
    let stores, reader = chordQueue ()
    let cell, links = spinningLinks ()
    let model = inverseModel ()
    let arrangement = arrangementIn (snd (List.item 1 (fiveLayouts ())))
    let channels = 2
    let source = QueueSource.make (SpeakerStage.make reader (SpeakerRenderer.start model arrangement) links) channels
    let block = Array.zeroCreate<float32> (channels * 400)
    same 100 (source.Source.Fill(Span<float32>(block)))
    same 0 (source.Source.Fill(Span<float32>(block)))
    same 0 (source.Source.Fill(Span<float32>(block)))
    same 3 (source.Refusals ())
    Assert.True(Array.forall (fun sample -> sample = 0.0f) block, "sound while refused")
    covered cell (PlayedFrames.read links.LinkPlayed)
    let frames = 700
    let heard = Array.zeroCreate<float32> (channels * frames)
    same frames (source.Source.Fill(Span<float32>(heard)))
    same 3 (source.Refusals ())
    Assert.True(heard[0] = 0.0f && heard[1] = 0.0f, "the first sample after the refusals is not zero")
    let resumed = speakersFrom (SpeakerRenderer.resume (SpeakerRenderer.start model arrangement) (Walk.resumeFade ())) stores 3 channels frames
    same None (firstDifference heard resumed)

/// <summary>
/// A refusal in the middle of a crossing between two arrangements ends the crossing: the new arrangement, already the one in use, enters from silence like any resumed block, the old arrangement is not heard again, the request stays dealt with at the frame it began, and the layout is occupied until the entry is over.
/// </summary>
[<Fact>]
let ``a refusal in the middle of a change of layout resumes in the new arrangement from silence`` () =
    let stores, reader = chordQueue ()
    let cell, links0 = spinningLinks ()
    let model = inverseModel ()
    let before = arrangementIn (layoutOf StandardLayout.sevenPointOneCoreAudio)
    let after = arrangementIn (layoutOf StandardLayout.sevenPointOneWindows)
    let channels = 8

    let links =
        { links0 with
            LinkLayout =
                LatestValue.make
                    { RequestNumber = 1
                      RequestArrangement = ValueSome after
                      RequestFade = 400 } }

    let source = QueueSource.make (SpeakerStage.make reader (SpeakerRenderer.start model before) links) channels
    let block = Array.zeroCreate<float32> (channels * 400)
    same 100 (source.Source.Fill(Span<float32>(block)))
    same 1 (source.Refusals ())
    same [ 1, 0L ] (LayoutProgress.entries links.LinkProgress)
    Assert.True(LayoutProgress.fading links.LinkProgress, "the layout is settled while the entry waits")
    covered cell (PlayedFrames.read links.LinkPlayed)
    let frames = 900
    let heard = Array.zeroCreate<float32> (channels * frames)
    same frames (source.Source.Fill(Span<float32>(heard)))
    Assert.True(Array.forall (fun sample -> sample = 0.0f) heard[.. channels - 1], "the first frame after the refusal is not silent")
    let resumed = speakersFrom (SpeakerRenderer.resume (SpeakerRenderer.start model after) (Walk.resumeFade ())) stores 1 channels frames
    same None (firstDifference heard resumed)
    Assert.False(LayoutProgress.fading links.LinkProgress, "the layout is still occupied after the entry")

/// <summary>
/// The head stage resumes as the loudspeaker stage does: after a refused window and a covering version, the next block's ears equal the offline composition of the renderer whose store was resumed (tails cleared, next frame forgotten), entering from silence over the same frames, bit for bit; the first frame is zero and after the entry the ears equal the resumed renderer's own, unfaded.
/// </summary>
[<Fact>]
let ``the head stage resumes after a refused window by the fade from silence`` () =
    let stores, reader = chordQueue ()
    let cell, links = spinningLinks ()
    let head = handHead ()
    let slots = DryStore.slotCount (Array.head stores)
    let largest = DryStore.capacity (Array.head stores)
    let stage = made (HeadStage.make reader head slots largest links)
    let source = QueueSource.make stage 2
    let block = Array.zeroCreate<float32> (2 * 400)
    same 100 (source.Source.Fill(Span<float32>(block)))
    same 1 (source.Refusals ())
    covered cell (PlayedFrames.read links.LinkPlayed)
    let frames = 900
    let heard = Array.zeroCreate<float32> (2 * frames)
    same frames (source.Source.Fill(Span<float32>(heard)))
    same 1 (source.Refusals ())
    Assert.True(heard[0] = 0.0f && heard[1] = 0.0f, "the first sample after the refusal is not zero")
    let listening = wholeTrajectory [ yawPose 0L 0.0 ] 4000000L
    let state = HeadStateStore.ofState (made (HeadRenderer.start head slots))
    let work = made (HeadRenderer.workspaceFor state largest)
    let left = Array.zeroCreate<float32> largest
    let right = Array.zeroCreate<float32> largest
    let written = HeadStateStore.spare state
    made (HeadRenderer.renderWindow state written (Array.head stores) 0 100 listening work (Span<float32>(left)) (Span<float32>(right)))
    HeadStateStore.resume written
    let plain = Array.zeroCreate<float32> (2 * frames)

    let rec go before after index done' =
        match done' >= frames with
        | true -> ()
        | false ->
            let store = Array.item index stores
            let take = min (frames - done') (DryStore.frames store)
            made (HeadRenderer.renderWindow before after store 0 take listening work (Span<float32>(left)) (Span<float32>(right)))

            for frame in 0 .. take - 1 do
                plain[2 * (done' + frame)] <- left[frame]
                plain[2 * (done' + frame) + 1] <- right[frame]

            go after before (index + 1) (done' + take)

    go written (HeadStateStore.spare state) 1 0
    let fade = Walk.resumeFade ()

    let faded =
        Array.mapi (fun index sample -> match index / 2 < fade with | true -> sample * (float32 (index / 2) / float32 fade) | false -> sample) plain

    same None (firstDifference heard faded)
    Assert.True((firstDifference heard plain).IsSome, "the entry changed nothing: the test shows nothing")
    Assert.True(Array.exists (fun sample -> sample <> 0.0f) heard[2 * fade ..], "silence after the entry")
