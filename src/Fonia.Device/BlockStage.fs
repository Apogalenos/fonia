namespace Fonia.Device

open System
open Fonia.Place

/// <summary>
/// The late stage over the block queue, as a function shape for static dispatch (ADR-0016 rule 3, ADR-0017 rule 2): what the device's callback calls to fill the block it lent.
/// </summary>
/// <remarks>
/// A stage is its own state and reads its own queue: Run receives the block the device lent, interleaved by the granted channels, fills all of it (silence where the queue held no more) and returns the stage as it is afterwards. It runs on the device's thread, so it allocates nothing, takes no lock and blocks on nothing. The interface, not a function type, because a function type cannot take a span; the implementer is an immutable struct, so a caller generic over it is specialised for each stage, with no delegate, no closure and no allocation. The layout, loudspeakers or headphones, is chosen once, when the player starts, by which struct is made; nothing is asked of it again.
/// </remarks>
type IBlockStage<'stage> =
    /// <summary>Fills the block the device lent, in place.</summary>
    /// <param name="target">The block lent by the device: whole frames of the granted channels, interleaved.</param>
    /// <param name="channels">The samples of a frame.</param>
    /// <returns>The stage after this block.</returns>
    abstract Run: target: Span<float32> * channels: int -> 'stage
    /// <summary>How many blocks so far the queue could not fill, saturating.</summary>
    abstract Underruns: int
    /// <summary>How many blocks the stage had to give up because the renderer refused them, saturating; zero in a session that is consistent.</summary>
    abstract Refusals: int
    /// <summary>The frames of the last block that were real sound; the rest of it was made silence.</summary>
    abstract Filled: int

/// <summary>
/// What renders a window of a stored block to the device's samples, as a function shape for static dispatch: the loudspeakers' renderer or the head's, chosen once when the player starts.
/// </summary>
/// <remarks>
/// An immutable struct holds the renderer's state, in whatever memory it keeps; Window returns it as it is after the window, or nothing when the window is refused, in which case nothing was written and the struct is not replaced. It runs on the device's thread and allocates nothing.
/// </remarks>
type IWindowRenderer<'R> =
    /// <summary>Renders a run of a store's frames from an offset into the lent samples.</summary>
    /// <param name="store">The store at the front of the queue.</param>
    /// <param name="offset">The frame of the store the window begins at.</param>
    /// <param name="count">The frames of the window, at least one.</param>
    /// <param name="trajectory">The listener's trajectory over at least the window's frames.</param>
    /// <param name="target">The lent samples of exactly the window: its frames times the device's channels, interleaved.</param>
    /// <returns>The renderer after the window, or nothing when the window was refused.</returns>
    abstract Window: store: DryStore * offset: int * count: int * trajectory: Trajectory * target: Span<float32> -> 'R voption
    /// <summary>Changes the arrangement in use, from the next window's first frame, over a fade.</summary>
    /// <param name="arrangement">The arrangement asked for.</param>
    /// <param name="fade">The frames of the fade.</param>
    /// <returns>The renderer after the change, or nothing when it refuses: a crossing already in progress or a fade out of range.</returns>
    abstract Change: arrangement: Arrangement * fade: int -> 'R voption
    /// <summary>Whether no change of layout is waiting or in progress.</summary>
    abstract Settled: bool
    /// <summary>Resumes after a block that was given up: the next window is rendered whichever block it belongs to, entering from silence.</summary>
    /// <param name="fade">The frames of the entry.</param>
    /// <returns>The renderer, ready for any next block.</returns>
    abstract Resume: fade: int -> 'R

/// <summary>
/// What a walk over the queue changes of a stage: the renderer, the frames of the front block already played and the two counts.
/// </summary>
[<Struct; NoEquality; NoComparison>]
type Walk<'R> =
    {
        /// <summary>The renderer and its state.</summary>
        WalkRenderer: 'R
        /// <summary>The frames of the front block already played.</summary>
        WalkOffset: int
        /// <summary>The blocks the queue could not fill.</summary>
        WalkUnderruns: int
        /// <summary>The blocks given up on a refusal.</summary>
        WalkRefusals: int
        /// <summary>The frames of the last block that were real sound.</summary>
        WalkFilled: int
    }

module Walk =

    /// <summary>
    /// The frames over which a stage enters from silence after a block it gave up.
    /// </summary>
    /// <returns>The frames.</returns>
    let resumeFade () = 256

    /// <summary>
    /// A count one more, saturating at the largest 32-bit integer.
    /// </summary>
    /// <param name="count">The count.</param>
    /// <returns>The count plus one, or the count when it is the largest.</returns>
    let private counted count = if count < Int32.MaxValue then count + 1 else count

    /// <summary>
    /// Fills the rest of a block from the queue, a window of the front store at a time.
    /// </summary>
    /// <param name="reader">The queue's reader end.</param>
    /// <param name="listening">The version of the listener's trajectory the callback uses.</param>
    /// <param name="target">The block lent.</param>
    /// <param name="channels">The samples of a frame.</param>
    /// <param name="walk">The walk so far.</param>
    /// <param name="written">The frames already written.</param>
    /// <returns>The walk after the block.</returns>
    /// <remarks>An empty queue gives silence for the rest of the block and one underrun; a window the renderer refuses, or that the version's trajectories do not cover (a moving head at the window's end), gives up the front block, silence for the rest of the block and one refusal, and the renderer is resumed (it expects no particular next frame and enters from silence), so the next window that can be rendered is. A run that crosses the end of the version's window is cut there and the rest is served by the held trajectory. Nothing allocates and nothing waits.</remarks>
    [<TailCall>]
    let rec fill<'R when 'R: struct and 'R :> IWindowRenderer<'R>> reader listening (target: Span<float32>) channels (walk: Walk<'R>) written =
        let wanted = target.Length / channels - written

        match wanted with
        | 0 -> walk
        | _ ->
            match BlockQueue.front reader with
            | ValueNone ->
                target.Slice(written * channels).Clear()

                { WalkRenderer = walk.WalkRenderer
                  WalkOffset = walk.WalkOffset
                  WalkUnderruns = counted walk.WalkUnderruns
                  WalkRefusals = walk.WalkRefusals
                  WalkFilled = written }
            | ValueSome store ->
                let frames = DryStore.frames store
                let struct (trajectory, take) = Listener.choose listening (DryStore.first store + int64 walk.WalkOffset) (min wanted (frames - walk.WalkOffset))

                let rendered =
                    match trajectory with
                    | ValueNone -> ValueNone
                    | ValueSome covering -> walk.WalkRenderer.Window(store, walk.WalkOffset, take, covering, target.Slice(written * channels, take * channels))

                match rendered with
                | ValueNone ->
                    BlockQueue.release reader
                    target.Slice(written * channels).Clear()

                    { WalkRenderer = walk.WalkRenderer.Resume(resumeFade ())
                      WalkOffset = 0
                      WalkUnderruns = walk.WalkUnderruns
                      WalkRefusals = counted walk.WalkRefusals
                      WalkFilled = written }
                | ValueSome next ->
                    let used = walk.WalkOffset + take

                    match used = frames with
                    | true -> BlockQueue.release reader
                    | false -> ()

                    fill
                        reader
                        listening
                        target
                        channels
                        { WalkRenderer = next
                          WalkOffset = (if used = frames then 0 else used)
                          WalkUnderruns = walk.WalkUnderruns
                          WalkRefusals = walk.WalkRefusals
                          WalkFilled = walk.WalkFilled }
                        (written + take)

/// <summary>
/// What the player shares with the device's stage: the cells and records of the listener and of the layout.
/// </summary>
[<NoEquality; NoComparison>]
type StageLinks =
    {
        /// <summary>The cell the host publishes the listener's trajectory to; read once by each callback.</summary>
        LinkListener: LatestValue<Published>
        /// <summary>The sample position of the next frame to be played, which the callback advances by the real frames it gives.</summary>
        LinkPlayed: PlayedFrames
        /// <summary>The record of which version each callback used.</summary>
        LinkUse: UseRecord
        /// <summary>The cell the host puts a change of layout to.</summary>
        LinkLayout: LatestValue<LayoutRequest>
        /// <summary>What the stage tells the host of the changes.</summary>
        LinkProgress: LayoutProgress
    }

/// <summary>
/// The stage over the block queue: the front block is rendered from where the last call stopped, as many frames as the device asked for, by the window renderer the player chose.
/// </summary>
[<Struct; NoEquality; NoComparison>]
type PlacedStage<'R when 'R: struct and 'R :> IWindowRenderer<'R>> =
    {
        /// <summary>The reader end of the block queue.</summary>
        StageReader: BlockQueueReader
        /// <summary>What the player shares with the stage.</summary>
        StageLinks: StageLinks
        /// <summary>Where the walk over the queue stands.</summary>
        StageWalk: Walk<'R>
    }

    interface IBlockStage<PlacedStage<'R>> with
        /// <summary>Fills the block from the queue.</summary>
        /// <param name="target">The block lent.</param>
        /// <param name="channels">The samples of a frame.</param>
        /// <returns>The stage after the block.</returns>
        member stage.Run(target, channels) =
            let links = stage.StageLinks
            let version = (LatestValue.read links.LinkListener).Latest
            let first = PlayedFrames.read links.LinkPlayed
            let request = LatestValue.read links.LinkLayout

            let renderer =
                match request.RequestNumber > LayoutProgress.applied links.LinkProgress, request.RequestArrangement with
                | true, ValueSome arrangement ->
                    match stage.StageWalk.WalkRenderer.Change(arrangement, request.RequestFade) with
                    | ValueSome changed ->
                        LayoutProgress.dealt links.LinkProgress request.RequestNumber first
                        changed
                    | ValueNone ->
                        LayoutProgress.dealt links.LinkProgress request.RequestNumber -1L
                        stage.StageWalk.WalkRenderer
                | _ -> stage.StageWalk.WalkRenderer

            let walked =
                Walk.fill
                    stage.StageReader
                    version
                    target
                    channels
                    { WalkRenderer = renderer
                      WalkOffset = stage.StageWalk.WalkOffset
                      WalkUnderruns = stage.StageWalk.WalkUnderruns
                      WalkRefusals = stage.StageWalk.WalkRefusals
                      WalkFilled = target.Length / channels }
                    0

            PlayedFrames.add links.LinkPlayed walked.WalkFilled
            UseRecord.add links.LinkUse version.VersionNumber first walked.WalkFilled
            LayoutProgress.settled links.LinkProgress walked.WalkRenderer.Settled

            { StageReader = stage.StageReader
              StageLinks = links
              StageWalk = walked }

        /// <summary>The blocks the queue could not fill.</summary>
        member stage.Underruns = stage.StageWalk.WalkUnderruns

        /// <summary>The blocks given up on a refusal.</summary>
        member stage.Refusals = stage.StageWalk.WalkRefusals

        /// <summary>The frames of the last block that were real sound.</summary>
        member stage.Filled = stage.StageWalk.WalkFilled

module PlacedStage =

    /// <summary>
    /// A stage before any block.
    /// </summary>
    /// <param name="reader">The queue's reader end.</param>
    /// <param name="renderer">The window renderer at the start.</param>
    /// <param name="links">What the player shares with the stage.</param>
    /// <returns>The stage.</returns>
    let make reader renderer links =
        { StageReader = reader
          StageLinks = links
          StageWalk =
            { WalkRenderer = renderer
              WalkOffset = 0
              WalkUnderruns = 0
              WalkRefusals = 0
              WalkFilled = 0 } }

/// <summary>
/// The loudspeakers' window renderer: the layout in use and the frame the next window must begin at.
/// </summary>
[<Struct; NoEquality; NoComparison>]
type SpeakerWindows =
    {
        /// <summary>The renderer's state.</summary>
        SpeakersState: SpeakerState
    }

    interface IWindowRenderer<SpeakerWindows> with
        /// <summary>Renders the window by SpeakerRenderer.renderWindow.</summary>
        /// <param name="store">The store.</param>
        /// <param name="offset">The first frame.</param>
        /// <param name="count">The frames.</param>
        /// <param name="trajectory">The trajectory.</param>
        /// <param name="target">The lent samples.</param>
        /// <returns>The renderer after the window, or nothing.</returns>
        member renderer.Window(store, offset, count, trajectory, target) =
            match SpeakerRenderer.renderWindow renderer.SpeakersState store offset count trajectory target with
            | Refused _ -> ValueNone
            | Rendered next -> ValueSome { SpeakersState = next }

        /// <summary>Changes the arrangement by SpeakerRenderer.change.</summary>
        /// <param name="arrangement">The arrangement asked for.</param>
        /// <param name="fade">The frames of the fade.</param>
        /// <returns>The renderer after the change, or nothing.</returns>
        member renderer.Change(arrangement, fade) =
            match SpeakerRenderer.change renderer.SpeakersState arrangement fade with
            | Error _ -> ValueNone
            | Ok next -> ValueSome { SpeakersState = next }

        /// <summary>Resumes by SpeakerRenderer.resume.</summary>
        /// <param name="fade">The frames of the entry.</param>
        /// <returns>The renderer.</returns>
        member renderer.Resume fade = { SpeakersState = SpeakerRenderer.resume renderer.SpeakersState fade }

        /// <summary>Whether the layout is settled.</summary>
        member renderer.Settled =
            match SpeakerRenderer.fade renderer.SpeakersState with
            | Settled -> true
            | PendingCrossing _
            | PendingEntry _
            | Crossing _
            | Entering _ -> false

module SpeakerStage =

    /// <summary>
    /// A loudspeaker stage before any block.
    /// </summary>
    /// <param name="reader">The queue's reader end.</param>
    /// <param name="state">The renderer's state at the start.</param>
    /// <param name="links">What the player shares with the stage.</param>
    /// <returns>The stage.</returns>
    let make reader state links =
        PlacedStage.make reader { SpeakersState = state } links

    /// <summary>
    /// The renderer's state inside a stage.
    /// </summary>
    /// <param name="stage">The stage.</param>
    /// <returns>The state.</returns>
    let state stage = stage.StageWalk.WalkRenderer.SpeakersState
