namespace Fonia.Device

open System
open System.Threading
open Fonia.Engine
open Fonia.Patch
open Fonia.Output
open Fonia.Place
open Fonia.Primitives

/// <summary>
/// How a player is made.
/// </summary>
[<NoEquality; NoComparison>]
type PlayerSettings =
    {
        /// <summary>The layout of the device's channels, stated by the host with the device; its channel count is the device's.</summary>
        Layout: Layout
        /// <summary>The ring's length in frames; it holds what the render thread has made and the device has not yet taken.</summary>
        RingFrames: int
        /// <summary>The largest block one turn of the render thread renders.</summary>
        LargestBlock: int
        /// <summary>How many frames the ring is to hold before the device is started, so that the device does not begin on an empty ring; at most the ring's length, zero for none.</summary>
        PrimeFrames: int
        /// <summary>What the render thread is told of the ring's room, given the room it has; the identity, but in a test that slows the thread.</summary>
        RoomSeen: int -> int
        /// <summary>How many definitions may be admitted after the player starts, over those the engine starts with; the reserve an admission is made against.</summary>
        Admissible: int
    }

/// <summary>
/// How a player of placed sound is made: the engine's published blocks cross to the device through a block queue and a late stage projects them onto the layout in use.
/// </summary>
[<NoEquality; NoComparison>]
type PlacedSettings =
    {
        /// <summary>The layout of the device's channels, stated by the host with the device; its channel count is the device's.</summary>
        PlacedLayout: Layout
        /// <summary>The blocks the queue holds; the device is started when it is full.</summary>
        QueueBlocks: int
        /// <summary>The largest block one turn of the render thread renders, which is also the capacity of every block of the queue.</summary>
        PlacedLargest: int
        /// <summary>The most ranges one turn may have, one store lent for each, at least one.</summary>
        TurnBlocks: int
        /// <summary>The model of the distance gain of the loudspeaker renderer.</summary>
        PlacedModel: DistanceModel
        /// <summary>The head of the headphones: its radius, the speed of sound, the ear filter, the distance model and the slew; unused on loudspeakers.</summary>
        PlacedHead: HeadSetting
        /// <summary>The listener at the start: the poses, the anchors and the sizes of what the player keeps; the host sends the poses that follow with sendPose.</summary>
        PlacedListener: ListenerSettings
        /// <summary>How many definitions may be admitted after the player starts, over those the engine starts with.</summary>
        PlacedAdmissible: int
    }

/// <summary>
/// Why a call on a player did not do what it was asked.
/// </summary>
type PlayerFault =
    | EngineRateDiffers of engine: int * granted: int
    | EngineChannelsDiffer of engine: int * granted: int
    | LayoutChannelsDiffer of layout: int * granted: int
    | RingRefused of fault: RingFault
    | BuffersRefused of fault: LentRefused
    | DeviceRefused of fault: DeviceFault
    | DeviceThrew of exceptionType: string * message: string
    | RenderThreadFailed of fault: AdvanceFault
    | PlacedRenderFailed of fault: QueuedFault
    | QueueRefused of fault: BlockQueueFault
    | RenderThreadThrew of exceptionType: string * message: string
    | RenderThreadEnded
    | HeadStageRefused of fault: HeadStageFault
    | HorizonRefused of fault: HorizonFault
    | ListenerRefused of fault: ListenerFault
    | NotPlacing
    | RestartOnNewDevice
    | LayoutChangeRefused of fault: ChangeFault
    | LayoutChangeUnderway
    | AlreadyStopped
    | AdmissionNotMade of fault: AdmissionFault
    | ReserveNotTaken of fault: ReserveRefused

/// <summary>
/// Why the standard head is not made.
/// </summary>
type StandardHeadFault =
    | HeadOutsideRange of fault: HeadFault
    | EarsOutsideRange of fault: EarFault

/// <summary>
/// What renders, by what it writes to: a thread's task over the ring or the block queue, or the device's own pull, which holds the engine it has reached.
/// </summary>
type private Work =
    | RingWork of System.Threading.Tasks.Task<Result<Engine, AdvanceFault>>
    | QueueWork of System.Threading.Tasks.Task<Result<Engine, QueuedFault>>
    | PullWork of reached: (unit -> Result<Engine, QueuedFault>)

/// <summary>
/// The render thread as the player holds it: the means to stop it and the task that ends with its result.
/// </summary>
[<NoEquality; NoComparison>]
type private Thread =
    {
        /// <summary>Set to ask the thread to finish.</summary>
        Halt: CancellationTokenSource
        /// <summary>The thread's task.</summary>
        Work: Work
    }

/// <summary>
/// What a placing player shares between the host's threads and the device's callback: the cell of the latest trajectory, the count of frames played and the record of the versions the callbacks used.
/// </summary>
[<NoEquality; NoComparison>]
type private Placing =
    {
        /// <summary>What the host and the device's stage share: the cells and the records.</summary>
        PlacingLinks: StageLinks
        /// <summary>The channels of the loudspeakers in use, or nothing on headphones, which are never changed in place.</summary>
        PlacingChannels: int voption
    }

/// <summary>
/// What an admission of definitions is made against, fixed when the player starts.
/// </summary>
[<NoEquality; NoComparison>]
type private Admitting =
    {
        /// <summary>The sample rate of the engine.</summary>
        AdmitRate: Fonia.Primitives.SampleRate
        /// <summary>The most samples a call may have, which the lanes of the definitions are laid out for.</summary>
        AdmitLength: int
        /// <summary>The definitions held and the room left for more.</summary>
        AdmitReserve: LatestValue<Reserve>
    }

/// <summary>
/// An engine playing through a render thread, a ring and a device.
/// </summary>
[<NoEquality; NoComparison>]
type Player =
    private
        {
            /// <summary>Where events and admissions of definitions are left for the render thread, in the order they were posted.</summary>
            Inbox: Mailbox<Arrival>
            /// <summary>Where the render thread leaves the journals.</summary>
            Outbox: Mailbox<Journal<DefinitionKey, Reason>>
            /// <summary>The render thread.</summary>
            Rendering: Thread
            /// <summary>The device the frames go to.</summary>
            Device: IDevice
            /// <summary>The engine's clock when the device was started.</summary>
            First: int64
            /// <summary>The count of starved blocks.</summary>
            Count: unit -> int
            /// <summary>The count of blocks a placing stage gave up on a refusal; zero for a player over a ring.</summary>
            Gave: unit -> int
            /// <summary>What the host reaches the listener by; nothing for a player over a ring.</summary>
            Placing: Placing option
            /// <summary>Reads where the player is, without a lock and without allocating.</summary>
            Where: unit -> PlayerClock
            /// <summary>What an admission is made against.</summary>
            Admitting: Admitting
        }

module Player =

    /// <summary>
    /// The settings a player is made with.
    /// </summary>
    /// <param name="layout">The layout of the device's channels.</param>
    /// <param name="ringFrames">The ring's length.</param>
    /// <param name="largestBlock">The largest block.</param>
    /// <returns>The settings: the device is started when the ring is full, and the render thread sees the ring's room as it is.</returns>
    let settings layout ringFrames largestBlock =
        { Layout = layout
          RingFrames = ringFrames
          LargestBlock = largestBlock
          PrimeFrames = ringFrames
          RoomSeen = id
          Admissible = 256 }

    /// <summary>
    /// The head of the headphones a player uses unless the host states another: the research note's radius of 0.0875 metres and speed of sound of 343 metres a second, a far ear lowered to half for a source straight to one side, and the renderer's default slew of one thirty-second of a sample a sample.
    /// </summary>
    /// <param name="rate">The device's rate in hertz.</param>
    /// <param name="model">The model of the distance gain.</param>
    /// <returns>The setting, or what is outside its range.</returns>
    let standardHead rate model =
        match HeadModel.create 0.0875 343.0 rate, EarFilter.headShadow 0.5f with
        | Error fault, _ -> Error(HeadOutsideRange fault)
        | _, Error fault -> Error(EarsOutsideRange fault)
        | Ok head, Ok ears ->
            Ok
                { SettingHead = head
                  SettingEars = ears
                  SettingAttenuation = model
                  SettingSlew = HeadRenderer.defaultSlew () }

    /// <summary>
    /// What a task wait throws is turned into a typed fault: the type and message of what ended the thread.
    /// </summary>
    /// <param name="thread">The render thread.</param>
    /// <returns>Its result, or the type and message of what ended it.</returns>
    /// <remarks>Reading the result of a task is documented to throw the AggregateException that holds what ended the task, and nothing else of use here; any other exception is a defect and propagates.</remarks>
    let private joined thread =
        try
            match thread.Work with
            | RingWork task -> task.Result |> Result.mapError RenderThreadFailed
            | QueueWork task -> task.Result |> Result.mapError PlacedRenderFailed
            | PullWork reached -> reached () |> Result.mapError PlacedRenderFailed
        with :? AggregateException as failure ->
            let cause = failure.GetBaseException()
            Error(RenderThreadThrew(cause.GetType().FullName, cause.Message))

    /// <summary>
    /// A fault from the device's call, or the type and message of what a source that threw made the call throw.
    /// </summary>
    /// <param name="call">The call on the device.</param>
    /// <returns>Unit, or the fault.</returns>
    /// <remarks>A device that runs its source on a thread of its own, or a simulated one on the caller's, waits for the end of that run in its stop: the documented way a task's wait reports what ended it is an AggregateException, which a defect in a source can cause. Any other exception propagates.</remarks>
    let private guarded call =
        try
            call () |> Result.mapError DeviceRefused
        with :? AggregateException as failure ->
            let cause = failure.GetBaseException()
            Error(DeviceThrew(cause.GetType().FullName, cause.Message))

    /// <summary>
    /// Stops the render thread and waits for it.
    /// </summary>
    /// <param name="thread">The render thread.</param>
    /// <returns>The engine at the end, or why not.</returns>
    let private stoppedThread thread =
        thread.Halt.Cancel()
        let ended = joined thread
        thread.Halt.Dispose()
        ended

    /// <summary>
    /// The fault of an engine made for another rate than the device granted.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <param name="device">The device.</param>
    /// <returns>The fault with both rates in hertz, or nothing when they are the same.</returns>
    let private rateRefusal engine (device: IDevice) =
        match Engine.rate engine, device.Granted.GrantedRate with
        | SampleRate.Hertz engineHertz, grantedHertz when engineHertz <> grantedHertz ->
            Some(EngineRateDiffers(engineHertz, grantedHertz))
        | _ -> None

    /// <summary>
    /// The refusal when the layout the host states has not the channels the device was granted.
    /// </summary>
    /// <param name="layout">The layout the host states.</param>
    /// <param name="granted">The channels the device was granted.</param>
    /// <returns>The refusal with both counts, or nothing when they are the same.</returns>
    let private layoutRefusal layout granted =
        match Layout.channelCount layout, granted with
        | layoutChannels, grantedChannels when layoutChannels <> grantedChannels ->
            Some(LayoutChannelsDiffer(layoutChannels, grantedChannels))
        | _ -> None

    /// <summary>
    /// The refusal when the engine's channels are not those the device was granted: an engine of one channel does not play on a device of more, because nothing here spreads one channel over several.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <param name="granted">The channels the device was granted.</param>
    /// <returns>The refusal, or nothing when they are the same.</returns>
    let private channelsRefusal engine granted =
        match Engine.channels engine, granted with
        | engineChannels, grantedChannels when engineChannels <> grantedChannels ->
            Some(EngineChannelsDiffer(engineChannels, grantedChannels))
        | _ -> None

    /// <summary>
    /// What an admission to a player is made against.
    /// </summary>
    /// <param name="engine">The engine at the start, which holds the definitions the reserve begins with.</param>
    /// <param name="length">The most samples a call may have.</param>
    /// <param name="room">How many more definitions may be admitted.</param>
    /// <returns>The rate, the length and the reserve.</returns>
    let private admittingOf engine length room =
        { AdmitRate = Engine.rate engine
          AdmitLength = length
          AdmitReserve = Reserve.make (Engine.definitionKeys engine) room }

    /// <summary>
    /// The frames a device that plays ahead must still have for its source to wait for more: five milliseconds.
    /// </summary>
    /// <param name="rate">The rate in hertz.</param>
    /// <returns>The frames.</returns>
    let private reserveOf rate = rate / 200

    /// <summary>
    /// The reader of where a player is, for an engine at a clock.
    /// </summary>
    /// <param name="engine">The engine at the start, whose clock is where rendering and taking both begin and whose rate is the player's.</param>
    /// <param name="ring">The frames between the render thread and the device.</param>
    /// <param name="rendered">The cell the render thread writes.</param>
    /// <param name="taken">Reads the frames the device has taken since the start.</param>
    /// <returns>The cell the render thread is to write and the function that reads the clock: Taken is read before Rendered.</returns>
    let private positionReader engine ring rendered taken =
        let first = int64 (Engine.clock engine)
        let (SampleRate.Hertz hertz) = Engine.rate engine

        fun () ->
            let taking = taken ()

            { ClockRendered = FrameCell.read rendered * 1L<sample>
              ClockTaken = (first + taking) * 1L<sample>
              ClockRing = ring
              ClockHertz = hertz }

    /// <summary>
    /// Starts playing: the ring and the buffers are made, the render thread starts, then the device is started with the source over the ring.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="stage">The late stage between the ring and the device, a struct implementing ILateStage of itself.</param>
    /// <param name="engine">The engine at the start.</param>
    /// <param name="device">The device; it is started with the player's frame source.</param>
    /// <returns>The player, or why not; a refusal leaves no thread behind.</returns>
    /// <remarks>
    /// The engine's rate is compared with the rate the device granted before anything is made, and a difference is
    /// refused with both rates (ADR-0004 rule B): the plan is compiled for the device's rate and the caller makes the
    /// engine again for the granted rate; there is no resampler. The ring has the engine's channels, which must be the device's: the layout the host states is refused when its channel count is not the grant's, and an engine of one channel is refused on a device of more.
    /// </remarks>
    let start<'L when 'L: struct and 'L :> ILateStage<'L>> settings (stage: 'L) engine device =
        match rateRefusal engine device, layoutRefusal settings.Layout device.Granted.GrantedChannels, channelsRefusal engine device.Granted.GrantedChannels with
        | Some fault, _, _ -> Error fault
        | None, Some fault, _ -> Error fault
        | None, None, Some fault -> Error fault
        | None, None, None ->
            match Ring.make (Engine.channels engine) settings.RingFrames, Lent.make settings.LargestBlock 1 engine with
            | Error fault, _ -> Error(RingRefused fault)
            | _, Error fault -> Error(BuffersRefused fault)
            | Ok(writer, reader), Ok lent ->
                let inbox = Mailbox.make ()
                let outbox = Mailbox.make ()
                let halt = new CancellationTokenSource()
                let source = RingSource.make stage reader
                let renderSettings = { Largest = settings.LargestBlock; RoomSeen = settings.RoomSeen }
                let rendered = FrameCell.make (int64 (Engine.clock engine))
                let work = RenderThread.startUrgently (device.Urgency settings.LargestBlock) rendered renderSettings lent writer inbox outbox (fun () -> halt.IsCancellationRequested) engine
                let rendering = { Halt = halt; Work = RingWork work }

                let rec primed () =
                    match Ring.available reader >= min settings.PrimeFrames settings.RingFrames, work.IsCompleted with
                    | true, _ -> Ok()
                    | false, true ->
                        match stoppedThread rendering with
                        | Error fault -> Error fault
                        | Ok _ -> Error RenderThreadEnded
                    | false, false ->
                        RenderThread.pause ()
                        primed ()

                match primed () with
                | Error fault -> Error fault
                | Ok() ->
                    let waiting =
                        { Ready = fun () -> Ring.available reader
                          Ended = fun () -> work.IsCompleted
                          Holds = device.Ahead
                          Reserve = reserveOf device.Granted.GrantedRate
                          Portion = max 1 (min settings.LargestBlock (settings.RingFrames / 2))
                          Behind = source.Source
                          WaitingChannels = Engine.channels engine }

                    match guarded (fun () -> device.Start(PatientSource.over RenderThread.pause waiting)) with
                    | Ok() ->
                        Ok
                            { Inbox = inbox
                              Outbox = outbox
                              Rendering = rendering
                              Device = device
                              First = int64 (Engine.clock engine)
                              Count = source.Starved
                              Gave = (fun () -> 0)
                              Placing = None
                              Where = positionReader engine settings.RingFrames rendered source.Taken
                              Admitting = admittingOf engine settings.LargestBlock settings.Admissible }
                    | Error fault ->
                        stoppedThread rendering |> ignore
                        Error fault

    /// <summary>
    /// The cell, the count of frames played and the record of the placing player, with version zero of the trajectory made from the listener at the start.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="engine">The engine, whose rate and clock fix the window and the first frame.</param>
    /// <returns>What the host and the device share, or why not.</returns>
    /// <remarks>Each version covers from the frame the device has reached the queue's depth in frames and the horizon in frames.</remarks>
    let private listenerOf settings engine =
        let listener = settings.PlacedListener

        match Horizon.create listener.ListenerHorizonSeconds, Engine.rate engine with
        | Error fault, _ -> Error(HorizonRefused fault)
        | Ok horizon, SampleRate.Hertz hertz ->
            let plan =
                { PlanClock = listener.ListenerClock
                  PlanSpan = listener.ListenerSpan
                  PlanHorizon = horizon
                  PlanWindow = int64 settings.QueueBlocks * int64 settings.PlacedLargest + int64 (ceil (listener.ListenerHorizonSeconds * float hertz))
                  PlanKeep = listener.ListenerKeep
                  PlanKeepVersions = listener.ListenerKeepVersions }

            let first = int64 (Engine.clock engine)

            match Listener.start plan listener.ListenerPoses listener.ListenerAnchors first with
            | Error fault -> Error(ListenerRefused fault)
            | Ok published ->
                Ok
                    { PlacingLinks =
                        { LinkListener = LatestValue.make published
                          LinkPlayed = PlayedFrames.make first
                          LinkUse = UseRecord.make listener.ListenerRecord
                          LinkLayout = LatestValue.make (LayoutRequest.none ())
                          LinkProgress = LayoutProgress.make 64 }
                      PlacingChannels =
                        match settings.PlacedLayout with
                        | Loudspeakers _ -> ValueSome(Layout.channelCount settings.PlacedLayout)
                        | Headphones -> ValueNone }

    /// <summary>
    /// What a placing player does whatever the layout: the queue and the buffers are made, the render thread is started and the queue filled where a thread renders, then the device is started with a source over the stage the layout chose.
    /// </summary>
    /// <param name="by">Who renders: a thread of the player's own, or the device's pull.</param>
    /// <param name="settings">The settings.</param>
    /// <param name="engine">The engine at the start, of either delivery.</param>
    /// <param name="device">The device.</param>
    /// <param name="stageOf">Makes the stage from the queue's reader end and the number of slots, or says why not.</param>
    /// <returns>The player, or why not; a refusal leaves no thread behind.</returns>
    let private placing<'S when 'S: struct and 'S :> IBlockStage<'S>> by settings engine (device: IDevice) (stageOf: BlockQueueReader -> int -> StageLinks -> Result<'S, PlayerFault>) =
        let slots = VoiceTable.slotCount (Engine.table engine)

        match BlockQueue.make settings.QueueBlocks slots settings.PlacedLargest, Lent.make settings.PlacedLargest settings.TurnBlocks engine, DryStore.make slots settings.PlacedLargest with
        | Error fault, _, _ -> Error(QueueRefused fault)
        | _, Error fault, _ -> Error(BuffersRefused fault)
        | _, _, Error fault -> Error(QueueRefused(BlocksRefused fault))
        | Ok(writer, reader), Ok lent, Ok bedStore ->
            match listenerOf settings engine with
            | Error fault -> Error fault
            | Ok placing ->
              match stageOf reader slots placing.PlacingLinks with
              | Error fault -> Error fault
              | Ok stage ->
                let inbox = Mailbox.make ()
                let outbox = Mailbox.make ()
                let halt = new CancellationTokenSource()
                let source = QueueSource.make stage device.Granted.GrantedChannels
                let rendered = FrameCell.make (int64 (Engine.clock engine))
                let ready () = int (FrameCell.read rendered - PlayedFrames.read placing.PlacingLinks.LinkPlayed)

                let playing rendering =
                    { Inbox = inbox
                      Outbox = outbox
                      Rendering = rendering
                      Device = device
                      First = int64 (Engine.clock engine)
                      Count = source.Underruns
                      Gave = source.Refusals
                      Placing = Some placing
                      Where =
                        positionReader engine (settings.QueueBlocks * settings.PlacedLargest) rendered (fun () ->
                            PlayedFrames.read placing.PlacingLinks.LinkPlayed - int64 (Engine.clock engine))
                      Admitting = admittingOf engine settings.PlacedLargest settings.PlacedAdmissible }

                match by with
                | DevicePull ->
                    let pull = RenderPull.make rendered settings.PlacedLargest lent bedStore writer inbox outbox engine
                    let pulled = RenderPull.source pull.Turn ready settings.PlacedLargest device.Granted.GrantedChannels source.Source

                    guarded (fun () -> device.Start pulled)
                    |> Result.map (fun () -> playing { Halt = halt; Work = PullWork pull.Reached })
                | OwnThread ->
                    let renderSettings = { Largest = settings.PlacedLargest; RoomSeen = id }
                    let work = RenderThread.startQueuedUrgently (device.Urgency settings.PlacedLargest) rendered renderSettings lent bedStore writer inbox outbox (fun () -> halt.IsCancellationRequested) engine
                    let rendering = { Halt = halt; Work = QueueWork work }

                    let rec primed () =
                        match BlockQueue.available reader >= settings.QueueBlocks, work.IsCompleted with
                        | true, _ -> Ok()
                        | false, true ->
                            match stoppedThread rendering with
                            | Error fault -> Error fault
                            | Ok _ -> Error RenderThreadEnded
                        | false, false ->
                            RenderThread.pause ()
                            primed ()

                    match primed () with
                    | Error fault -> Error fault
                    | Ok() ->
                        let waiting =
                            { Ready =
                                fun () ->
                                    match BlockQueue.available reader >= settings.QueueBlocks with
                                    | true -> Int32.MaxValue
                                    | false -> ready ()
                              Ended = fun () -> work.IsCompleted
                              Holds = device.Ahead
                              Reserve = reserveOf device.Granted.GrantedRate
                              Portion = max 1 settings.PlacedLargest
                              Behind = source.Source
                              WaitingChannels = device.Granted.GrantedChannels }

                        match guarded (fun () -> device.Start(PatientSource.over RenderThread.pause waiting)) with
                        | Ok() -> Ok(playing rendering)
                        | Error fault ->
                            stoppedThread rendering |> ignore
                            Error fault

    /// <summary>
    /// Starts the player of placed sound: the queue, the buffers and what renders are made, then the device is started with a source over the queue and the stage of the layout.
    /// </summary>
    /// <param name="by">Who renders: a thread of the player's own, or the device's pull, for a program that has one thread only.</param>
    /// <param name="settings">The settings.</param>
    /// <param name="engine">The engine at the start, of either delivery.</param>
    /// <param name="device">The device; it is started with the player's frame source.</param>
    /// <returns>The player, or why not; a refusal leaves no thread behind.</returns>
    /// <remarks>
    /// The engine's rate must be the device's, as for start, and the layout's channel count the device's. An engine of one channel that delivers only the mix plays on any layout: its output is the bed (rule S39). The layout is matched ONCE here: loudspeakers make a SpeakerStage and headphones a HeadStage, and the source is made over that type, so the device's callback never asks which it is. Rendered by the device's pull, the samples are the same, no thread is started and nothing waits.
    /// </remarks>
    let startPlacedBy by settings engine device =
        match rateRefusal engine device, layoutRefusal settings.PlacedLayout device.Granted.GrantedChannels with
        | Some fault, _ -> Error fault
        | None, Some fault -> Error fault
        | None, None ->
            match settings.PlacedLayout with
            | Headphones ->
                placing by settings engine device (fun reader slots links ->
                    HeadStage.make reader settings.PlacedHead slots settings.PlacedLargest links
                    |> Result.mapError HeadStageRefused)
            | Loudspeakers arrangement ->
                placing by settings engine device (fun reader _ links ->
                    Ok(SpeakerStage.make reader (SpeakerRenderer.start settings.PlacedModel arrangement) links))

    /// <summary>
    /// Starts the player of placed sound with a render thread of its own.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="engine">The engine at the start, of either delivery.</param>
    /// <param name="device">The device; it is started with the player's frame source.</param>
    /// <returns>The player, or why not; a refusal leaves no thread behind.</returns>
    let startPlaced settings engine device =
        startPlacedBy OwnThread settings engine device

    /// <summary>
    /// Hands scheduled events to the render thread, from any thread.
    /// </summary>
    /// <param name="events">The events, oldest first; each is applied at its sample or, if that has been rendered, at the first sample not yet rendered, and journalled with both.</param>
    /// <param name="player">The player.</param>
    /// <returns>Unit, or that the player has stopped.</returns>
    let send events player =
        match Mailbox.post (Events events) player.Inbox with
        | true -> Ok()
        | false -> Error AlreadyStopped

    /// <summary>
    /// Adds definitions to the engine of a player that is playing, from any thread.
    /// </summary>
    /// <param name="definitions">The definitions, each compiled for the player's rate, none with a key the player holds or sent before.</param>
    /// <param name="player">The player.</param>
    /// <returns>Unit when the admission was left for the render thread, or why it was refused on the caller's side: nothing to add, a key twice or held, a plan compiled for another rate, a lane that cannot be made, more definitions than the reserve has room for, or that the player has stopped. A refusal leaves everything as it was.</returns>
    /// <remarks>
    /// The lanes (a workspace and the blocks of each definition) are made here, on the caller's thread, so that the render thread only takes the admission as one value and adds it with a few map nodes, once, in the order of the posts: an event posted after the admission finds the definitions when it is applied, one posted before it is applied against the definitions it was sent for. The capacity of voices and of buses is the engine's, fixed when it was made; the reserve is the number of definitions that may be added. A key counts against the reserve for good, also if the player is later stopped.
    /// </remarks>
    let admit definitions player =
        let against = player.Admitting

        match Admission.make against.AdmitRate against.AdmitLength definitions with
        | Error fault -> Error(AdmissionNotMade fault)
        | Ok admission ->
            match Reserve.take (Admission.keys admission) against.AdmitReserve with
            | Error fault -> Error(ReserveNotTaken fault)
            | Ok() ->
                match Mailbox.post (Admit admission) player.Inbox with
                | true -> Ok()
                | false -> Error AlreadyStopped

    /// <summary>
    /// Where the player is.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The clock: the engine's clock after its last turn, the first sample the device has not taken, the ring's frames and the rate; read from any thread, allocating nothing and waiting for nothing.</returns>
    /// <remarks>It is a reading, not a stream: read it again for a later one. Rendered is written by the render thread before the frames of its turn reach the ring, so an event for a sample before it is certainly late; see PlayerClock.onTimeFrom for the sample from which an event is certainly on time.</remarks>
    let clock player = player.Where ()

    /// <summary>
    /// The first sample not yet heard, now: what a program that draws in time with the sound follows.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The sample: on a device that plays ahead, what has left its queue; on any other, what the device has taken less the latency the system reports, or what it has taken when it reports none. It never passes the clock's ClockTaken, which is ahead of it by the sound handed to the system and not yet heard.</returns>
    /// <remarks>Read it from any thread, as often as wanted: on a device that plays ahead it allocates nothing, moves on between two blocks and never goes back.</remarks>
    let heard player =
        let clock = player.Where ()

        match player.Device.Ahead() with
        | PlaysAhead(heard, _, _, _) -> min clock.ClockTaken ((player.First + heard) * 1L<sample>)
        | PlaysAsAsked ->
            match player.Device.Latency() with
            | LatencyReported latency ->
                max (player.First * 1L<sample>) (clock.ClockTaken - int64 (Latency.frames clock.ClockHertz latency) * 1L<sample>)
            | LatencyNotReported
            | LatencyNotYetKnown -> clock.ClockTaken

    /// <summary>
    /// Takes the journal of everything recorded since the last take.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The journal, in the order of application; empty when nothing was recorded.</returns>
    /// <remarks>
    /// The render thread leaves one journal for each turn that recorded something, and they stay until taken: a
    /// session that applies events grows by one entry for each event, so the caller takes it as often as it likes and
    /// the memory held is bounded by the events applied since its last take. A turn that records nothing leaves nothing.
    /// </remarks>
    let takeJournal player =
        { Entries = Mailbox.takeAll player.Outbox |> List.collect _.Entries }

    /// <summary>
    /// The gaps in the sound: the blocks the device asked for that the ring could not fill, and the times the system itself ran out because the program was held up.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The count, which saturates at the largest 32-bit integer; it allocates nothing.</returns>
    let underruns player =
        match player.Device.Ahead() with
        | PlaysAsAsked -> player.Count ()
        | PlaysAhead(_, _, _, dry) -> int (min (int64 Int32.MaxValue) (int64 (player.Count ()) + int64 dry))

    /// <summary>
    /// Stops the device and the render thread, which are both gone when this returns.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The engine as it ended, with the events sent and not yet taken by the thread entered into it, and the journal not yet taken; or why not. Stopping twice is a fault.</returns>
    /// <remarks>
    /// The inbox is shut first, so a send after this is refused and no event is lost: each is in the journal or in the
    /// engine's pending events. The device is stopped before the thread, so that the source is not called after
    /// the ring stops being filled; a device whose source threw reports it here as a fault, and the thread is stopped
    /// all the same.
    /// </remarks>
    let stop player =
        match Mailbox.shut player.Inbox with
        | None -> Error AlreadyStopped
        | Some left ->
            let device = guarded player.Device.Stop
            let thread = stoppedThread player.Rendering
            let remaining = Mailbox.shut player.Outbox |> Option.defaultValue []

            match device, thread with
            | Error fault, _ -> Error fault
            | Ok(), Error fault -> Error fault
            | Ok(), Ok ended ->
                let struct (settled, entries) = RenderLoop.settle left ended
                Ok(settled, { Entries = (remaining |> List.collect _.Entries) @ entries })

    /// <summary>
    /// The blocks a placing player gave up on because the renderer refused them.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The count, which saturates; zero for a session that is consistent and for a player over a ring.</returns>
    let refusals player = player.Gave ()

    /// <summary>
    /// What a player reaches the listener by.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The shared cells, or that the player is not a placing one.</returns>
    let private placingOf player =
        match player.Placing with
        | Some placing -> Ok placing
        | None -> Error NotPlacing

    /// <summary>
    /// Sends the listener's next pose samples and anchors, from any thread: a new version of the trajectory is made on the caller's thread and published to the device's callbacks.
    /// </summary>
    /// <param name="update">The new samples, in the order they arrived, and the new anchors, ascending after those sent before.</param>
    /// <param name="player">The player.</param>
    /// <returns>The number of the version published, or why not (nothing changes then).</returns>
    /// <remarks>
    /// The version is made from the latest one's samples and anchors (the newest ones the plan keeps) with the update's added, for a window that begins at the frame the device has played to and lasts the queue's depth and the horizon; it is published by one compare-and-exchange of the cell, which is read by a volatile read by each callback, so the callback allocates nothing and waits for nothing. Any number of threads may send: the writers are serialised by the compare-and-exchange, each retry making the version again from the newer state, so no version is lost or torn and the numbers are consecutive. What the caller's thread allocates for each pose (the lists, the sorted history, the pieces of the trajectory and the held one, the log's cell) grows with the samples kept, and its effect on the collector's pauses was not measured.
    /// </remarks>
    let sendPose update player =
        match placingOf player with
        | Error fault -> Error fault
        | Ok placing ->
            let played = PlayedFrames.read placing.PlacingLinks.LinkPlayed

            LatestValue.update placing.PlacingLinks.LinkListener (Listener.advance update played)
            |> Result.map (fun published -> published.Latest.VersionNumber)
            |> Result.mapError ListenerRefused

    /// <summary>
    /// The versions of the trajectory the log keeps, oldest first.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The newest versions, as many as the plan keeps; empty for a player that does not place.</returns>
    /// <remarks>Each version holds what it was made from, so Listener.rebuild makes it again from the record alone.</remarks>
    let listenerLog player =
        match player.Placing with
        | Some placing -> (LatestValue.read placing.PlacingLinks.LinkListener).Log |> List.rev
        | None -> []

    /// <summary>
    /// How many versions have left the log.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The count; zero for a player that does not place.</returns>
    let listenerDropped player =
        match player.Placing with
        | Some placing -> (LatestValue.read placing.PlacingLinks.LinkListener).Dropped
        | None -> 0

    /// <summary>
    /// The sample position of the next frame to be played.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The position; zero for a player that does not place.</returns>
    let playedFrames player =
        match player.Placing with
        | Some placing -> PlayedFrames.read placing.PlacingLinks.LinkPlayed
        | None -> 0L

    /// <summary>
    /// Whether the record of used versions was full, so that it no longer holds every callback.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>True once a callback found it full.</returns>
    let recordOverflowed player =
        match player.Placing with
        | Some placing -> UseRecord.overflowed placing.PlacingLinks.LinkUse
        | None -> false

    /// <summary>
    /// The callbacks recorded so far, oldest first: the version each used, its first frame and the real frames it played.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>The entries; empty for a player that does not place.</returns>
    let callbackRecord player =
        match player.Placing with
        | Some placing -> UseRecord.entries placing.PlacingLinks.LinkUse
        | None -> []

    /// <summary>
    /// Asks the loudspeaker stage to change to another arrangement of the same channels, from the first frame of the block it renders next, crossing from the old to the new over a fade.
    /// </summary>
    /// <param name="arrangement">The arrangement of the new layout.</param>
    /// <param name="fade">The length of the crossing in frames, from one to the longest fade.</param>
    /// <param name="player">The player.</param>
    /// <returns>The number of the request, or why not; nothing changes when it is refused.</returns>
    /// <remarks>
    /// Only loudspeakers to loudspeakers of the SAME number of channels change in place. Any other change (another number of channels, or headphones to loudspeakers or the other way, and any change on headphones) is a new device: it is refused with RestartOnNewDevice, and the host stops the player and starts another, which fades in from silence, not a crossfade. Plugging headphones in is a new device. A request while another waits for the stage or while a crossing is in progress is refused with LayoutChangeUnderway. The requests are serialised by the cell's compare-and-exchange; Player.layoutChanges tells the frame at which each began.
    /// </remarks>
    let changeLayout arrangement fade player =
        match placingOf player with
        | Error fault -> Error fault
        | Ok placing ->
            let links = placing.PlacingLinks

            match placing.PlacingChannels, Layout.channelCount (Loudspeakers arrangement) with
            | ValueNone, _ -> Error RestartOnNewDevice
            | ValueSome channels, asked when channels <> asked -> Error RestartOnNewDevice
            | ValueSome _, _ when fade < 1 -> Error(LayoutChangeRefused(FadeWithoutFrames fade))
            | ValueSome _, _ when fade > SpeakerRenderer.longestFade () -> Error(LayoutChangeRefused(FadeTooLong fade))
            | ValueSome _, _ ->
                LatestValue.update links.LinkLayout (fun current ->
                    match LayoutProgress.occupied links.LinkProgress current with
                    | true -> Error LayoutChangeUnderway
                    | false ->
                        Ok
                            { RequestNumber = current.RequestNumber + 1
                              RequestArrangement = ValueSome arrangement
                              RequestFade = fade })
                |> Result.map _.RequestNumber

    /// <summary>
    /// The changes of layout the stage has dealt with, oldest first.
    /// </summary>
    /// <param name="player">The player.</param>
    /// <returns>For each the request's number and the frame at which the change began, minus one for a request the renderer refused; empty for a player that does not place.</returns>
    let layoutChanges player =
        match player.Placing with
        | Some placing -> LayoutProgress.entries placing.PlacingLinks.LinkProgress
        | None -> []
