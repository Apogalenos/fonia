namespace Fonia

open Fonia.Engine
open Fonia.Music
open Fonia.Device
open Fonia.Output
open Fonia.Place
open Fonia.Primitives

/// <summary>
/// Why a sound was not fired onto an output.
/// </summary>
type FireFault =
    | SoundNotCompiled of faults: SoundFault list
    | DefinitionNotMade of fault: OfflineFault
    | NotAdmitted of fault: PlayerFault
    | NotDelivered of fault: PlayerFault

/// <summary>
/// What an application output is made with.
/// </summary>
type OutputSettings =
    {
        /// The frames of the ring between the render thread and the device.
        RingFrames: int
        /// The largest block the render thread makes.
        LargestBlock: int
        /// The seconds of sound handed to the system ahead of time, which it plays on while the program is held up; a new sound is heard later by as much. On a system that takes none ahead, the ring is longer by as much.
        AheadSeconds: float
        /// How many instances may sound at once; beyond it the engine steals the oldest.
        Voices: int
        /// The seconds a stolen instance fades over.
        StealSeconds: float
        /// The seconds a sound that holds is held before it is released.
        HoldSeconds: float<s>
        /// How many different sounds may be prepared over the life of the output.
        Admissible: int
    }

module OutputSettings =

    let standard =
        { RingFrames = 512
          LargestBlock = 256
          AheadSeconds = 0.05
          Voices = 32
          StealSeconds = 0.005
          HoldSeconds = 2.0<s>
          Admissible = 1024 }

/// <summary>
/// The definitions an output holds and the numbers it gives to what comes next.
/// </summary>
[<NoEquality; NoComparison>]
type private Table =
    {
        /// <summary>The number the next definition is given, from one.</summary>
        NextDefinition: int64
        /// <summary>The number the next instance is given, from one.</summary>
        NextInstance: int64
        /// <summary>The prepared sounds, by the hash of each sound, with the definition number each was given.</summary>
        Prepared: Map<int, (Sound * int64) list>
    }

/// <summary>
/// Whether an output places a sound: the mix alone, across only, or across and up.
/// </summary>
type private Placing =
    | Unplaced
    | AcrossOnly
    | AcrossAndUp

/// <summary>
/// An output kept open: one player on one device, onto which sounds are fired from any thread.
/// </summary>
[<NoEquality; NoComparison>]
type AudioOutput =
    private
        {
            /// <summary>The player rendering the output.</summary>
            Player: Player
            /// <summary>The rate in hertz the device granted.</summary>
            Rate: int
            /// <summary>The settings the output was made with.</summary>
            Settings: OutputSettings
            /// <summary>The definitions admitted and the numbers of what comes next.</summary>
            Table: LatestValue<Table>
            /// <summary>What releases the device when the output is closed.</summary>
            Release: unit -> unit
            /// <summary>Whether the output places a sound, and how.</summary>
            Placing: Placing
            /// <summary>Reads the level of every channel of the device.</summary>
            Levels: unit -> OutputLevels
        }

module Firing =
    /// <summary>
    /// The number of the definition of a sound, preparing and admitting it when the output does not hold it yet.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="output">The output.</param>
    /// <returns>The definition number, or why it was not prepared.</returns>
    /// <remarks>
    /// The fast path takes no lock. A sound the table does not hold is prepared under a lock on the table's cell, so that two threads preparing the same sound do not both admit it; the table is read again inside the lock.
    /// </remarks>
    let private definitionFor sound output =
        let player = output.Player
        let rate = output.Rate
        let cell = output.Table

        /// <summary>
        /// The number of the definition of the sound in a table, when the table holds it.
        /// </summary>
        /// <param name="table">The table.</param>
        /// <returns>The number, or nothing.</returns>
        let numberIn table =
            table.Prepared
            |> Map.tryFind (hash sound)
            |> Option.bind (List.tryFind (fun (prepared, _) -> prepared = sound))
            |> Option.map snd

        /// <summary>
        /// Prepares and admits the sound under the lock on the table's cell.
        /// </summary>
        /// <returns>The number of its definition, or why not.</returns>
        let admitted () =
            lock cell (fun () ->
                let table = LatestValue.read cell

                match numberIn table with
                | Some number -> Ok number
                | None ->
                    let number = table.NextDefinition

                    Sound.toPatch sound
                    |> Result.mapError SoundNotCompiled
                    |> Result.bind (fun patch ->
                        let release =
                            match Sound.release sound with
                            | Some seconds -> seconds / 1.0<s>
                            | None -> Score.defaultRelease / 1.0<s>

                        Score.definitions rate [ Score.definition (int number) 1 release patch ]
                        |> Result.mapError (DefinitionsNotMade >> OfflineFault.EngineRefused >> DefinitionNotMade)
                        |> Result.bind (fun made ->
                            Player.admit (Definitions.toList made) player
                            |> Result.mapError NotAdmitted
                            |> Result.bind (fun () ->
                                /// <summary>
                                /// The table with the sound recorded at its definition number and the next definition number raised.
                                /// </summary>
                                /// <param name="current">The table read before the change.</param>
                                /// <returns>The next table.</returns>
                                let changed current =
                                    Ok
                                        { current with
                                            NextDefinition = current.NextDefinition + 1L
                                            Prepared =
                                                current.Prepared
                                                |> Map.change (hash sound) (function
                                                    | Some entries -> Some((sound, number) :: entries)
                                                    | None -> Some [ sound, number ]) }

                                LatestValue.update cell changed
                                |> Result.map (fun _ -> number)))))

        match LatestValue.read cell |> numberIn with
        | Some number -> Ok number
        | None -> admitted ()

    /// <summary>
    /// The scheduled events of one start: its start event and its release, at the end of a sound that ends by itself and after the hold of one that does not.
    /// </summary>
    /// <param name="frame">The sample it starts at.</param>
    /// <param name="rate">The rate in hertz.</param>
    /// <param name="settings">The settings.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="instance">The number of the firing, from one.</param>
    /// <param name="start">The start event.</param>
    /// <returns>The scheduled events, whose sequence number is the instance's.</returns>
    /// <remarks>The engine keeps a voice until it is released, also one that has fallen silent: without a release every sound fired would go on being rendered, up to the output's voices.</remarks>
    let private startAndRelease frame rate settings sound instance start =
        let scheduled =
            { At = frame * 1L<sample>
              Sequence = instance
              Event = start }

        let seconds =
            match Sound.length sound with
            | SoundLength.Lasts lasting -> lasting
            | SoundLength.Holds -> settings.HoldSeconds

        [ scheduled
          { At = (frame + int64 (ceil (seconds / 1.0<s> * float rate))) * 1L<sample>
            Sequence = instance
            Event = ReleaseInstance(InstanceId instance) } ]

    /// <summary>
    /// The scheduled events of one firing of a prepared sound: its start and its release.
    /// </summary>
    /// <param name="definition">The number of the sound's definition.</param>
    /// <param name="instance">The number of the firing, from one.</param>
    /// <param name="frame">The sample it starts at.</param>
    /// <param name="rate">The rate in hertz.</param>
    /// <param name="settings">The settings.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The scheduled events, whose sequence number is the instance's.</returns>
    let private scheduledOf definition instance frame rate settings sound =
        startAndRelease frame rate settings sound instance (StartInstance(DefinitionId definition, InstanceId instance, Map.empty))

    /// <summary>
    /// Fires a sound whose start events are a function of its definition and instance numbers, numbering the instance once.
    /// </summary>
    /// <param name="eventsOf">The start events of a firing, for its definition and instance numbers.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="output">The output.</param>
    /// <returns>Unit when the events were left for the render thread, or why not.</returns>
    let private fireEvents eventsOf sound output =
        definitionFor sound output
        |> Result.bind (fun definition ->
            LatestValue.update output.Table (fun table -> Ok { table with NextInstance = table.NextInstance + 1L })
            |> Result.map (fun after -> after.NextInstance - 1L)
            |> Result.bind (fun instance ->
                Player.send (eventsOf definition instance) output.Player
                |> Result.mapError NotDelivered))

    /// <summary>
    /// Where the sound of a control is on an output.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <param name="control">The control in its window.</param>
    /// <returns>The point, or the origin on an output that does not place.</returns>
    let private placeOf output control =
        match output.Placing with
        | Unplaced -> Point.saturated 0.0 0.0 0.0
        | AcrossOnly -> Position.across control
        | AcrossAndUp -> Position.acrossAndUp control

    /// <summary>
    /// Fires a sound at a sample, started with arguments and placed as the output's channels decide.
    /// </summary>
    /// <param name="frame">The sample.</param>
    /// <param name="place">The point, used on an output with more than one channel.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="arguments">The arguments the instance starts with.</param>
    /// <param name="output">The output.</param>
    /// <returns>Unit when the events were left for the render thread, or why not.</returns>
    let private firePlacedEvents frame place sound arguments output =
        fireEvents
            (fun definition instance ->
                let start =
                    match output.Placing with
                    | Unplaced -> StartInstance(DefinitionId definition, InstanceId instance, arguments)
                    | AcrossOnly
                    | AcrossAndUp -> StartPlaced(DefinitionId definition, InstanceId instance, arguments, place)

                startAndRelease frame output.Rate output.Settings sound instance start)
            sound
            output

    /// <summary>
    /// Whether an output of a layout places a sound across only, or across and up.
    /// </summary>
    /// <param name="layout">The layout.</param>
    /// <returns>The placing: headphones and loudspeakers with height place across and up, other loudspeakers across only.</returns>
    let private placingOf layout =
        match layout with
        | Headphones -> AcrossAndUp
        | Loudspeakers arrangement ->
            match Arrangement.faces arrangement with
            | [] -> AcrossOnly
            | _ -> AcrossAndUp

    /// <summary>
    /// The typed fault of a placed output whose late stage was refused.
    /// </summary>
    /// <param name="fault">Why the late stage was not made.</param>
    /// <returns>The fault, as the output's.</returns>
    let private refusedPlaced fault =
        OfflineFault.EngineRefused (RenderFault.LateStageFailed fault)
        |> PlayFault.NotPrepared

    /// <summary>
    /// Makes an output over a device of one channel whose levels are read elsewhere.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="release">What releases the device when the output is closed.</param>
    /// <param name="levels">What reads the level of every channel of the device behind.</param>
    /// <param name="device">The device, of one channel.</param>
    /// <returns>The output, or why the player was not started.</returns>
    let private overMeasured settings release levels device =
        let layout = StandardLayout.mono |> Result.defaultWith (fun _ -> failwith "the mono layout was refused")

        let start playerSettings engine = Player.start playerSettings (LateStage.identity ()) engine device
        let rate = device.Granted.GrantedRate

        let playerSettings =
            { Player.settings layout (Depth.ring settings.AheadSeconds settings.RingFrames rate (device.Ahead())) settings.LargestBlock with
                Admissible = settings.Admissible }

        Engine.create rate settings.Voices settings.StealSeconds Definitions.empty
        |> Result.mapError (EngineNotMade >> OfflineFault.EngineRefused >> PlayFault.NotPrepared)
        |> Result.bind (fun engine ->
            start playerSettings engine
            |> Result.mapError PlayerRefused
            |> Result.map (fun player ->
                { Player = player
                  Rate = rate
                  Settings = settings
                  Table = LatestValue.make { NextDefinition = 1L; NextInstance = 1L; Prepared = Map.empty }
                  Placing = Unplaced
                  Levels = levels
                  Release = release }))

    /// <summary>
    /// Makes an output over a device already opened.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="release">What releases the device when the output is closed.</param>
    /// <param name="device">The device, of one channel.</param>
    /// <returns>The output, or why the player was not started.</returns>
    /// <remarks>The levels of the output are those of the frames this device is handed.</remarks>
    let over settings release device =
        let observed, levels = Metering.observed device
        overMeasured settings release levels observed

    /// <summary>
    /// Opens the device of a backend and makes an output over it.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="backend">How the device is opened.</param>
    /// <returns>The output, or why not.</returns>
    let openWith settings backend =
        match backend.Open(Depth.request settings.AheadSeconds) with
        | Error fault -> Error(NoDevice fault)
        | Ok opened ->
            match overMeasured settings opened.Release opened.Levels opened.Playing with
            | Error fault ->
                opened.Release()
                Error fault
            | Ok output -> Ok output

    /// <summary>
    /// Makes the definition of a sound and admits it to the output, once.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="output">The output.</param>
    /// <returns>Unit, also when the sound was held already, or why not.</returns>
    let prepare sound output = definitionFor sound output |> Result.map ignore

    /// <summary>
    /// Fires a sound so that it starts at a stated sample of the output's clock.
    /// </summary>
    /// <param name="frame">The sample, of the player's clock.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="output">The output.</param>
    /// <returns>Unit when the events were left for the render thread, or why not.</returns>
    let fireAtFrame frame sound output =
        fireEvents (fun definition instance -> scheduledOf definition instance frame output.Rate output.Settings sound) sound output

    /// <summary>
    /// Fires a sound now.
    /// </summary>
    /// <param name="sound">The sound.</param>
    /// <param name="output">The output.</param>
    /// <returns>Unit when the events were left for the render thread, or why not.</returns>
    let fire sound output =
        let clock = Player.clock output.Player
        fireAtFrame (int64 clock.ClockRendered) sound output

    /// <summary>
    /// The level of every channel of the output's device over the last fifty milliseconds.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <returns>The levels; the floor on every channel once the output is closed.</returns>
    let levels output = output.Levels()

    /// <summary>
    /// Closes an output: stops the player and releases the device.
    /// </summary>
    /// <param name="output">The output.</param>
    /// <returns>The journal of what the render thread did, or why the player did not stop.</returns>
    let close output =
        let stopped = Player.stop output.Player
        output.Release ()

        match stopped with
        | Ok(_, journal) -> Ok journal
        | Error fault -> Error(PlayerNotStopped fault)

    /// <summary>
    /// The layout a device of some channels is assumed to have.
    /// </summary>
    /// <param name="channels">The channels the device was granted.</param>
    /// <returns>The standard layout of that count: one, two, four, six or eight channels; nothing for another count.</returns>
    let standardLayoutOf channels =
        match channels with
        | 1 -> StandardLayout.mono |> Result.toOption
        | 2 -> StandardLayout.stereo |> Result.toOption
        | 4 -> StandardLayout.quadraphonic |> Result.toOption
        | 6 -> StandardLayout.fivePointOne |> Result.toOption
        | 8 -> StandardLayout.sevenPointOneCoreAudio |> Result.toOption
        | _ -> None

    /// <summary>
    /// Makes an output that places sound over a device of its own channels, laid out as stated.
    /// </summary>
    /// <param name="by">Who renders.</param>
    /// <param name="blocks">The blocks of the queue between the engine and the device.</param>
    /// <param name="settings">The settings.</param>
    /// <param name="layout">The layout of the device's channels, whose count is the device's.</param>
    /// <param name="release">What releases the device when the output is closed.</param>
    /// <param name="device">The device.</param>
    /// <returns>The output, or why not.</returns>
    let private overPlacedBy by blocks settings layout release device =
        let observed, levels = Metering.observed device
        let rate = observed.Granted.GrantedRate

        let model =
            InverseAttenuation.create 1.0f<metre> 1.0f
            |> Result.map InverseModel
            |> Result.mapError (LateStageFault.DistanceRefused >> refusedPlaced)

        let head model =
            Player.standardHead (float rate) model
            |> Result.mapError (function
                | StandardHeadFault.HeadOutsideRange fault -> LateStageFault.HeadModelRefused fault
                | StandardHeadFault.EarsOutsideRange fault -> LateStageFault.EarFilterRefused fault)
            |> Result.mapError refusedPlaced

        let listener =
            TrackerClock.create "fonia-samples" (int64 rate)
            |> Result.mapError (LateStageFault.ListenerClockRefused >> refusedPlaced)
            |> Result.bind (fun clock ->
                ClockAnchor.create 0L 0L
                |> Result.mapError (LateStageFault.ListenerAnchorRefused >> refusedPlaced)
                |> Result.bind (fun first ->
                    ClockAnchor.create (int64 rate) (int64 rate)
                    |> Result.mapError (LateStageFault.ListenerAnchorRefused >> refusedPlaced)
                    |> Result.map (fun second ->
                        { ListenerClock = clock
                          ListenerSpan = MapSpan.standard
                          ListenerHorizonSeconds = 0.05
                          ListenerPoses =
                            [ { SamplePose = Pose.upright (Point.saturated 0.0 0.0 0.0)
                                SampleClock = clock
                                SampleTicks = 0L
                                SampleKind = Measured
                                SampleLinear = None
                                SampleAngular = None } ]
                          ListenerAnchors = [ first; second ]
                          ListenerKeep = 64
                          ListenerKeepVersions = 1024
                          ListenerRecord = 1024 })))

        Engine.createDelivering WithVoices rate settings.Voices settings.StealSeconds Definitions.empty
        |> Result.mapError (EngineNotMade >> OfflineFault.EngineRefused >> PlayFault.NotPrepared)
        |> Result.bind (fun engine ->
            model
            |> Result.bind (fun madeModel ->
                head madeModel
                |> Result.bind (fun madeHead ->
                    listener
                    |> Result.bind (fun madeListener ->
                        Player.startPlacedBy
                            by
                            { PlacedLayout = layout
                              QueueBlocks = blocks
                              PlacedLargest = settings.LargestBlock
                              TurnBlocks = 8
                              PlacedModel = madeModel
                              PlacedHead = madeHead
                              PlacedListener = madeListener
                              PlacedAdmissible = settings.Admissible }
                            engine
                            observed
                        |> Result.mapError PlayerRefused
                        |> Result.map (fun player ->
                            { Player = player
                              Rate = rate
                              Settings = settings
                              Table = LatestValue.make { NextDefinition = 1L; NextInstance = 1L; Prepared = Map.empty }
                              Placing = placingOf layout
                              Levels = levels
                              Release = release })))))

    /// <summary>
    /// Makes an output over a device of its own channels, laid out as stated.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="layout">The layout of the device's channels, whose count is the device's.</param>
    /// <param name="release">What releases the device when the output is closed.</param>
    /// <param name="device">The device.</param>
    /// <returns>The output, or why not.</returns>
    let overPlaced settings layout release device =
        match Layout.channelCount layout with
        | 1 -> over settings release device
        | _ ->
            let ring = Depth.ring settings.AheadSeconds settings.RingFrames device.Granted.GrantedRate (device.Ahead())
            overPlacedBy OwnThread (max 2 (ring / settings.LargestBlock)) settings layout release device

    /// <summary>
    /// Makes an output that renders when its device asks for sound and starts no thread, for a program that has one thread only, such as a page of a browser.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="opened">The device opened, with its layout where the system tells it, and what releases it when the output is closed.</param>
    /// <returns>The output, or why not; a refusal releases nothing.</returns>
    /// <remarks>The samples are those of an output with a thread. What is held ready is the device's own buffer: the queue holds two blocks, so that a sound fired is not kept waiting behind sound made too early.</remarks>
    let overPulled settings opened =
        let channels = opened.Channels.Granted.GrantedChannels

        match opened.Stated |> Option.orElse (standardLayoutOf channels) with
        | None -> Error(NoStandardLayout channels)
        | Some layout -> overPlacedBy DevicePull 2 settings layout opened.Free opened.Channels

    /// <summary>
    /// Opens the device of a placed backend and makes an output over its own channels.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="layout">The layout the program states, or nothing for the standard layout of the device's channel count.</param>
    /// <param name="backend">How the device is opened.</param>
    /// <returns>The output, or why not.</returns>
    let openPlacedWith settings layout backend =
        match backend.OpenPlaced (Depth.request settings.AheadSeconds) with
        | Error fault -> Error(NoDevice fault)
        | Ok opened ->
            let channels = opened.Channels.Granted.GrantedChannels

            let chosen =
                match layout with
                | Some stated -> Ok stated
                | None ->
                    match opened.Stated with
                    | Some stated -> Ok stated
                    | None ->
                        match standardLayoutOf channels with
                        | Some standard -> Ok standard
                        | None -> Error(NoStandardLayout channels)

            match chosen with
            | Error fault ->
                opened.Free()
                Error fault
            | Ok resolved ->
                match overPlaced settings resolved opened.Free opened.Channels with
                | Error fault ->
                    opened.Free()
                    Error fault
                | Ok output -> Ok output

    /// <summary>
    /// Fires a sound at a stated sample and at a stated point.
    /// </summary>
    /// <param name="frame">The sample.</param>
    /// <param name="place">The point.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="output">The output.</param>
    /// <returns>Unit when the events were left for the render thread, or why not.</returns>
    let firePlacedAtFrame frame place sound output =
        firePlacedEvents frame place sound Map.empty output

    /// <summary>
    /// Fires a sound now at a stated point.
    /// </summary>
    /// <param name="place">The point.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="output">The output.</param>
    /// <returns>Unit when the events were left for the render thread, or why not.</returns>
    let firePlaced place sound output =
        let clock = Player.clock output.Player
        firePlacedAtFrame (int64 clock.ClockRendered) place sound output

    /// <summary>
    /// Fires a sound at a stated sample, placed where a control is and pitched by its size.
    /// </summary>
    /// <param name="frame">The sample.</param>
    /// <param name="control">The control in its window.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="output">The output.</param>
    /// <returns>Unit when the events were left for the render thread, or why not.</returns>
    /// <remarks>A sound with no oscillator to pitch keeps its own pitch and is placed all the same.</remarks>
    let fireFromAtFrame frame control sound output =
        let cents = Sizing.cents control.Bounds

        match cents = 0.0<cent>, Pitching.steerable sound with
        | true, _
        | false, Error NotPitchable -> firePlacedEvents frame (placeOf output control) sound Map.empty output
        | false, Ok steerable ->
            let name, value = Pitching.argument cents steerable
            firePlacedEvents frame (placeOf output control) steerable.SteeredSound (Map [ ParameterName name, float32 value ]) output

    /// <summary>
    /// Fires a sound now, placed where a control is and pitched by its size.
    /// </summary>
    /// <param name="control">The control in its window.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="output">The output.</param>
    /// <returns>Unit when the events were left for the render thread, or why not.</returns>
    /// <remarks>A sound with no oscillator to pitch keeps its own pitch and is placed all the same.</remarks>
    let fireFrom control sound output =
        let clock = Player.clock output.Player
        fireFromAtFrame (int64 clock.ClockRendered) control sound output
