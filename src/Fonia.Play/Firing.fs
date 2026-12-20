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
        { RingFrames = 1024
          LargestBlock = 256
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
    /// The scheduled events of one firing of a prepared sound: its start and, for a sound that holds, its release after the hold.
    /// </summary>
    /// <param name="definition">The number of the sound's definition.</param>
    /// <param name="instance">The number of the firing, from one.</param>
    /// <param name="frame">The sample it starts at.</param>
    /// <param name="rate">The rate in hertz.</param>
    /// <param name="settings">The settings.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>The scheduled events, whose sequence number is the instance's.</returns>
    let private scheduledOf definition instance frame rate settings sound =
        let start =
            { At = frame * 1L<sample>
              Sequence = instance
              Event = StartInstance(DefinitionId definition, InstanceId instance, Map.empty) }

        match Sound.length sound with
        | SoundLength.Lasts _ -> [ start ]
        | SoundLength.Holds ->
            let hold = int64 (ceil (settings.HoldSeconds / 1.0<s> * float rate))

            [ start
              { At = (frame + hold) * 1L<sample>
                Sequence = instance
                Event = ReleaseInstance(InstanceId instance) } ]

    /// <summary>
    /// Makes an output over a device already opened.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="release">What releases the device when the output is closed.</param>
    /// <param name="device">The device, of one channel.</param>
    /// <returns>The output, or why the player was not started.</returns>
    let over settings release device =
        let layout = StandardLayout.mono |> Result.defaultWith (fun fault -> failwith $"the mono layout was refused: %A{fault}")

        let playerSettings =
            { Player.settings layout settings.RingFrames settings.LargestBlock with
                Admissible = settings.Admissible }

        let start engine = Player.start playerSettings (LateStage.identity ()) engine device
        let rate = device.Granted.GrantedRate

        Engine.create rate settings.Voices settings.StealSeconds Definitions.empty
        |> Result.mapError (EngineNotMade >> OfflineFault.EngineRefused >> PlayFault.NotPrepared)
        |> Result.bind (fun engine ->
            start engine
            |> Result.mapError PlayerRefused
            |> Result.map (fun player ->
                { Player = player
                  Rate = rate
                  Settings = settings
                  Table = LatestValue.make { NextDefinition = 1L; NextInstance = 1L; Prepared = Map.empty }
                  Release = release }))

    /// <summary>
    /// Opens the device of a backend and makes an output over it.
    /// </summary>
    /// <param name="settings">The settings.</param>
    /// <param name="backend">How the device is opened.</param>
    /// <returns>The output, or why not.</returns>
    let openWith settings backend =
        match backend.Open(Request.automatic 7UL) with
        | Error fault -> Error(NoDevice fault)
        | Ok opened ->
            match over settings opened.Release opened.Playing with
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
        definitionFor sound output
        |> Result.bind (fun definition ->
            LatestValue.update output.Table (fun table -> Ok { table with NextInstance = table.NextInstance + 1L })
            |> Result.map (fun after -> after.NextInstance - 1L)
            |> Result.bind (fun instance ->
                Player.send (scheduledOf definition instance frame output.Rate output.Settings sound) output.Player
                |> Result.mapError NotDelivered))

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
