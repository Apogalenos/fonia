namespace Fonia

open System
open System.Diagnostics
open System.Threading
open Fonia.Output
open Fonia.Device
open Fonia.Music
open Fonia.Place
open Fonia.Primitives

/// <summary>
/// Why something was not played; each case carries the fault underneath.
/// </summary>
type PlayFault =
    | NoDevice of fault: BackendFault
    | SongRefused of faults: PhraseFault list
    | SoundRefused of faults: SoundFault list
    | NotPrepared of fault: OfflineFault
    | PlayerRefused of fault: PlayerFault
    | PlaybackStalled of played: int64 * wanted: int
    | DeviceEndedPlaying of state: DeviceState * played: int64
    | PlayerNotStopped of fault: PlayerFault
    | RecordingRefused of fault: ReplayFault
    | DeviceRefused of fault: DeviceFault
    | NoStandardLayout of channels: int

/// <summary>
/// What playing is done with: the ring, the largest block, the seconds a sound is held, and the patience.
/// </summary>
type PlaySettings =
    {
        /// The frames of the ring between the render thread and the device.
        RingFrames: int
        /// The largest block the render thread makes.
        LargestBlock: int
        /// The seconds of sound handed to the system ahead of time, which it plays on while the program is held up; on a system that takes none ahead, the ring is longer by as much.
        AheadSeconds: float
        /// The seconds a sound with no length is held before it is released: a default chosen for Audio.play, the surface not saying (ADR-0019 rule 11).
        HoldSeconds: float<s>
        /// The seconds played after the last sound of a phrase has ended, and after a sound that holds is released, for an echo or a hall; a sound that ends by itself carries its own tail.
        TailSeconds: float<s>
        /// The seconds waited for the device beyond the length of the sound before playing is given up as stalled.
        PatienceSeconds: float
        /// The milliseconds between the host's calls of the device's poll while it waits.
        PollMilliseconds: int
    }

module PlaySettings =

    let standard =
        { RingFrames = 4096
          LargestBlock = 1024
          AheadSeconds = 0.2
          HoldSeconds = 2.0<s>
          TailSeconds = 0.25<s>
          PatienceSeconds = 5.0
          PollMilliseconds = 1000 }

module Playing =

    /// <summary>
    /// Whether the device has ended for good while it was asked to play.
    /// </summary>
    /// <param name="state">The device's state.</param>
    /// <returns>True when the device is gone or faulted, which no waiting will mend; false for a device that is stopped, started, waiting for a gesture or interrupted, which may yet go on.</returns>
    let private ended state =
        match state with
        | Gone
        | Faulted _ -> true
        | Stopped
        | Started
        | WaitingForGesture
        | Interrupted -> false

    /// <summary>
    /// The frames of sound that have been heard, on a device that says so, and otherwise those the device has taken.
    /// </summary>
    /// <param name="opened">The device.</param>
    /// <returns>The frames.</returns>
    let private heard opened =
        match opened.Playing.Ahead() with
        | PlaysAhead(frames, _, _, _) -> frames
        | PlaysAsAsked -> opened.FramesPlayed()

    /// <summary>
    /// Waits until a number of frames has been heard, or the time is up, or the device has ended.
    /// </summary>
    /// <param name="started">The timestamp taken when the wait began.</param>
    /// <param name="limit">The milliseconds to wait at most.</param>
    /// <param name="every">The milliseconds between two calls of the device's poll.</param>
    /// <param name="polled">The timestamp taken when the device was last polled, or when the wait began.</param>
    /// <param name="wanted">The frames to wait for.</param>
    /// <param name="opened">The device.</param>
    /// <returns>The frames played when the wait ended.</returns>
    /// <remarks>
    /// The wait is the host's own thread, so the host's check for a change the system does not tell is made here: the device's poll is called when the milliseconds given have passed since the last, and a device that the poll finds changed is then seen gone by the state read that follows.
    /// </remarks>
    [<TailCall>]
    let rec private waitFor started limit every polled wanted opened =
        let played = heard opened

        match played >= int64 wanted || Stopwatch.GetElapsedTime(started).TotalMilliseconds > limit || ended (opened.Playing.State()) with
        | true -> played
        | false ->
            Thread.Sleep 5

            match Stopwatch.GetElapsedTime(polled).TotalMilliseconds >= float every with
            | true ->
                opened.Poll()
                waitFor started limit every (Stopwatch.GetTimestamp()) wanted opened
            | false -> waitFor started limit every polled wanted opened

    /// <summary>
    /// Opens the device, prepares what is to be played at the device's own rate, plays it to its end and closes the device.
    /// </summary>
    /// <param name="backend">How the device is opened.</param>
    /// <param name="settings">What playing is done with.</param>
    /// <param name="prepare">Makes, for the rate granted, the engine with its events entered and the samples to play.</param>
    /// <returns>Unit when the sound was played and the device closed, or the first fault.</returns>
    /// <remarks>
    /// It blocks. The engine is made for the rate the device granted, so nothing is resampled. The device is closed on every path.
    /// </remarks>
    let run backend settings prepare =
        match backend.Open(Depth.request settings.AheadSeconds) with
        | Error fault -> Error(NoDevice fault)
        | Ok opened ->
            let granted = opened.Playing.Granted

            match prepare granted.GrantedRate with
            | Error fault ->
                opened.Release()
                Error fault
            | Ok(engine, length) ->
                let layout = StandardLayout.mono |> Result.defaultWith (fun _ -> failwith "the mono layout was refused")

                match Player.start (Player.settings layout (Depth.ring settings.AheadSeconds settings.RingFrames granted.GrantedRate (opened.Playing.Ahead())) settings.LargestBlock) (LateStage.identity ()) engine opened.Playing with
                | Error fault ->
                    opened.Release()
                    Error(PlayerRefused fault)
                | Ok player ->
                    let limit = ((float length / float granted.GrantedRate + settings.PatienceSeconds) * 1000.0)
                    let began = Stopwatch.GetTimestamp()
                    let played = waitFor began limit settings.PollMilliseconds began length opened
                    let state = opened.Playing.State()
                    let stopped = Player.stop player
                    opened.Release()

                    match played >= int64 length, stopped with
                    | true, Ok _ -> Ok()
                    | false, _ ->
                        match state with
                        | Gone
                        | Faulted _ as state -> Error(DeviceEndedPlaying(state, played))
                        | Stopped
                        | Started
                        | WaitingForGesture
                        | Interrupted -> Error(PlaybackStalled(played, length))
                    | true, Error fault -> Error(PlayerNotStopped fault)

    /// <summary>
    /// The engine and the samples of a phrase at a rate.
    /// </summary>
    /// <param name="settings">What playing is done with.</param>
    /// <param name="song">The phrase.</param>
    /// <param name="rate">The rate in hertz.</param>
    /// <returns>The engine with its events entered and the samples to play, or why not.</returns>
    let preparedSong settings song rate =
        Score.compile (rate * 1<Hz>) song
        |> Result.mapError SongRefused
        |> Result.bind (fun compiled ->
            Score.prepare settings.TailSeconds compiled
            |> Result.mapError NotPrepared
            |> Result.map (fun (engine, length, _) -> engine, length))

    /// <summary>
    /// The engine and the samples of a sound at a rate: a sound that ends by itself is played to its end, and one that holds is held for the seconds the settings state, then released.
    /// </summary>
    /// <param name="settings">What playing is done with.</param>
    /// <param name="sound">The sound.</param>
    /// <param name="rate">The rate in hertz.</param>
    /// <returns>The engine with its events entered and the samples to play, or why not.</returns>
    /// <remarks>
    /// Whether a sound ends by itself is read from the sound (`Sound.length`), never heard. A sound that ends is started and never released, and plays the frames of its length, which hold its echo and hall; a sound that holds is played as it always was: held, released, and followed by the tail of the settings.
    /// </remarks>
    let preparedSound settings sound rate =
        let release =
            match Sound.release sound with
            | Some seconds -> seconds / 1.0<s>
            | None -> Score.defaultRelease / 1.0<s>

        Sound.toPatch sound
        |> Result.mapError SoundRefused
        |> Result.bind (fun patch ->
            let written = [ Fonia.Engine.Score.definition 1 1 release patch ]

            let events, length =
                match Sound.length sound with
                | SoundLength.Lasts seconds ->
                    [ Fonia.Engine.Score.atSecond 0.0 (Fonia.Engine.Score.start 1 1 []) ], int (ceil (seconds / 1.0<s> * float rate))
                | SoundLength.Holds ->
                    [ Fonia.Engine.Score.atSecond 0.0 (Fonia.Engine.Score.start 1 1 [])
                      Fonia.Engine.Score.atSecond (settings.HoldSeconds / 1.0<s>) (Fonia.Engine.Score.release 1) ],
                    int (ceil ((settings.HoldSeconds / 1.0<s> + release + settings.TailSeconds / 1.0<s>) * float rate))

            Fonia.Engine.Score.definitions rate written
            |> Result.mapError (Fonia.Engine.DefinitionsNotMade >> OfflineFault.EngineRefused >> NotPrepared)
            |> Result.bind (fun made ->
                Fonia.Engine.Engine.create rate 1 release made
                |> Result.mapError (Fonia.Engine.EngineNotMade >> OfflineFault.EngineRefused >> NotPrepared))
            |> Result.bind (fun engine ->
                Fonia.Engine.Score.scheduleChecked engine events
                |> Result.mapError (Fonia.Engine.EventsRefused >> OfflineFault.EngineRefused >> NotPrepared)
                |> Result.map (fun scheduled -> Fonia.Engine.Engine.enter scheduled engine, length)))

    /// <summary>
    /// Plays a phrase through a backend.
    /// </summary>
    /// <param name="backend">How the device is opened.</param>
    /// <param name="settings">What playing is done with.</param>
    /// <param name="song">The phrase.</param>
    /// <returns>Unit when it was played, or why not.</returns>
    let score backend settings song = run backend settings (preparedSong settings song)

    /// <summary>
    /// Plays a sound through a backend, held for the seconds the settings state.
    /// </summary>
    /// <param name="backend">How the device is opened.</param>
    /// <param name="settings">What playing is done with.</param>
    /// <param name="sound">The sound.</param>
    /// <returns>Unit when it was played, or why not.</returns>
    let sound backend settings sound = run backend settings (preparedSound settings sound)

    /// <summary>
    /// Plays a recording through a backend: opens the device, converts the recording to the device's rate and places its channels on the device's, plays it to its end and closes the device.
    /// </summary>
    /// <param name="backend">How the device is opened.</param>
    /// <param name="settings">What playing is done with.</param>
    /// <param name="recording">The recording, at any rate.</param>
    /// <returns>Unit when it was played and the device closed, or the first fault.</returns>
    /// <remarks>
    /// It blocks. The conversion is made after the device is opened, because the rate is the device's grant, and before it starts, so the device's thread only copies (`Replay`). The port a backend gives plays one channel, spread to the device's by the backend, so a recording of several channels is averaged to it today. The device is closed on every path.
    /// </remarks>
    let recording backend settings recording =
        match backend.Open(Depth.request settings.AheadSeconds) with
        | Error fault -> Error(NoDevice fault)
        | Ok opened ->
            let granted = opened.Playing.Granted

            match Replay.make granted.GrantedRate granted.GrantedChannels recording with
            | Error fault ->
                opened.Release()
                Error(RecordingRefused fault)
            | Ok replay ->
                let source, _ = ReplaySource.over replay
                let length = Replay.frames replay

                match opened.Playing.Start source with
                | Error fault ->
                    opened.Release()
                    Error(DeviceRefused fault)
                | Ok() ->
                    let limit = ((float length / float granted.GrantedRate + settings.PatienceSeconds) * 1000.0)
                    let began = Stopwatch.GetTimestamp()
                    let played = waitFor began limit settings.PollMilliseconds began length opened
                    let state = opened.Playing.State()
                    let stopped = opened.Playing.Stop()
                    opened.Release()

                    match played >= int64 length, stopped with
                    | true, Ok _ -> Ok()
                    | false, _ ->
                        match state with
                        | Gone
                        | Faulted _ as state -> Error(DeviceEndedPlaying(state, played))
                        | Stopped
                        | Started
                        | WaitingForGesture
                        | Interrupted -> Error(PlaybackStalled(played, length))
                    | true, Error fault -> Error(DeviceRefused fault)
