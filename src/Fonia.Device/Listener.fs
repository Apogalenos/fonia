namespace Fonia.Device

open Fonia.Place

/// <summary>
/// How the listener's trajectory is made over a session, fixed when the player starts.
/// </summary>
[<NoEquality; NoComparison>]
type ListenerPlan =
    {
        /// The clock the tracker's poses and anchors are stated on.
        PlanClock: TrackerClock
        /// How far apart two anchors must be for the map from the tracker's clock to the sample clock.
        PlanSpan: MapSpan
        /// How long after the last pose the head is assumed to go on moving.
        PlanHorizon: Horizon
        /// The frames each version of the trajectory covers from the frame the device had reached when it was made: the queue's depth and the horizon.
        PlanWindow: int64
        /// The newest pose samples and the newest anchors a version keeps; older ones are dropped.
        PlanKeep: int
        /// The newest versions the host's log keeps.
        PlanKeepVersions: int
    }

/// <summary>
/// What the host states about the listener when the player starts.
/// </summary>
[<NoEquality; NoComparison>]
type ListenerSettings =
    {
        /// The clock the tracker's poses and anchors are stated on.
        ListenerClock: TrackerClock
        /// How far apart two anchors must be for the map from the tracker's clock to the sample clock.
        ListenerSpan: MapSpan
        /// How long after the last pose the head is assumed to go on moving, in seconds, above zero and at most a quarter of a second.
        ListenerHorizonSeconds: float
        /// The pose samples the listener has at the start, at least one.
        ListenerPoses: PoseSample list
        /// The anchors at the start, at least two.
        ListenerAnchors: ClockAnchor list
        /// The newest pose samples and the newest anchors each version is made from.
        ListenerKeep: int
        /// The newest versions the log keeps.
        ListenerKeepVersions: int
        /// The callbacks the record of used versions holds before it stops and raises its flag.
        ListenerRecord: int
    }

/// <summary>
/// Why a version of the trajectory is not made.
/// </summary>
type ListenerFault =
    | PosesRefused of fault: HistoryFault
    | MapRefused of fault: ClockMapFault
    | TrajectoryRefused of fault: TrajectoryFault

/// <summary>
/// What the host sends with a pose: new pose samples and new anchors, each in order after those sent before.
/// </summary>
[<NoEquality; NoComparison>]
type PoseUpdate =
    {
        /// The pose samples, in the order they arrived.
        UpdateSamples: PoseSample list
        /// The anchors that tie the tracker's clock to the sample clock, ascending after those sent before.
        UpdateAnchors: ClockAnchor list
    }

/// <summary>
/// One version of the listener's trajectory with everything it was made from: the record by which it is rebuilt.
/// </summary>
/// <remarks>
/// The plan, the pose samples, the anchors and the first frame of the window are the arguments of Trajectory.over and ClockMap.fromAnchors and PoseHistory.create, so a version is rebuilt from these alone, with no other fact of the session, and the rebuilt trajectory has the same content. The held trajectory is the one that carries the head on after the window when the window ends in a held pose.
/// </remarks>
[<NoEquality; NoComparison>]
type TrajectoryVersion =
    {
        /// The number of the version, from zero.
        VersionNumber: int
        /// How it was made.
        VersionPlan: ListenerPlan
        /// The pose samples it was made from.
        VersionSamples: PoseSample list
        /// The anchors it was made from.
        VersionAnchors: ClockAnchor list
        /// The first frame of its window.
        VersionFirst: int64
        /// The trajectory over the window.
        VersionTrajectory: Trajectory
        /// The trajectory after the window, when the window's tail holds a pose.
        VersionHeld: Trajectory voption
    }

/// <summary>
/// The latest version and the log of the newest versions, which is what the cell holds.
/// </summary>
[<NoEquality; NoComparison>]
type Published =
    {
        /// The version the device's callbacks use.
        Latest: TrajectoryVersion
        /// The newest versions, newest first, at most as many as the plan keeps.
        Log: TrajectoryVersion list
        /// How many older versions have left the log.
        Dropped: int
    }

module Listener =

    /// <summary>
    /// The most frames the trajectory after a window covers: far more than a session lasts.
    /// </summary>
    /// <returns>The frames.</returns>
    let private afterFrames () = 1L <<< 40

    /// <summary>
    /// The newest items of a list.
    /// </summary>
    /// <param name="keep">How many to keep.</param>
    /// <param name="items">The items, oldest first.</param>
    /// <returns>The last keep items, or all of them.</returns>
    let private newest keep items =
        match List.length items - keep with
        | surplus when surplus > 0 -> List.skip surplus items
        | _ -> items

    /// <summary>
    /// Makes a version from what it is made of.
    /// </summary>
    /// <param name="number">The number of the version.</param>
    /// <param name="plan">The plan.</param>
    /// <param name="samples">The pose samples.</param>
    /// <param name="anchors">The anchors.</param>
    /// <param name="first">The first frame of the window.</param>
    /// <returns>The version, or why not.</returns>
    /// <remarks>The trajectory after the window is made only when the last piece of the window holds a pose: the head is then held there for good; a window that ends while the head still moves has none, and a frame past it is not covered.</remarks>
    let build number plan samples anchors first =
        match ClockMap.fromAnchors plan.PlanClock plan.PlanSpan anchors, PoseHistory.create plan.PlanClock samples with
        | Error fault, _ -> Error(MapRefused fault)
        | _, Error fault -> Error(PosesRefused fault)
        | Ok map, Ok history ->
            match Trajectory.over plan.PlanHorizon map history first plan.PlanWindow with
            | Error fault -> Error(TrajectoryRefused fault)
            | Ok trajectory ->
                let held =
                    match List.tryLast (Trajectory.pieces trajectory) with
                    | Some { PieceRule = HeldAfter _ } ->
                        match Trajectory.over plan.PlanHorizon map history (first + plan.PlanWindow) (afterFrames ()) with
                        | Ok after -> ValueSome after
                        | Error _ -> ValueNone
                    | _ -> ValueNone

                Ok
                    { VersionNumber = number
                      VersionPlan = plan
                      VersionSamples = samples
                      VersionAnchors = anchors
                      VersionFirst = first
                      VersionTrajectory = trajectory
                      VersionHeld = held }

    /// <summary>
    /// Makes the first published state.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <param name="samples">The first pose samples.</param>
    /// <param name="anchors">The first anchors.</param>
    /// <param name="first">The sample position of the first frame to be played.</param>
    /// <returns>Version zero, alone in the log, or why not.</returns>
    let start plan samples anchors first =
        build 0 plan samples anchors first |> Result.map (fun version -> { Latest = version; Log = [ version ]; Dropped = 0 })

    /// <summary>
    /// The state after an update: a new version made from the latest one's samples and anchors with the update's added, for a window that begins where the device has played to.
    /// </summary>
    /// <param name="update">What the host sent.</param>
    /// <param name="played">The sample position of the next frame to be played.</param>
    /// <param name="published">The state before.</param>
    /// <returns>The state after, or why not.</returns>
    /// <remarks>Pure: it is run again from a newer state when another writer got in first. It allocates what the lists, the history and the trajectory take, on the host's thread; how that weighs on the collector was not measured.</remarks>
    let advance update played published =
        let latest = published.Latest
        let plan = latest.VersionPlan
        let samples = newest plan.PlanKeep (latest.VersionSamples @ update.UpdateSamples)
        let anchors = newest plan.PlanKeep (latest.VersionAnchors @ update.UpdateAnchors)

        build (latest.VersionNumber + 1) plan samples anchors played
        |> Result.map (fun version ->
            let log = version :: published.Log

            { Latest = version
              Log = List.truncate plan.PlanKeepVersions log
              Dropped = published.Dropped + max 0 (List.length log - plan.PlanKeepVersions) })

    /// <summary>
    /// Rebuilds a version from its record alone.
    /// </summary>
    /// <param name="version">The version as recorded.</param>
    /// <returns>A version made again from the plan, the samples, the anchors and the first frame it holds, or why not.</returns>
    let rebuild version =
        build version.VersionNumber version.VersionPlan version.VersionSamples version.VersionAnchors version.VersionFirst

    /// <summary>
    /// The trajectory that serves a run of frames, and how many of the frames it serves.
    /// </summary>
    /// <param name="version">The version the callback uses.</param>
    /// <param name="sample">The sample position of the first frame of the run.</param>
    /// <param name="wanted">The frames of the run, at least one.</param>
    /// <returns>The window's trajectory and the frames of the run it serves (all of them, or those up to the window's end), the held trajectory and all the frames for a run after the window, or no trajectory when the window holds no pose after its end.</returns>
    /// <remarks>Nothing is allocated. A run that begins before the window is served by the window's trajectory too, which refuses it: the renderer says it is not covered.</remarks>
    let choose version sample wanted =
        let windowEnd = version.VersionFirst + version.VersionPlan.PlanWindow

        match sample < windowEnd with
        | true -> struct (ValueSome version.VersionTrajectory, int (min (int64 wanted) (windowEnd - sample)))
        | false -> struct (version.VersionHeld, wanted)
