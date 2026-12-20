namespace Fonia.Place

/// <summary>
/// How long after the last pose a head is still assumed to go on moving, in seconds.
/// </summary>
type Horizon = private Horizon of seconds: float

/// <summary>
/// Why a number of seconds is not a horizon.
/// </summary>
type HorizonFault = HorizonOutsideRange of seconds: float

/// <summary>
/// The poses a host has given, of one clock, in the order of the tracker's time.
/// </summary>
type PoseHistory =
    private
        {
            /// The clock of every sample.
            HistoryClock: TrackerClock
            /// The samples, by strictly ascending ticks.
            HistorySamples: PoseSample list
        }

/// <summary>
/// Why recorded poses are not a history.
/// </summary>
type HistoryFault =
    | SampleOnOtherClock of ticks: int64
    | SampleBeforeZero of ticks: int64

/// <summary>
/// Two poses and the stretch of the sample clock between them.
/// </summary>
type Leg =
    {
        /// The tracker's ticks of the earlier sample.
        EarlierTicks: int64
        /// The tracker's ticks of the later sample.
        LaterTicks: int64
        /// The earlier pose.
        EarlierPose: Pose
        /// The later pose.
        LaterPose: Pose
        /// The position of the earlier sample on the sample clock.
        EarlierAt: float
        /// The position of the later sample on the sample clock.
        LaterAt: float
    }

/// <summary>
/// The last pose and what carries the head on from it, with its velocity fading to nothing at the horizon.
/// </summary>
type Coast =
    {
        /// The tracker's ticks of the last sample.
        LastTicks: int64
        /// The last pose.
        LastPose: Pose
        /// The position of the last sample on the sample clock.
        LastAt: float
        /// The samples that pass in one second.
        SamplesInSecond: float
        /// The horizon in seconds.
        HorizonSeconds: float
        /// The linear velocity, when the sample had one.
        CoastLinear: Velocity option
        /// The angular velocity, when the sample had one.
        CoastAngular: Velocity option
    }

/// <summary>
/// Why a head is held where it is after the last pose.
/// </summary>
type HeldBecause =
    | NoVelocityGiven
    | LastWasPredicted
    | HorizonReached

/// <summary>
/// A head that stays in one pose.
/// </summary>
type Held =
    {
        /// The pose.
        HeldPose: Pose
        /// The tracker's ticks of the last sample.
        HeldTicks: int64
        /// The position of the last sample on the sample clock.
        HeldAt: float
        /// The samples that pass in one second.
        HeldSamplesInSecond: float
        /// Why it is held.
        HeldBecause: HeldBecause
    }

/// <summary>
/// How the pose is found at the samples of a piece.
/// </summary>
type Rule =
    | BeforeFirst of pose: Pose * ticks: int64
    | Between of Leg
    | Coasting of Coast
    | HeldAfter of Held

/// <summary>
/// A run of samples whose poses follow one rule.
/// </summary>
type Piece =
    {
        /// The first sample of the run.
        From: int64
        /// The sample after the last of the run.
        Until: int64
        /// The rule.
        PieceRule: Rule
    }

/// <summary>
/// The listener's poses over a stretch of the sample clock, as the pieces that make it: a closed form per piece, and the record of which samples were used.
/// </summary>
type Trajectory = private Trajectory of pieces: Piece list

/// <summary>
/// Why no trajectory is made.
/// </summary>
type TrajectoryFault =
    | NoPoseSamples
    | MapAndHistoryDisagreeOnClock
    | StretchNotValid of first: int64 * count: int64
    | PositionOutsideRange of ticks: int64

module Horizon =

    /// <summary>
    /// Makes a horizon.
    /// </summary>
    /// <param name="seconds">The time, above zero and at most a quarter of a second.</param>
    /// <returns>The horizon, or the fault.</returns>
    let create seconds =
        if not (seconds > 0.0 && seconds <= 0.25) then
            Error(HorizonOutsideRange seconds)
        else
            Ok(Horizon seconds)

    let standard = Horizon 0.05

module PoseHistory =

    /// <summary>
    /// Makes a history from the samples as they arrived.
    /// </summary>
    /// <param name="clock">The clock of the tracker.</param>
    /// <param name="samples">The samples in the order they arrived.</param>
    /// <returns>The history, or the fault.</returns>
    /// <remarks>
    /// The samples are put in the order of their ticks; of two samples with the same ticks the one that arrived later is kept.
    /// </remarks>
    let create clock samples =
        match List.tryFind (fun sample -> sample.SampleClock <> clock) samples with
        | Some sample -> Error(SampleOnOtherClock sample.SampleTicks)
        | None ->
            match List.tryFind (fun sample -> sample.SampleTicks < 0L) samples with
            | Some sample -> Error(SampleBeforeZero sample.SampleTicks)
            | None ->
                let ordered =
                    samples
                    |> List.fold (fun byTicks sample -> Map.add sample.SampleTicks sample byTicks) Map.empty
                    |> Map.toList
                    |> List.map snd

                Ok
                    { HistoryClock = clock
                      HistorySamples = ordered }

    /// <summary>
    /// The samples of a history.
    /// </summary>
    /// <param name="history">The history.</param>
    /// <returns>The samples by ascending ticks.</returns>
    let samples history = history.HistorySamples

    /// <summary>
    /// The clock of a history.
    /// </summary>
    /// <param name="history">The history.</param>
    /// <returns>The tracker's clock.</returns>
    let clockOf history = history.HistoryClock

module private TrajectoryGeometry =

    /// <summary>
    /// The sample boundary of a position on the sample clock.
    /// </summary>
    /// <param name="position">The position on the sample clock.</param>
    /// <returns>The smallest sample not before the position.</returns>
    let sampleBoundary position = int64 (ceil position)

    /// <summary>
    /// The sample boundary at which the horizon after the last pose is reached.
    /// </summary>
    /// <param name="lastAt">The position of the last sample on the sample clock.</param>
    /// <param name="horizonSeconds">The horizon in seconds.</param>
    /// <param name="samplesInSecond">The samples that pass in one second.</param>
    /// <returns>The smallest sample at or after the end of the horizon.</returns>
    let horizonBoundary lastAt horizonSeconds samplesInSecond =
        int64 (ceil (lastAt + horizonSeconds * samplesInSecond))

    /// <summary>
    /// The pose of a coast at a displacement time.
    /// </summary>
    /// <param name="coast">The coast.</param>
    /// <param name="displacement">The displacement time, in seconds.</param>
    /// <returns>The extrapolated pose.</returns>
    let coastPose coast displacement =
        let (Point.Coordinates(px, py, pz)) = coast.LastPose.Position

        let position =
            match coast.CoastLinear with
            | Some(Velocity.Parts(vx, vy, vz)) ->
                Point.saturated (px + vx * displacement) (py + vy * displacement) (pz + vz * displacement)
            | None -> coast.LastPose.Position

        let orientation =
            match coast.CoastAngular with
            | Some(Velocity.Parts(ox, oy, oz)) ->
                Quaternion.turned (ox, oy, oz) displacement coast.LastPose.Orientation
            | None -> coast.LastPose.Orientation

        { Position = position
          Orientation = orientation }

    /// <summary>
    /// The pose of a leg at a sample.
    /// </summary>
    /// <param name="leg">The leg.</param>
    /// <param name="sample">The sample, within the leg.</param>
    /// <returns>The interpolated pose.</returns>
    let betweenPose leg sample =
        let u = (float sample - leg.EarlierAt) / (leg.LaterAt - leg.EarlierAt)
        let (Point.Coordinates(ex, ey, ez)) = leg.EarlierPose.Position
        let (Point.Coordinates(lx, ly, lz)) = leg.LaterPose.Position

        let position =
            Point.saturated
                ((1.0 - u) * ex + u * lx)
                ((1.0 - u) * ey + u * ly)
                ((1.0 - u) * ez + u * lz)

        let orientation = Quaternion.between leg.EarlierPose.Orientation leg.LaterPose.Orientation u
        { Position = position; Orientation = orientation }

    /// <summary>
    /// The samples paired with their positions on the sample clock and their sample boundaries.
    /// </summary>
    /// <param name="map">The map from the tracker's clock to the sample clock.</param>
    /// <param name="samples">The samples by ascending ticks.</param>
    /// <returns>The paired samples, or the first position outside the range.</returns>
    let positionedSamples map samples =
        let place found sample =
            match found with
            | Error _ as refusal -> refusal
            | Ok placed ->
                let at = ClockMap.samplePosition map sample.SampleTicks

                if not (abs at < 4.0e18) then
                    Error(PositionOutsideRange sample.SampleTicks)
                else
                    Ok((sample, at, sampleBoundary at) :: placed)

        samples |> List.fold place (Ok []) |> Result.map List.rev

    /// <summary>
    /// The piece that holds the first pose before the first sample.
    /// </summary>
    /// <param name="firstSample">The first sample.</param>
    /// <param name="firstBound">The sample boundary of the first sample.</param>
    /// <returns>The piece before the first sample.</returns>
    let beforeFirstPiece (firstSample, _, firstBound) =
        { From = System.Int64.MinValue
          Until = firstBound
          PieceRule = BeforeFirst(firstSample.SamplePose, firstSample.SampleTicks) }

    /// <summary>
    /// The pieces that interpolate between consecutive samples.
    /// </summary>
    /// <param name="positioned">The samples paired with their positions and sample boundaries.</param>
    /// <returns>The pieces between consecutive samples, in order.</returns>
    let rec betweenPieces positioned =
        match positioned with
        | earlier :: (later :: _ as rest) ->
            let earlierSample, earlierAt, earlierBound = earlier
            let laterSample, laterAt, laterBound = later

            let leg =
                { EarlierTicks = earlierSample.SampleTicks
                  LaterTicks = laterSample.SampleTicks
                  EarlierPose = earlierSample.SamplePose
                  LaterPose = laterSample.SamplePose
                  EarlierAt = earlierAt
                  LaterAt = laterAt }

            { From = earlierBound
              Until = laterBound
              PieceRule = Between leg }
            :: betweenPieces rest
        | _ -> []

    /// <summary>
    /// The piece that holds a pose from a sample onwards.
    /// </summary>
    /// <param name="last">The last sample.</param>
    /// <param name="lastAt">The position of the last sample on the sample clock.</param>
    /// <param name="samplesInSecond">The samples that pass in one second.</param>
    /// <param name="pose">The pose to hold.</param>
    /// <param name="because">Why the pose is held.</param>
    /// <param name="from">The first sample of the piece.</param>
    /// <returns>The piece that holds the pose.</returns>
    let heldPiece last lastAt samplesInSecond pose because from =
        { From = from
          Until = System.Int64.MaxValue
          PieceRule =
            HeldAfter
                { HeldPose = pose
                  HeldTicks = last.SampleTicks
                  HeldAt = lastAt
                  HeldSamplesInSecond = samplesInSecond
                  HeldBecause = because } }

    /// <summary>
    /// The pieces after the last sample: a coast to the horizon when the last sample carried a velocity, then a hold.
    /// </summary>
    /// <param name="horizonSeconds">The horizon in seconds.</param>
    /// <param name="samplesInSecond">The samples that pass in one second.</param>
    /// <param name="last">The last sample.</param>
    /// <param name="lastAt">The position of the last sample on the sample clock.</param>
    /// <param name="lastBound">The sample boundary of the last sample.</param>
    /// <returns>The pieces after the last sample, in order.</returns>
    let tailPieces horizonSeconds samplesInSecond (last, lastAt, lastBound) =
        match last.SampleKind with
        | Measured ->
            match last.SampleLinear, last.SampleAngular with
            | Some _, _ | _, Some _ ->
                let coast =
                    { LastTicks = last.SampleTicks
                      LastPose = last.SamplePose
                      LastAt = lastAt
                      SamplesInSecond = samplesInSecond
                      HorizonSeconds = horizonSeconds
                      CoastLinear = last.SampleLinear
                      CoastAngular = last.SampleAngular }

                let horizonAt = horizonBoundary lastAt horizonSeconds samplesInSecond
                let held = heldPiece last lastAt samplesInSecond (coastPose coast (horizonSeconds * 0.5)) HorizonReached horizonAt

                [ { From = lastBound
                    Until = horizonAt
                    PieceRule = Coasting coast }
                  held ]
            | None, None -> [ heldPiece last lastAt samplesInSecond last.SamplePose NoVelocityGiven lastBound ]
        | Predicted -> [ heldPiece last lastAt samplesInSecond last.SamplePose LastWasPredicted lastBound ]

    /// <summary>
    /// Cuts a piece to the stretch of the sample clock, when any of it remains.
    /// </summary>
    /// <param name="first">The first sample of the stretch.</param>
    /// <param name="endSample">The sample after the last of the stretch.</param>
    /// <param name="piece">The piece.</param>
    /// <returns>The clipped piece, or nothing when the stretch does not meet it.</returns>
    let clipPiece first endSample piece =
        let from = max piece.From first
        let until = min piece.Until endSample

        if from < until then
            Some { piece with From = from; Until = until }
        else
            None

    /// <summary>
    /// Cuts every piece to the stretch of the sample clock, dropping the empty ones and keeping the order.
    /// </summary>
    /// <param name="first">The first sample of the stretch.</param>
    /// <param name="endSample">The sample after the last of the stretch.</param>
    /// <param name="pieces">The pieces over the whole timeline.</param>
    /// <returns>The pieces within the stretch, in order.</returns>
    let rec clipPieces first endSample pieces =
        match pieces with
        | [] -> []
        | piece :: rest ->
            match clipPiece first endSample piece with
            | Some clipped -> clipped :: clipPieces first endSample rest
            | None -> clipPieces first endSample rest

module Piece =

    /// <summary>
    /// The pose at a sample by the rule of a piece.
    /// </summary>
    /// <param name="piece">The piece.</param>
    /// <param name="sample">The sample, within the piece.</param>
    /// <returns>The pose.</returns>
    let poseAt piece sample =
        match piece.PieceRule with
        | BeforeFirst(pose, _) -> pose
        | Between leg -> TrajectoryGeometry.betweenPose leg sample
        | Coasting coast ->
            let a = (float sample - coast.LastAt) / coast.SamplesInSecond
            let displacement = a - (a * a) / (2.0 * coast.HorizonSeconds)
            TrajectoryGeometry.coastPose coast displacement
        | HeldAfter held -> held.HeldPose

    /// <summary>
    /// How long before a sample the last pose was given, in seconds of the tracker's clock.
    /// </summary>
    /// <param name="piece">The piece.</param>
    /// <param name="sample">The sample, within the piece.</param>
    /// <returns>The age, zero before the last pose.</returns>
    let ageSeconds piece sample =
        match piece.PieceRule with
        | BeforeFirst _ -> 0.0
        | Between _ -> 0.0
        | Coasting coast -> (float (sample + 0L) - coast.LastAt) / coast.SamplesInSecond
        | HeldAfter held -> (float (sample + 0L) - held.HeldAt) / held.HeldSamplesInSecond

module Trajectory =

    /// <summary>
    /// The listener's poses over a stretch of the sample clock.
    /// </summary>
    /// <param name="horizon">How long after the last pose a head is assumed to go on moving.</param>
    /// <param name="map">The map from the tracker's clock to the sample clock.</param>
    /// <param name="history">The poses.</param>
    /// <param name="first">The first sample of the stretch.</param>
    /// <param name="count">The number of samples.</param>
    /// <returns>The trajectory, or the fault.</returns>
    let over horizon map history first count =
        let (Horizon horizonSeconds) = horizon

        match PoseHistory.samples history with
        | [] -> Error NoPoseSamples
        | samples ->
            if ClockMap.clockOf map <> PoseHistory.clockOf history then
                Error MapAndHistoryDisagreeOnClock
            elif first < 0L || count < 0L || count > System.Int64.MaxValue - first then
                Error(StretchNotValid(first, count))
            else
                let samplesInSecond = ClockMap.samplesPerSecond map

                match TrajectoryGeometry.positionedSamples map samples with
                | Error fault -> Error fault
                | Ok [] -> Error NoPoseSamples
                | Ok (firstSample :: _ as positioned) ->
                    let lastSample = List.last positioned

                    let whole =
                        TrajectoryGeometry.beforeFirstPiece firstSample
                        :: (TrajectoryGeometry.betweenPieces positioned
                            @ TrajectoryGeometry.tailPieces horizonSeconds samplesInSecond lastSample)

                    let endSample = first + count
                    Ok(Trajectory(TrajectoryGeometry.clipPieces first endSample whole))

    /// <summary>
    /// The pieces of a trajectory, in order of their samples.
    /// </summary>
    /// <param name="trajectory">The trajectory.</param>
    /// <returns>The pieces.</returns>
    let pieces (Trajectory trajectory) = trajectory

    /// <summary>
    /// Finds the piece of a stretch that holds a sample and its pose.
    /// </summary>
    /// <param name="pieces">The pieces, in order.</param>
    /// <param name="sample">The sample.</param>
    /// <returns>The pose, or nothing when no piece holds the sample.</returns>
    let rec private poseAmong pieces sample =
        match pieces with
        | [] -> None
        | piece :: rest ->
            if sample >= piece.From && sample < piece.Until then
                Some(Piece.poseAt piece sample)
            else
                poseAmong rest sample

    /// <summary>
    /// The pose at one sample of a trajectory.
    /// </summary>
    /// <param name="trajectory">The trajectory.</param>
    /// <param name="sample">The sample.</param>
    /// <returns>The pose, or nothing outside the stretch.</returns>
    let poseAt trajectory sample =
        let (Trajectory pieces) = trajectory
        poseAmong pieces sample
