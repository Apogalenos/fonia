namespace Fonia.Place

/// <summary>
/// Why a clock is not a clock of a tracker.
/// </summary>
type ClockFault =
    | ClockNameEmpty
    | TicksPerSecondNotPositive of ticksPerSecond: int64

/// <summary>
/// A tracker's own clock: who keeps it and how many of its ticks make a second, as the host states them.
/// </summary>
/// <remarks>
/// Two clocks are the same clock when both fields are equal. The library assumes no unit: OpenXR counts nanoseconds,
/// another tracker may count milliseconds. It is not the audio clock.
/// </remarks>
type TrackerClock =
    private
        {
            /// The identity of the clock.
            ClockName: string
            /// How many ticks make one second.
            TicksInSecond: int64
        }

/// <summary>
/// Whether a tracker measured a pose or the host predicted it.
/// </summary>
type PoseKind =
    | Measured
    | Predicted

/// <summary>
/// Why three numbers are not a velocity.
/// </summary>
type VelocityFault =
    | VelocityNotFinite of offender: float
    | VelocityBeyondLimit of magnitude: float

/// <summary>
/// A velocity of a head: metres per second for a position, radians per second about the world's axes for an orientation.
/// </summary>
/// <remarks>
/// The limits (1000 metres per second, 20 radians per second as a magnitude) are far above a head and a headset and
/// exist so that no extrapolation can leave the range of the arithmetic.
/// </remarks>
type Velocity =
    private
        {
            /// The part along the first axis.
            VelocityX: float
            /// The part along the second axis.
            VelocityY: float
            /// The part along the third axis.
            VelocityZ: float
        }

/// <summary>
/// A pose as a host gives it.
/// </summary>
type PoseSample =
    {
        /// The pose.
        SamplePose: Pose
        /// The identity of the clock the timestamp is of, with its ticks in a second as the host states them.
        SampleClock: TrackerClock
        /// The tracker's own timestamp, a count of the tracker clock's ticks since the clock's own origin, not below zero.
        SampleTicks: int64
        /// Whether the tracker measured it or the host predicted it.
        SampleKind: PoseKind
        /// The linear velocity in metres per second, when the host has it.
        SampleLinear: Velocity option
        /// The angular velocity in radians per second about the world's axes, when the host has it.
        SampleAngular: Velocity option
    }

/// <summary>
/// Why a pair of a tracker time and an audio sample is not an anchor.
/// </summary>
type AnchorFault = AnchorBelowZero of ticks: int64 * sample: int64

/// <summary>
/// One observation of both clocks at the same moment.
/// </summary>
/// <remarks>
/// The host reads the tracker's clock and the audio clock (the sample position the output is at, or presents) as close
/// together as it can, and passes both numbers. Neither count is negative, so that no difference of two can overflow.
/// </remarks>
type ClockAnchor =
    private
        {
            /// The tracker's ticks at the observation.
            AnchorTicks: int64
            /// The engine's sample position at the observation.
            AnchorSample: int64
        }

/// <summary>
/// The least time between the two anchors a map is made from, in seconds.
/// </summary>
type MapSpan = private MapSpan of seconds: float

/// <summary>
/// Why a number of seconds is not a span.
/// </summary>
type SpanFault = SpanOutsideRange of seconds: float

/// <summary>
/// Why anchors give no map.
/// </summary>
type ClockMapFault =
    | NoAnchors
    | OneAnchor
    | AnchorsNotAscending of index: int
    | AnchorsTooClose of widestSeconds: float

/// <summary>
/// An affine map from a tracker's ticks to positions on the engine's sample clock.
/// </summary>
/// <remarks>
/// position(t) = latestSample + samplesPerTick x (t - latestTicks), in double, through the two anchors it was made
/// from; the position is fractional.
/// </remarks>
type ClockMap =
    private
        {
            /// The clock the ticks are of.
            MapClock: TrackerClock
            /// The ticks of the latest anchor.
            LatestTicks: int64
            /// The sample of the latest anchor.
            LatestSample: int64
            /// The samples that pass in one tick, from the two anchors.
            SamplesPerTick: float
        }

module TrackerClock =

    /// <summary>
    /// Makes a tracker's clock.
    /// </summary>
    /// <param name="name">The identity of the clock, not empty.</param>
    /// <param name="ticksPerSecond">How many ticks make a second, above zero.</param>
    /// <returns>The clock, or the fault.</returns>
    let create name ticksPerSecond =
        if name = "" then
            Error ClockNameEmpty
        elif ticksPerSecond <= 0L then
            Error(TicksPerSecondNotPositive ticksPerSecond)
        else
            Ok { ClockName = name; TicksInSecond = ticksPerSecond }

    /// <summary>
    /// How many ticks of a clock make a second.
    /// </summary>
    /// <param name="clock">The clock.</param>
    /// <returns>The ticks in a second.</returns>
    let ticksPerSecond clock = clock.TicksInSecond

module Velocity =

    /// <summary>
    /// Makes a velocity whose magnitude is held below a limit.
    /// </summary>
    /// <param name="limit">The largest magnitude allowed.</param>
    /// <param name="x">The part along the first axis.</param>
    /// <param name="y">The part along the second axis.</param>
    /// <param name="z">The part along the third axis.</param>
    /// <returns>The velocity, or the fault: a part not finite, or a magnitude above the limit.</returns>
    let private bounded limit x y z =
        match List.tryFind (System.Double.IsFinite >> not) [ x; y; z ] with
        | Some offender -> Error(VelocityNotFinite offender)
        | None ->
            let magnitude = sqrt (x * x + y * y + z * z)

            if magnitude > limit then
                Error(VelocityBeyondLimit magnitude)
            else
                Ok
                    { VelocityX = x + 0.0
                      VelocityY = y + 0.0
                      VelocityZ = z + 0.0 }

    /// <summary>
    /// Makes a linear velocity in metres per second.
    /// </summary>
    /// <param name="x">The part along the first axis.</param>
    /// <param name="y">The part along the second axis.</param>
    /// <param name="z">The part along the third axis.</param>
    /// <returns>The velocity, or the fault: a part not finite, or a magnitude above 1000.</returns>
    let linear x y z = bounded 1000.0 x y z

    /// <summary>
    /// Makes an angular velocity in radians per second about the world's axes.
    /// </summary>
    /// <param name="x">The part about the first axis.</param>
    /// <param name="y">The part about the second axis.</param>
    /// <param name="z">The part about the third axis.</param>
    /// <returns>The velocity, or the fault: a part not finite, or a magnitude above 20.</returns>
    let angular x y z = bounded 20.0 x y z

    /// <summary>
    /// The three parts of a velocity, for matching in place of an accessor.
    /// </summary>
    /// <param name="velocity">The velocity.</param>
    /// <returns>The three parts.</returns>
    let (|Parts|) velocity = velocity.VelocityX, velocity.VelocityY, velocity.VelocityZ

module ClockAnchor =

    /// <summary>
    /// Makes an anchor.
    /// </summary>
    /// <param name="ticks">The tracker's ticks at the observation, not below zero.</param>
    /// <param name="sample">The engine's sample position at the observation, not below zero.</param>
    /// <returns>The anchor, or the fault.</returns>
    let create ticks sample =
        if ticks < 0L || sample < 0L then
            Error(AnchorBelowZero(ticks, sample))
        else
            Ok { AnchorTicks = ticks; AnchorSample = sample }

module MapSpan =

    /// <summary>
    /// Makes a span.
    /// </summary>
    /// <param name="seconds">The span, above zero and at most 3600.</param>
    /// <returns>The span, or the fault.</returns>
    let create seconds =
        if not (seconds > 0.0 && seconds <= 3600.0) then
            Error(SpanOutsideRange seconds)
        else
            Ok(MapSpan seconds)

    let standard = MapSpan 1.0

module ClockMap =

    /// <summary>
    /// Makes the map from the anchors the host has recorded.
    /// </summary>
    /// <param name="clock">The tracker's clock.</param>
    /// <param name="span">The least time between the two anchors used.</param>
    /// <param name="anchors">The anchors, oldest first.</param>
    /// <returns>The map, or the fault.</returns>
    /// <remarks>
    /// Every anchor must be later than the one before in both clocks (the first that is not is named by its index). The
    /// map goes through the latest anchor and the newest earlier one that is at least the span before it. No anchor, one
    /// anchor, or no anchor far enough from the latest is a fault, never a guess of a rate.
    /// </remarks>
    let fromAnchors clock span anchors =
        let (MapSpan spanSeconds) = span

        let notAscending (previous, current) =
            not (current.AnchorTicks > previous.AnchorTicks && current.AnchorSample > previous.AnchorSample)

        match anchors with
        | [] -> Error NoAnchors
        | [ _ ] -> Error OneAnchor
        | _ ->
            match anchors |> List.pairwise |> List.indexed |> List.tryFind (fun (_, pair) -> notAscending pair) with
            | Some (offset, _) -> Error(AnchorsNotAscending (offset + 1))
            | None ->
                let latest = List.last anchors
                let earlier = anchors |> List.rev |> List.tail
                let secondsBetween anchor = float (latest.AnchorTicks - anchor.AnchorTicks) / float clock.TicksInSecond

                match List.tryFind (fun anchor -> secondsBetween anchor >= spanSeconds) earlier with
                | None ->
                    let widest = float (latest.AnchorTicks - (List.head anchors).AnchorTicks) / float clock.TicksInSecond
                    Error(AnchorsTooClose widest)
                | Some anchor ->
                    let samplesPerTick =
                        float (latest.AnchorSample - anchor.AnchorSample) / float (latest.AnchorTicks - anchor.AnchorTicks)

                    Ok
                        { MapClock = clock
                          LatestTicks = latest.AnchorTicks
                          LatestSample = latest.AnchorSample
                          SamplesPerTick = samplesPerTick }

    /// <summary>
    /// The position on the engine's sample clock of a tracker time.
    /// </summary>
    /// <param name="map">The map.</param>
    /// <param name="ticks">The tracker's ticks.</param>
    /// <returns>The sample position, fractional.</returns>
    let samplePosition map ticks =
        float map.LatestSample + map.SamplesPerTick * float (ticks - map.LatestTicks)

    /// <summary>
    /// How many samples of the engine's clock pass in one second of the tracker's clock.
    /// </summary>
    /// <param name="map">The map.</param>
    /// <returns>The samples per second.</returns>
    let samplesPerSecond map =
        map.SamplesPerTick * float map.MapClock.TicksInSecond

    /// <summary>
    /// The clock a map is of.
    /// </summary>
    /// <param name="map">The map.</param>
    /// <returns>The tracker's clock.</returns>
    let clockOf map = map.MapClock
