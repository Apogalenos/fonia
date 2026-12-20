namespace Fonia.Primitives

open System
open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// Why a segment of an envelope is refused.
/// </summary>
type EnvelopeError =
    | SegmentStartsBeforeClock of sample: int64
    | SegmentEndsBeforeStart of startSample: int64 * endSample: int64
    | LevelNotFinite of value: float
    | OctavesRefused of octaves: float

/// <summary>
/// One segment of an envelope as a patch states it: its clocks, its start value and either its end value or its octaves.
/// </summary>
type SegmentSpecification =
    | StraightSegment of startSample: int64 * startValue: float * endSample: int64 * endValue: float
    | ExponentialSegment of startSample: int64 * startValue: float * endSample: int64 * octaves: float

/// <summary>
/// Why a list of segments is refused as an envelope, with the position of the segment in the list.
/// </summary>
type SegmentFault =
    | SegmentRefused of index: int * fault: EnvelopeError
    | SegmentsOverlap of index: int * previousEnd: int64 * start: int64

/// <summary>
/// The shape of a segment between its start and its end.
/// </summary>
type internal Shape =
    | Straight of ramp: Ramp
    | Exponential of octaves: float

/// <summary>
/// One segment of an envelope: a shape between a start sample and an end sample, from a start value.
/// </summary>
type Segment =
    private
        {
            /// The clock where the segment starts.
            StartSample: int64
            /// The clock where the segment ends.
            EndSample: int64
            /// The value at the start and before it.
            StartValue: float
            /// The shape between the two.
            Shape: Shape
        }

/// <summary>
/// An envelope: segments in the order of their start, each in force from its start until the next one starts, and each
/// evaluated from the absolute sample clock with no history (ADR-0012 rule 7).
/// </summary>
/// <remarks>
/// Before the first segment the envelope holds the first segment's start value; after a segment ends it holds that
/// segment's end value until the next begins; an envelope with no segment is silence, zero everywhere.
/// </remarks>
type Envelope =
    private
        {
            /// The segments in the order of their start.
            Segments: Segment list
        }

module Envelope =

    [<Literal>]
    let octaveLimit = 1000.0

    let private magic = 6755399441055744.0

    /// <summary>
    /// Two to a whole power as a double, from the bits of its exponent.
    /// </summary>
    /// <param name="whole">The power, from -1000 to 1000.</param>
    /// <returns>The power of two, exactly.</returns>
    let private scaleOf whole = BitConverter.Int64BitsToDouble((int64 whole + 1023L) <<< 52)

    /// <summary>
    /// The level of an exponential segment after a number of samples, rounded once to single precision and cut to zero
    /// below the cut-off.
    /// </summary>
    /// <param name="startValue">The value at the start.</param>
    /// <param name="octaves">The octaves from the start value to the end value.</param>
    /// <param name="position">The samples from the start of the segment.</param>
    /// <param name="length">The length of the segment.</param>
    /// <returns>The start value times two to the power of the octaves times position over length.</returns>
    /// <remarks>
    /// The exponent is x = (octaves * position) / length in double, two operations; at or beyond the length it is the octaves
    /// themselves, and at or before the start it is zero. The nearest whole number w to x, ties to even, is taken by adding
    /// and taking away 1.5 times 2 to the power 52, the fraction x - w is exact, the power of the fraction is the kernel
    /// PowerOfTwo on its float32, the whole power is an exact double built from bits, and the level is
    /// (startValue * power) * 2^w in double rounded once to float32 and cut by CutOff. No platform function is called.
    /// </remarks>
    let private exponentialLevel startValue octaves position length =
        let exponent =
            match position >= length, position <= 0L with
            | true, _ -> octaves
            | false, true -> 0.0
            | false, false -> (octaves * float position) / float length

        let whole = (exponent + magic) - magic
        let power = PowerOfTwo.number (float32 (exponent - whole))
        CutOff.scalar (float32 ((startValue * float power) * scaleOf (int whole)))

    /// <summary>
    /// The value a segment holds before it starts.
    /// </summary>
    /// <param name="segment">The segment.</param>
    /// <returns>The start value as single precision, cut for an exponential.</returns>
    let private levelBefore segment =
        match segment.Shape with
        | Straight _ -> float32 segment.StartValue
        | Exponential _ -> CutOff.scalar (float32 segment.StartValue)

    /// <summary>
    /// The value of a segment at a clock.
    /// </summary>
    /// <param name="segment">The segment.</param>
    /// <param name="clock">The absolute sample clock.</param>
    /// <returns>The end value at or after the end, otherwise the closed form of the shape.</returns>
    let private levelAt segment clock =
        match segment.Shape with
        | Straight ramp -> float32 (Ramp.valueAt ramp (clock * 1L<sample>))
        | Exponential octaves -> exponentialLevel segment.StartValue octaves (clock - segment.StartSample) (segment.EndSample - segment.StartSample)

    let silence = { Segments = [] }

    /// <summary>
    /// The last segment that has started by a clock, found in one pass over the segments in the order of their start.
    /// </summary>
    /// <param name="position">The absolute sample clock.</param>
    /// <param name="found">The last started segment so far, none at first.</param>
    /// <param name="segments">The segments not yet looked at.</param>
    /// <returns>The last segment whose start is at or before the clock, or none.</returns>
    /// <remarks>
    /// The starts strictly increase (put keeps only the segments that start before the new one), so the first segment that has
    /// not started ends the search: it is the same answer as the last started segment of the whole list, with no copy of the
    /// list, no closure and no option allocated.
    /// </remarks>
    [<TailCall>]
    let rec private lastStarted position found segments =
        match segments with
        | [] -> found
        | segment :: rest ->
            match segment.StartSample <= position with
            | true -> lastStarted position (ValueSome segment) rest
            | false -> found

    /// <summary>
    /// The value of an envelope at a clock, rounded once to single precision.
    /// </summary>
    /// <param name="envelope">The envelope.</param>
    /// <param name="clock">The absolute sample clock.</param>
    /// <returns>The value of the last segment that has started by the clock; before the first segment, its start value;
    /// zero for no segment.</returns>
    let valueAt envelope clock =
        let position = clock / 1L<sample>

        match lastStarted position ValueNone envelope.Segments, envelope.Segments with
        | ValueSome segment, _ -> levelAt segment position
        | ValueNone, first :: _ -> levelBefore first
        | ValueNone, [] -> 0.0f

    /// <summary>
    /// Checks the clocks and the start value of a segment.
    /// </summary>
    /// <param name="startSample">The clock where the segment starts.</param>
    /// <param name="startValue">The value at the start.</param>
    /// <param name="endSample">The clock where the segment ends.</param>
    /// <returns>Nothing, or the first fault in the order of the start before the clock, the end before the start and the
    /// start value that is not a finite single-precision number.</returns>
    let private checkStart startSample startValue endSample =
        match startSample < 0L, endSample < startSample, Single.IsFinite(float32 startValue) with
        | true, _, _ -> Error(SegmentStartsBeforeClock startSample)
        | false, true, _ -> Error(SegmentEndsBeforeStart(startSample, endSample))
        | false, false, false -> Error(LevelNotFinite startValue)
        | false, false, true -> Ok()

    /// <summary>
    /// Puts a segment into an envelope from its start: segments that start at or after it are dropped, and the segments
    /// before it stay, so that a clock before the start still has the value it had.
    /// </summary>
    /// <param name="envelope">The running envelope.</param>
    /// <param name="segment">The segment.</param>
    /// <returns>The envelope with the segment in force from its start.</returns>
    let private put envelope segment =
        { Segments = List.filter (fun each -> each.StartSample < segment.StartSample) envelope.Segments @ [ segment ] }

    /// <summary>
    /// Makes a straight segment.
    /// </summary>
    /// <param name="startSample">The clock where the segment starts; it must not be before the clock.</param>
    /// <param name="startValue">The value at the start.</param>
    /// <param name="endSample">The clock where the segment ends; it must not be before the start.</param>
    /// <param name="endValue">The value at the end and after it.</param>
    /// <returns>The segment, or the first fault.</returns>
    let private straightSegment startSample startValue endSample endValue =
        match checkStart startSample startValue endSample, Single.IsFinite(float32 endValue) with
        | Error fault, _ -> Error fault
        | Ok(), false -> Error(LevelNotFinite endValue)
        | Ok(), true ->
            match Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue with
            | Ok ramp ->
                Ok
                    { StartSample = startSample
                      EndSample = endSample
                      StartValue = startValue
                      Shape = Straight ramp }
            | Error(SampleBeforeClock sample) -> Error(SegmentStartsBeforeClock sample)
            | Error(EndBeforeStart(first, last)) -> Error(SegmentEndsBeforeStart(first, last))
            | Error(ValueNotFinite value) -> Error(LevelNotFinite value)

    /// <summary>
    /// Makes a straight segment and puts it into an envelope.
    /// </summary>
    /// <param name="running">The envelope the segment is put into.</param>
    /// <param name="startSample">The clock where the segment starts; it must not be before the clock.</param>
    /// <param name="startValue">The value at the start.</param>
    /// <param name="endSample">The clock where the segment ends; it must not be before the start.</param>
    /// <param name="endValue">The value at the end and after it.</param>
    /// <returns>The envelope, or the first fault.</returns>
    let private putStraight running startSample startValue endSample endValue =
        straightSegment startSample startValue endSample endValue |> Result.map (put running)

    /// <summary>
    /// Makes an exponential segment.
    /// </summary>
    /// <param name="startSample">The clock where the segment starts; it must not be before the clock.</param>
    /// <param name="startValue">The value at the start.</param>
    /// <param name="endSample">The clock where the segment ends; it must not be before the start.</param>
    /// <param name="octaves">The octaves from the start value to the end value.</param>
    /// <returns>The segment, or the first fault.</returns>
    let private exponentialSegment startSample startValue endSample octaves =
        let segment =
            { StartSample = startSample
              EndSample = endSample
              StartValue = startValue
              Shape = Exponential octaves }

        match checkStart startSample startValue endSample, Double.IsFinite octaves && abs octaves <= octaveLimit with
        | Error fault, _ -> Error fault
        | Ok(), false -> Error(OctavesRefused octaves)
        | Ok(), true ->
            match Single.IsFinite(exponentialLevel startValue octaves 1L 1L) with
            | true -> Ok segment
            | false -> Error(OctavesRefused octaves)

    /// <summary>
    /// Makes an exponential segment and puts it into an envelope.
    /// </summary>
    /// <param name="running">The envelope the segment is put into.</param>
    /// <param name="startSample">The clock where the segment starts; it must not be before the clock.</param>
    /// <param name="startValue">The value at the start.</param>
    /// <param name="endSample">The clock where the segment ends; it must not be before the start.</param>
    /// <param name="octaves">The octaves from the start value to the end value.</param>
    /// <returns>The envelope, or the first fault.</returns>
    let private putExponential running startSample startValue endSample octaves =
        exponentialSegment startSample startValue endSample octaves |> Result.map (put running)

    /// <summary>
    /// An envelope of one straight segment from a value at one sample to a value at a later one.
    /// </summary>
    /// <param name="startSample">The clock where the segment starts; it must not be before the clock.</param>
    /// <param name="startValue">The value at the start and before it.</param>
    /// <param name="endSample">The clock where the segment ends; it must not be before the start.</param>
    /// <param name="endValue">The value at the end and after it.</param>
    /// <returns>The envelope, or the first fault.</returns>
    /// <remarks>
    /// A hold is a straight segment between equal values: its value is the start value and nothing else, so no case of its own
    /// is needed.
    /// </remarks>
    let linear startSample startValue endSample endValue = putStraight silence startSample startValue endSample endValue

    /// <summary>
    /// An envelope of one exponential segment, which changes by a number of octaves over its length.
    /// </summary>
    /// <param name="startSample">The clock where the segment starts; it must not be before the clock.</param>
    /// <param name="startValue">The value at the start and before it.</param>
    /// <param name="endSample">The clock where the segment ends; it must not be before the start.</param>
    /// <param name="octaves">The octaves from the start value to the end value: the end value is the start value times two to
    /// this power, so a fall to a thousandth is minus ten octaves, nearly (log2 of 0.001 is -9.9658).</param>
    /// <returns>The envelope, or the first fault; octaves that are not finite, beyond 1000 or that take the end value out of
    /// the single-precision range are refused.</returns>
    /// <remarks>
    /// The user of the type supplies the octaves, not the end value, so that no logarithm is taken by the kernel: it calls no
    /// platform function. The octaves are at most Envelope.octaveLimit (1000) in magnitude, so that the whole part of an
    /// exponent has an exact double of two to that power. An exponential never reaches zero by itself: a level below 2 to the power -100 (the cut-off of
    /// ADR-0009) is cut to exactly positive zero and stays zero to the end of the segment, so a fall to silence is a segment
    /// whose octaves carry it below that. A start value of zero stays zero; the sign of the start value is kept.
    /// </remarks>
    let exponential startSample startValue endSample octaves = putExponential silence startSample startValue endSample octaves

    /// <summary>
    /// Starts a straight segment while an envelope runs: the segment starts from the value the running envelope has at that
    /// sample, bit for bit, and ends at another sample with another value (ADR-0001 rule 14a).
    /// </summary>
    /// <param name="running">The envelope in force when the new segment starts.</param>
    /// <param name="startSample">The clock where the segment starts; it must not be before the clock.</param>
    /// <param name="endSample">The clock where the segment ends; it must not be before the start.</param>
    /// <param name="endValue">The value at the end and after it.</param>
    /// <returns>The envelope: the running segments that start before the new one, and the new one; or the first fault.</returns>
    let linearFrom running startSample endSample endValue =
        putStraight running startSample (float (valueAt running (startSample * 1L<sample>))) endSample endValue

    /// <summary>
    /// Starts an exponential segment while an envelope runs, from the value the running envelope has at that sample, bit for
    /// bit.
    /// </summary>
    /// <param name="running">The envelope in force when the new segment starts.</param>
    /// <param name="startSample">The clock where the segment starts; it must not be before the clock.</param>
    /// <param name="endSample">The clock where the segment ends; it must not be before the start.</param>
    /// <param name="octaves">The octaves from the running value to the end value.</param>
    /// <returns>The envelope, or the first fault.</returns>
    let exponentialFrom running startSample endSample octaves =
        putExponential running startSample (float (valueAt running (startSample * 1L<sample>))) endSample octaves

    /// <summary>
    /// Makes a segment from its specification.
    /// </summary>
    /// <param name="specification">The segment as a patch states it.</param>
    /// <returns>The segment, or the first fault.</returns>
    let private segmentOf specification =
        match specification with
        | StraightSegment(startSample, startValue, endSample, endValue) -> straightSegment startSample startValue endSample endValue
        | ExponentialSegment(startSample, startValue, endSample, octaves) -> exponentialSegment startSample startValue endSample octaves

    /// <summary>
    /// Takes one more specification into the faults and the segments found so far.
    /// </summary>
    /// <param name="found">The faults so far and the segments made so far, the latest of each first.</param>
    /// <param name="next">The position of the specification in the list, and the specification.</param>
    /// <returns>The faults and the segments with the specification taken in.</returns>
    let private takeSpecification found next =
        let faults, segments = found
        let index, specification = next

        match segmentOf specification, segments with
        | Error fault, _ -> SegmentRefused(index, fault) :: faults, segments
        | Ok segment, previous :: _ when segment.StartSample < previous.EndSample ->
            SegmentsOverlap(index, previous.EndSample, segment.StartSample) :: faults, segment :: segments
        | Ok segment, _ -> faults, segment :: segments

    /// <summary>
    /// An envelope made of segments that each carry their own start value, in the order they start: the way a patch states
    /// an envelope.
    /// </summary>
    /// <param name="specifications">The segments in the order of their start.</param>
    /// <returns>The envelope, or every fault found, each with the position of its segment.</returns>
    /// <remarks>
    /// A segment that starts where the one before ends, or at the same clock as a segment of no length, takes over at that
    /// clock: the later segment gives the value there (decision D8 of the reference renders). A segment that starts before
    /// the one before it ends overlaps it and is refused, as is a segment that starts before the one before it starts. A gap
    /// between two segments is allowed: the envelope holds the end value of the earlier one until the later one starts. The
    /// start value of a segment need not be the end value of the one before, so a step is allowed. Before the first segment
    /// the envelope holds the start value of the first; with no segment it is silence. The makers that take the running value
    /// stay for an interruption while a sound plays.
    /// </remarks>
    let ofSegments specifications =
        match List.indexed specifications |> List.fold takeSpecification ([], []) with
        | [], segments -> Ok { Segments = List.rev segments }
        | faults, _ -> Error(List.rev faults)

    /// <summary>
    /// A body that gives the value of an envelope over a block generated from the index of each sample.
    /// </summary>
    [<Struct>]
    type private EnvelopeBody =
        {
            /// The envelope evaluated.
            Envelope: Envelope
            /// The clock of the first sample of the block.
            Clock: int64
        }

        interface IIndexBody with
            /// <summary>
            /// The value of the envelope at the clock of the index.
            /// </summary>
            /// <param name="index">The index from the start of the block.</param>
            /// <returns>The value.</returns>
            member body.Number index = valueAt body.Envelope ((body.Clock + int64 index) * 1L<sample>)

            /// <summary>
            /// The same value at four consecutive indices.
            /// </summary>
            /// <param name="first">The index of the first lane; the others follow.</param>
            /// <returns>The four values.</returns>
            member body.Lanes first =
                Vector128.Create(valueAt body.Envelope ((body.Clock + int64 first) * 1L<sample>), valueAt body.Envelope ((body.Clock + int64 first + 1L) * 1L<sample>), valueAt body.Envelope ((body.Clock + int64 first + 2L) * 1L<sample>), valueAt body.Envelope ((body.Clock + int64 first + 3L) * 1L<sample>))

    /// <summary>
    /// Fills a block with the value of an envelope at each clock, one value at a time.
    /// </summary>
    /// <param name="envelope">The envelope.</param>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    let fillNumbers envelope clock target =
        BlockApplication.fillNumbers { Envelope = envelope; Clock = clock / 1L<sample> } target

    /// <summary>
    /// The value of the segment in force at a clock, or the value before the first segment.
    /// </summary>
    /// <param name="holding">The segment in force, or none before the first segment.</param>
    /// <param name="floor">The value before the first segment.</param>
    /// <param name="clock">The absolute sample clock.</param>
    /// <returns>The level of the segment at the clock, or the floor.</returns>
    let private levelHeld holding floor clock =
        match holding with
        | ValueSome segment -> levelAt segment clock
        | ValueNone -> floor

    /// <summary>
    /// A stretch of a block over which one segment of an envelope is in force, with the segments still to start after it.
    /// </summary>
    [<Struct>]
    type BlockStretch =
        {
            /// The index of the stretch's first sample in the block.
            BlockFrom: int
            /// The index after the stretch's last sample in the block.
            BlockStop: int
            /// The segment in force over the stretch, or none before the first segment.
            BlockHolding: Segment voption
            /// The segments that start after the stretch.
            BlockWaiting: Segment list
        }

    /// <summary>
    /// Walks the segments that have started by a position, taking the last one.
    /// </summary>
    /// <param name="position">The absolute sample clock.</param>
    /// <param name="held">The last started segment so far, none at first.</param>
    /// <param name="rest">The segments not yet looked at.</param>
    /// <returns>The last segment whose start is at or before the clock and the segments not yet started.</returns>
    [<TailCall>]
    let rec private startedBy position held rest =
        match rest with
        | [] -> struct (held, rest)
        | segment :: later ->
            match segment.StartSample <= position with
            | true -> startedBy position (ValueSome segment) later
            | false -> struct (held, rest)

    /// <summary>
    /// The stretch of a block that begins at an index, from the segment in force and the segments still to start.
    /// </summary>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="length">The length of the block.</param>
    /// <param name="index">The index of the stretch's first sample in the block.</param>
    /// <param name="held">The last started segment before the stretch.</param>
    /// <param name="waiting">The segments not yet started before the stretch.</param>
    /// <returns>The stretch, or none when the index is at or after the length.</returns>
    let private stretchFrom clock length index held waiting =
        match index >= length with
        | true -> ValueNone
        | false ->
            let struct (current, remaining) = startedBy (clock + int64 index) held waiting

            let stop =
                match remaining with
                | next :: _ -> int (min (next.StartSample - clock) (int64 length))
                | [] -> length

            ValueSome { BlockFrom = index; BlockStop = stop; BlockHolding = current; BlockWaiting = remaining }

    /// <summary>
    /// The first stretch of a block.
    /// </summary>
    /// <param name="envelope">The envelope.</param>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="length">The length of the block.</param>
    /// <returns>The stretch, or none for a block of no samples.</returns>
    let firstStretch envelope clock length = stretchFrom (clock / 1L<sample>) length 0 ValueNone envelope.Segments

    /// <summary>
    /// The stretch of a block after a stretch.
    /// </summary>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="length">The length of the block.</param>
    /// <param name="stretch">The stretch before.</param>
    /// <returns>The stretch, or none when the block ends with the stretch before.</returns>
    let nextStretch clock length stretch =
        stretchFrom (clock / 1L<sample>) length stretch.BlockStop stretch.BlockHolding stretch.BlockWaiting

    /// <summary>
    /// A body that gives the value of an envelope held by one segment over a stretch of a block.
    /// </summary>
    [<Struct>]
    type private StretchBody =
        {
            /// The segment in force, or none before the first segment.
            Holding: Segment voption
            /// The value before the first segment.
            Floor: float32
            /// The clock of the first sample of the block.
            Origin: int64
        }

        interface IIndexBody with
            /// <summary>
            /// The value of the stretch at the clock of the index.
            /// </summary>
            /// <param name="index">The index from the start of the block.</param>
            /// <returns>The value.</returns>
            member body.Number index = levelHeld body.Holding body.Floor (body.Origin + int64 index)

            /// <summary>
            /// The same value at four consecutive indices.
            /// </summary>
            /// <param name="first">The index of the first lane; the others follow.</param>
            /// <returns>The four values.</returns>
            member body.Lanes first =
                let clock = body.Origin + int64 first

                Vector128.Create(
                    levelHeld body.Holding body.Floor clock,
                    levelHeld body.Holding body.Floor (clock + 1L),
                    levelHeld body.Holding body.Floor (clock + 2L),
                    levelHeld body.Holding body.Floor (clock + 3L)
                )

    /// <summary>
    /// Fills a block by stretches of one segment each, passing every segment boundary that falls in the block.
    /// </summary>
    /// <param name="floor">The value before the first segment.</param>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <param name="length">The length of the block.</param>
    /// <param name="stretch">The next stretch to fill, or none when the block ends.</param>
    [<TailCall>]
    let rec private fillStretches floor clock target length stretch =
        match stretch with
        | ValueNone -> ()
        | ValueSome current ->
            BlockApplication.fillRange { Holding = current.BlockHolding; Floor = floor; Origin = clock } target current.BlockFrom current.BlockStop
            fillStretches floor clock target length (stretchFrom clock length current.BlockStop current.BlockHolding current.BlockWaiting)

    /// <summary>
    /// Fills a block with the value of an envelope at each clock, by stretches of one segment each.
    /// </summary>
    /// <param name="envelope">The envelope.</param>
    /// <param name="clock">The clock of the first sample of the block.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    /// <remarks>
    /// Each stretch is filled from the segment in force over it, with every segment boundary that falls in the block passed
    /// in turn. Within a stretch the samples are filled four at a time by the lanes of the body where four remain, and the
    /// scalar tail inside the stretch one at a time. Each sample is still the value at its own clock, so a block cut
    /// anywhere, or begun at any clock, gives the same bits as the whole.
    /// </remarks>
    let fillLanes envelope clock target =
        let floor =
            match envelope.Segments with
            | first :: _ -> levelBefore first
            | [] -> 0.0f

        fillStretches floor (clock / 1L<sample>) target target.Length (firstStretch envelope clock target.Length)
