namespace Fonia.Place

/// <summary>
/// A source's motion in the world over a stretch of the sample clock: a closed-form ramp of its three coordinates.
/// </summary>
/// <remarks>
/// The ramp's own parameters, on the absolute sample clock, never the values at the ends of a block: a block that cuts a ramp
/// carries the whole ramp, so that the position at a sample is the same however the stream is cut. The position at sample t
/// is From before or at Start, To at or after End, else From + (To - From) * ((t - Start) / (End - Start)) in double, each
/// coordinate on its own. A source that does not move is a ramp whose two points are the same.
/// </remarks>
type SourceRamp =
    private
        {
            /// The sample at which the ramp leaves its first point.
            RampStart: int64
            /// The sample at which the ramp reaches its second point.
            RampEnd: int64
            /// The position up to the start.
            RampFrom: Point
            /// The position from the end.
            RampTo: Point
        }

/// <summary>
/// Why a ramp is refused.
/// </summary>
type RampFault = RampEndsBeforeItStarts of start: int64 * ending: int64

/// <summary>
/// A run of consecutive samples of a block over which a source follows one ramp.
/// </summary>
type MotionSegment =
    {
        /// The number of samples, at least one.
        SegmentLength: int
        /// The ramp followed.
        SegmentRamp: SourceRamp
    }

/// <summary>
/// One voice of a block: which instance of the slot it is, its dry samples and the motion of its source.
/// </summary>
/// <remarks>
/// The dry samples are what the voice makes with no head and no place in them (the instance's one channel), one for each
/// frame of the block, positive zero before the voice starts and after it ends. The array is never changed once the
/// voice is made. The segments follow each other from the block's first frame and cover all of it. The begin is the
/// frame on the sample clock at which the instance began, the same number in every block that carries the instance: a
/// renderer that meets a generation for the first time starts that voice's state from the geometry at this frame, and
/// not at the first frame of whatever block the stream was cut into.
/// </remarks>
type Voice =
    {
        /// Which instance has the slot: another number is another instance, whose memory starts from silence.
        VoiceGeneration: int
        /// The first frame of the instance on the sample clock: its state begins here whatever block holds the frame.
        VoiceBegin: int64
        /// The dry samples, one for each frame of the block.
        VoiceDry: float32[]
        /// The motion of the source over the block, in order from its first frame.
        VoiceMotion: MotionSegment list
    }

/// <summary>
/// A voice slot of a block.
/// </summary>
/// <remarks>
/// Silent: nothing sounds in the slot this block and the renderer drops the slot's memory at the block's first frame, so
/// a producer that wants the tail of a voice's ears played out keeps the slot Sounding, with zeros and its last motion, for
/// the longest delay (the renderer's capacity) after the voice ended.
/// </remarks>
type DrySlot =
    | Silent
    | Sounding of Voice

/// <summary>
/// Why a block is refused.
/// </summary>
type BlockFault =
    | NoFrames
    | DryLengthDiffers of slot: int * expected: int * found: int
    | SegmentWithoutFrames of slot: int * segment: int
    | MotionDoesNotCoverBlock of slot: int * covered: int * expected: int

/// <summary>
/// The dry voices of a stretch of the sample clock and the motion of their sources: what the late stage renders against the listener's trajectory, for headphones and loudspeakers alike.
/// </summary>
/// <remarks>
/// Private representation, one maker, which checks what the renderer relies on: at least one frame, every Sounding voice has
/// one dry sample per frame, and its segments have frames and add up to the block.
/// </remarks>
[<NoEquality; NoComparison>]
type DryBlock =
    private
        {
            /// The number of frames.
            BlockFrames: int
            /// The first frame on the sample clock.
            BlockFirst: int64
            /// The slots in order.
            BlockSlots: DrySlot[]
        }

module SourceRamp =

    /// <summary>
    /// A source that stays where it is.
    /// </summary>
    /// <param name="point">The position.</param>
    /// <returns>The ramp.</returns>
    let held point =
        { RampStart = 0L
          RampEnd = 1L
          RampFrom = point
          RampTo = point }

    /// <summary>
    /// A source that moves in a straight line at a constant speed between two samples and stays at the end.
    /// </summary>
    /// <param name="start">The sample the movement starts at.</param>
    /// <param name="ending">The sample it ends at, after the start.</param>
    /// <param name="fromPoint">Where the source is up to the start.</param>
    /// <param name="toPoint">Where it is from the end.</param>
    /// <returns>The ramp, or the end not after the start.</returns>
    let between start ending fromPoint toPoint =
        if ending > start then
            Ok
                { RampStart = start
                  RampEnd = ending
                  RampFrom = fromPoint
                  RampTo = toPoint }
        else
            Error(RampEndsBeforeItStarts(start, ending))

    /// <summary>
    /// The position of a source at a sample.
    /// </summary>
    /// <param name="ramp">The ramp.</param>
    /// <param name="sample">The sample on the absolute clock.</param>
    /// <returns>The three coordinates.</returns>
    let positionAt ramp sample =
        let (Point.Axes(fx, fy, fz)) = ramp.RampFrom
        let (Point.Axes(tx, ty, tz)) = ramp.RampTo

        if sample <= ramp.RampStart then
            struct (fx, fy, fz)
        elif sample >= ramp.RampEnd then
            struct (tx, ty, tz)
        else
            let along = float (sample - ramp.RampStart) / float (ramp.RampEnd - ramp.RampStart)
            struct (fx + (tx - fx) * along, fy + (ty - fy) * along, fz + (tz - fz) * along)

module DryBlock =

    /// <summary>
    /// Checks one voice of a slot.
    /// </summary>
    /// <param name="frames">The block's frames.</param>
    /// <param name="slot">The slot's number.</param>
    /// <param name="voice">The voice.</param>
    /// <returns>Nothing wrong, or the first fault.</returns>
    let private fault frames slot voice =
        let lengths = voice.VoiceMotion |> List.map _.SegmentLength
        let covered = List.sum lengths

        if Array.length voice.VoiceDry <> frames then
            Some(DryLengthDiffers(slot, frames, Array.length voice.VoiceDry))
        else
            match List.tryFindIndex (fun length -> length < 1) lengths with
            | Some segment -> Some(SegmentWithoutFrames(slot, segment))
            | None when covered <> frames -> Some(MotionDoesNotCoverBlock(slot, covered, frames))
            | None -> None

    /// <summary>
    /// Makes a block.
    /// </summary>
    /// <param name="frames">The number of frames, at least one.</param>
    /// <param name="first">The first frame on the sample clock.</param>
    /// <param name="slots">The slots in order.</param>
    /// <returns>The block, or the first fault.</returns>
    let create frames first slots =
        if frames < 1 then
            Error NoFrames
        else
            let faults =
                slots
                |> List.mapi (fun slot content ->
                    match content with
                    | Silent -> None
                    | Sounding voice -> fault frames slot voice)
                |> List.choose id

            match faults with
            | refused :: _ ->
                Error refused
            | [] ->
                Ok
                    { BlockFrames = frames
                      BlockFirst = first
                      BlockSlots = Array.ofList slots }

    /// <summary>
    /// The number of frames of a block.
    /// </summary>
    /// <param name="block">The block.</param>
    /// <returns>The frames.</returns>
    let frames block = block.BlockFrames

    /// <summary>
    /// The first frame of a block on the sample clock.
    /// </summary>
    /// <param name="block">The block.</param>
    /// <returns>The frame.</returns>
    let first block = block.BlockFirst

    /// <summary>
    /// The slots of a block in order.
    /// </summary>
    /// <param name="block">The block.</param>
    /// <returns>The slots, which the caller does not change.</returns>
    let slots block = block.BlockSlots
