namespace Fonia.Device.Browser

/// <summary>
/// How the frames reach the worklet.
/// </summary>
type Delivery =
    | SharedRing
    | Messages

/// <summary>
/// The size of the ring the worklet drains: how many frames it holds and how many channels a frame has.
/// </summary>
type RingShape =
    {
        /// The frames the ring holds.
        Frames: int
        /// The channels of a frame, interleaved.
        Channels: int
    }

/// <summary>
/// Why a ring shape was refused.
/// </summary>
type ShapeFault =
    | FramesNotPositive of frames: int
    | ChannelsNotPositive of channels: int
    | TooLarge of frames: int * channels: int

module Protocol =

    let version = 1
    let versionSlot = 0
    let writeSlot = 1
    let readSlot = 2
    let underrunSlot = 3
    let framesSlot = 4
    let channelsSlot = 5
    let headerWords = 8
    let headerBytes = 4 * headerWords
    let longestFrames = 1 <<< 24

    /// <summary>
    /// Makes a ring shape, or says why not.
    /// </summary>
    /// <param name="frames">The frames the ring holds.</param>
    /// <param name="channels">The channels of a frame.</param>
    /// <returns>The shape, or the fault.</returns>
    let shape frames channels =
        match frames, channels with
        | _ when frames < 1 -> Error(FramesNotPositive frames)
        | _ when channels < 1 -> Error(ChannelsNotPositive channels)
        | _ when frames > longestFrames || int64 frames * int64 channels > int64 (1 <<< 27) -> Error(TooLarge(frames, channels))
        | _ -> Ok { Frames = frames; Channels = channels }

    /// <summary>
    /// The frames between two indices of the ring, from the one behind to the one ahead.
    /// </summary>
    /// <param name="ring">The ring's shape.</param>
    /// <param name="ahead">The index ahead, from zero to twice the frames less one.</param>
    /// <param name="behind">The index behind.</param>
    /// <returns>The frames, from zero to the ring's frames.</returns>
    let fill ring ahead behind =
        match ahead - behind with
        | difference when difference < 0 -> difference + 2 * ring.Frames
        | difference -> difference

    /// <summary>
    /// The frames the writer can write.
    /// </summary>
    /// <param name="ring">The ring's shape.</param>
    /// <param name="write">The write index.</param>
    /// <param name="read">The read index.</param>
    /// <returns>The free frames.</returns>
    let free ring write read = ring.Frames - fill ring write read

    /// <summary>
    /// An index moved on by some frames.
    /// </summary>
    /// <param name="ring">The ring's shape.</param>
    /// <param name="index">The index.</param>
    /// <param name="count">The frames, not more than the ring's.</param>
    /// <returns>The new index, modulo twice the frames.</returns>
    let advance ring index count =
        match index + count - 2 * ring.Frames with
        | wrapped when wrapped >= 0 -> wrapped
        | _ -> index + count

    /// <summary>
    /// The frame an index names: the index modulo the frames.
    /// </summary>
    /// <param name="ring">The ring's shape.</param>
    /// <param name="index">The index.</param>
    /// <returns>The frame position in the storage.</returns>
    let slot ring index =
        match index - ring.Frames with
        | beyond when beyond >= 0 -> beyond
        | _ -> index

    /// <summary>
    /// The frames of a write that fit before the end of the storage.
    /// </summary>
    /// <param name="ring">The ring's shape.</param>
    /// <param name="index">The write index.</param>
    /// <param name="count">The frames to write.</param>
    /// <returns>The frames of the first part; the rest of the write starts at the storage's first frame.</returns>
    let firstPart ring index count = min count (ring.Frames - slot ring index)
