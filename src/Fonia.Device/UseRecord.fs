namespace Fonia.Device

open System.Threading

/// <summary>
/// The record of which version of the listener's trajectory each of the device's callbacks used, with the frames it played, in arrays made once with a stated capacity.
/// </summary>
/// <remarks>
/// Written by the device's thread only, each entry before the count that publishes it by a volatile write, so a reader that reads the count first sees whole entries. When the capacity is reached the record stops recording and raises a flag that the host can read; it never allocates, blocks or overwrites.
/// </remarks>
type UseRecord =
    {
        /// The number of the version each callback used.
        UsedVersions: int[]
        /// The sample position of the first frame each callback played.
        UsedFirsts: int64[]
        /// The real frames each callback played.
        UsedFrames: int[]
        /// How many entries are written.
        UsedCount: int ref
        /// One once a callback found the record full.
        UsedOverflow: int ref
    }

module UseRecord =

    /// <summary>
    /// Makes an empty record.
    /// </summary>
    /// <param name="capacity">The callbacks it can hold, at least one.</param>
    /// <returns>The record.</returns>
    let make capacity =
        let length = max 1 capacity

        { UsedVersions = Array.zeroCreate length
          UsedFirsts = Array.zeroCreate length
          UsedFrames = Array.zeroCreate length
          UsedCount = ref 0
          UsedOverflow = ref 0 }

    /// <summary>
    /// Records one callback; called by the device's thread only.
    /// </summary>
    /// <param name="record">The record.</param>
    /// <param name="version">The number of the version the callback used.</param>
    /// <param name="first">The sample position of the callback's first frame.</param>
    /// <param name="frames">The real frames the callback played.</param>
    let add record version first frames =
        let count = record.UsedCount.Value

        match count < Array.length record.UsedVersions with
        | true ->
            record.UsedVersions[count] <- version
            record.UsedFirsts[count] <- first
            record.UsedFrames[count] <- frames
            Volatile.Write(&record.UsedCount.contents, count + 1)
        | false -> Volatile.Write(&record.UsedOverflow.contents, 1)

    /// <summary>
    /// Whether a callback found the record full, so that the record no longer holds every callback.
    /// </summary>
    /// <param name="record">The record.</param>
    /// <returns>True once the capacity was reached and a callback was not recorded.</returns>
    let overflowed record = Volatile.Read(&record.UsedOverflow.contents) = 1

    /// <summary>
    /// The callbacks recorded so far, oldest first.
    /// </summary>
    /// <param name="record">The record.</param>
    /// <returns>For each callback the version it used, its first frame and the real frames it played.</returns>
    /// <remarks>Allocates: for the host and for tests.</remarks>
    let entries record =
        let count = Volatile.Read(&record.UsedCount.contents)
        List.init count (fun index -> record.UsedVersions[index], record.UsedFirsts[index], record.UsedFrames[index])
