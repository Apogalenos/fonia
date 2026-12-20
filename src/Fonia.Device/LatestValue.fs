namespace Fonia.Device

open System.Threading

/// <summary>
/// The cell through which the latest of a series of immutable values crosses from the host's threads to the device's callback: one reference, read by a volatile read and replaced by compare-and-exchange.
/// </summary>
/// <remarks>
/// The writers are serialised by compare-and-exchange: a writer reads the value, computes the next from it by a pure function and swaps it in only if the cell still holds the value it read, else it computes again from the new one. So any number of host threads may write and no value is ever lost or torn; the reader takes whatever was last swapped in and never waits. The allocation is the writer's.
/// </remarks>
type LatestValue<'T when 'T: not struct> =
    {
        /// <summary>The reference to the latest value.</summary>
        LatestCell: 'T ref
    }

/// <summary>
/// The number of frames the device has played, as a 64-bit integer that cannot tear on a 32-bit target: written by the device's thread only, read by any.
/// </summary>
type PlayedFrames =
    {
        /// <summary>The count.</summary>
        PlayedCell: int64 ref
    }

module LatestValue =

    /// <summary>
    /// Makes a cell holding a value.
    /// </summary>
    /// <param name="value">The value it holds at first.</param>
    /// <returns>The cell.</returns>
    let make value = { LatestCell = ref value }

    /// <summary>
    /// The value the cell holds now.
    /// </summary>
    /// <param name="cell">The cell.</param>
    /// <returns>The value; nothing is allocated and nothing waits.</returns>
    let read cell = Volatile.Read(&cell.LatestCell.contents)

    /// <summary>
    /// Replaces the value by one computed from it, again from the new value if another writer got in first.
    /// </summary>
    /// <param name="cell">The cell.</param>
    /// <param name="change">The pure function from the value to the next one, or why not; it may run more than once.</param>
    /// <returns>The value now in the cell, or why the change was refused.</returns>
    [<TailCall>]
    let rec update cell change =
        let current = read cell

        match change current with
        | Error fault -> Error fault
        | Ok next ->
            match obj.ReferenceEquals(Interlocked.CompareExchange<_>(&cell.LatestCell.contents, next, current), current) with
            | true -> Ok next
            | false -> update cell change

module PlayedFrames =

    /// <summary>
    /// Makes a count that starts at a frame.
    /// </summary>
    /// <param name="first">The sample position of the first frame to be played.</param>
    /// <returns>The count.</returns>
    let make first = { PlayedCell = ref first }

    /// <summary>
    /// The sample position of the next frame to be played, read so that it cannot tear.
    /// </summary>
    /// <param name="played">The count.</param>
    /// <returns>The position.</returns>
    let read played = Interlocked.Read(&played.PlayedCell.contents)

    /// <summary>
    /// Adds the frames a callback played; called by the device's thread only.
    /// </summary>
    /// <param name="played">The count.</param>
    /// <param name="frames">The real frames the callback gave.</param>
    let add played frames = Interlocked.Add(&played.PlayedCell.contents, int64 frames) |> ignore
