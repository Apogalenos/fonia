namespace Fonia.Device

open System.Threading
open Fonia.Primitives

/// <summary>
/// Where a player is: what has been rendered, what the device has taken, how much the ring can hold and the rate.
/// </summary>
/// <remarks>
/// A value read at one moment, never changing. Taken is read before Rendered, so Taken never exceeds Rendered; the device
/// may take more frames between the two reads, so Rendered may exceed Taken by more than the ring by the frames taken in
/// between, never by more than that. Rendered less Taken is the sound waiting in the ring (the queue, for a player of
/// placed sound). Taken counts the frames of sound the device's callback received: a callback the ring could not fill takes
/// fewer frames and the silence it was given is not counted.
/// </remarks>
[<Struct>]
type PlayerClock =
    {
        /// <summary>The engine's clock after the last turn: the first sample not yet rendered; an event for an earlier sample is late.</summary>
        ClockRendered: int64<sample>
        /// <summary>The first sample the device has not yet taken: the samples before it have been handed to the device.</summary>
        ClockTaken: int64<sample>
        /// <summary>The frames the ring holds, or the queue for a player of placed sound.</summary>
        ClockRing: int
        /// <summary>The rate in hertz the player renders at.</summary>
        ClockHertz: int
    }

/// <summary>
/// A count of frames that one thread writes and any thread reads, as a 64-bit integer that cannot tear on a 32-bit target.
/// </summary>
type FrameCell =
    {
        /// <summary>The count.</summary>
        FrameCount: int64 ref
    }

module FrameCell =

    /// <summary>
    /// Makes a cell holding a count.
    /// </summary>
    /// <param name="first">The count at first.</param>
    /// <returns>The cell.</returns>
    let make first = { FrameCount = ref first }

    /// <summary>
    /// The count, read so that it cannot tear.
    /// </summary>
    /// <param name="cell">The cell.</param>
    /// <returns>The count.</returns>
    let read cell = Interlocked.Read(&cell.FrameCount.contents)

    /// <summary>
    /// Replaces the count; called by the one thread that owns the cell.
    /// </summary>
    /// <param name="cell">The cell.</param>
    /// <param name="count">The new count.</param>
    let write cell count = Interlocked.Exchange(&cell.FrameCount.contents, count) |> ignore

module PlayerClock =

    /// <summary>
    /// The sound waiting between the render thread and the device.
    /// </summary>
    /// <param name="clock">The clock.</param>
    /// <returns>The frames rendered and not yet taken.</returns>
    let lead clock = clock.ClockRendered - clock.ClockTaken

    /// <summary>
    /// Whether an event for a sample is certain to be late.
    /// </summary>
    /// <param name="sample">The sample the event is for.</param>
    /// <param name="clock">The clock.</param>
    /// <returns>True when the sample is before the first sample not yet rendered, so the engine applies the event at that sample instead.</returns>
    let isLate sample clock = sample < clock.ClockRendered

    /// <summary>
    /// The first sample for which an event is certain to be on time, if it is sent within a number of frames of this reading.
    /// </summary>
    /// <param name="within">The frames the device may take between this reading and the send, zero or more.</param>
    /// <param name="clock">The clock.</param>
    /// <returns>The sample.</returns>
    /// <remarks>The render thread never has more than the ring ahead of the device, so when it picks the event up its clock is at most the device's position then plus the ring, and the device's position then is at most this reading's plus the frames it takes in the time the sender needs; the render thread's turn length does not enter, because the ring bounds it already.</remarks>
    let onTimeFrom within clock = clock.ClockTaken + int64 clock.ClockRing * 1L<sample> + int64 within * 1L<sample>
