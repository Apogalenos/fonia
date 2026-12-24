namespace Fonia.Device.Linux

open System
open System.Diagnostics
open System.Threading
open Fonia.Device

/// <summary>
/// What a stream asked to hold sound ahead tells of it: the cells, and the frames the server keeps it at.
/// </summary>
type Handing =
    {
        /// What is told of the sound handed over.
        Told: AheadCells
        /// The frames the server keeps the stream at: those asked until the stream is made, then those granted.
        Kept: int ref
    }

module Handing =

    /// <summary>
    /// What a stream tells, for the buffering asked of it.
    /// </summary>
    /// <param name="rate">The stream's rate.</param>
    /// <param name="channels">The stream's channels.</param>
    /// <param name="buffer">The buffer asked for.</param>
    /// <returns>Nothing for a stream that leaves the buffer to the server.</returns>
    let forBuffer rate channels buffer =
        match buffer.TargetBytes with
        | None -> ValueNone
        | Some bytes ->
            ValueSome
                { Told = AheadCells.make rate
                  Kept = ref (bytes / (4 * channels)) }

    /// <summary>
    /// A source that tells what it hands to a server that asks for as much as brings the stream back to its length.
    /// </summary>
    /// <param name="handing">What the stream tells.</param>
    /// <param name="pulled">The source behind and the channels of a frame.</param>
    /// <returns>The source.</returns>
    /// <remarks>
    /// The server says nothing of what is left when it asks, but it asks for what is missing: the rest is what is left. It runs on the library's thread and allocates nothing.
    /// </remarks>
    let telling handing pulled =
        { new IFrameSource with
            /// <summary>Says how long the stream lasts, asks the source, and says what was handed over.</summary>
            /// <param name="target">The span lent.</param>
            /// <returns>The frames the source gave.</returns>
            member _.Fill target =
                let now = Stopwatch.GetTimestamp()
                let asked = target.Length / pulled.PulledChannels
                let left = max 0 (Volatile.Read(&handing.Kept.contents) - asked)

                match AheadCells.read handing.Told now with
                | PlaysAsAsked
                | PlaysAhead(_, _, Int32.MaxValue, _) -> ()
                | PlaysAhead _ -> AheadCells.lasts handing.Told now left

                let given = max 0 (min asked (pulled.PulledSource.Fill target))
                AheadCells.lasts handing.Told now (left + asked)
                AheadCells.handed handing.Told given asked
                given }
