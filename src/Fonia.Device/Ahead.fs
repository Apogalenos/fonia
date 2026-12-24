namespace Fonia.Device

open System
open System.Diagnostics
open System.Threading

/// <summary>
/// What a device holds of the sound it was handed, read at one moment.
/// </summary>
/// <remarks>
/// PlaysAsAsked: the device asks for each block as it plays it and holds nothing of its own beyond what its latency says. PlaysAhead: the device is handed sound before it is heard. Heard: the frames the source gave that have been heard, never fewer than an earlier reading. Queued: the frames handed and not yet heard, silence included. Spare: the frames that may still pass before the system has nothing left to play; the largest 32-bit integer while it has not begun to play, zero once it has stopped. Dry: how many times the system ran out since the device was opened, saturating.
/// </remarks>
[<Struct>]
type Ahead =
    | PlaysAsAsked
    | PlaysAhead of heard: int64 * queued: int * spare: int * dry: int

/// <summary>
/// The cells a device that plays ahead keeps: written by the thread that hands it sound, read by any.
/// </summary>
/// <remarks>
/// The moment the queue runs out is one 64-bit timestamp, so that a reader works out from one number and its own clock what has been heard since the last block was handed over. The writer publishes that moment before the frames given, and a reader reads the frames first, so a reading between the two is too early by a block and never too late; the most heard so far is kept, so that a reading never goes back.
/// </remarks>
type AheadCells =
    private
        {
            /// <summary>The rate in hertz.</summary>
            AheadHertz: int
            /// <summary>The timestamp at which the queue runs out, the largest 64-bit integer while the system has not begun to play, the smallest once it has stopped.</summary>
            RunsOut: int64 ref
            /// <summary>The frames before the end of the queue at which the system takes the last of it.</summary>
            Taking: int ref
            /// <summary>The frames the source gave.</summary>
            Gave: int64 ref
            /// <summary>The frames of silence at the end of the queue, after the last frame the source gave.</summary>
            Trailing: int64 ref
            /// <summary>The frames handed over since the last start, silence included.</summary>
            Handed: int64 ref
            /// <summary>The most frames heard at any reading.</summary>
            MostHeard: int64 ref
            /// <summary>The times the system ran out.</summary>
            RanOut: int ref
        }

module AheadCells =

    [<Literal>]
    let private NotYet = Int64.MaxValue

    [<Literal>]
    let private NoLonger = Int64.MinValue

    /// <summary>
    /// The cells of a device that has been handed nothing.
    /// </summary>
    /// <param name="hertz">The rate the device was granted.</param>
    /// <returns>The cells.</returns>
    let make hertz =
        { AheadHertz = hertz
          RunsOut = ref NoLonger
          Taking = ref 0
          Gave = ref 0L
          Trailing = ref 0L
          Handed = ref 0L
          MostHeard = ref 0L
          RanOut = ref 0 }

    /// <summary>
    /// Raises the most heard so far to a count, if it is higher.
    /// </summary>
    /// <param name="cells">The cells.</param>
    /// <param name="heard">The count.</param>
    /// <returns>The most heard, this count included.</returns>
    [<TailCall>]
    let rec private atLeast cells heard =
        let most = Interlocked.Read(&cells.MostHeard.contents)

        match heard > most with
        | false -> most
        | true ->
            match Interlocked.CompareExchange(&cells.MostHeard.contents, heard, most) = most with
            | true -> heard
            | false -> atLeast cells heard

    /// <summary>
    /// What the device holds at a moment.
    /// </summary>
    /// <param name="cells">The cells.</param>
    /// <param name="now">The moment, a timestamp of the stopwatch.</param>
    /// <returns>The reading; it allocates nothing.</returns>
    let read cells now =
        let gave = Interlocked.Read(&cells.Gave.contents)
        let trailing = Interlocked.Read(&cells.Trailing.contents)
        let dry = Volatile.Read(&cells.RanOut.contents)

        match Interlocked.Read(&cells.RunsOut.contents) with
        | NoLonger -> PlaysAhead(Interlocked.Read(&cells.MostHeard.contents), 0, 0, dry)
        | NotYet ->
            PlaysAhead(Interlocked.Read(&cells.MostHeard.contents), int (Interlocked.Read(&cells.Handed.contents)), Int32.MaxValue, dry)
        | runsOut ->
            let queued = max 0L (int64 (float (runsOut - now) * float cells.AheadHertz / float Stopwatch.Frequency))
            let heard = atLeast cells (gave - max 0L (queued - trailing))
            PlaysAhead(heard, int queued, max 0 (int queued - Volatile.Read(&cells.Taking.contents)), dry)

    /// <summary>
    /// Says that the device is about to be handed its first sound and does not play yet.
    /// </summary>
    /// <param name="cells">The cells.</param>
    let starting cells =
        Interlocked.Exchange(&cells.Handed.contents, 0L) |> ignore
        Interlocked.Exchange(&cells.RunsOut.contents, NotYet) |> ignore

    /// <summary>
    /// Says that the device has stopped, and that what it had not played will not be heard.
    /// </summary>
    /// <param name="cells">The cells.</param>
    /// <param name="now">The moment.</param>
    let stopped cells now =
        read cells now |> ignore
        Interlocked.Exchange(&cells.RunsOut.contents, NoLonger) |> ignore

    /// <summary>
    /// Says how long the queue lasts from a moment on, unless the device has stopped.
    /// </summary>
    /// <param name="cells">The cells.</param>
    /// <param name="now">The moment.</param>
    /// <param name="frames">The frames handed over and not yet heard then.</param>
    let lasts cells now frames =
        match Interlocked.Read(&cells.RunsOut.contents) with
        | NoLonger -> ()
        | before ->
            let runsOut = now + int64 (float frames * float Stopwatch.Frequency / float cells.AheadHertz)
            Interlocked.CompareExchange(&cells.RunsOut.contents, runsOut, before) |> ignore

    /// <summary>
    /// Says how far before the end of the queue the system takes the last of it.
    /// </summary>
    /// <param name="cells">The cells.</param>
    /// <param name="frames">The frames.</param>
    let taking cells frames =
        Volatile.Write(&cells.Taking.contents, frames)

    /// <summary>
    /// Counts a block handed over.
    /// </summary>
    /// <param name="cells">The cells.</param>
    /// <param name="given">The frames of it the source gave.</param>
    /// <param name="frames">The frames of the block; those the source did not give are silence.</param>
    let handed cells given frames =
        let trailing =
            match given with
            | 0 -> Interlocked.Read(&cells.Trailing.contents) + int64 frames
            | _ -> int64 (frames - given)

        Interlocked.Exchange(&cells.Trailing.contents, trailing) |> ignore
        Interlocked.Add(&cells.Handed.contents, int64 frames) |> ignore
        Interlocked.Add(&cells.Gave.contents, int64 given) |> ignore

    /// <summary>
    /// Counts one time that the system ran out of sound.
    /// </summary>
    /// <param name="cells">The cells.</param>
    let ranOut cells =
        match Volatile.Read(&cells.RanOut.contents) with
        | Int32.MaxValue -> ()
        | count -> Volatile.Write(&cells.RanOut.contents, count + 1)
