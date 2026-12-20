namespace Fonia.Device

open System.Threading
open Fonia.Place

/// <summary>
/// What the host asks of the loudspeaker stage: a new arrangement of the same channels and the frames over which the old and the new cross.
/// </summary>
[<NoEquality; NoComparison>]
type LayoutRequest =
    {
        /// <summary>The number of the request, from one; zero is the state before any request.</summary>
        RequestNumber: int
        /// <summary>The arrangement asked for; nothing before any request.</summary>
        RequestArrangement: Arrangement voption
        /// <summary>The frames of the fade.</summary>
        RequestFade: int
    }

/// <summary>
/// What the device's stage tells the host of the requests: the last it dealt with together with whether a crossing is in progress, in one cell, and a record of when each began, in arrays made once.
/// </summary>
/// <remarks>
/// Written by the device's thread only, each entry before the volatile write of the count that publishes it; read by any thread by volatile reads. The number of the last request dealt with and whether a crossing is in progress are the two halves of one 64-bit value (the number shifted left by one, the crossing in the lowest bit), so that one read gives both facts and a host can never see the one without the other. When the record is full it stops recording and the request is still dealt with.
/// </remarks>
type LayoutProgress =
    {
        /// <summary>The number of the last request the stage dealt with, shifted left by one, and one in the lowest bit while a crossing is in progress.</summary>
        ProgressState: int64 ref
        /// <summary>The number of each request recorded.</summary>
        ProgressNumbers: int[]
        /// <summary>The first frame of each change, or minus one for a request the renderer refused.</summary>
        ProgressFrames: int64[]
        /// <summary>How many entries are written.</summary>
        ProgressCount: int ref
    }

module LayoutRequest =

    /// <summary>
    /// The state before any request.
    /// </summary>
    /// <returns>Request number zero.</returns>
    let none () =
        { RequestNumber = 0
          RequestArrangement = ValueNone
          RequestFade = 0 }

module LayoutProgress =

    /// <summary>
    /// Makes the progress with room for a number of requests.
    /// </summary>
    /// <param name="capacity">The requests the record holds, at least one.</param>
    /// <returns>The progress, with nothing dealt with.</returns>
    let make capacity =
        let length = max 1 capacity

        { ProgressState = ref 0L
          ProgressNumbers = Array.zeroCreate length
          ProgressFrames = Array.zeroCreate length
          ProgressCount = ref 0 }

    /// <summary>
    /// The number of the last request the stage dealt with.
    /// </summary>
    /// <param name="progress">The progress.</param>
    /// <returns>The number.</returns>
    let applied progress = int (Volatile.Read(&progress.ProgressState.contents) >>> 1)

    /// <summary>
    /// Whether a crossing is in progress.
    /// </summary>
    /// <param name="progress">The progress.</param>
    /// <returns>True while the old and the new layout cross.</returns>
    let fading progress = Volatile.Read(&progress.ProgressState.contents) &&& 1L = 1L

    /// <summary>
    /// Whether a request is waiting for the stage or a crossing is in progress, so that another request must be refused.
    /// </summary>
    /// <param name="progress">The progress.</param>
    /// <param name="request">The request the cell holds now.</param>
    /// <returns>True while the stage has not dealt with the request or the old and the new layout cross.</returns>
    /// <remarks>One read of the one cell gives both facts, so a request cannot slip between the stage's dealing with the last and its noting of the crossing.</remarks>
    let occupied progress request =
        let state = Volatile.Read(&progress.ProgressState.contents)
        request.RequestNumber > int (state >>> 1) || state &&& 1L = 1L

    /// <summary>
    /// The value of the cell for a request number and a crossing.
    /// </summary>
    /// <param name="number">The number of the last request dealt with.</param>
    /// <param name="crossing">Whether a crossing is in progress.</param>
    /// <returns>The number shifted left by one with the crossing in the lowest bit.</returns>
    let private stateOf number crossing =
        (int64 number <<< 1) ||| (if crossing then 1L else 0L)

    /// <summary>
    /// Notes that the stage dealt with a request; called by the device's thread only.
    /// </summary>
    /// <param name="progress">The progress.</param>
    /// <param name="number">The request's number.</param>
    /// <param name="frame">The first frame of the change, or minus one when the renderer refused it.</param>
    /// <remarks>A change the renderer took is a crossing from this write on, in the same cell as the number; a refused one leaves the crossing as it was.</remarks>
    let dealt progress number frame =
        let count = progress.ProgressCount.Value

        match count < Array.length progress.ProgressNumbers with
        | true ->
            progress.ProgressNumbers[count] <- number
            progress.ProgressFrames[count] <- frame
            Volatile.Write(&progress.ProgressCount.contents, count + 1)
        | false -> ()

        Volatile.Write(&progress.ProgressState.contents, stateOf number (frame >= 0L || fading progress))

    /// <summary>
    /// Notes whether a crossing is in progress; called by the device's thread only.
    /// </summary>
    /// <param name="progress">The progress.</param>
    /// <param name="settled">Whether the layout is settled.</param>
    let settled progress settled =
        Volatile.Write(&progress.ProgressState.contents, stateOf (applied progress) (not settled))

    /// <summary>
    /// The requests dealt with so far, oldest first.
    /// </summary>
    /// <param name="progress">The progress.</param>
    /// <returns>For each the request's number and the first frame of the change, minus one for a refused one.</returns>
    /// <remarks>Allocates: for the host and for tests.</remarks>
    let entries progress =
        let count = Volatile.Read(&progress.ProgressCount.contents)
        List.init count (fun index -> progress.ProgressNumbers[index], progress.ProgressFrames[index])
