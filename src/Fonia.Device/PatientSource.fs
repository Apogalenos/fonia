namespace Fonia.Device

open System

/// <summary>
/// What a source waits on when the device has time to spare: the frames made and not yet taken, and what the device still holds.
/// </summary>
[<NoEquality; NoComparison>]
type Waiting =
    {
        /// The frames made and not yet taken, or the largest 32-bit integer when no more can be made before some are taken.
        Ready: unit -> int
        /// Whether no more frames will be made.
        Ended: unit -> bool
        /// What the device holds now.
        Holds: unit -> Ahead
        /// The frames the device must still have to play for the source to wait.
        Reserve: int
        /// The most frames taken at a time, no more than can be made ahead.
        Portion: int
        /// The source behind.
        Behind: IFrameSource
        /// The samples of a frame.
        WaitingChannels: int
    }

module PatientSource =

    /// <summary>
    /// Waits until the frames wanted are made, no more will be made, or the device has only its reserve left.
    /// </summary>
    /// <param name="pause">Waits a little.</param>
    /// <param name="waiting">What is waited on.</param>
    /// <param name="wanted">The frames wanted.</param>
    [<TailCall>]
    let rec private await pause waiting wanted =
        match waiting.Ready() >= wanted || waiting.Ended() with
        | true -> ()
        | false ->
            match waiting.Holds() with
            | PlaysAsAsked -> ()
            | PlaysAhead(_, _, spare, _) when spare <= waiting.Reserve -> ()
            | PlaysAhead _ ->
                pause ()
                await pause waiting wanted

    /// <summary>
    /// Fills a block portion by portion, waiting before each, until it is full or a portion comes back short.
    /// </summary>
    /// <param name="pause">Waits a little.</param>
    /// <param name="waiting">What is waited on.</param>
    /// <param name="target">The block lent.</param>
    /// <param name="given">The frames filled so far.</param>
    /// <returns>The frames filled.</returns>
    [<TailCall>]
    let rec private portions pause waiting (target: Span<float32>) given =
        match min waiting.Portion (target.Length / waiting.WaitingChannels - given) with
        | 0 -> given
        | wanted ->
            await pause waiting wanted
            let got = waiting.Behind.Fill(target.Slice(given * waiting.WaitingChannels, wanted * waiting.WaitingChannels))

            match got < wanted with
            | true -> given + got
            | false -> portions pause waiting target (given + got)

    /// <summary>
    /// A source that, for a device that plays ahead, waits for frames not yet made while the device has time to spare, and for any other device is the source behind.
    /// </summary>
    /// <param name="pause">Waits a little.</param>
    /// <param name="waiting">What is waited on.</param>
    /// <returns>The source.</returns>
    /// <remarks>
    /// After a hold-up a device that plays ahead asks for many blocks at once, more than has been made. To answer with silence then would put a gap into sound that has none: the system still has some to play. The wait ends when the device is down to its reserve, so a sound that is truly late is a short block and counted, as before. The thread that waits is never one the hardware waits for.
    /// </remarks>
    let over pause waiting =
        { new IFrameSource with
            /// <summary>Fills the block, waiting where the device allows it.</summary>
            /// <param name="target">The block lent.</param>
            /// <returns>The frames given.</returns>
            member _.Fill target =
                match waiting.Holds() with
                | PlaysAsAsked -> waiting.Behind.Fill target
                | PlaysAhead _ -> portions pause waiting target 0 }
