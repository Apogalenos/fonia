namespace Fonia.Device

/// <summary>
/// The means a platform gives a thread that makes sound to run ahead of ordinary threads: called on that thread, and used by one thread only.
/// </summary>
[<NoEquality; NoComparison>]
type Urgency =
    {
        /// Asks the system to run the calling thread ahead of ordinary ones; false when it does not, in which case the thread goes on as it was.
        Raise: unit -> bool
        /// Gives the calling thread back its ordinary place.
        Lower: unit -> unit
        /// The milliseconds of a clock that never goes back.
        Milliseconds: unit -> int64
    }

/// <summary>
/// Where a thread stands with its urgency: never given any, running ahead of others and since when it has worked without a rest, or back in its ordinary place until it next rests.
/// </summary>
[<Struct>]
type Hurry =
    | Ordinary
    | Urgent of since: int64
    | Eased

module Urgency =

    [<Literal>]
    let longestRun = 100L

    let none =
        { Raise = fun () -> false
          Lower = ignore
          Milliseconds = fun () -> 0L }

    /// <summary>
    /// Asks for the urgency at the beginning of a thread, or again after it had to give it back.
    /// </summary>
    /// <param name="urgency">The platform's means.</param>
    /// <returns>Where the thread stands.</returns>
    let enter urgency =
        match urgency.Raise() with
        | true -> Urgent(urgency.Milliseconds())
        | false -> Ordinary

    /// <summary>
    /// Where a thread stands after a turn of its work.
    /// </summary>
    /// <param name="urgency">The platform's means.</param>
    /// <param name="rested">Whether the turn found nothing to do and the thread slept.</param>
    /// <param name="hurry">Where it stood before.</param>
    /// <returns>Where it stands now.</returns>
    /// <remarks>
    /// A thread that runs ahead of others and never sleeps would hold a processor against everything else on the machine: macOS was seen to leave such a thread at its priority for four seconds. A thread that has worked for a tenth of a second without a rest is making sound no faster than it is played, so its priority does no good; it is given back until the thread rests again.
    /// </remarks>
    let turned urgency rested hurry =
        match hurry, rested with
        | Ordinary, _ -> Ordinary
        | Urgent _, true -> Urgent(urgency.Milliseconds())
        | Urgent since, false ->
            match urgency.Milliseconds() - since > longestRun with
            | true ->
                urgency.Lower()
                Eased
            | false -> hurry
        | Eased, true -> enter urgency
        | Eased, false -> Eased

    /// <summary>
    /// Gives the urgency back at the end of a thread.
    /// </summary>
    /// <param name="urgency">The platform's means.</param>
    /// <param name="hurry">Where the thread stands.</param>
    let leave urgency hurry =
        match hurry with
        | Urgent _ -> urgency.Lower()
        | Ordinary
        | Eased -> ()
