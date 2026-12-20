namespace Fonia.Device

open System.Threading

/// <summary>
/// What a mailbox holds: the items posted so far, the latest first, or the end of its life.
/// </summary>
type Box<'item> =
    | Open of items: 'item list
    | Shut

/// <summary>
/// The place through which values cross from one thread to another with no lock: events to the render thread, journals back to the caller.
/// </summary>
/// <remarks>
/// One cell holds an immutable value (Box), and every change of it is one compare-and-exchange or one exchange, so an
/// item is taken by exactly one taker and nothing is read that was not removed in the same step. The allocation is the
/// poster's: one cons cell for each post, which is the render thread's own when it posts a journal (one cell for each
/// turn that recorded something, nothing for a turn that did not). A take from an empty box allocates nothing. Items
/// come out in the order they were posted, which is the order the posts were made in; two posters racing are ordered by
/// who won, so the engine, which orders events by sample and sequence number, and not the mailbox, decides what
/// happens first. A shut mailbox refuses every post, which is how a stopped player refuses a send.
/// </remarks>
[<NoEquality; NoComparison>]
type Mailbox<'item> =
    private
        {
            /// <summary>The one cell, changed only by compare-and-exchange or exchange.</summary>
            Cell: Box<'item> ref
        }

module Mailbox =

    /// <summary>
    /// Makes an empty open mailbox.
    /// </summary>
    /// <returns>The mailbox.</returns>
    let make () = { Cell = ref (Open []) }

    /// <summary>
    /// Leaves one item in a mailbox.
    /// </summary>
    /// <param name="item">The item.</param>
    /// <param name="mailbox">The mailbox.</param>
    /// <returns>True when the item was left; false when the mailbox is shut and nothing was left.</returns>
    let rec post item mailbox =
        match Volatile.Read(&mailbox.Cell.contents) with
        | Shut -> false
        | Open held as seen ->
            match obj.ReferenceEquals(Interlocked.CompareExchange(&mailbox.Cell.contents, Open(item :: held), seen), seen) with
            | true -> true
            | false -> post item mailbox

    /// <summary>
    /// The items of a box, oldest first.
    /// </summary>
    /// <param name="held">The items, latest first.</param>
    /// <returns>The items, oldest first.</returns>
    let private oldestFirst held =
        match held with
        | [] -> []
        | _ -> List.rev held

    /// <summary>
    /// Takes every item left, leaving the mailbox open and empty.
    /// </summary>
    /// <param name="mailbox">The mailbox.</param>
    /// <returns>The items, in the order they were posted; none when the mailbox is empty or shut.</returns>
    let rec takeAll mailbox =
        match Volatile.Read(&mailbox.Cell.contents) with
        | Shut -> []
        | Open [] -> []
        | Open held as seen ->
            match obj.ReferenceEquals(Interlocked.CompareExchange(&mailbox.Cell.contents, Open [], seen), seen) with
            | true -> oldestFirst held
            | false -> takeAll mailbox

    /// <summary>
    /// Shuts a mailbox for good and takes what it held.
    /// </summary>
    /// <param name="mailbox">The mailbox.</param>
    /// <returns>The items left, in the order they were posted, the first time; none after that.</returns>
    let shut mailbox =
        match Interlocked.Exchange(&mailbox.Cell.contents, Shut) with
        | Shut -> None
        | Open held -> Some(oldestFirst held)
