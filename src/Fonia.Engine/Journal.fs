namespace Fonia.Engine

/// <summary>
/// One thing a call recorded.
/// </summary>
/// <remarks>
/// The reason of a refusal is a type of the caller (the engine's own union of reasons, of which the voice table's
/// Refusal is the part that depends on it). A steal is its own entry: it follows from the events, so a replay does not
/// feed it back. An admission of definitions is one entry, or one refusal naming the first key that was the cause; neither is an event, so a replay does not feed them back, and a replay is given the definitions the journal names.
/// </remarks>
type Entry<'definition, 'reason> =
    | Applied of applied: Landed<'definition>
    | Refused of refused: Landed<'definition> * reason: 'reason
    | Stole of sequence: int64 * steal: Steal
    | Admitted of definitions: 'definition list
    | AdmissionRefused of definition: 'definition
    | Withdrew of sequence: int64 * dropped: Scheduled<'definition> list

/// <summary>
/// What a call recorded, in the order it happened.
/// </summary>
type Journal<'definition, 'reason> =
    {
        /// <summary>The entries in order; an applied event shows the sample it was asked for and its effective one.</summary>
        Entries: Entry<'definition, 'reason> list
    }

module Journal =

    let empty = { Entries = [] }

    /// <summary>
    /// Adds an entry after the others.
    /// </summary>
    /// <param name="entry">The entry.</param>
    /// <param name="journal">The journal.</param>
    /// <returns>The journal with the entry last.</returns>
    let add entry journal = { Entries = journal.Entries @ [ entry ] }

    /// <summary>
    /// Puts one journal after another.
    /// </summary>
    /// <param name="first">The journal that happened first.</param>
    /// <param name="second">The journal that happened after it.</param>
    /// <returns>Both, in order.</returns>
    let join first second = { Entries = first.Entries @ second.Entries }

    /// <summary>
    /// The journal of the events a span applied, each as applied at its effective sample.
    /// </summary>
    /// <param name="cuts">The cuts of a span.</param>
    /// <returns>The entries in order, stretch by stretch.</returns>
    let ofCuts cuts =
        { Entries =
            cuts.Stretches
            |> List.collect (fun stretch -> stretch.Applied |> List.map Entry.Applied) }

    /// <summary>
    /// The events a journal applied, in order.
    /// </summary>
    /// <param name="journal">The journal.</param>
    /// <returns>The events, each stamped with its effective sample (the sample asked for is in the entry).</returns>
    let applied journal =
        journal.Entries
        |> List.choose (function
            | Entry.Applied landed -> Some landed.Effective
            | Entry.Refused(_, _) -> None
            | Entry.Stole(_, _) -> None
            | Entry.Admitted _ -> None
            | Entry.AdmissionRefused _ -> None
            | Entry.Withdrew(_, _) -> None)

    /// <summary>
    /// The events to feed back to replay a journal: every one it applied or refused, at its recorded effective sample.
    /// </summary>
    /// <param name="journal">The journal.</param>
    /// <returns>The pending events.</returns>
    let replay journal =
        journal.Entries
        |> List.choose (function
            | Entry.Applied landed -> Some landed.Effective
            | Entry.Refused(landed, _) -> Some landed.Effective
            | Entry.Stole(_, _) -> None
            | Entry.Admitted _ -> None
            | Entry.AdmissionRefused _ -> None
            | Entry.Withdrew(_, _) -> None)
        |> Pending.ofList

    /// <summary>
    /// The steals a journal recorded, in order, each with the sequence number of the start that made it.
    /// </summary>
    /// <param name="journal">The journal.</param>
    /// <returns>The steals.</returns>
    let steals journal =
        journal.Entries
        |> List.choose (function
            | Entry.Stole(sequence, steal) -> Some(sequence, steal)
            | Entry.Applied _ -> None
            | Entry.Refused(_, _) -> None
            | Entry.Admitted _ -> None
            | Entry.AdmissionRefused _ -> None
            | Entry.Withdrew(_, _) -> None)

    /// <summary>
    /// The events a journal refused, in order, each with the reason.
    /// </summary>
    /// <param name="journal">The journal.</param>
    /// <returns>The refused events as they were scheduled, and why each was refused.</returns>
    let refusals journal =
        journal.Entries
        |> List.choose (function
            | Entry.Refused(landed, reason) -> Some(landed.Effective, reason)
            | Entry.Applied _ -> None
            | Entry.Stole(_, _) -> None
            | Entry.Admitted _ -> None
            | Entry.AdmissionRefused _ -> None
            | Entry.Withdrew(_, _) -> None)

    /// <summary>
    /// The definitions a journal admitted, in order, one list for each admission.
    /// </summary>
    /// <param name="journal">The journal.</param>
    /// <returns>The keys of each admission that was made.</returns>
    let admissions journal =
        journal.Entries
        |> List.choose (function
            | Entry.Admitted keys -> Some keys
            | Entry.Applied _ -> None
            | Entry.Refused(_, _) -> None
            | Entry.Stole(_, _) -> None
            | Entry.AdmissionRefused _ -> None
            | Entry.Withdrew(_, _) -> None)

    /// <summary>
    /// The admissions a journal refused, in order.
    /// </summary>
    /// <param name="journal">The journal.</param>
    /// <returns>The first key of each refused admission that was the cause.</returns>
    let admissionRefusals journal =
        journal.Entries
        |> List.choose (function
            | Entry.AdmissionRefused key -> Some key
            | Entry.Applied _ -> None
            | Entry.Refused(_, _) -> None
            | Entry.Stole(_, _) -> None
            | Entry.Admitted _ -> None
            | Entry.Withdrew(_, _) -> None)

    /// <summary>
    /// The withdrawals a journal recorded, in order.
    /// </summary>
    /// <param name="journal">The journal.</param>
    /// <returns>The sequence number of each withdrawal and the events it dropped.</returns>
    let withdrawals journal =
        journal.Entries
        |> List.choose (function
            | Entry.Withdrew(sequence, dropped) -> Some(sequence, dropped)
            | Entry.Applied _ -> None
            | Entry.Refused(_, _) -> None
            | Entry.Stole(_, _) -> None
            | Entry.Admitted _ -> None
            | Entry.AdmissionRefused _ -> None)
