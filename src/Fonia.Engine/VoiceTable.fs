namespace Fonia.Engine

open System
open Fonia.Primitives

/// <summary>
/// Why a capacity is refused.
/// </summary>
type CapacityRefused = CapacityBelowOne of voices: int

/// <summary>
/// How many live instances (sounding or releasing) a voice table keeps, at least one.
/// </summary>
/// <remarks>Made only by Capacity.create. The table has twice as many slots: the other half is for stolen instances, which fade beside their replacements until their removal sample.</remarks>
type Capacity =
    private
        {
            /// <summary>The number of voices.</summary>
            VoiceTotal: int
        }

/// <summary>
/// Why the voice table refuses an operation; the table is then unchanged. These are the table's part of the journal's reasons (the specification's unknown-instance, duplicate-identity and not-sounding, and the seventh: every slot for a fading instance is taken).
/// </summary>
type Refusal =
    | UnknownInstance of instance: InstanceId
    | DuplicateInstance of instance: InstanceId
    | NotSounding of instance: InstanceId
    | GhostsFull of newcomer: InstanceId

/// <summary>
/// An instance taken from its place by a start: the victim fades and is removed at a known sample.
/// </summary>
type Steal =
    {
        /// <summary>The sample of the start that stole.</summary>
        StolenAt: int64<sample>
        /// <summary>The instance that was stolen.</summary>
        Victim: InstanceId
        /// <summary>The instance whose start stole it.</summary>
        Replacement: InstanceId
        /// <summary>The sample at which the victim is removed.</summary>
        RemovedAt: int64<sample>
    }

/// <summary>
/// The instances that sound, in a fixed number of slots, with a map from identity to slot and the order of mixing.
/// </summary>
/// <remarks>
/// Every change makes a new table with a new array; the old one is not touched. The map and the order are derived from
/// the slots by one function, so they always agree with them. The order of mixing is by start sample then identity,
/// never by slot or by the history of insertion.
/// </remarks>
type VoiceTable<'plan, 'state> =
    private
        {
            /// <summary>How many instances may sound or release.</summary>
            Voices: Capacity
            /// <summary>The release policy a steal's fade follows.</summary>
            StealFade: ReleasePolicy
            /// <summary>The slots; a free slot holds nothing.</summary>
            Slots: Instance<'plan, 'state> option array
            /// <summary>The slot of each identity.</summary>
            SlotOfIdentity: Map<InstanceId, int>
            /// <summary>The identities in the order of mixing.</summary>
            Mixing: InstanceId list
            /// <summary>How many instances have been started in it: the generation of the next one, kept in the value so that a snapshot and a replay agree.</summary>
            Starts: int
        }

module Capacity =

    /// <summary>
    /// Makes a capacity.
    /// </summary>
    /// <param name="voices">How many instances may sound or release, at least one.</param>
    /// <returns>The capacity, or why it is refused.</returns>
    let create voices =
        match voices < 1 with
        | true -> Error(CapacityBelowOne voices)
        | false -> Ok { VoiceTotal = voices }

    /// <summary>
    /// The number of voices.
    /// </summary>
    /// <param name="capacity">The capacity.</param>
    /// <returns>The number, at least one.</returns>
    let voices capacity = capacity.VoiceTotal

module VoiceTable =

    /// <summary>
    /// Derives the map and the order of mixing from the slots and makes the table.
    /// </summary>
    /// <param name="voices">The capacity of the table.</param>
    /// <param name="stealFade">The policy of the fade of a stolen instance.</param>
    /// <param name="starts">The count of starts so far.</param>
    /// <param name="slots">The slots of the table.</param>
    /// <returns>The table with its map and order derived from the slots.</returns>
    let private ofSlots voices stealFade starts slots =
        let slotOfIdentity =
            slots
            |> Array.indexed
            |> Array.fold
                (fun map (index, slot) ->
                    match slot with
                    | Some one -> map |> Map.add one.Identity index
                    | None -> map)
                Map.empty

        let mixing =
            slots
            |> Array.choose id
            |> Array.toList
            |> List.sortBy (fun one -> one.StartedAt, one.Identity)
            |> List.map _.Identity

        { Voices = voices
          StealFade = stealFade
          Slots = slots
          SlotOfIdentity = slotOfIdentity
          Mixing = mixing
          Starts = starts }

    /// <summary>
    /// Finds the lowest free slot.
    /// </summary>
    /// <param name="slots">The slots of the table.</param>
    /// <returns>The index of the lowest free slot, or nothing when every slot is taken.</returns>
    let private freeSlot slots = slots |> Array.tryFindIndex Option.isNone

    /// <summary>
    /// Chooses the victim of a steal among the live instances.
    /// </summary>
    /// <param name="live">The instances that are not stolen.</param>
    /// <returns>The oldest releasing instance, else the oldest sounding one (oldest: least start sample, then least identity); nothing only when none is live.</returns>
    let private victimChoice live =
        let rank one =
            match one.Life with
            | Releasing _ -> (0, one.StartedAt, one.Identity)
            | Sounding -> (1, one.StartedAt, one.Identity)
            | Stolen _ -> (2, one.StartedAt, one.Identity)

        live |> List.sortBy rank |> List.tryHead

    /// <summary>
    /// Makes an empty table.
    /// </summary>
    /// <param name="capacity">How many instances may sound or release; there are twice as many slots.</param>
    /// <param name="stealFade">The policy of the fade of a stolen instance.</param>
    /// <returns>The table with every slot free.</returns>
    let make capacity stealFade =
        let voices = Capacity.voices capacity
        let slots = Array.init (2 * voices) (fun _ -> None)
        ofSlots capacity stealFade 0 slots

    /// <summary>
    /// The count of starts that follows the one a table has reached: one more, wrapping to zero after the largest 32-bit integer.
    /// </summary>
    /// <param name="table">The table.</param>
    /// <returns>The count, never negative.</returns>
    let private nextStart table = (table.Starts + 1) &&& Int32.MaxValue

    /// <summary>
    /// The number of instances a table has started, which is the generation the next one gets.
    /// </summary>
    /// <param name="table">The table.</param>
    /// <returns>The count, from zero to the largest 32-bit integer.</returns>
    let starts table = table.Starts

    /// <summary>
    /// A table that has already started a number of instances.
    /// </summary>
    /// <param name="count">The starts so far; only its low 31 bits are kept, so the count is never negative.</param>
    /// <param name="table">The table.</param>
    /// <returns>The table with its counter set: for a table restored from a snapshot, and for a test of the wrap.</returns>
    let startedBefore count table = { table with Starts = count &&& Int32.MaxValue }

    /// <summary>
    /// The capacity of a table.
    /// </summary>
    /// <param name="table">The table.</param>
    /// <returns>The capacity.</returns>
    let capacity table = table.Voices

    /// <summary>
    /// The policy of the fade of a stolen instance.
    /// </summary>
    /// <param name="table">The table.</param>
    /// <returns>The policy.</returns>
    let stealFade table = table.StealFade

    /// <summary>
    /// The number of slots of a table, twice its capacity.
    /// </summary>
    /// <param name="table">The table.</param>
    /// <returns>The number of slots.</returns>
    let slotCount table = table.Slots |> Array.length

    /// <summary>
    /// The slots of a table in slot order.
    /// </summary>
    /// <param name="table">The table.</param>
    /// <returns>What each slot holds, or nothing for a free slot.</returns>
    let slots table = table.Slots |> Array.toList

    /// <summary>
    /// The slot an instance is in.
    /// </summary>
    /// <param name="identity">The identity.</param>
    /// <param name="table">The table.</param>
    /// <returns>The slot, or nothing when no instance has the identity.</returns>
    let slotOf identity table = table.SlotOfIdentity |> Map.tryFind identity

    /// <summary>
    /// The slot an instance is in, found without allocating.
    /// </summary>
    /// <param name="identity">The identity.</param>
    /// <param name="table">The table.</param>
    /// <returns>The slot, or nothing when no instance has the identity.</returns>
    /// <remarks>A walk over the slots, which are few (twice the capacity), where the map of identities would allocate its answer at every lookup: the engine asks once for each placed instance in every range of a call.</remarks>
    let slotIndexOf identity table =
        let rec from index =
            match index >= Array.length table.Slots with
            | true -> ValueNone
            | false ->
                match table.Slots[index] with
                | Some one when one.Identity = identity -> ValueSome index
                | Some _
                | None -> from (index + 1)

        from 0

    /// <summary>
    /// Finds an instance by its identity.
    /// </summary>
    /// <param name="identity">The identity.</param>
    /// <param name="table">The table.</param>
    /// <returns>The instance, or nothing when none has the identity.</returns>
    let find identity table =
        slotOf identity table
        |> Option.bind (fun index -> Array.tryItem index table.Slots)
        |> Option.flatten

    /// <summary>
    /// The instances in the order of mixing: by start sample, then identity.
    /// </summary>
    /// <param name="table">The table.</param>
    /// <returns>Every instance held, including those releasing or stolen.</returns>
    let instances table =
        table.Mixing
        |> List.choose (fun identity -> find identity table)

    /// <summary>
    /// How many instances the table holds, stolen ones included.
    /// </summary>
    /// <param name="table">The table.</param>
    /// <returns>The count.</returns>
    let count table = table.Slots |> Array.choose id |> Array.length

    /// <summary>
    /// Starts an instance, stealing one when every voice is taken.
    /// </summary>
    /// <param name="instance">The instance, whose start sample is the sample of the start; it is entered as sounding.</param>
    /// <param name="table">The table.</param>
    /// <returns>The table with it and the steal it made, if any; or why it is refused and nothing changes.</returns>
    let start instance table =
        let newcomer = { instance with Life = Sounding; Generation = table.Starts }
        let duplicate = slotOf newcomer.Identity table |> Option.isSome

        let live =
            instances table
            |> List.filter (fun one ->
                match one.Life with
                | Stolen _ -> false
                | Sounding -> true
                | Releasing _ -> true)

        let free = freeSlot table.Slots
        let victim = victimChoice live
        let hasVoice = List.length live < Capacity.voices table.Voices

        match duplicate, hasVoice, free, victim with
        | true, _, _, _ -> Error(DuplicateInstance newcomer.Identity)
        | false, true, Some index, _ ->
            let nextSlots =
                table.Slots
                |> Array.mapi (fun position slot ->
                    match position = index with
                    | true -> Some newcomer
                    | false -> slot)

            Ok(ofSlots table.Voices table.StealFade (nextStart table) nextSlots, None)
        | false, true, None, _ -> Error(GhostsFull newcomer.Identity)
        | false, false, _, None -> Error(GhostsFull newcomer.Identity)
        | false, false, None, Some _ -> Error(GhostsFull newcomer.Identity)
        | false, false, Some index, Some chosen ->
            let removal =
                match chosen.Life with
                | Releasing releasedEnd -> releasedEnd
                | Sounding -> ReleasePolicy.removalSample table.StealFade newcomer.StartedAt
                | Stolen stolenEnd -> stolenEnd

            let nextSlots =
                table.Slots
                |> Array.mapi (fun position slot ->
                    match position = index, slot with
                    | true, _ -> Some newcomer
                    | false, Some one when one.Identity = chosen.Identity -> Some { one with Life = Stolen removal }
                    | false, _ -> slot)

            let steal =
                { StolenAt = newcomer.StartedAt
                  Victim = chosen.Identity
                  Replacement = newcomer.Identity
                  RemovedAt = removal }

            Ok(ofSlots table.Voices table.StealFade (nextStart table) nextSlots, Some steal)

    /// <summary>
    /// Releases a sounding instance.
    /// </summary>
    /// <param name="identity">The instance.</param>
    /// <param name="at">The sample the release takes effect at.</param>
    /// <param name="policy">The release policy of the instance's definition.</param>
    /// <param name="table">The table.</param>
    /// <returns>The table with the instance releasing, or why it is refused and nothing changes.</returns>
    let release identity at policy table =
        match find identity table with
        | None -> Error(UnknownInstance identity)
        | Some({ Life = Sounding } as current) ->
            let released = { current with Life = Releasing(ReleasePolicy.removalSample policy at) }

            let nextSlots =
                table.Slots
                |> Array.map (Option.map (fun one -> if one.Identity = identity then released else one))

            Ok(ofSlots table.Voices table.StealFade table.Starts nextSlots)
        | Some { Life = Releasing _ } -> Error(NotSounding identity)
        | Some { Life = Stolen _ } -> Error(NotSounding identity)

    /// <summary>
    /// Removes every instance whose removal sample has come.
    /// </summary>
    /// <param name="at">The sample; an instance removed at it is gone from it on.</param>
    /// <param name="table">The table.</param>
    /// <returns>The table without them, and the instances removed in the order of mixing.</returns>
    let removeDue at table =
        let due one =
            match Life.removedAt one.Life with
            | Some removedAt -> removedAt <= at
            | None -> false
        let removed = instances table |> List.filter due
        let nextSlots =
            table.Slots |> Array.map (Option.filter (fun one -> not (due one)))

        ofSlots table.Voices table.StealFade table.Starts nextSlots, removed

    /// <summary>
    /// Puts changed versions of instances in their places.
    /// </summary>
    /// <param name="changed">The instances, each with the identity and the start sample of one the table holds.</param>
    /// <param name="table">The table.</param>
    /// <returns>The table in which each instance named is replaced; an identity the table does not hold changes nothing.</returns>
    /// <remarks>
    /// Only what an instance sounds with may differ (its state, its life): the slots are copied once, and the map and the order of mixing, which depend on the identity and the start sample alone, are kept.
    /// </remarks>
    let replaceAll changed table =
        let byIdentity = changed |> List.map (fun one -> one.Identity, one) |> Map.ofList

        let nextSlots =
            table.Slots
            |> Array.map (
                Option.map (fun one ->
                    match Map.tryFind one.Identity byIdentity with
                    | Some changedOne -> changedOne
                    | None -> one)
            )

        { table with Slots = nextSlots }
