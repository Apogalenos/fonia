namespace Fonia.Device

open Fonia.Engine

/// <summary>
/// The definitions a player holds and how many more it may be given: the reservation an admission is made against.
/// </summary>
type Reserve =
    {
        /// <summary>The keys of every definition the engine holds or has been sent.</summary>
        ReserveHeld: Set<DefinitionKey>
        /// <summary>How many more definitions may be admitted.</summary>
        ReserveLeft: int
    }

/// <summary>
/// Why a reservation is refused.
/// </summary>
type ReserveRefused =
    | KeyAlreadyReserved of key: DefinitionKey
    | ReserveExceeded of wanted: int * left: int

module Reserve =

    /// <summary>
    /// Makes the cell that holds a reservation.
    /// </summary>
    /// <param name="held">The keys the engine starts with.</param>
    /// <param name="room">How many more definitions may be admitted, below zero counted as none.</param>
    /// <returns>The cell.</returns>
    let make held room =
        LatestValue.make
            { ReserveHeld = Set.ofList held
              ReserveLeft = max 0 room }

    /// <summary>
    /// Reserves room for the keys of an admission.
    /// </summary>
    /// <param name="keys">The keys, none of them twice.</param>
    /// <param name="cell">The cell.</param>
    /// <returns>Nothing when the keys were reserved, one step of a compare-and-exchange so that of two callers racing for one key exactly one has it; or the first key already held, or that the room left is less than the keys wanted. Nothing is reserved on a refusal.</returns>
    let take keys cell =
        LatestValue.update cell (fun current ->
            match keys |> List.tryFind (fun key -> Set.contains key current.ReserveHeld), List.length keys > current.ReserveLeft with
            | Some key, _ -> Error(KeyAlreadyReserved key)
            | None, true -> Error(ReserveExceeded(List.length keys, current.ReserveLeft))
            | None, false ->
                Ok
                    { ReserveHeld = keys |> List.fold (fun held key -> Set.add key held) current.ReserveHeld
                      ReserveLeft = current.ReserveLeft - List.length keys })
        |> Result.map ignore

    /// <summary>
    /// How many more definitions may be admitted.
    /// </summary>
    /// <param name="cell">The cell.</param>
    /// <returns>The room left.</returns>
    let left cell = (LatestValue.read cell).ReserveLeft
