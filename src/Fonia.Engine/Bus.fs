namespace Fonia.Engine

open Fonia.Patch
open Fonia.Primitives

/// <summary>
/// The phase of a bus's life.
/// </summary>
/// <remarks>A closing bus has the sample at which it is removed; it takes no new route and no bus delivers to it newly.</remarks>
type BusLife =
    | Open
    | Closing of removedAt: int64<sample>

/// <summary>
/// One bus: an effect that is given the sum of what is routed to it and delivers to the main mix or to a bus declared before.
/// </summary>
/// <remarks>Its state is that of a sounding part, as an instance's: the plan it started on, the state after the last sample, a level that is one while it is open and a line to zero while it closes.</remarks>
type Bus =
    {
        /// <summary>The name the caller gave it.</summary>
        BusNamed: BusName
        /// <summary>The version of the definition whose plan is its effect.</summary>
        BusEffect: DefinitionKey
        /// <summary>Its place among the sums lent, the least free when it was declared.</summary>
        BusSlot: int
        /// <summary>Where its output is added.</summary>
        BusOutput: Destination
        /// <summary>The phase of its life.</summary>
        BusPhase: BusLife
        /// <summary>The sample it was declared at; its clock runs from there.</summary>
        BusDeclaredAt: int64<sample>
        /// <summary>The number of its effect's audio input among the ports of the plan, in their canonical order.</summary>
        BusInput: int
        /// <summary>Its state, which the engine supplies.</summary>
        BusSounding: Sounding
    }

/// <summary>
/// The buses of an engine, in the order they were declared, with the most there may be.
/// </summary>
/// <remarks>
/// A bus may deliver only to the main mix or to a bus declared before it, so the order of declaration is an order of evaluation backwards and no cycle can be formed (docs/spec/reference-scores.md, S58). The representation is private: every change goes through this module.
/// </remarks>
[<NoEquality; NoComparison>]
type Buses =
    private
        {
            /// <summary>The most buses, open or closing, that may exist at once.</summary>
            Capacity: int
            /// <summary>The buses in the order they were declared.</summary>
            Declared: Bus list
        }

module Buses =

    /// <summary>
    /// Buses of a stated capacity, none declared.
    /// </summary>
    /// <param name="capacity">The most buses that may exist at once, zero or more.</param>
    /// <returns>The buses.</returns>
    let make capacity = { Capacity = capacity; Declared = [] }

    /// <summary>
    /// The most buses that may exist at once.
    /// </summary>
    /// <param name="buses">The buses.</param>
    /// <returns>The capacity.</returns>
    let capacity buses = buses.Capacity

    /// <summary>
    /// The buses in the order they were declared.
    /// </summary>
    /// <param name="buses">The buses.</param>
    /// <returns>The buses, the earliest first.</returns>
    let inDeclarationOrder buses = buses.Declared

    /// <summary>
    /// The buses in the order they are evaluated: the latest declared first.
    /// </summary>
    /// <param name="buses">The buses.</param>
    /// <returns>The buses, the latest first.</returns>
    let inEvaluationOrder buses = List.rev buses.Declared

    /// <summary>
    /// Whether no bus exists.
    /// </summary>
    /// <param name="buses">The buses.</param>
    /// <returns>True when none is declared.</returns>
    let isEmpty buses = List.isEmpty buses.Declared

    /// <summary>
    /// How many buses exist, open or closing.
    /// </summary>
    /// <param name="buses">The buses.</param>
    /// <returns>The count.</returns>
    let count buses = List.length buses.Declared

    /// <summary>
    /// The bus of a name.
    /// </summary>
    /// <param name="name">The name.</param>
    /// <param name="buses">The buses.</param>
    /// <returns>The bus, or nothing when none has the name.</returns>
    let find name buses = buses.Declared |> List.tryFind (fun one -> one.BusNamed = name)

    /// <summary>
    /// The slot of the bus of a name, without allocating.
    /// </summary>
    /// <param name="name">The name.</param>
    /// <param name="buses">The buses.</param>
    /// <returns>The slot, or nothing when none has the name.</returns>
    let slotOf name buses =
        let rec search remaining =
            match remaining with
            | [] -> ValueNone
            | one :: rest ->
                match one.BusNamed = name with
                | true -> ValueSome one.BusSlot
                | false -> search rest

        search buses.Declared

    /// <summary>
    /// The least slot no bus holds, when the capacity allows another bus.
    /// </summary>
    /// <param name="buses">The buses.</param>
    /// <returns>The slot, or nothing when the capacity is reached.</returns>
    let freeSlot buses =
        List.init buses.Capacity id
        |> List.tryFind (fun slot -> buses.Declared |> List.forall (fun one -> one.BusSlot <> slot))

    /// <summary>
    /// Adds a bus after the others.
    /// </summary>
    /// <param name="bus">The bus, whose slot is free and whose name is not taken.</param>
    /// <param name="buses">The buses.</param>
    /// <returns>The buses with it last.</returns>
    let add bus buses = { buses with Declared = buses.Declared @ [ bus ] }

    /// <summary>
    /// Puts changed versions of buses in their places.
    /// </summary>
    /// <param name="changed">The buses, each the name of one that exists.</param>
    /// <param name="buses">The buses.</param>
    /// <returns>The buses with the changed ones in the places of those of the same name.</returns>
    let replaceAll changed buses =
        let replacement one =
            changed |> List.tryFind (fun other -> other.BusNamed = one.BusNamed) |> Option.defaultValue one

        { buses with Declared = buses.Declared |> List.map replacement }

    /// <summary>
    /// The samples at which the closing buses are removed.
    /// </summary>
    /// <param name="buses">The buses.</param>
    /// <returns>The samples, in the order of declaration.</returns>
    let removalSamples buses =
        buses.Declared
        |> List.choose (fun one ->
            match one.BusPhase with
            | Open -> None
            | Closing removedAt -> Some removedAt)

    /// <summary>
    /// Removes every bus whose removal sample has come.
    /// </summary>
    /// <param name="at">The sample; a bus removed at it is gone from it on.</param>
    /// <param name="buses">The buses.</param>
    /// <returns>The buses without them; the same buses when none is due.</returns>
    let removeDue at buses =
        let due one =
            match one.BusPhase with
            | Open -> false
            | Closing removedAt -> removedAt <= at

        match List.exists due buses.Declared with
        | false -> buses
        | true -> { buses with Declared = buses.Declared |> List.filter (fun one -> not (due one)) }

    /// <summary>
    /// Whether another bus, open or closing, delivers to the bus of a name.
    /// </summary>
    /// <param name="name">The name.</param>
    /// <param name="buses">The buses.</param>
    /// <returns>True when one does.</returns>
    let isDeliveredTo name buses =
        buses.Declared |> List.exists (fun one -> one.BusOutput = Bus name)

module BusEffect =

    /// <summary>
    /// The number of the audio input of a plan among its ports.
    /// </summary>
    /// <param name="plan">The plan.</param>
    /// <returns>The number in the plan's canonical order of ports when the plan has exactly one port of the role audio input and one output; otherwise nothing, and the plan is not an effect for a bus.</returns>
    let inputOf plan =
        let inputs =
            Plan.ports plan
            |> List.indexed
            |> List.filter (fun (_, port) -> port.PortRole = AudioInput)

        match inputs, Plan.outputs plan with
        | [ (position, _) ], [ _ ] -> Some position
        | _ -> None
