namespace Fonia.Engine

open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// Why an engine is not made.
/// </summary>
type EngineRefused =
    | RateRefused of fault: SampleRateError
    | VoicesRefused of fault: CapacityRefused
    | StealFadeRefused of fault: ReleaseRefused
    | PlanRateDiffers of key: DefinitionKey

/// <summary>
/// Why a number of buses is refused.
/// </summary>
type BusCapacityRefused =
    | BusCapacityBelowZero of buses: int
    | BusesAlreadyDeclared of declared: int

/// <summary>
/// Why an admission of definitions to a running engine is refused: nothing of it is taken.
/// </summary>
type AdmitFault =
    | HeldAlready of key: DefinitionKey
    | AdmitRateDiffers of key: DefinitionKey

/// <summary>
/// What an engine delivers: one mixed channel only, or the mixed channel of what has no place together with the dry voices of what has.
/// </summary>
/// <remarks>
/// A setting of the engine, never of a definition: a patch has no channels and knows nothing of loudspeakers (ADR-0005
/// addition, rule B). An engine that delivers only the mix refuses every place event as unplaceable, so nothing a
/// caller sends is silently dropped; an engine that delivers voices queues the dry voices of its placed instances and
/// never projects them (ADR-0017 rule 2).
/// </remarks>
type Delivery =
    | MixedOnly
    | WithVoices

/// <summary>
/// Why an event the engine could not apply was refused: the closed set of the specification's decision S10, and the seventh of the voice table.
/// </summary>
[<RequireQualifiedAccess>]
type Reason =
    | UnknownInstance
    | UnknownParameter
    | OutOfRange
    | DuplicateIdentity
    | UnknownDefinition
    | NotSounding
    | GhostsFull
    | Unplaceable
    | WrongUnit
    | RevisionMissing
    | RevisionDiffers
    | FlowRefused
    | UnknownBus
    | DuplicateBus
    | BusesFull
    | NotABusEffect
    | BusInUse
    | BusNotSounding
    | RoutedPlaced
    | NotDrivable
    | LayerKindDiffers
    | UnknownLayer

/// <summary>
/// What an event changes of the engine besides the voice table: the version of each definition a start takes, and the buses.
/// </summary>
/// <remarks>One record, so that the engine and a call carry them together and a call that changes neither allocates nothing for them.</remarks>
type Standing =
    {
        /// <summary>The version a start of each definition takes now.</summary>
        StandingCurrent: Map<DefinitionId, DefinitionKey>
        /// <summary>The buses, with the most that may exist at once: none, and room for none, until a caller gives more.</summary>
        StandingBuses: Buses
    }

/// <summary>
/// The engine as one immutable value: the definitions, the voice table, the pending events and the clock.
/// </summary>
/// <remarks>
/// Moved only by Advance.advance. The definitions are fixed when the engine is made; a replace only chooses among the versions they hold. The clock is the next sample to render; every removal due at or before it has been made.
/// </remarks>
[<NoEquality; NoComparison>]
type Engine =
    internal
        {
            /// <summary>The sample rate every definition was compiled for.</summary>
            EngineRate: SampleRate
            /// <summary>Every version of every definition.</summary>
            EngineDefinitions: Definitions<Plan>
            /// <summary>The version a start of each definition takes now, and the buses.</summary>
            EngineStanding: Standing
            /// <summary>The instances that sound or fade.</summary>
            EngineTable: VoiceTable<Plan, Sounding>
            /// <summary>The events not yet applied.</summary>
            EnginePending: Pending<DefinitionKey>
            /// <summary>The next sample to render.</summary>
            EngineClock: int64<sample>
            /// <summary>What it delivers.</summary>
            EngineDelivery: Delivery
        }

module Engine =

    /// <summary>
    /// Makes an engine at sample zero with no instance and no pending event.
    /// </summary>
    /// <param name="delivery">What it delivers: the mix only, or the mix with the dry voices of placed instances.</param>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="voices">How many instances may sound or release, at least one.</param>
    /// <param name="stealFade">The seconds a stolen instance fades over, converted at the rate by R5 into at least one sample.</param>
    /// <param name="definitions">The definitions; a start of a definition takes its lowest version until a replace chooses another.</param>
    /// <returns>The engine, or the first setting that is refused: a rate, a capacity or a fade that is not allowed, or a definition compiled for another rate.</returns>
    let createDelivering delivery rate voices stealFade definitions =
        let made =
            SampleRate.create rate
            |> Result.mapError RateRefused
            |> Result.bind (fun sampleRate ->
                Capacity.create voices
                |> Result.mapError VoicesRefused
                |> Result.bind (fun capacity ->
                    ReleasePolicy.fadeOutSeconds sampleRate stealFade
                    |> Result.mapError StealFadeRefused
                    |> Result.map (fun policy -> sampleRate, VoiceTable.make capacity policy)))

        made
        |> Result.bind (fun (sampleRate, table) ->
            match Definitions.toList definitions |> List.tryFind (fun each -> Plan.rate each.Compiled <> sampleRate) with
            | Some other -> Error(PlanRateDiffers other.Named)
            | None -> Ok(sampleRate, table))
        |> Result.map (fun (sampleRate, table) ->
            { EngineRate = sampleRate
              EngineDefinitions = definitions
              EngineStanding =
                { StandingCurrent =
                    Definitions.toList definitions
                    |> List.rev
                    |> List.map (fun each -> each.Named.Id, each.Named)
                    |> Map.ofList
                  StandingBuses = Buses.make 0 }
              EngineTable = table
              EnginePending = Pending.empty
              EngineClock = 0L<sample>
              EngineDelivery = delivery })

    /// <summary>
    /// Makes an engine that delivers only the mix, of one channel, at sample zero with no instance and no pending event.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="voices">How many instances may sound or release, at least one.</param>
    /// <param name="stealFade">The seconds a stolen instance fades over, converted at the rate by R5 into at least one sample.</param>
    /// <param name="definitions">The definitions; a start of a definition takes its lowest version until a replace chooses another.</param>
    /// <returns>The engine, or the first setting that is refused: a rate, a capacity or a fade that is not allowed, or a definition compiled for another rate.</returns>
    let create rate voices stealFade definitions = createDelivering MixedOnly rate voices stealFade definitions

    /// <summary>
    /// The same engine with room for a number of buses.
    /// </summary>
    /// <param name="buses">The most buses that may exist at once, zero or more.</param>
    /// <param name="engine">The engine, which has no bus yet.</param>
    /// <returns>The engine, or that the number is below zero or that a bus is already declared; the buffers lent to it by Lent.make hold that many sums.</returns>
    let withBusCapacity buses engine =
        match buses < 0, Buses.count engine.EngineStanding.StandingBuses with
        | true, _ -> Error(BusCapacityBelowZero buses)
        | false, 0 -> Ok { engine with EngineStanding = { engine.EngineStanding with StandingBuses = Buses.make buses } }
        | false, declared -> Error(BusesAlreadyDeclared declared)

    /// <summary>
    /// Adds definitions to the engine, all or none.
    /// </summary>
    /// <param name="definitions">The definitions, each compiled for the engine's rate and none of them with a key the engine holds or another of them has.</param>
    /// <param name="engine">The engine.</param>
    /// <returns>The engine holding them too, or the first fault: a key already held, or a plan compiled for another rate; the engine is then unchanged.</returns>
    /// <remarks>
    /// The definitions only grow. A start of a definition identity the engine did not hold takes the lowest version among those admitted for it, as Engine.create gives; an identity it already held keeps the version it starts with, and a replace chooses another. Nothing else of the engine moves: its voices, buses, pending events and clock are as they were.
    /// </remarks>
    let admit definitions engine =
        let ascending = definitions |> List.sortBy _.Named

        ascending
        |> List.fold
            (fun grown each ->
                grown
                |> Result.bind (fun (held, current) ->
                    match Plan.rate each.Compiled = engine.EngineRate, Definitions.register each held with
                    | false, _ -> Error(AdmitRateDiffers each.Named)
                    | true, Error(KeyTaken key) -> Error(HeldAlready key)
                    | true, Ok registered ->
                        match Map.containsKey each.Named.Id current with
                        | true -> Ok(registered, current)
                        | false -> Ok(registered, Map.add each.Named.Id each.Named current)))
            (Ok(engine.EngineDefinitions, engine.EngineStanding.StandingCurrent))
        |> Result.map (fun (held, current) ->
            { engine with
                EngineDefinitions = held
                EngineStanding = { engine.EngineStanding with StandingCurrent = current } })

    /// <summary>
    /// The keys of every version of every definition the engine holds.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <returns>The keys in order.</returns>
    let definitionKeys engine =
        Definitions.toList engine.EngineDefinitions |> List.map _.Named

    /// <summary>
    /// Puts events among the pending ones.
    /// </summary>
    /// <param name="events">The events, in any order.</param>
    /// <param name="engine">The engine.</param>
    /// <returns>The engine with them pending; an event scheduled before the clock is late and takes the clock's sample when it is applied.</returns>
    let enter events engine =
        { engine with
            EnginePending = Pending.insertAll events engine.EnginePending }

    /// <summary>
    /// The sample rate every definition of the engine was compiled for.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <returns>The rate.</returns>
    let rate engine = engine.EngineRate

    /// <summary>
    /// What the engine delivers.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <returns>The delivery.</returns>
    let delivery engine = engine.EngineDelivery

    /// <summary>
    /// The number of channels of the mix the engine renders: one, whatever it delivers besides.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <returns>One.</returns>
    let channels _ = 1

    /// <summary>
    /// The buses, in the order they were declared.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <returns>The buses, the earliest declared first.</returns>
    let buses engine = Buses.inDeclarationOrder engine.EngineStanding.StandingBuses

    /// <summary>
    /// The next sample to render.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <returns>The clock.</returns>
    let clock engine = engine.EngineClock

    /// <summary>
    /// The voice table.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <returns>The table.</returns>
    let table engine = engine.EngineTable

    /// <summary>
    /// The events not yet applied.
    /// </summary>
    /// <param name="engine">The engine.</param>
    /// <returns>The pending events.</returns>
    let pending engine = engine.EnginePending

    /// <summary>
    /// The version a start of a definition takes now.
    /// </summary>
    /// <param name="definition">The identity of the definition.</param>
    /// <param name="engine">The engine.</param>
    /// <returns>The key, or nothing when the engine has no such definition.</returns>
    let current definition engine = Map.tryFind definition engine.EngineStanding.StandingCurrent
