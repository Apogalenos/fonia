namespace Fonia.Engine

open Fonia.Primitives
open Fonia.Place
open Fonia.Flow

/// <summary>
/// The identity of a definition, given by the caller.
/// </summary>
/// <remarks>The order is that of the number.</remarks>
[<Struct>]
type DefinitionId = DefinitionId of definition: int64

/// <summary>
/// The identity of an instance, given by the caller; the engine never makes one up.
/// </summary>
/// <remarks>The order is that of the number; the order of the sum will use it.</remarks>
[<Struct>]
type InstanceId = InstanceId of instance: int64

/// <summary>
/// The name of a parameter.
/// </summary>
/// <remarks>The order is the ordinal order of the text. Whether a name is one the definition has is checked where an event enters the engine.</remarks>
[<Struct>]
type ParameterName = ParameterName of name: string

/// <summary>
/// The name of a bus, given by the caller.
/// </summary>
/// <remarks>The order is the ordinal order of the text. A name with no space and at least one character can be written in a script; the engine does not look at the text.</remarks>
[<Struct>]
type BusName = BusName of name: string

/// <summary>
/// Where an instance's samples, or a bus's, are added: the main mix (the bed), or a bus.
/// </summary>
type Destination =
    | Main
    | Bus of bus: BusName

/// <summary>
/// The name of a modulation layer of a parameter, given by the caller.
/// </summary>
/// <remarks>The order is the ordinal order of the text, which is the order the layers of a parameter are added in (ADR-0018 rule 6).</remarks>
[<Struct>]
type LayerName = LayerName of name: string

/// <summary>
/// Which part of a parameter an event replaces: the base, one named additive modulation, all of it, or one named ratio modulation.
/// </summary>
/// <remarks>
/// A parameter is its base plus its named additive modulations, added in the order of their names, times its named ratio modulations, multiplied in the order of their names (ADR-0018 rule 6 and S67). An event replaces one layer whole, or all of them (both kinds); nothing reaches inside an expression. A name is one layer, additive or ratio, never both (S68). The case of the ratio is the last, so that every earlier value keeps its place in a comparison.
/// </remarks>
type Layer =
    | Base
    | Modulation of name: LayerName
    | AllLayers
    | Ratio of name: LayerName

/// <summary>
/// The definition and revision a flow was written for.
/// </summary>
/// <remarks>
/// Units are erased when a program runs, so what is journalled names the revision it was checked against; an event
/// with no stamp is refused where it is applied, with a typed reason.
/// </remarks>
type Stamp =
    | Unstamped
    | Stamped of definition: DefinitionId * revision: int

/// <summary>
/// What an event may name besides a definition: one instance, or one bus.
/// </summary>
/// <remarks>The order is that of the cases and then of the name, so that a set of targets has one order.</remarks>
type Target =
    | TargetInstance of instance: InstanceId
    | TargetBus of bus: BusName

/// <summary>
/// What may happen to the engine, as a value that can be stored and compared by content.
/// </summary>
/// <remarks>
/// The type parameter is the definition a replacement carries; it must be comparable by content (the engine's own
/// definition will carry a key of its content, not the plan). Values are finite single-precision numbers once checked
/// where the event enters. The order of the cases is part of the total order of events: it breaks a tie of sample and
/// sequence number.
/// </remarks>
type Event<'definition> =
    | StartInstance of definition: DefinitionId * instance: InstanceId * arguments: Map<ParameterName, float32>
    | SetParameter of instance: InstanceId * parameter: ParameterName * value: float32
    | RampParameter of instance: InstanceId * parameter: ParameterName * target: float32 * duration: int64<sample>
    | ReleaseInstance of instance: InstanceId
    | ReplaceDefinition of definition: DefinitionId * replacement: 'definition
    | StartPlaced of definition: DefinitionId * instance: InstanceId * arguments: Map<ParameterName, float32> * place: Point
    | SetPlace of instance: InstanceId * place: Point
    | RampPlace of instance: InstanceId * place: Point * duration: int64<sample>
    | SendFlow of instance: InstanceId * parameter: ParameterName * layer: Layer * flow: Expression * unit: UnitKind * stamp: Stamp
    | DeclareBus of bus: BusName * effect: DefinitionId * output: Destination
    | RouteInstance of instance: InstanceId * destination: Destination
    | RemoveBus of bus: BusName
    | RemoveModulation of instance: InstanceId * parameter: ParameterName * name: LayerName
    | WithdrawPending of targets: Set<Target>
    | SetLevel of target: Target * level: float32
    | RampLevel of target: Target * level: float32 * duration: int64<sample>

/// <summary>
/// An event with the sample it is for and its sequence number.
/// </summary>
/// <remarks>
/// The fields are in the order of the total order: by sample, then sequence number, then the content of the event
/// (which only matters for two events a caller gave the same sequence number). Where an event was applied, At is its
/// effective sample, not the one it was scheduled for.
/// </remarks>
type Scheduled<'definition> =
    {
        /// <summary>The sample the event is for, or, once applied, the sample it took effect at.</summary>
        At: int64<sample>
        /// <summary>The sequence number the caller gave, which orders events of one sample.</summary>
        Sequence: int64
        /// <summary>What happens.</summary>
        Event: Event<'definition>
    }

module Targeting =

    /// <summary>
    /// The instances and buses an event names.
    /// </summary>
    /// <param name="event">The event.</param>
    /// <returns>The targets it acts on, which a withdrawal of the same target drops while the event is pending; none for a replace of a definition and for a withdrawal.</returns>
    /// <remarks>A route names the instance it routes, not the bus it routes to: a bus withdrawn while a route to it is pending makes the route fail as an unknown bus when it is applied.</remarks>
    let named event =
        match event with
        | StartInstance(_, instance, _)
        | StartPlaced(_, instance, _, _)
        | SetParameter(instance, _, _)
        | RampParameter(instance, _, _, _)
        | ReleaseInstance instance
        | SetPlace(instance, _)
        | RampPlace(instance, _, _)
        | SendFlow(instance, _, _, _, _, _)
        | RouteInstance(instance, _)
        | RemoveModulation(instance, _, _) -> [ TargetInstance instance ]
        | DeclareBus(bus, _, _)
        | RemoveBus bus -> [ TargetBus bus ]
        | SetLevel(target, _)
        | RampLevel(target, _, _) -> [ target ]
        | ReplaceDefinition(_, _) -> []
        | WithdrawPending _ -> []
