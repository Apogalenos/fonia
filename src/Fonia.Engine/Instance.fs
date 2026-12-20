namespace Fonia.Engine

open Fonia.Primitives

/// <summary>
/// The phase of an instance's life.
/// </summary>
/// <remarks>Each phase holds only what it needs: a releasing or stolen instance has the sample at which it is removed.</remarks>
type Life =
    | Sounding
    | Releasing of removedAt: int64<sample>
    | Stolen of removedAt: int64<sample>

/// <summary>
/// One playing of a definition, as a value.
/// </summary>
/// <remarks>
/// The first type parameter is the plan it started on, the second is its state (the render state of the plan, which the engine supplies). Changing an instance makes a new one. What a plan's parameters sound with is part of its state, which the engine supplies.
/// </remarks>
type Instance<'plan, 'state> =
    {
        /// <summary>The identity the caller gave it.</summary>
        Identity: InstanceId
        /// <summary>The version of the definition it started on.</summary>
        DefinedBy: DefinitionKey
        /// <summary>The plan it started on, which a later replacement of the definition does not change.</summary>
        Plan: 'plan
        /// <summary>The sample it started at; its clock runs from there.</summary>
        StartedAt: int64<sample>
        /// <summary>The phase of its life.</summary>
        Life: Life
        /// <summary>Where it is added.</summary>
        Destination: Destination
        /// <summary>Its state.</summary>
        State: 'state
        /// <summary>The count of starts before it in its table, which tells one instance of a slot from the next.</summary>
        Generation: int
    }

module Life =

    /// <summary>
    /// The sample at which an instance in a phase of life is removed.
    /// </summary>
    /// <param name="life">The phase.</param>
    /// <returns>The sample, or nothing while it is sounding.</returns>
    let removedAt life =
        match life with
        | Sounding -> None
        | Releasing removedAt -> Some removedAt
        | Stolen removedAt -> Some removedAt

module Instance =

    /// <summary>
    /// Starts an instance of a definition: sounding, for the main destination.
    /// </summary>
    /// <param name="identity">The identity the caller gave it.</param>
    /// <param name="definition">The definition, whose version and plan it keeps.</param>
    /// <param name="startedAt">The sample it starts at.</param>
    /// <param name="state">Its state.</param>
    /// <returns>The instance, with generation zero until a table starts it.</returns>
    let start identity definition startedAt state =
        { Identity = identity
          DefinedBy = definition.Named
          Plan = definition.Compiled
          StartedAt = startedAt
          Life = Sounding
          Destination = Main
          State = state
          Generation = 0 }
