namespace Fonia

/// <summary>
/// The parameter an act steers, with its unit erased: the name a score addresses, what the value is for, and the unit the engine's event carries as data.
/// </summary>
/// <remarks>
/// The unit as data follows from the role: a role that is a frequency is hertz, every other has no unit. A port in hertz is made by `Port.hertz`, whose role is a frequency.
/// </remarks>
type Steered =
    {
        /// The name of the port.
        SteeredName: string
        /// What the value is for.
        SteeredRole: Fonia.Patch.Role
        /// The unit as data, for what is journalled.
        SteeredUnit: Fonia.Flow.UnitKind
    }

/// <summary>
/// What a user steers a parameter with, at a time: one case for each thing that can be done, and the unit erased, so that acts on ports in hertz, in cents and with no unit are one type in one list.
/// </summary>
/// <remarks>
/// Towards moves the base from where it is to a value; Set holds the base at a value; Modulate adds a named layer, or replaces the one of that name, with a flow; Bend does so with a flow in cents, a ratio of the pitch; Unmodulate takes a named layer away. An act is data, compared by content; the engine's events are made from it where the phrase is compiled.
/// </remarks>
[<RequireQualifiedAccess>]
type Act =
    | Towards of Steered * Journey
    | Set of Steered * Fonia.Flow.Expression
    | Modulate of Steered * ModulationName * Fonia.Flow.Expression
    | Bend of Steered * ModulationName * Fonia.Flow.Expression
    | Unmodulate of Steered * ModulationName

module Steered =

    /// <summary>
    /// The unit as data that a role stands for.
    /// </summary>
    /// <param name="role">The role.</param>
    /// <returns>Hertz for a frequency, no unit for every other role.</returns>
    let private unitOf role =
        match role with
        | Fonia.Patch.Role.Frequency
        | Fonia.Patch.Role.FrequencyFrom
        | Fonia.Patch.Role.FrequencyTo -> Fonia.Flow.InHertz
        | Fonia.Patch.Role.Level
        | Fonia.Patch.Role.Factor
        | Fonia.Patch.Role.Depth
        | Fonia.Patch.Role.ModulationIndex
        | Fonia.Patch.Role.LevelFrom
        | Fonia.Patch.Role.LevelTo
        | Fonia.Patch.Role.ValueFrom
        | Fonia.Patch.Role.ValueTo
        | Fonia.Patch.Role.OctaveSpan
        | Fonia.Patch.Role.StartSteps
        | Fonia.Patch.Role.AudioInput -> Fonia.Flow.NoUnit

    /// <summary>
    /// The parameter a port names, with its unit erased.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <returns>The name, the role and the unit as data.</returns>
    /// <example>
    /// <code>
    /// let steered = Steered.ofPort Port.cutoff
    /// </code>
    /// </example>
    let ofPort { Name = name; Role = role; Default = _ } =
        { SteeredName = name
          SteeredRole = role
          SteeredUnit = unitOf role }

module Act =

    /// <summary>
    /// The parameter an act steers.
    /// </summary>
    /// <param name="act">The act.</param>
    /// <returns>The name, the role and the unit as data.</returns>
    /// <example>
    /// <code>
    /// let steered = Steer.set Port.cutoff 800.0&lt;Hz&gt; |> Act.steered
    /// </code>
    /// </example>
    let steered act =
        match act with
        | Act.Towards(steered, _)
        | Act.Set(steered, _)
        | Act.Modulate(steered, _, _)
        | Act.Bend(steered, _, _)
        | Act.Unmodulate(steered, _) -> steered

    /// <summary>
    /// The expression of an act, by way of the completion that a move being specified needs.
    /// </summary>
    /// <param name="completion">How a journey is completed into an expression, with a tempo or without.</param>
    /// <param name="act">The act.</param>
    /// <returns>The expression, or none for an act that takes a layer away, or every fault of the move.</returns>
    let private resolved completion act =
        match act with
        | Act.Towards(_, journey) -> completion journey |> Result.map Some
        | Act.Set(_, flow)
        | Act.Modulate(_, _, flow)
        | Act.Bend(_, _, flow) -> Ok(Some flow)
        | Act.Unmodulate _ -> Ok None

    /// <summary>
    /// The expression of an act that needs no tempo.
    /// </summary>
    /// <param name="act">The act.</param>
    /// <returns>The expression with no unit, none for an act that takes a layer away, or every fault of the move; a length in beats is a missing tempo.</returns>
    /// <example>
    /// <code>
    /// let expression = Steer.set Port.cutoff 800.0&lt;Hz&gt; |> Act.expression
    /// </code>
    /// </example>
    let expression act = resolved Journey.expression act

    /// <summary>
    /// The expression of an act at a position of a tempo map.
    /// </summary>
    /// <param name="map">The tempo map of the phrase.</param>
    /// <param name="position">The position in beats the act is at.</param>
    /// <param name="act">The act.</param>
    /// <returns>The expression with no unit, none for an act that takes a layer away, or every fault of the move.</returns>
    /// <example>
    /// <code>
    /// let expression =
    ///     TempoMap.make 120.0&lt;bpm&gt; []
    ///     |> Result.map (fun map ->
    ///         Steer.towards Port.cutoff (Flow.towards 4000.0&lt;Hz&gt; |> Flow.lastingBeats 8.0&lt;beat&gt;)
    ///         |> Act.expressionAt map Beats.zero)
    /// </code>
    /// </example>
    let expressionAt map position act =
        resolved (Journey.expressionAt map position) act
