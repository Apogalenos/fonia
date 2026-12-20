namespace Fonia

/// <summary>
/// The name of a modulation layer of a parameter: what a score adds, replaces or takes away by name.
/// </summary>
/// <remarks>
/// The name is carried as written, as the text of the engine's own layer name; the engine's `Modulation` layer holds a text today, and this type wraps one until the engine has a type of its own for it. A name is never taken from an F# binding.
/// </remarks>
type ModulationName = private ModulationName of string

module Layer =

    /// <summary>
    /// The layer of a name that the user writes once and uses in every act that adds, replaces or takes it away.
    /// </summary>
    /// <param name="label">The name of the layer.</param>
    /// <returns>The layer.</returns>
    /// <example>
    /// <code>
    /// let vibrato = Layer.named "vibrato"
    /// </code>
    /// </example>
    let named label = ModulationName label

    /// <summary>
    /// The name of a layer as the user wrote it, for the engine's own layer.
    /// </summary>
    /// <param name="layer">The layer.</param>
    /// <returns>The text.</returns>
    /// <example>
    /// <code>
    /// let text = Layer.named "vibrato" |> Layer.label
    /// </code>
    /// </example>
    let label layer =
        match layer with
        | ModulationName text -> text
