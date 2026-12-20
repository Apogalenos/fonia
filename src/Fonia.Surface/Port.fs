namespace Fonia

/// <summary>
/// A named parameter of a sound: the durable name a score addresses it by, what its value is for, and the value it has when nothing is lent.
/// </summary>
/// <remarks>
/// The unit is a type: a port in hertz and a port with no unit are different types, so a filter that wants a cut-off in hertz refuses a level.
/// The name and the role are carried as written; the patch's own `compile` refuses a name outside the legal form and a default outside the range of the role, with every other fault.
/// </remarks>
type Port<[<Measure>] 'u> =
    {
        /// The name a score addresses the port by; it is never taken from an F# binding or from a position.
        Name: string
        /// What the value is for, which gives the range of the default and of every value an event sets.
        Role: Fonia.Patch.Role
        /// The value the port has when nothing is lent.
        Default: float<'u>
    }

module Port =

    /// <summary>
    /// Declares a port in hertz of a name that the user writes once.
    /// </summary>
    /// <param name="name">The durable name of the port.</param>
    /// <returns>The port, whose default is 440 hertz, changed by record copy.</returns>
    /// <example>
    /// <code>
    /// let grit = Port.hertz "grit"
    /// </code>
    /// </example>
    let hertz name =
        { Name = name
          Role = Fonia.Patch.Role.Frequency
          Default = 440.0<Hz> }

    /// <summary>
    /// Declares a port with no unit, a gain or a ratio, of a name that the user writes once.
    /// </summary>
    /// <param name="name">The durable name of the port.</param>
    /// <returns>The port, whose default is one, changed by record copy.</returns>
    /// <example>
    /// <code>
    /// let grit = Port.dimensionless "grit"
    /// </code>
    /// </example>
    let dimensionless name =
        { Name = name
          Role = Fonia.Patch.Role.Factor
          Default = 1.0 }

    let pitch = hertz "pitch"

    let level = { dimensionless "level" with Role = Fonia.Patch.Role.Level }

    let cutoff = { hertz "cutoff" with Default = 1000.0<Hz> }

    /// <summary>
    /// The patch of a port: a source with no input and one output whose value is lent at render time and is the default when nothing is lent.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <returns>The patch the older `Synth.parameter` makes of the name, the role and the default.</returns>
    /// <example>
    /// <code>
    /// let patch = Port.pitch |> Port.patch
    /// </code>
    /// </example>
    let patch port = Fonia.Synth.Synth.parameter port.Name port.Role (float port.Default)
