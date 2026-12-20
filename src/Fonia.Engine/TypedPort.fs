namespace Fonia.Engine

open Fonia.Flow

/// <summary>
/// A parameter port of a sound as a typed value: its name, its unit as a type, and the definition revision it is declared for.
/// </summary>
/// <remarks>
/// Its representation is private and its makers, in the module Port, are the only way in. A flow can be sent to it only
/// if the flow is in its unit: the compiler refuses a flow in hertz for a port in seconds, and no cast is made. A sound
/// declares each of its ports once, as a value; a name used in a score is then an identifier, so a misspelt one does not
/// compile. The names in strings of the earlier events stay beside it. That the definition really has such a port in
/// such a unit is checked where the score is validated and where the event is applied, with typed refusals.
/// </remarks>
type Port<[<Measure>] 'u> =
    private
        {
            /// The name the definition gives the port.
            DeclaredName: ParameterName
            /// The unit, as a type and as data.
            DeclaredUnit: UnitName<'u>
            /// The definition and the revision the port is declared for.
            DeclaredFor: DefinitionKey
        }

module Port =

    /// <summary>
    /// Declares a port in hertz.
    /// </summary>
    /// <param name="key">The definition and revision it is declared for.</param>
    /// <param name="name">The name the definition gives the port.</param>
    /// <returns>The port.</returns>
    let hertz key name =
        { DeclaredName = ParameterName name
          DeclaredUnit = UnitName.hertz
          DeclaredFor = key }

    /// <summary>
    /// Declares a port in seconds.
    /// </summary>
    /// <param name="key">The definition and revision it is declared for.</param>
    /// <param name="name">The name the definition gives the port.</param>
    /// <returns>The port.</returns>
    let seconds key name =
        { DeclaredName = ParameterName name
          DeclaredUnit = UnitName.seconds
          DeclaredFor = key }

    /// <summary>
    /// Declares a port with no unit: a gain, a ratio, an index.
    /// </summary>
    /// <param name="key">The definition and revision it is declared for.</param>
    /// <param name="name">The name the definition gives the port.</param>
    /// <returns>The port.</returns>
    let dimensionless key name =
        { DeclaredName = ParameterName name
          DeclaredUnit = UnitName.dimensionless
          DeclaredFor = key }

    /// <summary>
    /// The name of a port as an event holds it.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <returns>The name.</returns>
    let parameter port = port.DeclaredName

    /// <summary>
    /// The unit of a port as a name tied to the type: what a flow is checked against.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <returns>The name of the unit.</returns>
    let unitName port = port.DeclaredUnit

    /// <summary>
    /// The unit of a port as data, for what is journalled.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <returns>The kind of the unit.</returns>
    let unitKind port = UnitName.kind port.DeclaredUnit

    /// <summary>
    /// The definition and revision a port is declared for, as an event stamps them.
    /// </summary>
    /// <param name="port">The port.</param>
    /// <returns>The stamp.</returns>
    let stamp port = Stamped(port.DeclaredFor.Id, port.DeclaredFor.Version)
