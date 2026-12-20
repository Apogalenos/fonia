namespace Fonia.Patch

/// <summary>
/// Why the name of a parameter port is refused.
/// </summary>
/// <remarks>
/// The legal form of a name is one to 64 UTF-16 code units, the first an ASCII letter and each of the others an ASCII letter, an ASCII digit, an underscore, a hyphen or a full stop. A null name is the empty name.
/// </remarks>
type PortNameFault =
    | NameEmpty
    | NameTooLong of length: int * limit: int
    | NameCharacterRefused of position: int * unit: char

/// <summary>
/// One parameter port of a plan: a name, the role that gives its range and the value it has when nothing is lent.
/// </summary>
type PortSpec =
    {
        /// The name, in its legal form.
        PortName: string
        /// What the port's value is for, which gives its unit and its range.
        PortRole: Role
        /// The default, as the step reads it.
        PortDefault: float32
    }

module Ports =

    [<Literal>]
    let longestName = 64

    /// <summary>
    /// Matches a primitive that is a parameter port.
    /// </summary>
    /// <param name="prim">The primitive.</param>
    /// <returns>The name, the role and the held default of a parameter port, otherwise none.</returns>
    let (|PortOf|_|) prim =
        match prim with
        | Prim.ParameterPort(name, role, value) -> Some(name, role, value)
        | _ -> None

    /// <summary>
    /// Whether a unit is allowed at a position of a name.
    /// </summary>
    /// <param name="position">The position in the name.</param>
    /// <param name="unit">The UTF-16 code unit.</param>
    /// <returns>True when the unit is allowed at the position.</returns>
    let private allowedAt position unit =
        match position with
        | 0 -> System.Char.IsAsciiLetter unit
        | _ ->
            System.Char.IsAsciiLetter unit
            || System.Char.IsAsciiDigit unit
            || unit = '_'
            || unit = '-'
            || unit = '.'

    /// <summary>
    /// The fault of a name, if it has one.
    /// </summary>
    /// <param name="name">The name as the patch carries it.</param>
    /// <returns>The first fault in the order empty, too long, then the first refused character; none for a name in its legal form.</returns>
    let nameFault name =
        match System.String.IsNullOrEmpty name with
        | true -> Some NameEmpty
        | false ->
            match String.length name > longestName with
            | true -> Some(NameTooLong(String.length name, longestName))
            | false ->
                name
                |> Seq.mapi (fun position unit -> position, unit)
                |> Seq.tryFind (fun (position, unit) -> not (allowedAt position unit))
                |> Option.map (fun (position, unit) -> NameCharacterRefused(position, unit))

    /// <summary>
    /// The ports a table reads, one for each name.
    /// </summary>
    /// <param name="nodes">The nodes of the patch, after moves.</param>
    /// <returns>One port for each distinct name, with the role and the default of the first node that has it, in the canonical order: by name, compared as code units.</returns>
    let listed nodes =
        nodes
        |> List.fold
            (fun seen each ->
                match each.Prim with
                | PortOf(name, role, Real32.Real32 value) ->
                    match Map.containsKey name seen with
                    | true -> seen
                    | false -> Map.add name (role, value) seen
                | _ -> seen)
            Map.empty
        |> Map.toList
        |> List.map (fun (name, (role, value)) ->
            { PortName = name
              PortRole = role
              PortDefault = value })

    /// <summary>
    /// The nodes that give a name a second default.
    /// </summary>
    /// <param name="nodes">The nodes of the patch, after moves.</param>
    /// <returns>For each later node of a name whose default is not the first node's by its bits: the name, the first node with its default, and the later node with its default; in the order of the later nodes.</returns>
    let disagreements nodes =
        nodes
        |> List.indexed
        |> List.fold
            (fun (firsts, found) (index, each) ->
                match each.Prim with
                | PortOf(name, _, value) ->
                    match Map.tryFind name firsts with
                    | None -> Map.add name (index, value) firsts, found
                    | Some(firstIndex, firstValue) ->
                        match value = firstValue with
                        | true -> firsts, found
                        | false -> firsts, (name, (firstIndex, firstValue), (index, value)) :: found
                | _ -> firsts, found)
            (Map.empty, [])
        |> snd
        |> List.rev

    /// <summary>
    /// The nodes that give a name a second role.
    /// </summary>
    /// <param name="nodes">The nodes of the patch, after moves.</param>
    /// <returns>For each later node of a name whose role is not the first node's: the name, the first node with its role, and the later node with its role; in the order of the later nodes.</returns>
    let roleDisagreements nodes =
        nodes
        |> List.indexed
        |> List.fold
            (fun (firsts, found) (index, each) ->
                match each.Prim with
                | PortOf(name, role, _) ->
                    match Map.tryFind name firsts with
                    | None -> Map.add name (index, role) firsts, found
                    | Some(firstIndex, firstRole) ->
                        match role = firstRole with
                        | true -> firsts, found
                        | false -> firsts, (name, (firstIndex, firstRole), (index, role)) :: found
                | _ -> firsts, found)
            (Map.empty, [])
        |> snd
        |> List.rev

    /// <summary>
    /// Whether a value lent to a port lies in the range of the port's role.
    /// </summary>
    /// <param name="rate">The sample rate, which bounds a frequency to half of it in magnitude.</param>
    /// <param name="port">The port.</param>
    /// <param name="value">The value, as the event carries it.</param>
    /// <returns>True for a value inside the closed range of the role; an infinity and a not-a-number are outside every range.</returns>
    let admits rate port value =
        Parameter.check (Parameter.specification rate port.PortRole) (Parameter.whole port.PortRole) (float (value * 1.0f))
        |> Result.isOk
