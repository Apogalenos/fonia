namespace Fonia.Engine

/// <summary>
/// What names one version of a definition: its identity and its version.
/// </summary>
/// <remarks>
/// This is what an event and the journal hold of a definition, so that they stay small and comparable by content; the
/// plan itself is kept in the engine's Definitions, which only grows, so a replay given the same Definitions finds the
/// plan of every key a journal names.
/// </remarks>
type DefinitionKey =
    {
        /// <summary>The identity the caller gave the definition.</summary>
        Id: DefinitionId
        /// <summary>The version, which the caller raises when it replaces the definition.</summary>
        Version: int
    }

/// <summary>
/// A sound that can be played: a plan with a name, a version and a way to leave.
/// </summary>
/// <remarks>The type parameter is the compiled plan, which the engine supplies; this module never looks inside it.</remarks>
type Definition<'plan> =
    {
        /// <summary>Its identity and version.</summary>
        Named: DefinitionKey
        /// <summary>How an instance of it leaves when released.</summary>
        Release: ReleasePolicy
        /// <summary>The compiled plan.</summary>
        Compiled: 'plan
    }

/// <summary>
/// Why a definition is not registered.
/// </summary>
type DefinitionsRefused = KeyTaken of key: DefinitionKey

/// <summary>
/// Every version of every definition the engine has been given, found by its key.
/// </summary>
/// <remarks>It only grows: a version is never replaced or removed, so a key names one plan for ever.</remarks>
type Definitions<'plan> =
    private
        {
            /// <summary>The definitions by key.</summary>
            Registered: Map<DefinitionKey, Definition<'plan>>
        }

module Definitions =

    let empty = { Registered = Map.empty }

    /// <summary>
    /// Registers a definition.
    /// </summary>
    /// <param name="definition">The definition.</param>
    /// <param name="definitions">The definitions.</param>
    /// <returns>The definitions with it, or that its key is taken.</returns>
    let register definition definitions =
        match Map.containsKey definition.Named definitions.Registered with
        | true -> Error(KeyTaken definition.Named)
        | false ->
            Ok
                { Registered = Map.add definition.Named definition definitions.Registered }

    /// <summary>
    /// Finds a definition by its key.
    /// </summary>
    /// <param name="key">The key.</param>
    /// <param name="definitions">The definitions.</param>
    /// <returns>The definition, or nothing when the key was never registered.</returns>
    let find key definitions = Map.tryFind key definitions.Registered

    /// <summary>
    /// How many versions are registered.
    /// </summary>
    /// <param name="definitions">The definitions.</param>
    /// <returns>The count.</returns>
    let count definitions = Map.count definitions.Registered

    /// <summary>
    /// Every definition registered, in the order of their keys.
    /// </summary>
    /// <param name="definitions">The definitions.</param>
    /// <returns>The definitions, by identity and then version.</returns>
    let toList definitions = definitions.Registered |> Map.toList |> List.map snd
