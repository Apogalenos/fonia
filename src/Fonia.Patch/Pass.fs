namespace Fonia.Patch

/// <summary>
/// A pass over a patch: what to start from, what to do at each node, and how to finish (ADR-0001 rule 8).
/// </summary>
/// <remarks>
/// The fold visits the nodes in ascending order of index, so every node is visited after the nodes it reads, a delay's
/// source excepted. A pass is a record of functions and nothing else: no class, no interface.
/// </remarks>
type Pass<'state, 'result> =
    {
        /// The state before the first node, from the number of inputs of the patch.
        Start: int -> 'state
        /// The next state from the state, the index of a node and the node.
        Visit: 'state -> int -> Node -> 'state
        /// The result from the last state and the nodes that are the outputs.
        Finish: 'state -> int list -> 'result
    }

module Pass =

    /// <summary>
    /// Runs a pass over a patch.
    /// </summary>
    /// <param name="pass">The pass.</param>
    /// <param name="patch">The patch.</param>
    /// <returns>The pass's result.</returns>
    let run pass patch =
        patch
        |> Patch.nodes
        |> List.indexed
        |> List.fold (fun state (index, node) -> pass.Visit state index node) (pass.Start(Patch.inputCount patch))
        |> fun last -> pass.Finish last (Patch.outputs patch)
