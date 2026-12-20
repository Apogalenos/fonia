namespace Fonia.Patch

module Feedback =

    /// <summary>
    /// Every node that a frontier of nodes depends on, itself included, through any chain of sources.
    /// </summary>
    /// <param name="sourcesOf">The sources of a node.</param>
    /// <param name="seen">The nodes already reached.</param>
    /// <param name="frontier">The nodes whose sources are still to be followed.</param>
    /// <returns>The set of nodes reached.</returns>
    [<TailCall>]
    let rec private reached sourcesOf seen frontier =
        match frontier with
        | [] -> seen
        | node :: rest ->
            match Set.contains node seen with
            | true -> reached sourcesOf seen rest
            | false -> reached sourcesOf (Set.add node seen) (List.append (sourcesOf node) rest)

    /// <summary>
    /// Whether each delay of a table lies on a feedback path.
    /// </summary>
    /// <param name="rate">The sample rate the delays are converted at.</param>
    /// <param name="nodes">The table of nodes, a valid one.</param>
    /// <returns>One path for each delay, in the order of the table, which is the order of the ring numbers.</returns>
    /// <remarks>
    /// A delay is on a feedback path when its source depends, through any chain of nodes, on the delay's own output: the
    /// delay is among the nodes its source reaches by following sources, the source itself included (ADR-0009 rule 3). A
    /// delay is judged by its own source, so a delay inside the body of a loop whose source does not depend on its output is
    /// off the path, and so is one whose output feeds a loop that does not feed it.
    /// </remarks>
    let delayPaths rate nodes =
        let sources = nodes |> List.mapi (fun index each -> index, each.Sources) |> Map.ofList
        let sourcesOf node = Map.tryFind node sources |> Option.defaultValue []

        nodes
        |> List.indexed
        |> List.choose (fun (index, each) ->
            match Footprint.delaySamples rate each.Prim > 0 with
            | false -> None
            | true ->
                match Set.contains index (reached sourcesOf Set.empty (Node.pastSources each)) with
                | true -> Some OnFeedbackPath
                | false -> Some OffFeedbackPath)
