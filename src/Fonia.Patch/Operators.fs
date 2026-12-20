namespace Fonia.Patch

open Fonia.Primitives

/// <summary>
/// What a recursion closes its loop through.
/// </summary>
/// <remarks>
/// Every number is carried as it was asked for and checked by `compile` with every other fault (ADR-0014 rule 11). A fixed delay is one for each fed back output; a modulated delay is read at a position that is an input of the body, within a range in seconds, and a fixed delay is in seconds too.
/// </remarks>
[<RequireQualifiedAccess>]
type LoopThrough =
    | Delay of seconds: Real64
    | ModulatedDelay of least: Real64 * greatest: Real64

module Operators =

    /// <summary>
    /// What a port of the patch being joined is connected to.
    /// </summary>
    type private Wiring =
        | Existing of node: int
        | Fresh of port: int

    /// <summary>
    /// The first key, from this one on, that is not taken.
    /// </summary>
    /// <param name="taken">The keys already in use.</param>
    /// <param name="key">The key wanted.</param>
    /// <returns>The key itself if it is free, else the first later copy of it that is.</returns>
    [<TailCall>]
    let rec private firstFree taken key =
        match Set.contains key taken with
        | true -> firstFree taken (NodeKey.nextCopy key)
        | false -> key

    /// <summary>
    /// The keys of the nodes that own memory.
    /// </summary>
    /// <param name="nodes">The nodes.</param>
    /// <returns>The set of their keys.</returns>
    let private keysOf nodes =
        nodes |> List.choose (fun node -> Prim.keyOf node.Prim) |> Set.ofList

    /// <summary>
    /// The nodes with every key already taken replaced by its first free copy, in the order of the nodes.
    /// </summary>
    /// <param name="taken">The keys already in use.</param>
    /// <param name="nodes">The nodes to rename.</param>
    /// <returns>The nodes, none of whose keys is in the taken set or repeated.</returns>
    let private withFreeKeys taken nodes =
        nodes
        |> List.mapFold
            (fun used node ->
                match Prim.keyOf node.Prim with
                | None -> node, used
                | Some key ->
                    let free = firstFree used key
                    { node with Prim = Prim.withKey free node.Prim }, Set.add free used)
            taken
        |> fst

    /// <summary>
    /// Appends the nodes of a patch to a draft, each input port of the patch connected as the wiring says.
    /// </summary>
    /// <param name="basis">The draft that is added to.</param>
    /// <param name="second">The patch that is joined on.</param>
    /// <param name="wiring">What each input port of the second patch is connected to.</param>
    /// <returns>The draft with the second patch's nodes added, and the nodes that are the second patch's outputs.</returns>
    let private embed basis second wiring =
        let count = List.length basis.Nodes
        let nodes = Patch.nodes second |> withFreeKeys (keysOf basis.Nodes)

        let placements =
            nodes
            |> List.mapFold
                (fun next node ->
                    match Prim.portOf node.Prim |> Option.map wiring with
                    | Some(Existing target) -> (target, false), next
                    | Some(Fresh _)
                    | None -> (next, true), next + 1)
                count
            |> fst

        let targets = placements |> List.map fst |> List.toArray

        let renamed node =
            match Prim.portOf node.Prim |> Option.map wiring with
            | Some(Fresh port) ->
                { Prim = Prim.Input port
                  Sources = [] }
            | Some(Existing _)
            | None ->
                { node with
                    Sources = node.Sources |> List.map (fun source -> targets[source]) }

        let added =
            List.zip nodes placements
            |> List.choose (fun (node, (_, emitted)) ->
                match emitted with
                | true -> Some(renamed node)
                | false -> None)

        { basis with Nodes = basis.Nodes @ added }, Patch.outputs second |> List.map (fun output -> targets[output])

    /// <summary>
    /// The draft that a patch is.
    /// </summary>
    /// <param name="patch">The patch.</param>
    /// <returns>Its inputs, outputs and nodes.</returns>
    let private draftOf patch =
        { Draft.Inputs = Patch.inputCount patch
          Outputs = Patch.outputs patch
          Nodes = Patch.nodes patch }

    /// <summary>
    /// The first patch feeding the second, output to input by position.
    /// </summary>
    /// <param name="first">The patch that comes first.</param>
    /// <param name="second">The patch that reads its outputs.</param>
    /// <returns>The joined patch.</returns>
    /// <remarks>
    /// With k the smaller of the first's outputs and the second's inputs, the first k outputs feed the first k inputs.
    /// The inputs of the result are the first's, then the second's that found no output; its outputs are the second's,
    /// then the first's that found no input. With the numbers equal this is the sequence of Faust's `:`. The result
    /// is associative; a bundle of wires of the right width is its identity on either side.
    /// </remarks>
    let sequence first second =
        let produced = Patch.outputs first
        let connected = min (List.length produced) (Patch.inputCount second)

        let wiring port =
            match port < connected with
            | true -> Existing produced[port]
            | false -> Fresh(Patch.inputCount first + port - connected)

        let joined, outputs = embed (draftOf first) second wiring

        Patch.settle
            { joined with
                Inputs = Patch.inputCount first + Patch.inputCount second - connected
                Outputs = outputs @ List.skip connected produced }

    /// <summary>
    /// Two patches side by side.
    /// </summary>
    /// <param name="first">The patch on the left.</param>
    /// <param name="second">The patch on the right.</param>
    /// <returns>The patch whose inputs are the first's and then the second's, and whose outputs are likewise.</returns>
    /// <remarks>
    /// Associative; the empty patch is its identity on either side; it interchanges with the sequence when the
    /// arities fit (`(a, b) ; (c, d) = (a ; c), (b ; d)` with `a` and `c`, `b` and `d` joining exactly).
    /// </remarks>
    let alongside first second =
        let joined, outputs =
            embed (draftOf first) second (fun port -> Fresh(Patch.inputCount first + port))

        Patch.settle
            { joined with
                Inputs = Patch.inputCount first + Patch.inputCount second
                Outputs = Patch.outputs first @ outputs }

    /// <summary>
    /// The first patch's outputs fanned out over the second's inputs, input p of the second reading output p mod m.
    /// </summary>
    /// <param name="first">The patch that fans out, with m outputs.</param>
    /// <param name="second">The patch that reads them.</param>
    /// <returns>The joined patch.</returns>
    /// <remarks>
    /// When the first has at least one output and the second has at least as many inputs, every output is read, the
    /// signals are shared and no node is copied. Otherwise it is the sequence. Faust's `&lt;:` with the total rule for
    /// the cases it refuses. A bundle of wires as wide as the first's outputs is its identity on the right.
    /// </remarks>
    let split first second =
        let produced = Patch.outputs first
        let fanned = List.length produced

        match fanned > 0 && Patch.inputCount second >= fanned with
        | true ->
            let joined, outputs = embed (draftOf first) second (fun port -> Existing produced[port % fanned])

            Patch.settle
                { joined with
                    Inputs = Patch.inputCount first
                    Outputs = outputs }
        | false -> sequence first second

    /// <summary>
    /// The first patch's outputs summed, input p of the second reading the sum of outputs p, p + n, p + 2n and so on.
    /// </summary>
    /// <param name="first">The patch whose outputs are summed, with m outputs.</param>
    /// <param name="second">The patch that reads the sums, with n inputs.</param>
    /// <returns>The joined patch.</returns>
    /// <remarks>
    /// When the second has at least one input and the first at least as many outputs, each sum is a left fold of `Add`
    /// in the order of the outputs (the sum of one output is the output itself). Otherwise it is the sequence. Faust's
    /// `:&gt;` with the total rule for the cases it refuses. A bundle of wires as wide as the first's outputs is its
    /// identity on the right.
    /// </remarks>
    let merge first second =
        let produced = Patch.outputs first
        let received = Patch.inputCount second
        let sources = List.length produced

        match received > 0 && sources >= received with
        | true ->
            let sumOf port (count, added) =
                produced
                |> List.indexed
                |> List.filter (fun (position, _) -> position % received = port)
                |> List.fold
                    (fun (accumulated, count, added) (_, node) ->
                        match accumulated with
                        | None -> Some node, count, added
                        | Some previous ->
                            Some count,
                            count + 1,
                            { Prim = Prim.Add
                              Sources = [ previous; node ] }
                            :: added)
                    (None, count, added)

            let sums, (_, added) =
                List.init received id
                |> List.mapFold
                    (fun (count, added) port ->
                        let total, count, added = sumOf port (count, added)
                        total, (count, added))
                    (List.length (Patch.nodes first), [])

            let wiring port =
                match sums[port] with
                | Some node -> Existing node
                | None -> Fresh(Patch.inputCount first + port)

            let summed =
                { draftOf first with
                    Nodes = Patch.nodes first @ List.rev added }

            let joined, outputs = embed summed second wiring

            Patch.settle
                { joined with
                    Inputs = Patch.inputCount first
                    Outputs = outputs }
        | false -> sequence first second

    /// <summary>
    /// The keys of the delays of the feedbacks of a loop, one for each fed back output.
    /// </summary>
    /// <param name="key">The name of the feedback.</param>
    /// <param name="fedBack">The number of fed back outputs.</param>
    /// <param name="body">The body, whose keys are taken.</param>
    /// <returns>The key of each delay, the part j of the key or its first free copy.</returns>
    let private delayKeysOf key fedBack body =
        List.init fedBack id
        |> List.mapFold
            (fun used index ->
                let free = firstFree used (NodeKey.part key index)
                free, Set.add free used)
            (keysOf (Patch.nodes body))
        |> fst
        |> List.toArray

    /// <summary>
    /// The nodes of a body with the input ports before a number replaced and the others renumbered down.
    /// </summary>
    /// <param name="fedBack">How many first input ports are consumed.</param>
    /// <param name="replacement">The node that stands for the input port of a number below `fedBack`.</param>
    /// <param name="nodes">The nodes of the body.</param>
    /// <returns>The nodes, an input beyond the fed back ones renumbered and every other node as it was.</returns>
    let private closedNodes fedBack replacement nodes =
        nodes
        |> List.map (fun node ->
            match Prim.portOf node.Prim with
            | Some port when port < fedBack -> replacement port
            | Some port ->
                { node with
                    Prim = Prim.Input(port - fedBack) }
            | None -> node)

    /// <summary>
    /// A body with its first outputs fed back to its first inputs through a delay, or its first output fed back through a modulated delay.
    /// </summary>
    /// <param name="key">The name of the feedback; the delay of feedback j is named by the part j of this key.</param>
    /// <param name="through">What the loop closes through: a fixed delay of a length, or a modulated delay of a range.</param>
    /// <param name="body">The patch that is fed back.</param>
    /// <returns>The patch with the body's inputs less the fed back ones, and all the body's outputs.</returns>
    /// <remarks>
    /// Through a fixed delay, with f the smaller of the body's inputs and outputs, output j feeds input j for j below f,
    /// through its own delay (Faust's `~`, with the total rule for unequal numbers; f is zero for a body with no input or
    /// no output, which is returned as it is). An input the body never reads gets no delay. A loop without a delay
    /// cannot be written: the length is carried as asked and `compile` refuses one below a sample, and the delay is the
    /// one node that may read a later one (ADR-0001 rule 5).
    /// Through a modulated delay, output 0 is the signal written into the line and input 0 the signal read from it, at
    /// the position that input 1 gives. The position stays an input of the result, now its first, whether or not the body
    /// reads it, and every output is kept. A body with fewer than two inputs or no output has no loop to close and is
    /// returned as it is; an input 0 the body never reads gets no delay.
    /// </remarks>
    let recursion key through body =
        let produced = Patch.outputs body

        match through with
        | LoopThrough.Delay seconds ->
            let fedBack = min (Patch.inputCount body) (List.length produced)
            let delayKeys = delayKeysOf key fedBack body

            let nodes =
                Patch.nodes body
                |> closedNodes fedBack (fun port ->
                    { Prim = Prim.Delay(delayKeys[port], seconds)
                      Sources = [ produced[port] ] })

            Patch.settle
                { Inputs = Patch.inputCount body - fedBack
                  Outputs = produced
                  Nodes = nodes }
        | LoopThrough.ModulatedDelay(least, greatest) ->
            match Patch.inputCount body >= 2 && not (List.isEmpty produced) with
            | false -> body
            | true ->
                let delayKey = (delayKeysOf key 1 body)[0]

                let reads =
                    Patch.nodes body |> List.exists (fun node -> Prim.portOf node.Prim = Some 0)

                let position = { Prim = Prim.Input 0; Sources = [] }

                let prelude, shift =
                    match reads with
                    | true -> [ position ], (+) 1
                    | false -> [], id

                let nodes =
                    Patch.nodes body
                    |> List.map (Node.mapAll shift)
                    |> closedNodes 1 (fun _ ->
                        { Prim = Prim.ModulatedDelay(delayKey, least, greatest)
                          Sources = [ shift produced[0]; 0 ] })

                Patch.settle
                    { Inputs = Patch.inputCount body - 1
                      Outputs = produced |> List.map shift
                      Nodes = prelude @ nodes }
