module Fonia.Patch.Tests.LivenessTests

open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PatchGen
open Fonia.Patch.Tests.PlanSupport

let private constant = Prim.Constant(real32 1.0f)
let private gain = Prim.Gain(real32 2.0f)
let private other = Prim.Gain(real32 3.0f)
let private operator = Prim.Operator(key "o", steady 220.0, real32 1.0f)

/// <summary>
/// The slot of each node and the slot count of a table.
/// </summary>
/// <param name="nodes">The table.</param>
/// <param name="outputs">The outputs.</param>
/// <returns>The slots by node, and the count.</returns>
let private slotsOf nodes outputs =
    let allocation = Liveness.assign nodes outputs
    List.init (List.length nodes) (fun index -> Map.find index allocation.Slots), allocation.Count

/// <summary>
/// A chain of gains, which work in place, lives in one slot.
/// </summary>
[<Fact>]
let ``a chain of gains works in place in one slot`` () =
    same ([ 0; 0; 0 ], 1) (slotsOf [ node constant []; node gain [ 0 ]; node other [ 1 ] ] [ 2 ])

/// <summary>
/// A phase-modulated oscillator does not work in place, so its output takes another slot.
/// </summary>
[<Fact>]
let ``a kernel that does not work in place never shares its source's slot`` () =
    same ([ 0; 1 ], 2) (slotsOf [ node constant []; node operator [ 0 ] ] [ 1 ])

/// <summary>
/// Two sources read for the last time by a product both fall free, and a later node reuses the slot that is free.
/// </summary>
[<Fact>]
let ``a slot is reused after its last reader`` () =
    let nodes =
        [ node constant []
          node constant []
          node Prim.Multiply [ 0; 1 ]
          node constant []
          node Prim.Add [ 2; 3 ] ]

    same ([ 0; 1; 0; 1; 0 ], 2) (slotsOf nodes [ 4 ])

/// <summary>
/// A node read by two later nodes keeps its slot until the later of them.
/// </summary>
[<Fact>]
let ``a node read twice keeps its slot until its later reader`` () =
    let nodes =
        [ node constant []
          node gain [ 0 ]
          node other [ 0 ]
          node Prim.Add [ 1; 2 ] ]

    same ([ 0; 1; 0; 0 ], 2) (slotsOf nodes [ 3 ])

/// <summary>
/// A node that reads one source twice, in place at both positions, shares its slot.
/// </summary>
[<Fact>]
let ``a product of a node with itself works in place`` () =
    same ([ 0; 0 ], 1) (slotsOf [ node constant []; node Prim.Multiply [ 0; 0 ] ] [ 1 ])

/// <summary>
/// The outputs of a patch stay in their slots to the end of the block.
/// </summary>
[<Fact>]
let ``the outputs of a patch are never given up`` () =
    let nodes = [ node constant []; node constant []; node Prim.Add [ 0; 1 ] ]
    same ([ 0; 1; 1 ], 2) (slotsOf nodes [ 0; 2 ])

/// <summary>
/// A node that nothing reads gives up its slot at once.
/// </summary>
[<Fact>]
let ``a node nothing reads gives its slot up at its own step`` () =
    same ([ 0; 0 ], 1) (slotsOf [ node constant []; node constant [] ] [ 1 ])

/// <summary>
/// The source of a delay is read after every node has run, so its slot is kept to the end.
/// </summary>
[<Fact>]
let ``the source of a delay keeps its slot to the end of the block`` () =
    let nodes =
        [ node (Prim.Delay(key "d", real64 (4.0 / 48000.0))) [ 1 ]
          node constant []
          node gain [ 1 ] ]

    same ([ 0; 0; 1 ], 2) (slotsOf nodes [ 2 ])

/// <summary>
/// A feedback table puts the sum, which the delay reads, in the slot of the output.
/// </summary>
[<Fact>]
let ``a feedback loop's sum lives to the end and the delay's output falls free after its reader`` () =
    let nodes =
        [ node (Prim.Delay(key "d", real64 (1.0 / 48000.0))) [ 3 ]
          node gain [ 0 ]
          node constant []
          node Prim.Add [ 2; 1 ] ]

    same ([ 0; 0; 1; 0 ], 2) (slotsOf nodes [ 3 ])

/// <summary>
/// A ramped gain takes a scratch slot besides its own, and a bank takes two.
/// </summary>
[<Fact>]
let ``scratch slots are other than the output and the sources and are made when none is free`` () =
    let ramped = Liveness.assign [ node constant []; node (Prim.RampedGain(lineOf 0.0 1.0)) [ 0 ] ] [ 1 ]
    same 2 ramped.Count
    same (Map.ofList [ 1, [ 1 ] ]) ramped.Scratch
    same (Map.ofList [ 0, 0; 1, 0 ]) ramped.Slots

    let bank = Liveness.assign [ node (Prim.Bank(key "b", [])) [] ] [ 0 ]
    same 3 bank.Count
    same (Map.ofList [ 0, [ 1; 2 ] ]) bank.Scratch

/// <summary>
/// A scratch block takes the lowest free slot other than the output's before a new one is made.
/// </summary>
[<Fact>]
let ``a scratch block takes a free slot other than the output's before a new one is made`` () =
    let nodes =
        [ node constant []
          node constant []
          node constant []
          node Prim.Add [ 0; 1 ]
          node Prim.Add [ 3; 2 ]
          node (Prim.Bank(key "b", [])) [] ]

    let allocation = Liveness.assign nodes [ 4; 5 ]
    same (Map.ofList [ 0, 0; 1, 1; 2, 2; 3, 0; 4, 0; 5, 1 ]) allocation.Slots
    same (Map.ofList [ 5, [ 2; 3 ] ]) allocation.Scratch
    same 4 allocation.Count

/// <summary>
/// A scratch block is never in the slot of a source that is read for the last time by the same step, even when the output went to a lower free slot.
/// </summary>
[<Fact>]
let ``a scratch block is never in the slot of a source read by its own step`` () =
    let nodes =
        [ node constant []
          node constant []
          node gain [ 0 ]
          node (Prim.RampedGain(lineOf 0.0 1.0)) [ 1 ] ]

    let allocation = Liveness.assign nodes [ 3 ]
    same (Map.ofList [ 0, 0; 1, 1; 2, 0; 3, 0 ]) allocation.Slots
    same (Map.ofList [ 3, [ 2 ] ]) allocation.Scratch
    same 3 allocation.Count

/// <summary>
/// The last step that reads each node, by the definition and not by the code.
/// </summary>
/// <param name="nodes">The table.</param>
/// <param name="outputs">The outputs.</param>
/// <param name="index">The node.</param>
/// <returns>The last step that reads it, the number of nodes for the end of the block, its own step when nothing reads it.</returns>
let private lastRead nodes outputs index =
    let count = List.length nodes

    let readers =
        nodes
        |> List.indexed
        |> List.collect (fun (reader, each) ->
            each.Sources
            |> List.filter (fun source -> source = index)
            |> List.map (fun _ ->
                match Prim.readsPast each.Prim with
                | true -> count
                | false -> reader))

    let leaving =
        match List.contains index outputs with
        | true -> [ count ]
        | false -> []

    match readers @ leaving with
    | [] -> index
    | found -> List.max found

/// <summary>
/// The two nodes that share a slot are never alive together, unless the later kernel works in place on the earlier node.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>Whether the assignment is sound.</returns>
let private sound patch =
    let nodes = Patch.nodes patch
    let outputs = Patch.outputs patch
    let allocation = Liveness.assign nodes outputs
    let slot index = Map.find index allocation.Slots
    let last = lastRead nodes outputs
    let count = List.length nodes

    let sharing =
        [ for first in 0 .. count - 1 do
              for later in first + 1 .. count - 1 do
                  if slot first = slot later then
                      first, later ]

    let pairsSound =
        sharing
        |> List.forall (fun (first, later) ->
            let laterNode = List.item later nodes

            let readsInPlace =
                laterNode.Sources
                |> List.indexed
                |> List.forall (fun (position, source) ->
                    source <> first || List.contains position (Liveness.inPlace laterNode.Prim))

            last first < later || (last first = later && not (Prim.readsPast laterNode.Prim) && readsInPlace))

    let scratchSound =
        allocation.Scratch
        |> Map.forall (fun index scratch ->
            let node = List.item index nodes

            let busy =
                slot index
                :: [ for earlier in 0 .. index - 1 do
                         if last earlier >= index then
                             slot earlier ]

            let busyForReader = busy @ (node.Sources |> List.map slot)
            List.length (List.distinct scratch) = List.length scratch
            && scratch |> List.forall (fun each -> not (List.contains each busyForReader)))

    let withinCount =
        [ 0 .. count - 1 ] |> List.forall (fun index -> slot index < allocation.Count)
        && allocation.Scratch |> Map.forall (fun _ scratch -> scratch |> List.forall (fun each -> each < allocation.Count))

    pairsSound && scratchSound && withinCount && allocation.Count <= count + 2 * count

/// <summary>
/// On generated patches, no two nodes alive at once share a slot, scratch blocks are free of everything alive, and every slot is counted.
/// </summary>
[<Property(MaxTest = 400)>]
let ``no two live nodes share a slot on generated patches`` () =
    Prop.forAll (Arb.fromGen (patchOf "p" 3)) sound

/// <summary>
/// The same check with tables that have delays and gains in a loop, built by the recursion operator.
/// </summary>
[<Fact>]
let ``no two live nodes share a slot in a recursion`` () =
    let body = Operators.sequence (Operators.alongside Patch.add Patch.wire) (Patch.multiply)
    let looped = Operators.recursion (key "r") (LoopThrough.Delay(real64 (3.0 / 48000.0))) body
    Assert.True(sound looped)
