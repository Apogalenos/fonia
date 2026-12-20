module Fonia.Patch.Tests.DraftSupport

open System
open FsCheck.FSharp
open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// A node.
/// </summary>
/// <param name="prim">The primitive.</param>
/// <param name="sources">The indices of its sources.</param>
/// <returns>The node.</returns>
let node prim sources = { Node.Prim = prim; Sources = sources }

/// <summary>
/// A single-precision value of a number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The value.</returns>
let real32 number = Real32.ofNumber number

/// <summary>
/// A double-precision value of a number.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The value.</returns>
let real64 number = Real64.ofNumber number

/// <summary>
/// The key of a name.
/// </summary>
/// <param name="name">The name.</param>
/// <returns>The key of its first copy.</returns>
let key name = NodeKey.named name

/// <summary>
/// A steady tuning.
/// </summary>
/// <param name="hertz">The frequency.</param>
/// <returns>The tuning.</returns>
let steady hertz = Tuning.Steady(real64 hertz)

/// <summary>
/// A line from zero seconds to the time of one hundred samples.
/// </summary>
/// <param name="startValue">The value at the start.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The line.</returns>
let lineOf startValue endValue =
    { Line.StartTime = real64 0.0
      StartValue = real64 startValue
      EndTime = real64 (100.0 / 48000.0)
      EndValue = real64 endValue }

/// <summary>
/// A duty that must be valid.
/// </summary>
/// <param name="threshold">The steps at which the pulse falls, at least one.</param>
/// <returns>The duty.</returns>
let dutyOf threshold =
    match Duty.ofThreshold threshold with
    | Ok duty -> duty
    | Error error -> failwith $"a duty of the test is refused: %A{error}"

/// <summary>
/// The patch of a draft that must be valid.
/// </summary>
/// <param name="draft">The draft.</param>
/// <returns>The canonical patch.</returns>
let settled draft =
    match Patch.ofDraft draft with
    | Ok patch -> patch
    | Error errors -> failwith $"a draft of the test is refused: %A{errors}"

/// <summary>
/// The draft that a patch is, for settling again.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The draft with the patch's inputs, outputs and nodes.</returns>
let draftOf patch =
    { Draft.Inputs = Patch.inputCount patch
      Outputs = Patch.outputs patch
      Nodes = Patch.nodes patch }

let private realPool = [ 0.0f; -0.0f; 1.0f; 0.5f ]

/// <summary>
/// The primitives that read nothing, with a small pool of parameters so that repeats are frequent.
/// </summary>
/// <param name="index">The index of the node, which makes the keys of the nodes that own memory.</param>
/// <param name="inputs">The number of input ports.</param>
/// <param name="owners">Whether primitives that own memory may be chosen.</param>
/// <returns>The primitives to choose from.</returns>
let private leafPrims index inputs owners =
    let owner = key $"k{index}"

    let memoryless =
        [ for value in realPool -> Prim.Constant(real32 value) ]
        @ [ Prim.Ramp(lineOf 0.0 1.0)
            Prim.Noise(NoiseKey.ofSeed 1UL 0UL)
            Prim.Noise(NoiseKey.ofSeed 1UL 1UL)
            Prim.Envelope [] ]
        @ [ for port in 0 .. inputs - 1 -> Prim.Input port ]
        @ [ Prim.ParameterPort("p", Level, real32 0.5f); Prim.ParameterPort("q", Level, real32 -2.0f) ]

    let owning =
        [ Prim.Sine(owner, steady 440.0)
          Prim.Saw(owner, steady 110.0)
          Prim.Pulse(owner, 0x80000000u, steady 110.0)
          Prim.Triangle(owner, Tuning.Sweeping(lineOf 100.0 200.0))
          Prim.Bank(owner, []) ]

    match owners with
    | true -> memoryless @ owning
    | false -> memoryless

/// <summary>
/// The primitives that read one signal.
/// </summary>
/// <param name="index">The index of the node.</param>
/// <param name="owners">Whether primitives that own memory may be chosen.</param>
/// <returns>The primitives to choose from.</returns>
let private unaryPrims index owners =
    let memoryless =
        [ Prim.Gain(real32 2.0f); Prim.Gain(real32 0.5f); Prim.RampedGain(lineOf 0.0 1.0) ]

    match owners with
    | true -> memoryless @ [ Prim.Operator(key $"k{index}", steady 220.0, real32 1.0f) ]
    | false -> memoryless

let private binaryPrims = [ Prim.Multiply; Prim.Add; Prim.AmplitudeModulate(real32 0.5f) ]

/// <summary>
/// A generator of the node at an index of a draft of a given size.
/// </summary>
/// <param name="total">The number of nodes of the draft.</param>
/// <param name="inputs">The number of input ports.</param>
/// <param name="owners">Whether primitives that own memory may be chosen.</param>
/// <param name="index">The index of the node.</param>
/// <param name="owners">Whether primitives that own memory may be chosen.</param>
/// <returns>The generator.</returns>
let private nodeAt total inputs owners index =
    let earlier = Gen.choose (0, max (index - 1) 0)

    let leaf = Gen.elements (leafPrims index inputs owners) |> Gen.map (fun prim -> node prim [])

    let unary =
        Gen.zip (Gen.elements (unaryPrims index owners)) earlier
        |> Gen.map (fun (prim, source) -> node prim [ source ])

    let binary =
        Gen.zip3 (Gen.elements binaryPrims) earlier earlier
        |> Gen.map (fun (prim, first, second) -> node prim [ first; second ])

    let delay =
        Gen.zip (Gen.choose (1, 3)) (Gen.choose (0, total - 1))
        |> Gen.map (fun (samples, source) -> node (Prim.Delay(key $"k{index}", real64 (float samples / 48000.0))) [ source ])

    match index, owners with
    | 0, true -> Gen.frequency [ 4, leaf; 1, delay ]
    | 0, false -> leaf
    | _, true -> Gen.frequency [ 3, leaf; 4, unary; 4, binary; 2, delay ]
    | _, false -> Gen.frequency [ 3, leaf; 4, unary; 4, binary ]

/// <summary>
/// A generator of the nodes of a draft, from an index on.
/// </summary>
/// <param name="total">The number of nodes of the draft.</param>
/// <param name="inputs">The number of input ports.</param>
/// <param name="owners">Whether primitives that own memory may be chosen.</param>
/// <param name="index">The index of the first node to make.</param>
/// <returns>The generator.</returns>
let rec private nodesFrom total inputs owners index =
    match index = total with
    | true -> Gen.constant []
    | false ->
        nodeAt total inputs owners index
        |> Gen.bind (fun first -> nodesFrom total inputs owners (index + 1) |> Gen.map (fun rest -> first :: rest))

/// <summary>
/// A generator of valid drafts of at most eight nodes, with up to two inputs and up to three outputs; keys are
/// distinct, the pools of parameters are small so that a memoryless node repeats often, and a delay may read a later node.
/// </summary>
/// <param name="owners">Whether primitives that own memory may be chosen.</param>
/// <returns>The generator.</returns>
let draftsWith owners =
    Gen.zip3 (Gen.choose (0, 8)) (Gen.choose (0, 2)) (Gen.choose (0, 3))
    |> Gen.bind (fun (total, inputs, outputCount) ->
        let outputs =
            match total with
            | 0 -> Gen.constant []
            | _ -> Gen.listOfLength outputCount (Gen.choose (0, total - 1))

        Gen.zip (nodesFrom total inputs owners 0) outputs
        |> Gen.map (fun (nodes, outputs) ->
            { Draft.Inputs = inputs
              Outputs = outputs
              Nodes = nodes }))

let drafts = draftsWith true

let memorylessDrafts = draftsWith false

/// <summary>
/// The nodes a node reads at the same instant.
/// </summary>
/// <param name="node">The node.</param>
/// <returns>The sources, none for a delay.</returns>
let sameInstantSources node =
    match Prim.readsPast node.Prim with
    | true -> []
    | false -> node.Sources

/// <summary>
/// The order of a draft's nodes chosen by Kahn's method with a priority per node: at each step the placeable node of
/// least priority.
/// </summary>
/// <param name="nodes">The nodes of the draft.</param>
/// <param name="priorities">One priority per node.</param>
/// <returns>The old indices in the new order.</returns>
let private orderBy nodes priorities =
    let sources = nodes |> List.map sameInstantSources |> List.toArray
    let priority = List.toArray priorities

    let rec place placed waiting =
        match waiting with
        | [] -> List.rev placed
        | _ ->
            let ready = waiting |> List.filter (fun index -> sources[index] |> List.forall (fun source -> List.contains source placed))
            let chosen = ready |> List.minBy (fun index -> priority[index], index)
            place (chosen :: placed) (waiting |> List.filter (fun index -> index <> chosen))

    place [] (List.init (List.length nodes) id)

/// <summary>
/// A draft with its nodes in another valid order and its indices renamed to match.
/// </summary>
/// <param name="priorities">One priority per node, which decides the order.</param>
/// <param name="draft">The draft.</param>
/// <returns>The same graph, laid out differently.</returns>
let reordered priorities draft =
    let order = orderBy draft.Nodes (List.truncate (List.length draft.Nodes) priorities)
    let newIndex = order |> List.indexed |> List.map (fun (position, old) -> old, position) |> Map.ofList
    let renamed = List.map (fun source -> Map.find source newIndex)
    let old = List.toArray draft.Nodes

    { draft with
        Outputs = renamed draft.Outputs
        Nodes =
            order
            |> List.map (fun index ->
                { old[index] with
                    Sources = renamed old[index].Sources }) }

let priorities = Gen.listOfLength 8 (Gen.choose (0, 1000))

/// <summary>
/// A draft in which every node that owns no memory is written twice, the copy straight after the original, the copy
/// reading the copies; the outputs name the originals.
/// </summary>
/// <param name="draft">A draft without a delay.</param>
/// <returns>The doubled draft.</returns>
let doubled draft =
    let slot index = 2 * index

    let both =
        draft.Nodes
        |> List.collect (fun original ->
            let first = { original with Sources = original.Sources |> List.map slot }
            let second = { original with Sources = original.Sources |> List.map (fun source -> slot source + 1) }
            [ first; second ])

    { draft with
        Outputs = draft.Outputs |> List.map slot
        Nodes = both }
