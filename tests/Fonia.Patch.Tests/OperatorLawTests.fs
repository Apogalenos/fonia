module Fonia.Patch.Tests.OperatorLawTests

open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PatchGen

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value written by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Fails the test when a patch is not the table written by hand.
/// </summary>
/// <param name="inputs">The number of inputs written by hand.</param>
/// <param name="outputs">The outputs written by hand.</param>
/// <param name="nodes">The nodes written by hand.</param>
/// <param name="patch">The patch the code produced.</param>
let private tableIs inputs outputs nodes patch =
    same inputs (Patch.inputCount patch)
    same outputs (Patch.outputs patch)
    same nodes (Patch.nodes patch)

/// <summary>
/// A constant patch.
/// </summary>
/// <param name="value">The value.</param>
/// <returns>The patch.</returns>
let private constantOf value = Patch.constant value

/// <summary>
/// The primitive of a constant.
/// </summary>
/// <param name="number">The value.</param>
/// <returns>The primitive.</returns>
let private valueOf number = Prim.Constant(real32 number)

/// <summary>
/// A sequence with the numbers fitting joins output to input by position.
/// </summary>
[<Fact>]
let ``a sequence with the numbers fitting joins output to input by position`` () =
    tableIs
        0
        [ 1 ]
        [ node (valueOf 1.0f) []; node (Prim.Gain(real32 2.0f)) [ 0 ] ]
        (Operators.sequence (constantOf 1.0f) (Patch.gain 2.0f))

/// <summary>
/// A sequence whose second patch has an input too many exposes it as an input of the result, after the first's.
/// </summary>
[<Fact>]
let ``a second patch with an input too many exposes it as an input`` () =
    tableIs
        1
        [ 2 ]
        [ node (Prim.Input 0) []; node (valueOf 1.0f) []; node Prim.Multiply [ 1; 0 ] ]
        (Operators.sequence (constantOf 1.0f) Patch.multiply)

/// <summary>
/// A sequence whose first patch has an output too many exposes it as an output of the result, after the second's.
/// </summary>
[<Fact>]
let ``a first patch with an output too many exposes it as an output`` () =
    let pair = Operators.alongside (constantOf 1.0f) (constantOf 2.0f)

    tableIs
        0
        [ 2; 1 ]
        [ node (valueOf 1.0f) []; node (valueOf 2.0f) []; node (Prim.Gain(real32 2.0f)) [ 0 ] ]
        (Operators.sequence pair (Patch.gain 2.0f))

/// <summary>
/// Two patches side by side keep their inputs and outputs in order.
/// </summary>
[<Fact>]
let ``two patches side by side keep their inputs and outputs in order`` () =
    tableIs
        2
        [ 2; 3 ]
        [ node (Prim.Input 0) []
          node (Prim.Input 1) []
          node (Prim.Gain(real32 2.0f)) [ 0 ]
          node (Prim.Gain(real32 3.0f)) [ 1 ] ]
        (Operators.alongside (Patch.gain 2.0f) (Patch.gain 3.0f))

/// <summary>
/// A split reads each output of the first as many times as the second has inputs for it, sharing the signal.
/// </summary>
[<Fact>]
let ``a split reads the outputs round the inputs of the second`` () =
    tableIs 0 [ 0; 0; 0 ] [ node (valueOf 1.0f) [] ] (Operators.split (constantOf 1.0f) (Patch.wires 3))

    let pair = Operators.alongside (constantOf 1.0f) (constantOf 2.0f)
    tableIs 0 [ 0; 1; 0 ] [ node (valueOf 1.0f) []; node (valueOf 2.0f) [] ] (Operators.split pair (Patch.wires 3))

    tableIs
        0
        [ 2 ]
        [ node (valueOf 1.0f) []; node (valueOf 2.0f) []; node Prim.Multiply [ 0; 1 ] ]
        (Operators.split pair Patch.multiply)

/// <summary>
/// A split that cannot fan out is a sequence: nothing is dropped.
/// </summary>
[<Fact>]
let ``a split with fewer inputs than outputs is a sequence`` () =
    let pair = Operators.alongside (constantOf 1.0f) (constantOf 2.0f)
    same (Operators.sequence pair (Patch.gain 2.0f)) (Operators.split pair (Patch.gain 2.0f))
    same (Operators.sequence Patch.empty (Patch.gain 2.0f)) (Operators.split Patch.empty (Patch.gain 2.0f))

/// <summary>
/// A merge sums the outputs that fall on one input as a left fold in the order of the outputs.
/// </summary>
[<Fact>]
let ``a merge sums the outputs of one input in order`` () =
    let pair = Operators.alongside (constantOf 1.0f) (constantOf 2.0f)

    tableIs
        0
        [ 3 ]
        [ node (valueOf 1.0f) []; node (valueOf 2.0f) []; node Prim.Add [ 0; 1 ]; node (Prim.Gain(real32 2.0f)) [ 2 ] ]
        (Operators.merge pair (Patch.gain 2.0f))

    let triple = Operators.alongside pair (constantOf 4.0f)

    tableIs
        0
        [ 4 ]
        [ node (valueOf 1.0f) []
          node (valueOf 2.0f) []
          node (valueOf 4.0f) []
          node Prim.Add [ 0; 1 ]
          node Prim.Add [ 3; 2 ] ]
        (Operators.merge triple Patch.wire)

    tableIs
        0
        [ 4 ]
        [ node (valueOf 1.0f) []
          node (valueOf 2.0f) []
          node (valueOf 4.0f) []
          node Prim.Add [ 0; 2 ]
          node Prim.Add [ 3; 1 ] ]
        (Operators.merge triple Patch.add)

/// <summary>
/// A merge that cannot sum is a sequence: nothing is dropped.
/// </summary>
[<Fact>]
let ``a merge with fewer outputs than inputs is a sequence`` () =
    same (Operators.sequence (constantOf 1.0f) Patch.add) (Operators.merge (constantOf 1.0f) Patch.add)
    same (Operators.sequence Patch.add Patch.empty) (Operators.merge Patch.add Patch.empty)

/// <summary>
/// A recursion feeds the first outputs back to the first inputs through delays named from its key.
/// </summary>
[<Fact>]
let ``a recursion feeds the first outputs back through delays`` () =
    let comb = Operators.sequence Patch.add (Patch.gain 0.5f)

    tableIs
        1
        [ 3 ]
        [ node (Prim.Input 0) []
          node (Prim.Delay(key "fb/0", real64 (1.0 / 48000.0))) [ 3 ]
          node Prim.Add [ 1; 0 ]
          node (Prim.Gain(real32 0.5f)) [ 2 ] ]
        (Operators.recursion (key "fb") (LoopThrough.Delay(real64 (1.0 / 48000.0))) comb)

    tableIs 0 [ 0 ] [ node (Prim.Delay(key "k/0", real64 (5.0 / 48000.0))) [ 0 ] ] (Operators.recursion (key "k") (LoopThrough.Delay(real64 (5.0 / 48000.0))) Patch.wire)

/// <summary>
/// Each fed back output goes through its own delay to the input of the same number, and an input beyond the fed back ones
/// is renumbered.
/// </summary>
[<Fact>]
let ``each fed back output goes to the input of its own number`` () =
    let pair = Operators.alongside (Patch.gain 2.0f) (Patch.gain 3.0f)

    tableIs
        0
        [ 2; 3 ]
        [ node (Prim.Delay(key "k/0", real64 (2.0 / 48000.0))) [ 2 ]
          node (Prim.Delay(key "k/1", real64 (2.0 / 48000.0))) [ 3 ]
          node (Prim.Gain(real32 2.0f)) [ 0 ]
          node (Prim.Gain(real32 3.0f)) [ 1 ] ]
        (Operators.recursion (key "k") (LoopThrough.Delay(real64 (2.0 / 48000.0))) pair)

    let wide = Operators.alongside (Patch.gain 2.0f) Patch.multiply

    tableIs
        1
        [ 3; 4 ]
        [ node (Prim.Input 0) []
          node (Prim.Delay(key "k/0", real64 (2.0 / 48000.0))) [ 3 ]
          node (Prim.Delay(key "k/1", real64 (2.0 / 48000.0))) [ 4 ]
          node (Prim.Gain(real32 2.0f)) [ 1 ]
          node Prim.Multiply [ 2; 0 ] ]
        (Operators.recursion (key "k") (LoopThrough.Delay(real64 (2.0 / 48000.0))) wide)

/// <summary>
/// A recursion has no loop to close for a body without an input or without an output, nor for an input nothing reads.
/// </summary>
[<Fact>]
let ``a recursion with nothing to feed back is the body`` () =
    let source = constantOf 1.0f
    same source (Operators.recursion (key "k") (LoopThrough.Delay(real64 (1.0 / 48000.0))) source)
    same Patch.empty (Operators.recursion (key "k") (LoopThrough.Delay(real64 (1.0 / 48000.0))) Patch.empty)

    let unused = settled { Draft.Inputs = 1; Outputs = [ 0 ]; Nodes = [ node (valueOf 1.0f) [] ] }
    tableIs 0 [ 0 ] [ node (valueOf 1.0f) [] ] (Operators.recursion (key "k") (LoopThrough.Delay(real64 (1.0 / 48000.0))) unused)

/// <summary>
/// The same patch twice has its nodes that own memory kept apart by copy number, in whatever grouping.
/// </summary>
[<Fact>]
let ``a patch joined with itself gives its owners the next copies and shares none`` () =
    let tone = Patch.sine (key "s") (steady 440.0)

    let expected =
        [ node (Prim.Sine(key "s", steady 440.0)) []
          node (Prim.Sine(NodeKey.nextCopy (key "s"), steady 440.0)) []
          node (Prim.Sine(NodeKey.nextCopy (NodeKey.nextCopy (key "s")), steady 440.0)) [] ]

    tableIs 0 [ 0; 1; 2 ] expected (Operators.alongside (Operators.alongside tone tone) tone)
    tableIs 0 [ 0; 1; 2 ] expected (Operators.alongside tone (Operators.alongside tone tone))

/// <summary>
/// A node that owns no memory is shared when the same patch is used twice: two copies of a noise source are one node.
/// </summary>
[<Fact>]
let ``a memoryless patch joined with itself is one node`` () =
    let hiss = Patch.noise (NoiseKey.ofSeed 3UL 4UL)
    tableIs 0 [ 0; 0 ] [ node (Prim.Noise(NoiseKey.ofSeed 3UL 4UL)) [] ] (Operators.alongside hiss hiss)

/// <summary>
/// Fails the test, naming the law, when a condition does not hold.
/// </summary>
/// <param name="law">The name of the law.</param>
/// <param name="condition">Whether it held.</param>
let private holds law condition =
    if not condition then
        Assert.Fail $"the law failed: {law}"

/// <summary>
/// The number of nodes of a patch that own memory.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The count.</returns>
let private ownersIn patch =
    Patch.nodes patch |> List.filter (fun current -> Prim.ownsMemory current.Prim) |> List.length

/// <summary>
/// The arity that the sequence gives: the inputs, then the outputs.
/// </summary>
/// <param name="first">The first patch.</param>
/// <param name="second">The second patch.</param>
/// <returns>The inputs and the outputs of their sequence by the rule.</returns>
let private sequenceArity first second =
    let fits = min (Patch.outputCount first) (Patch.inputCount second)

    Patch.inputCount first + Patch.inputCount second - fits,
    Patch.outputCount second + Patch.outputCount first - fits

/// <summary>
/// The arity of a patch.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The inputs and the outputs.</returns>
let private arityOf patch = Patch.inputCount patch, Patch.outputCount patch

/// <summary>
/// The sequence is associative.
/// </summary>
/// <param name="first">The first patch.</param>
/// <param name="second">The second patch.</param>
/// <param name="third">The third patch.</param>
/// <returns>Whether both groupings are the same table.</returns>
let private sequenceAssociates first second third =
    Operators.sequence (Operators.sequence first second) third = Operators.sequence first (Operators.sequence second third)

/// <summary>
/// The parallel operator is associative.
/// </summary>
/// <param name="first">The first patch.</param>
/// <param name="second">The second patch.</param>
/// <param name="third">The third patch.</param>
/// <returns>Whether both groupings are the same table.</returns>
let private alongsideAssociates first second third =
    Operators.alongside (Operators.alongside first second) third = Operators.alongside first (Operators.alongside second third)

/// <summary>
/// Sequence and parallel interchange when the arities fit.
/// </summary>
/// <param name="a">The upper patch of the first stage.</param>
/// <param name="b">The lower patch of the first stage.</param>
/// <param name="c">The upper patch of the second stage, with as many inputs as a has outputs.</param>
/// <param name="d">The lower patch of the second stage, with as many inputs as b has outputs.</param>
/// <returns>Whether both ways of joining them are the same table.</returns>
let private interchanges a b c d =
    let stages = Operators.sequence (Operators.alongside a b) (Operators.alongside c d)
    stages = Operators.alongside (Operators.sequence a c) (Operators.sequence b d)

/// <summary>
/// The wires, the empty patch and the split and the merge with a bundle of wires are identities.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>Whether every identity holds for it.</returns>
let private identitiesHold patch =
    let wired count = Patch.wires count
    Operators.sequence (wired (Patch.inputCount patch)) patch = patch
    && Operators.sequence patch (wired (Patch.outputCount patch)) = patch
    && Operators.alongside Patch.empty patch = patch
    && Operators.alongside patch Patch.empty = patch
    && Operators.split patch (wired (Patch.outputCount patch)) = patch
    && Operators.merge patch (wired (Patch.outputCount patch)) = patch

/// <summary>
/// A split into any number of inputs is a fan out to that many wires and then the sequence; so is a merge.
/// </summary>
/// <param name="first">The first patch.</param>
/// <param name="second">The second patch.</param>
/// <returns>Whether both decompositions hold, where the split and the merge apply.</returns>
let private fanOutDecomposes first second =
    let fan = Patch.outputCount first
    let inputs = Patch.inputCount second

    let splitting =
        match fan > 0 && inputs >= fan with
        | true -> Operators.split first second = Operators.sequence (Operators.split first (Patch.wires inputs)) second
        | false -> true

    let merging =
        match inputs > 0 && fan >= inputs with
        | true -> Operators.merge first second = Operators.sequence (Operators.merge first (Patch.wires inputs)) second
        | false -> true

    splitting && merging

let private pool =
    [ Patch.empty
      Patch.wire
      Patch.wires 2
      constantOf 1.0f
      constantOf -0.0f
      Patch.gain 2.0f
      Patch.multiply
      Patch.add
      Patch.sine (key "x") (steady 440.0)
      Patch.operator (key "y") (steady 220.0) 2.0f
      Patch.delay (key "z") (3.0 / 48000.0)
      Operators.alongside (constantOf 1.0f) (constantOf 2.0f)
      Operators.split (constantOf 1.0f) (Patch.wires 2)
      Operators.recursion (key "r") (LoopThrough.Delay(real64 (1.0 / 48000.0))) (Operators.sequence Patch.add (Patch.gain 0.5f))
      Operators.recursion
          (key "m")
          (LoopThrough.ModulatedDelay(real64 (2.0 / 48000.0), real64 (9.0 / 48000.0)))
          (Operators.sequence Patch.add (Patch.gain 0.5f)) ]

/// <summary>
/// The laws hold for every triple and quadruple of a pool of fixed small patches, the empty patch and a bundle of
/// wires among them.
/// </summary>
[<Fact>]
let ``the laws hold on fixed small patches`` () =
    for first in pool do
        holds "identities" (identitiesHold first)

        for second in pool do
            holds "fan out" (fanOutDecomposes first second)

            for third in pool do
                let distinct = List.length (List.distinct [ first; second; third ]) = 3

                match distinct with
                | true ->
                    holds "sequence" (sequenceAssociates first second third)
                    holds "parallel" (alongsideAssociates first second third)
                | false -> ()

    for a in pool do
        for b in pool do
            for c in pool do
                for d in pool do
                    let fitting = Patch.outputCount a = Patch.inputCount c && Patch.outputCount b = Patch.inputCount d
                    let distinct = List.length (List.distinct [ a; b; c; d ]) = 4

                    match fitting && distinct with
                    | true -> holds "interchange" (interchanges a b c d)
                    | false -> ()

/// <summary>
/// The sequence is associative on generated patches, whatever their arities.
/// </summary>
[<Property(MaxTest = 400)>]
let ``the sequence is associative`` () =
    Prop.forAll (Arb.fromGen (Gen.zip3 (patchOf "a" 2) (patchOf "b" 2) (patchOf "c" 2))) (fun (a, b, c) ->
        sequenceAssociates a b c)

/// <summary>
/// The parallel operator is associative on generated patches.
/// </summary>
[<Property(MaxTest = 400)>]
let ``the parallel operator is associative`` () =
    Prop.forAll (Arb.fromGen (Gen.zip3 (patchOf "a" 2) (patchOf "b" 2) (patchOf "c" 2))) (fun (a, b, c) ->
        alongsideAssociates a b c)

/// <summary>
/// Sequence and parallel interchange on generated patches whose arities fit.
/// </summary>
[<Property(MaxTest = 400)>]
let ``sequence and parallel interchange`` () =
    let fitted =
        Gen.zip (patchOf "a" 2) (patchOf "b" 2)
        |> Gen.bind (fun (a, b) ->
            Gen.zip (withInputs "c" (Patch.outputCount a)) (withInputs "d" (Patch.outputCount b))
            |> Gen.map (fun (c, d) -> a, b, c, d))

    Prop.forAll (Arb.fromGen fitted) (fun (a, b, c, d) -> interchanges a b c d)

/// <summary>
/// A bundle of wires, the empty patch, and the split and the merge with a bundle of wires, are identities.
/// </summary>
[<Property(MaxTest = 150)>]
let ``the wires the empty patch and the split and merge with wires are identities`` () =
    Prop.forAll (Arb.fromGen (patchOf "a" 3)) identitiesHold

/// <summary>
/// A split and a merge are a fan out to wires followed by the sequence.
/// </summary>
[<Property(MaxTest = 400)>]
let ``a split and a merge are a fan out to wires and then the sequence`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (patchOf "a" 2) (patchOf "b" 2))) (fun (a, b) -> fanOutDecomposes a b)

/// <summary>
/// A patch joined on to a sequence is the sequence of the patch joined, for the split and the merge, when the first fits.
/// </summary>
[<Property(MaxTest = 400)>]
let ``a split and a merge go through a sequence that fits`` () =
    let fitted =
        patchOf "a" 2
        |> Gen.bind (fun a ->
            Gen.zip (withInputs "b" (Patch.outputCount a)) (patchOf "c" 2) |> Gen.map (fun (b, c) -> a, b, c))

    Prop.forAll (Arb.fromGen fitted) (fun (a, b, c) ->
        Operators.sequence a (Operators.split b c) = Operators.split (Operators.sequence a b) c
        && Operators.sequence a (Operators.merge b c) = Operators.merge (Operators.sequence a b) c)

/// <summary>
/// The arity of the sequence and of the parallel operator follows the rule.
/// </summary>
[<Property(MaxTest = 400)>]
let ``the arity of a sequence and of a parallel follows the rule`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (patchOf "a" 2) (patchOf "b" 2))) (fun (a, b) ->
        arityOf (Operators.sequence a b) = sequenceArity a b
        && arityOf (Operators.alongside a b)
           = (Patch.inputCount a + Patch.inputCount b, Patch.outputCount a + Patch.outputCount b))

/// <summary>
/// The split and the merge have the arity of the second patch's outputs and the first's inputs where they fan out or
/// sum, and that of the sequence elsewhere.
/// </summary>
[<Property(MaxTest = 400)>]
let ``the arity of a split and of a merge follows the rule`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (patchOf "a" 2) (patchOf "b" 2))) (fun (a, b) ->
        let fan = Patch.outputCount a
        let inputs = Patch.inputCount b
        let direct = Patch.inputCount a, Patch.outputCount b

        let splitArity =
            match fan > 0 && inputs >= fan with
            | true -> direct
            | false -> sequenceArity a b

        let mergeArity =
            match inputs > 0 && fan >= inputs with
            | true -> direct
            | false -> sequenceArity a b

        arityOf (Operators.split a b) = splitArity && arityOf (Operators.merge a b) = mergeArity)

/// <summary>
/// A recursion has the body's outputs and the body's inputs less those fed back.
/// </summary>
[<Property(MaxTest = 150)>]
let ``a recursion keeps the outputs and consumes the fed back inputs`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (patchOf "a" 3) (Gen.choose (1, 5)))) (fun (body, samples) ->
        let fed = min (Patch.inputCount body) (Patch.outputCount body)
        let looped = Operators.recursion (key "loop") (LoopThrough.Delay(real64 (float samples / 48000.0))) body

        let delaysOf patch =
            Patch.nodes patch |> List.filter (fun current -> Prim.readsPast current.Prim) |> List.length

        let used =
            Patch.nodes body
            |> List.filter (fun current ->
                match Prim.portOf current.Prim with
                | Some port -> port < fed
                | None -> false)
            |> List.length

        arityOf looped = (Patch.inputCount body - fed, Patch.outputCount body)
        && delaysOf looped = used + delaysOf body)

/// <summary>
/// A recursion through a modulated delay consumes the delayed signal when the body has a position input and an output, and keeps every output.
/// </summary>
[<Property(MaxTest = 150)>]
let ``a recursion through a modulated delay consumes one input and keeps the outputs`` () =
    Prop.forAll (Arb.fromGen (patchOf "a" 3)) (fun body ->
        let looped =
            Operators.recursion (key "loop") (LoopThrough.ModulatedDelay(real64 (2.0 / 48000.0), real64 (9.0 / 48000.0))) body

        let closes = Patch.inputCount body >= 2 && Patch.outputCount body >= 1

        let reads =
            Patch.nodes body |> List.exists (fun current -> current.Prim = Prim.Input 0)

        let modulatedIn patch =
            Patch.nodes patch |> List.filter (fun current -> current.Prim.IsModulatedDelay) |> List.length

        let consumed =
            match closes with
            | true -> 1
            | false -> 0

        let added =
            match closes && reads with
            | true -> 1
            | false -> 0

        arityOf looped = (Patch.inputCount body - consumed, Patch.outputCount body)
        && modulatedIn looped = modulatedIn body + added)

/// <summary>
/// Whatever the operators build is a canonical table: every draft check passes and settling changes nothing.
/// </summary>
[<Property(MaxTest = 150)>]
let ``whatever the operators build is a canonical table`` () =
    Prop.forAll (Arb.fromGen (patchOf "a" 3)) (fun patch -> Patch.ofDraft (draftOf patch) = Ok patch)

/// <summary>
/// Nodes that own memory are never shared: joining two patches that give the same names keeps every node that owns
/// memory, renamed by copy, and no two hold one key.
/// </summary>
[<Property(MaxTest = 400)>]
let ``nodes that own memory are never shared even under the same names`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (patchOf "a" 2) (patchOf "a" 2))) (fun (a, b) ->
        let owners joined = ownersIn joined
        let keysOf joined = Patch.nodes joined |> List.choose (fun current -> Prim.keyOf current.Prim)

        [ Operators.sequence a b; Operators.alongside a b; Operators.split a b; Operators.merge a b ]
        |> List.forall (fun joined ->
            owners joined = ownersIn a + ownersIn b
            && List.length (keysOf joined) = List.length (List.distinct (keysOf joined))))

/// <summary>
/// The generator reaches what the laws are about: a feedback, a fan out that shares, a sum, nodes that own memory, a
/// patch with no input and a patch with several, and every output count from none to four.
/// </summary>
[<Fact>]
let ``the generator reaches recursion fan out sums owners and every arity`` () =
    let patches = Gen.sample 400 (patchOf "a" 3) |> Array.toList

    let any condition = patches |> List.exists condition

    let nodesWith condition patch =
        Patch.nodes patch |> List.exists (fun current -> condition current)

    let isSum current =
        match current.Prim with
        | Prim.Add -> true
        | Prim.Input _
        | Prim.ParameterPort _
        | Prim.Flow _
        | Prim.Constant _
        | Prim.Ramp _
        | Prim.Noise _
        | Prim.SampleSource _
        | Prim.Envelope _
        | Prim.Gain _
        | Prim.RampedGain _
        | Prim.Multiply
        | Prim.AmplitudeModulate _
        | Prim.Sine _
        | Prim.Operator _
        | Prim.Saw _
        | Prim.Pulse _
        | Prim.Triangle _
        | Prim.AdditiveWave _
        | Prim.Bank _
        | Prim.Delay _
        | Prim.ModulatedDelay _
        | Prim.Biquad _
        | Prim.OnePole _
        | Prim.StateVariableFilter _
        | Prim.Shaper _
        | Prim.Quantiser _
        | Prim.Hold _
        | Prim.StringLoop _
        | Prim.ShapedString _
        | Prim.BowedString _
        | Prim.ModalBank _
        | Prim.Pickup _
        | Prim.LevelFollower _
        | Prim.GainCurve _
        | Prim.DecibelLevel
        | Prim.DecibelGain -> false

    let feedsBack patch =
        Patch.nodes patch
        |> List.indexed
        |> List.exists (fun (index, current) -> Prim.readsPast current.Prim && List.exists (fun source -> source >= index) current.Sources)

    let shared patch =
        Patch.outputs patch |> List.length > (Patch.outputs patch |> List.distinct |> List.length)

    let throughModulated patch =
        Patch.nodes patch |> List.exists (fun current -> current.Prim.IsModulatedDelay)

    Assert.True(any feedsBack, "a feedback")
    Assert.True(any throughModulated, "a loop through a modulated delay")
    Assert.True(any shared, "an output shared by two ports")
    Assert.True(any (nodesWith isSum), "a sum")
    Assert.True(any (fun patch -> ownersIn patch >= 3), "three owners")
    Assert.True(any (fun patch -> Patch.inputCount patch = 0), "no input")
    Assert.True(any (fun patch -> Patch.inputCount patch >= 3), "three inputs")

    for count in 0..4 do
        Assert.True(any (fun patch -> Patch.outputCount patch = count), $"{count} outputs")
