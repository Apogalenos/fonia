module Fonia.Patch.Tests.PatchTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport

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
/// A draft with no input.
/// </summary>
/// <param name="outputs">The outputs.</param>
/// <param name="nodes">The nodes.</param>
/// <returns>The draft.</returns>
let private closed outputs nodes =
    { Draft.Inputs = 0
      Outputs = outputs
      Nodes = nodes }

let private one = Prim.Constant(real32 1.0f)
let private two = Prim.Constant(real32 2.0f)
let private doubleGain = Prim.Gain(real32 2.0f)

/// <summary>
/// The empty patch has no input, no node and no output.
/// </summary>
[<Fact>]
let ``the empty patch has no input no node and no output`` () =
    tableIs 0 [] [] Patch.empty
    same Patch.empty (settled (closed [] []))

/// <summary>
/// A constant is one node read by the one output.
/// </summary>
[<Fact>]
let ``a constant is one node that is the output`` () =
    tableIs 0 [ 0 ] [ node one [] ] (Patch.constant 1.0f)

/// <summary>
/// A primitive with sources reads the inputs of its patch in order.
/// </summary>
[<Fact>]
let ``a primitive with sources reads the inputs of its patch in order`` () =
    tableIs 1 [ 1 ] [ node (Prim.Input 0) []; node doubleGain [ 0 ] ] (Patch.gain 2.0f)

    tableIs
        2
        [ 2 ]
        [ node (Prim.Input 0) []; node (Prim.Input 1) []; node Prim.Multiply [ 0; 1 ] ]
        Patch.multiply

    tableIs
        2
        [ 2 ]
        [ node (Prim.Input 0) []; node (Prim.Input 1) []; node (Prim.AmplitudeModulate(real32 0.5f)) [ 0; 1 ] ]
        (Patch.amplitudeModulate 0.5f)

    tableIs
        1
        [ 1 ]
        [ node (Prim.Input 0) []; node (Prim.Operator(key "lead", steady 220.0, real32 3.0f)) [ 0 ] ]
        (Patch.operator (key "lead") (steady 220.0) 3.0f)

/// <summary>
/// A bundle of wires reads each input straight to the output of the same number.
/// </summary>
[<Fact>]
let ``a bundle of wires gives each input as the output of the same number`` () =
    tableIs 3 [ 0; 1; 2 ] [ node (Prim.Input 0) []; node (Prim.Input 1) []; node (Prim.Input 2) [] ] (Patch.wires 3)
    tableIs 1 [ 0 ] [ node (Prim.Input 0) [] ] Patch.wire
    tableIs 0 [] [] (Patch.wires 0)
    tableIs 0 [] [] (Patch.wires -4)

/// <summary>
/// Every constructor of a leaf makes a patch whose inputs are the primitive's sources and whose last node is the
/// primitive, and a primitive that owns memory carries the key it was given.
/// </summary>
[<Fact>]
let ``every leaf constructor makes the arity of its primitive`` () =
    let leaves =
        [ Patch.constant 1.0f
          Patch.ramp (lineOf 0.0 1.0)
          Patch.noise (NoiseKey.ofSeed 7UL 0UL)
          Patch.envelope []
          Patch.gain 1.0f
          Patch.rampedGain (lineOf 0.0 1.0)
          Patch.multiply
          Patch.add
          Patch.amplitudeModulate 0.25f
          Patch.sine (key "a") (steady 440.0)
          Patch.operator (key "b") (steady 440.0) 1.0f
          Patch.saw (key "c") (steady 110.0)
          Patch.pulse (key "d") (1.0 / 4294967296.0) (steady 110.0)
          Patch.triangle (key "e") (steady 110.0)
          Patch.bank (key "f") []
          Patch.delay (key "g") (1.0 / 48000.0) ]

    for leaf in leaves do
        let last = Patch.nodes leaf |> List.last
        same (Prim.arity last.Prim) (Patch.inputCount leaf)
        same (Prim.arity last.Prim) (List.length last.Sources)
        same [ Patch.inputCount leaf ] (Patch.outputs leaf)

/// <summary>
/// Exactly the oscillators and the delay own memory, and only the delay reads the past.
/// </summary>
[<Fact>]
let ``the oscillators and the delay own memory and only the delay reads the past`` () =
    let owners =
        [ Prim.Sine(key "a", steady 1.0)
          Prim.Operator(key "a", steady 1.0, real32 1.0f)
          Prim.Saw(key "a", steady 1.0)
          Prim.Pulse(key "a", 1u, steady 1.0)
          Prim.Triangle(key "a", steady 1.0)
          Prim.Bank(key "a", [])
          Prim.Delay(key "a", real64 (1.0 / 48000.0)) ]

    let others =
        [ Prim.Input 0
          one
          Prim.Ramp(lineOf 0.0 1.0)
          Prim.Noise(NoiseKey.ofSeed 1UL 1UL)
          Prim.Envelope []
          doubleGain
          Prim.RampedGain(lineOf 0.0 1.0)
          Prim.Multiply
          Prim.Add
          Prim.AmplitudeModulate(real32 1.0f) ]

    same [ true; true; true; true; true; true; true ] (owners |> List.map Prim.ownsMemory)
    same (List.replicate (List.length others) false) (others |> List.map Prim.ownsMemory)
    same [ false; false; false; false; false; false; true ] (owners |> List.map Prim.readsPast)
    same (List.replicate (List.length others) false) (others |> List.map Prim.readsPast)

    same
        (List.replicate (List.length owners) true)
        (owners |> List.map (fun prim -> Prim.keyOf prim = Some(key "a")))

    same (List.replicate (List.length others) None) (others |> List.map Prim.keyOf)

/// <summary>
/// The rate of a node is read from its primitive: a constant, a ramp, or audio.
/// </summary>
[<Fact>]
let ``the rate of a node is a constant a ramp or audio`` () =
    let rateOf prim =
        match prim with
        | Prim.ConstantRate -> "constant"
        | Prim.RampRate -> "ramp"
        | Prim.AudioRate -> "audio"

    same "constant" (rateOf one)
    same "ramp" (rateOf (Prim.Ramp(lineOf 0.0 1.0)))
    same "audio" (rateOf (Prim.RampedGain(lineOf 0.0 1.0)))
    same "audio" (rateOf (Prim.Noise(NoiseKey.ofSeed 0UL 0UL)))
    same "audio" (rateOf (Prim.Input 0))
    same "audio" (rateOf (Prim.Delay(key "d", real64 (1.0 / 48000.0))))

/// <summary>
/// A delay shorter than one sample is refused by its one maker.
/// </summary>
[<Fact>]
let ``a delay length below one is refused and one or more is kept`` () =
    for samples in [ 0; -1; Int32.MinValue ] do
        same (Error(LengthBelowOne samples)) (DelayLength.create samples)

    for samples in [ 1; 2; 48000; Int32.MaxValue ] do
        match DelayLength.create samples with
        | Ok(DelayLength.DelayLength found) -> same samples found
        | Error error -> Assert.Fail $"a length of {samples} is refused: %A{error}"

/// <summary>
/// Minus zero and plus zero are two values, every not-a-number is one value, and other numbers keep their bits.
/// </summary>
[<Fact>]
let ``numbers are held by their bits with one not-a-number`` () =
    Assert.NotEqual(real32 0.0f, real32 -0.0f)
    Assert.NotEqual(real64 0.0, real64 -0.0)
    let otherNaN32 = BitConverter.UInt32BitsToSingle 0xFFC00001u
    let otherNaN64 = BitConverter.UInt64BitsToDouble 0x7FF0000000000001UL
    same (real32 Single.NaN) (real32 otherNaN32)
    same (real64 Double.NaN) (real64 otherNaN64)
    same 0x7FC00000u (Real32.bits (real32 otherNaN32))
    same 0x7FF8000000000000UL (Real64.bits (real64 otherNaN64))
    same 0x80000000u (Real32.bits (real32 -0.0f))
    same 0x8000000000000000UL (Real64.bits (real64 -0.0))
    same 0x3F800000u (Real32.bits (real32 1.0f))
    same 0x3FF0000000000000UL (Real64.bits (real64 1.0))

/// <summary>
/// A number read back from its value is the number, bit for bit, unless it was a not-a-number.
/// </summary>
[<Property(MaxTest = 500)>]
let ``a number read back from its value has the same bits`` () =
    let anyBits = Gen.choose (Int32.MinValue, Int32.MaxValue) |> Gen.map uint32

    Prop.forAll (Arb.fromGen anyBits) (fun bits ->
        let number = BitConverter.UInt32BitsToSingle bits
        let (Real32.Real32 back) = real32 number

        Single.IsNaN number || BitConverter.SingleToUInt32Bits back = bits)

/// <summary>
/// Two nodes of the same memoryless primitive on the same sources are one node, and nothing reads the second.
/// </summary>
[<Fact>]
let ``two equal memoryless nodes are one node`` () =
    let draft = closed [ 2 ] [ node one []; node one []; node Prim.Add [ 0; 1 ] ]
    tableIs 0 [ 1 ] [ node one []; node Prim.Add [ 0; 0 ] ] (settled draft)

/// <summary>
/// Interning cascades: nodes that become equal once their sources are one node are one node too.
/// </summary>
[<Fact>]
let ``interning cascades up the table`` () =
    let draft =
        closed
            [ 4 ]
            [ node one []; node one []; node doubleGain [ 0 ]; node doubleGain [ 1 ]; node Prim.Add [ 2; 3 ] ]

    tableIs 0 [ 2 ] [ node one []; node doubleGain [ 0 ]; node Prim.Add [ 1; 1 ] ] (settled draft)

/// <summary>
/// The same primitive on different sources is two nodes.
/// </summary>
[<Fact>]
let ``the same primitive on different sources is two nodes`` () =
    let draft = closed [ 2; 3 ] [ node one []; node two []; node doubleGain [ 0 ]; node doubleGain [ 1 ] ]

    tableIs
        0
        [ 2; 3 ]
        [ node one []; node two []; node doubleGain [ 0 ]; node doubleGain [ 1 ] ]
        (settled draft)

/// <summary>
/// Minus zero and plus zero are never one node.
/// </summary>
[<Fact>]
let ``minus zero and plus zero are two nodes and two not-a-numbers are one`` () =
    let zeros = closed [ 0; 1 ] [ node (Prim.Constant(real32 -0.0f)) []; node (Prim.Constant(real32 0.0f)) [] ]

    tableIs
        0
        [ 1; 0 ]
        [ node (Prim.Constant(real32 0.0f)) []; node (Prim.Constant(real32 -0.0f)) [] ]
        (settled zeros)

    let notNumbers =
        closed
            [ 0; 1 ]
            [ node (Prim.Constant(real32 (BitConverter.UInt32BitsToSingle 0x7FC00001u))) []
              node (Prim.Constant(real32 (BitConverter.UInt32BitsToSingle 0xFFC00000u))) [] ]

    same 1 (List.length (Patch.nodes (settled notNumbers)))

/// <summary>
/// A node that owns memory is never shared: two oscillators of the same parameters under two keys are two nodes.
/// </summary>
[<Fact>]
let ``two oscillators with the same parameters and two keys are two nodes`` () =
    let sines =
        closed
            [ 2 ]
            [ node (Prim.Sine(key "b", steady 440.0)) []
              node (Prim.Sine(key "a", steady 440.0)) []
              node Prim.Add [ 0; 1 ] ]

    tableIs
        0
        [ 2 ]
        [ node (Prim.Sine(key "a", steady 440.0)) []
          node (Prim.Sine(key "b", steady 440.0)) []
          node Prim.Add [ 1; 0 ] ]
        (settled sines)

/// <summary>
/// Two delays of the same length on the same source are two nodes; they differ by their keys.
/// </summary>
[<Fact>]
let ``two delays on the same source are two nodes`` () =
    let draft =
        closed
            [ 1; 2 ]
            [ node one []
              node (Prim.Delay(key "x", real64 (4.0 / 48000.0))) [ 0 ]
              node (Prim.Delay(key "y", real64 (4.0 / 48000.0))) [ 0 ] ]

    same 3 (List.length (Patch.nodes (settled draft)))

/// <summary>
/// A noise source is a pure function of its key: one key is one node, two keys are two nodes.
/// </summary>
[<Fact>]
let ``two noise nodes with one key are one node and with two keys are two`` () =
    let draft whole second =
        closed
            [ 2 ]
            [ node (Prim.Noise(NoiseKey.ofSeed 5UL whole)) []
              node (Prim.Noise(NoiseKey.ofSeed 5UL second)) []
              node Prim.Add [ 0; 1 ] ]

    tableIs 0 [ 1 ] [ node (Prim.Noise(NoiseKey.ofSeed 5UL 0UL)) []; node Prim.Add [ 0; 0 ] ] (settled (draft 0UL 0UL))
    same 3 (List.length (Patch.nodes (settled (draft 0UL 1UL))))

/// <summary>
/// The table is in order of level: a node follows the nodes it reads, and the nodes of one level are in the order of
/// their primitive and sources.
/// </summary>
[<Fact>]
let ``the table is ordered by level and then by content`` () =
    let draft = closed [ 3 ] [ node one []; node doubleGain [ 0 ]; node two []; node Prim.Add [ 1; 2 ] ]

    tableIs
        0
        [ 3 ]
        [ node one []; node two []; node doubleGain [ 0 ]; node Prim.Add [ 2; 1 ] ]
        (settled draft)

/// <summary>
/// A delay may read a node that stands later: its output does not depend on it at the same instant.
/// </summary>
[<Fact>]
let ``a delay may read a later node`` () =
    let draft = closed [ 0 ] [ node (Prim.Delay(key "d", real64 (3.0 / 48000.0))) [ 1 ]; node one [] ]

    tableIs 0 [ 1 ] [ node one []; node (Prim.Delay(key "d", real64 (3.0 / 48000.0))) [ 0 ] ] (settled draft)

/// <summary>
/// A feedback through a delay is one node that reads a node that reads it.
/// </summary>
[<Fact>]
let ``a node that reads a delay may feed it`` () =
    let draft =
        { Draft.Inputs = 1
          Outputs = [ 2 ]
          Nodes =
            [ node (Prim.Delay(key "loop", real64 (1.0 / 48000.0))) [ 2 ]
              node (Prim.Input 0) []
              node Prim.Add [ 0; 1 ] ] }

    tableIs
        1
        [ 2 ]
        [ node (Prim.Input 0) []; node (Prim.Delay(key "loop", real64 (1.0 / 48000.0))) [ 2 ]; node Prim.Add [ 1; 0 ] ]
        (settled draft)

/// <summary>
/// Every fault of a draft is refused, each with its own error, and all at once.
/// </summary>
[<Fact>]
let ``every fault of a draft is refused with its own error`` () =
    let refused draft = Patch.draftErrors draft
    same [ NegativeInputs -1 ] (refused { Draft.Inputs = -1; Outputs = []; Nodes = [] })
    same [ SourceCountDiffers(0, 1, 0) ] (refused (closed [] [ node doubleGain [] ]))
    same [ SourceCountDiffers(1, 0, 1) ] (refused (closed [] [ node one []; node one [ 0 ] ]))
    same [ SourceOutOfRange(1, 5) ] (refused (closed [] [ node one []; node doubleGain [ 5 ] ]))
    same [ SourceOutOfRange(1, -1) ] (refused (closed [] [ node one []; node doubleGain [ -1 ] ]))
    same [ SourceNotEarlier(0, 0) ] (refused (closed [] [ node doubleGain [ 0 ] ]))
    same [ SourceNotEarlier(0, 1) ] (refused (closed [] [ node doubleGain [ 1 ]; node one [] ]))
    same [ PortOutOfRange(0, 0) ] (refused (closed [] [ node (Prim.Input 0) [] ]))
    same [ PortOutOfRange(0, -1) ] (refused { Draft.Inputs = 1; Outputs = []; Nodes = [ node (Prim.Input -1) [] ] })
    same [ OutputOutOfRange(1, 1) ] (refused (closed [ 0; 1 ] [ node one [] ]))
    same [ OutputOutOfRange(0, -1) ] (refused (closed [ -1 ] [ node one [] ]))

    same
        [ KeyRepeated(key "a", 0, 1) ]
        (refused (closed [] [ node (Prim.Sine(key "a", steady 1.0)) []; node (Prim.Saw(key "a", steady 2.0)) [] ]))

    same
        [ NegativeInputs -2; SourceCountDiffers(0, 1, 0); OutputOutOfRange(0, 3) ]
        (refused { Draft.Inputs = -2; Outputs = [ 3 ]; Nodes = [ node doubleGain [] ] })

    same [] (refused (closed [ 0 ] [ node one [] ]))

/// <summary>
/// A refused draft is not a patch.
/// </summary>
[<Fact>]
let ``a refused draft gives an error and not a patch`` () =
    same (Error [ OutputOutOfRange(0, 9) ]) (Patch.ofDraft (closed [ 9 ] []))

/// <summary>
/// The meaning of a node: its primitive over the meanings of its sources, a delay cut off at its key.
/// </summary>
type private Term = Term of Prim * Term list

/// <summary>
/// The meaning of every output of a draft and of the source of every delay, by the delay's key.
/// </summary>
/// <param name="draft">The draft.</param>
/// <returns>The terms of the outputs, and the terms of the delays' sources.</returns>
let private meaningOf draft =
    let nodes = List.toArray draft.Nodes

    let rec termOf index =
        let current = nodes[index]

        match Prim.readsPast current.Prim with
        | true -> Term(current.Prim, [])
        | false -> Term(current.Prim, current.Sources |> List.map termOf)

    let delayed =
        draft.Nodes
        |> List.choose (fun current ->
            match Prim.readsPast current.Prim, current.Sources with
            | true, [ source ] -> Some(Prim.keyOf current.Prim, termOf source)
            | true, _
            | false, _ -> None)
        |> List.sort

    draft.Outputs |> List.map termOf, delayed

/// <summary>
/// Settling keeps what every output and every delay's source computes.
/// </summary>
[<Property(MaxTest = 500)>]
let ``settling keeps the meaning of the draft`` () =
    Prop.forAll (Arb.fromGen drafts) (fun draft -> meaningOf draft = meaningOf (draftOf (settled draft)))

/// <summary>
/// Settling a patch again changes nothing.
/// </summary>
[<Property(MaxTest = 500)>]
let ``settling is idempotent`` () =
    Prop.forAll (Arb.fromGen drafts) (fun draft ->
        let patch = settled draft
        settled (draftOf patch) = patch)

/// <summary>
/// Every source of a node stands at a lower index, except a delay's.
/// </summary>
[<Property(MaxTest = 500)>]
let ``every source of a node but a delay's stands lower`` () =
    Prop.forAll (Arb.fromGen drafts) (fun draft ->
        let patch = settled draft
        let count = List.length (Patch.nodes patch)

        Patch.nodes patch
        |> List.indexed
        |> List.forall (fun (index, current) ->
            current.Sources
            |> List.forall (fun source ->
                source >= 0 && source < count && (Prim.readsPast current.Prim || source < index))))

/// <summary>
/// A node that owns no memory appears once for one primitive on the same sources; a node that owns memory is never
/// lost nor merged, and no two of them hold one key.
/// </summary>
[<Property(MaxTest = 500)>]
let ``memoryless nodes are interned and nodes that own memory are never shared`` () =
    Prop.forAll (Arb.fromGen drafts) (fun draft ->
        let settledNodes = Patch.nodes (settled draft)

        let memoryless =
            settledNodes |> List.filter (fun current -> not (Prim.ownsMemory current.Prim))

        let keysOf nodes = nodes |> List.choose (fun current -> Prim.keyOf current.Prim)

        let ownersAfter = keysOf settledNodes
        let ownersBefore = keysOf draft.Nodes

        List.length memoryless = List.length (List.distinct memoryless)
        && List.sort ownersAfter = List.sort ownersBefore
        && List.length ownersAfter = List.length (List.distinct ownersAfter))

/// <summary>
/// The table does not depend on the order the nodes were written in.
/// </summary>
[<Property(MaxTest = 500)>]
let ``the table does not depend on the order the nodes were written in`` () =
    Prop.forAll (Arb.fromGen (Gen.zip drafts priorities)) (fun (draft, priorities) ->
        settled (reordered priorities draft) = settled draft)

/// <summary>
/// A draft in which every memoryless node is written twice settles to the table of the draft written once.
/// </summary>
[<Property(MaxTest = 500)>]
let ``a draft with every node written twice gives the same table`` () =
    Prop.forAll (Arb.fromGen memorylessDrafts) (fun draft -> settled (doubled draft) = settled draft)

/// <summary>
/// The patch of a draft has the draft's number of inputs and of outputs.
/// </summary>
[<Property(MaxTest = 200)>]
let ``settling keeps the arity`` () =
    Prop.forAll (Arb.fromGen drafts) (fun draft ->
        let patch = settled draft
        Patch.inputCount patch = draft.Inputs && Patch.outputCount patch = List.length draft.Outputs)
