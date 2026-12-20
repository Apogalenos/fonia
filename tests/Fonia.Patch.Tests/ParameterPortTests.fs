module Fonia.Patch.Tests.ParameterPortTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport

/// <summary>
/// The bytes of an unsigned 32-bit number written by hand, least significant first.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The four bytes.</returns>
let private word value =
    [ value &&& 0xFFu; (value >>> 8) &&& 0xFFu; (value >>> 16) &&& 0xFFu; (value >>> 24) &&& 0xFFu ]
    |> List.map byte

let private header = [ 0x46uy; 0x4Fuy; 0x4Euy; 0x49uy; 0x41uy; 0x50uy; 0x41uy; 0x54uy ] @ word 2u

/// <summary>
/// The faults with a not-a-number value written as zero, so that two lists of them compare with F# equality.
/// </summary>
/// <param name="faults">The faults.</param>
/// <returns>The faults, the violation of a not-a-number kept.</returns>
let private comparable faults =
    faults
    |> List.map (fun fault ->
        match fault with
        | ParameterRefused(node, found) when Double.IsNaN found.Found -> ParameterRefused(node, { found with Found = 0.0 })
        | other -> other)

/// <summary>
/// A parameter port of the role level with a name and a default, as a patch.
/// </summary>
/// <param name="name">The name.</param>
/// <param name="value">The default.</param>
/// <returns>The patch with no input and one output.</returns>
let private port name value = Patch.parameterPort name Level value

/// <summary>
/// The sum of patches with one output each, added two by two from the left.
/// </summary>
/// <param name="patches">The patches, at least one.</param>
/// <returns>The patch with one output.</returns>
let private summed patches =
    patches
    |> List.reduce (fun total each -> Operators.sequence (Operators.alongside total each) Patch.add)

/// <summary>
/// The faults of the one node patch of a port.
/// </summary>
/// <param name="name">The name.</param>
/// <param name="value">The default.</param>
/// <returns>The faults compile finds.</returns>
let private faultsOfPort name value = faultsOf (compiled (port name value))

/// <summary>
/// A port encodes as tag 29, its name as sixteen bit units, its role as one byte and its default as the bits of a single, byte for byte.
/// </summary>
[<Fact>]
let ``a parameter port encodes its tag its name and its default byte for byte`` () =
    let expected =
        header
        @ word 0u
        @ word 1u
        @ ([ 29uy ] @ word 4u @ [ 0x67uy; 0uy; 0x61uy; 0uy; 0x69uy; 0uy; 0x6Euy; 0uy ] @ [ 0uy ] @ word 0x3F000000u @ word 0u)
        @ word 1u
        @ word 0u

    same (List.toArray expected) (PatchHash.encode (port "gain" 0.5f))

/// <summary>
/// The hashes of six patches with ports, made by the oracle's Python from the specification alone, are the code's.
/// </summary>
[<Fact>]
let ``patches with ports have the hashes the oracle's Python gives`` () =
    same "6e19ed2a7d6de3aa69f4fb06d1f9bb1e4f6abc93e783a24f4978be3666c5c44b" (PatchHash.hash (port "gain" 0.5f))

    same
        "6b4e0a6cfff469484494b6adc26458471fb6f1631a029613061fdd5e3a874705"
        (PatchHash.hash (summed [ port "b" 1.0f; port "a" -0.0f ]))

    same
        "223e1963f60e67951cc3f6c00a66155249d14b3092ecd83ed5df181e6dfd9b8e"
        (PatchHash.hash (Operators.alongside (Operators.alongside (port "" 0.0f) (port "a bé" 3.0f)) (port "a bé" 4.0f)))

    same "09a28a5f4e19e8a67da57d8816cba6a475e0abb284f6a12cfb94d94a56ff287e" (PatchHash.hash (port "n" nanf))

    same
        "9b0ec23b291a1bb3f3457a3552d1ec8841e90022c892d5a7705eb55a47382df5"
        (PatchHash.hash (Patch.parameterPort "pitch" Frequency 440.0f))

    same
        "95a900f3ba35882d6c681ed780c67f948d92e9cd432f98c4de66e25806f189f5"
        (PatchHash.hash (
            Operators.alongside
                (Operators.alongside (port "a" 1.0f) (Patch.parameterPort "a" Frequency 1.0f))
                (Patch.parameterPort "b" StartSteps 2.0f)
        ))

/// <summary>
/// The name, the role, the default and the sign of a zero default each change the hash.
/// </summary>
[<Fact>]
let ``changing the name or the default of a port changes the hash`` () =
    let hashes =
        [ port "a" 1.0f
          port "b" 1.0f
          port "a" 2.0f
          port "a" 0.0f
          port "a" -0.0f
          port "" 1.0f
          port "a" infinityf
          Patch.parameterPort "a" Frequency 1.0f
          Patch.parameterPort "a" Factor 1.0f ]
        |> List.map PatchHash.hash

    same (List.length hashes) (List.length (List.distinct hashes))

/// <summary>
/// A null name is the empty name, and the patch holds it so.
/// </summary>
[<Fact>]
let ``a null name is the empty name`` () =
    same (Patch.nodes (port "" 1.0f)) (Patch.nodes (port null 1.0f))

/// <summary>
/// A port owns no memory, reads nothing, and has no key, no state and no delay.
/// </summary>
[<Fact>]
let ``a port owns no memory and reads nothing`` () =
    let prim = Prim.ParameterPort("a", Level, real32 1.0f)
    same 0 (Prim.arity prim)
    same false (Prim.ownsMemory prim)
    same None (Prim.keyOf prim)
    same false (Prim.readsPast prim)
    same prim (Prim.withKey (key "other") prim)
    same [] (Footprint.initialCells prim)
    same 0 (Footprint.delaySamples (rateOf 48000) prim)
    same 0 (Liveness.scratchCount prim)

/// <summary>
/// The same name with the same default is one node; another name or another default is another node.
/// </summary>
[<Fact>]
let ``two ports of one name and default are one node`` () =
    let twice = Operators.alongside (port "a" 1.0f) (port "a" 1.0f)
    same 1 (List.length (Patch.nodes twice))
    same [ 0; 0 ] (Patch.outputs twice)
    same 2 (List.length (Patch.nodes (Operators.alongside (port "a" 1.0f) (port "a" 2.0f))))
    same 2 (List.length (Patch.nodes (Operators.alongside (port "a" 1.0f) (port "b" 1.0f))))
    same 2 (List.length (Patch.nodes (Operators.alongside (port "a" 0.0f) (port "a" -0.0f))))

/// <summary>
/// A port prints its name quoted, escaped as a key's is, its role and its default.
/// </summary>
[<Fact>]
let ``a port prints its name and its default`` () =
    same "patch inputs 0 outputs [0]\n0: parameter \"gain\" role level default 0.5" (Print.patch (port "gain" 0.5f))
    same "patch inputs 0 outputs [0]\n0: parameter \"a\\\"b\" role level default -0" (Print.patch (port "a\"b" -0.0f))
    same "patch inputs 0 outputs [0]\n0: parameter \"\" role level default NaN" (Print.patch (port "" nanf))

    same
        "patch inputs 0 outputs [0]\n0: parameter \"pitch\" role frequency default 440"
        (Print.patch (Patch.parameterPort "pitch" Frequency 440.0f))

/// <summary>
/// The plan lists its ports by name, compared as code units, one for each name, and each step reads its port by that position: the table settles same-level nodes by their primitive, so the ports stand in the table in that order too.
/// </summary>
[<Fact>]
let ``the plan lists its ports by name in code unit order`` () =
    let patch = summed [ port "b" 1.0f; port "a" 2.0f; port "B" 3.0f; port "a2" 4.0f ]
    let plan = planOf (compiled patch)

    let expected =
        [ { PortName = "B"; PortRole = Level; PortDefault = 3.0f }
          { PortName = "a"; PortRole = Level; PortDefault = 2.0f }
          { PortName = "a2"; PortRole = Level; PortDefault = 4.0f }
          { PortName = "b"; PortRole = Level; PortDefault = 1.0f } ]

    same expected (Plan.ports plan)

    let reads =
        Plan.steps plan
        |> List.choose (fun step ->
            match step with
            | Step.ParameterPort(number, slot) -> Some(number, slot)
            | _ -> None)

    same [ 0; 1; 2; 3 ] (List.map fst reads)
    same 4 (reads |> List.map snd |> List.distinct |> List.length)

/// <summary>
/// A plan with no port lists none, and a port has no cell, no ring and no state.
/// </summary>
[<Fact>]
let ``a port adds no state to the plan`` () =
    same [] (Plan.ports (planOf (compiled (Patch.constant 1.0f))))
    let plan = planOf (compiled (summed [ port "a" 1.0f; port "b" 2.0f ]))
    same [] (Plan.initialCells plan)
    same [] (Plan.rings plan)
    same 128 (Plan.innerBlockCap plan)

/// <summary>
/// Two defaults for one name are refused with both of them, and each later node that differs from the first is refused once.
/// </summary>
[<Fact>]
let ``two defaults for one name are refused carrying both`` () =
    let two = summed [ port "x" 1.0f; port "x" 2.0f ]
    same [ PortDefaultsDiffer("x", 0, real32 1.0f, 1, real32 2.0f) ] (faultsOf (compiled two))

    let three = summed [ port "x" 1.0f; port "y" 5.0f; port "x" 2.0f; port "x" 3.0f ]

    same
        [ PortDefaultsDiffer("x", 0, real32 1.0f, 1, real32 2.0f)
          PortDefaultsDiffer("x", 0, real32 1.0f, 2, real32 3.0f) ]
        (faultsOf (compiled three))

    same
        [ PortDefaultsDiffer("x", 0, real32 0.0f, 1, real32 -0.0f) ]
        (faultsOf (compiled (summed [ port "x" 0.0f; port "x" -0.0f ])))

    Assert.True((compiled (summed [ port "x" 1.0f; port "y" 1.0f ])).IsOk)

/// <summary>
/// The legal form of a name: one to 64 units, the first a letter of the ASCII alphabet, the others letters, digits, underscore, hyphen or full stop.
/// </summary>
[<Fact>]
let ``names in the legal form are accepted`` () =
    for name in [ "a"; "Z"; "gain"; "cut-off"; "cut_off"; "cut.off"; "a1"; "A_b-c.9"; String('a', 64); "a" + String('9', 63) ] do
        same None (Ports.nameFault name)
        Assert.True((compiled (port name 0.5f)).IsOk, name)

/// <summary>
/// Each way a name can be wrong has its own fault with the facts.
/// </summary>
[<Fact>]
let ``names outside the legal form are refused with the fault`` () =
    let cases =
        [ "", NameEmpty
          String('a', 65), NameTooLong(65, 64)
          String('a', 200), NameTooLong(200, 64)
          " a", NameCharacterRefused(0, ' ')
          "1a", NameCharacterRefused(0, '1')
          "_a", NameCharacterRefused(0, '_')
          "-a", NameCharacterRefused(0, '-')
          ".a", NameCharacterRefused(0, '.')
          "é", NameCharacterRefused(0, 'é')
          "a b", NameCharacterRefused(1, ' ')
          "a/b", NameCharacterRefused(1, '/')
          "a\"", NameCharacterRefused(1, '"')
          "ab\n", NameCharacterRefused(2, '\n')
          "a٣", NameCharacterRefused(1, '٣')
          "a𝄞", NameCharacterRefused(1, '\uD834')
          String('\uDD1E', 1), NameCharacterRefused(0, '\uDD1E') ]

    for name, fault in cases do
        same (Some fault) (Ports.nameFault name)
        same [ PortNameRefused(0, name, fault) ] (faultsOfPort name 0.5f)

    same (Some NameEmpty) (Ports.nameFault null)
    same [ PortNameRefused(0, "", NameEmpty) ] (faultsOfPort null 0.5f)

/// <summary>
/// Any name made of the legal characters, first a letter, up to 64 units, is accepted; one more unit is not.
/// </summary>
[<Property(MaxTest = 300)>]
let ``every name made of legal characters is accepted`` () =
    let letters = [ 'a' .. 'z' ] @ [ 'A' .. 'Z' ]
    let others = letters @ [ '0' .. '9' ] @ [ '_'; '-'; '.' ]

    let names =
        Gen.map2
            (fun first rest -> String(Array.ofList (first :: rest)))
            (Gen.elements letters)
            (Gen.listOfLength 63 (Gen.elements others) |> Gen.map2 (fun count all -> List.truncate count all) (Gen.choose (0, 63)))

    Prop.forAll (Arb.fromGen names) (fun name ->
        Ports.nameFault name = None && Ports.nameFault (name + String('a', 65 - String.length name)) = Some(NameTooLong(65, 64)))

/// <summary>
/// A default that is not a finite number is outside every range and is refused as a parameter, whatever the name; the largest numbers and the zeros are finite.
/// </summary>
[<Fact>]
let ``a default must be a finite number`` () =
    let refusal value violation =
        [ ParameterRefused(0, { Parameter = Parameter.whole Level; Found = float value; Violation = violation }) ]

    same (comparable (refusal nanf NotANumber)) (comparable (faultsOfPort "x" nanf))
    same (refusal infinityf (AboveHighest(float Single.MaxValue))) (faultsOfPort "x" infinityf)
    same (refusal -infinityf (BelowLowest(-(float Single.MaxValue)))) (faultsOfPort "x" -infinityf)

    for value in [ Single.MaxValue; Single.MinValue; Single.Epsilon; -0.0f; 0.0f; 1.0e-30f ] do
        Assert.True((compiled (port "x" value)).IsOk, string value)

/// <summary>
/// A node with a bad name and a bad default has both faults, the default's first, and every bad node is reported in the order of the table.
/// </summary>
[<Fact>]
let ``every fault of every port is reported in the order of the table`` () =
    let patch = summed [ port "1" nanf; port "ok" 1.0f; port "b d" 2.0f ]

    same
        (comparable
            [ ParameterRefused(0, { Parameter = Parameter.whole Level; Found = nan; Violation = NotANumber })
              PortNameRefused(0, "1", NameCharacterRefused(0, '1'))
              PortNameRefused(1, "b d", NameCharacterRefused(1, ' ')) ])
        (comparable (faultsOf (compiled patch)))

/// <summary>
/// A port that is the cut-off of a state-variable filter is not a constant, so no cut-off range is checked for it.
/// </summary>
[<Fact>]
let ``a port as a cut-off is never checked as a constant`` () =
    let filter = Patch.stateVariableFilter (key "v") LowPassOutput 0.7
    let patch = Operators.sequence (Operators.alongside (Patch.noise (NoiseKey.ofSeed 1UL 2UL)) (port "cut" 5.0f)) filter
    Assert.True((compiled patch).IsOk)

/// <summary>
/// Patches drawn with ports compile or are refused for a stated fault alone, and a port is never a step that holds state.
/// </summary>
[<Property(MaxTest = 300)>]
let ``drawn drafts with ports compile with one port for each name`` () =
    Prop.forAll (Arb.fromGen drafts) (fun draft ->
        let patch = settled draft

        match compiled patch with
        | Error _ -> true
        | Ok plan ->
            let names =
                Patch.nodes patch
                |> List.choose (fun each ->
                    match each.Prim with
                    | Prim.ParameterPort(name, _, _) -> Some name
                    | _ -> None)
                |> List.distinct
                |> List.sort

            names = (Plan.ports plan |> List.map _.PortName))

/// <summary>
/// The ports of a table take the first default of a name in the table's order, and each later node that disagrees is named with the first.
/// </summary>
[<Fact>]
let ``the ports of a table take the first default and name each disagreement`` () =
    let nodes =
        [ node (Prim.ParameterPort("b", Level, real32 1.0f)) []
          node (Prim.ParameterPort("a", Level, real32 2.0f)) []
          node (Prim.Constant(real32 9.0f)) []
          node (Prim.ParameterPort("b", Level, real32 3.0f)) []
          node (Prim.ParameterPort("a", Level, real32 2.0f)) []
          node (Prim.ParameterPort("b", Level, real32 4.0f)) [] ]

    same [ { PortName = "a"; PortRole = Level; PortDefault = 2.0f }; { PortName = "b"; PortRole = Level; PortDefault = 1.0f } ] (Ports.listed nodes)

    same
        [ "b", (0, real32 1.0f), (3, real32 3.0f)
          "b", (0, real32 1.0f), (5, real32 4.0f) ]
        (Ports.disagreements nodes)

    same [] (Ports.listed [])
    same [] (Ports.disagreements [ node (Prim.Constant(real32 1.0f)) [] ])

/// <summary>
/// A frequency port holds a default from minus half the rate to half the rate inclusive, and a level port every finite single; each bound is checked at the rate of the render, in both directions.
/// </summary>
[<Fact>]
let ``a default must lie in the range of its role at the rate`` () =
    let frequency value = Patch.parameterPort "f" Frequency value
    Assert.True((compiled (frequency 24000.0f)).IsOk)
    Assert.True((compiled (frequency -24000.0f)).IsOk)
    Assert.True((compiled (frequency 0.0f)).IsOk)

    let refusal found violation =
        [ ParameterRefused(0, { Parameter = Parameter.whole Frequency; Found = found; Violation = violation }) ]

    same (refusal (float 24000.5f) (AboveHighest 24000.0)) (faultsOf (compiled (frequency 24000.5f)))
    same (refusal (float -24001.0f) (BelowLowest -24000.0)) (faultsOf (compiled (frequency -24001.0f)))
    same (comparable (refusal nan NotANumber)) (comparable (faultsOf (compiled (frequency nanf))))
    same (refusal infinity (AboveHighest 24000.0)) (faultsOf (compiled (frequency infinityf)))
    Assert.True((compiled (Patch.parameterPort "g" Level 1.0e30f)).IsOk)

/// <summary>
/// Two ports of one name with different roles are refused with both roles and both nodes, each later node once; the first is the one the canonical table puts first, the role earliest in the declaration.
/// </summary>
[<Fact>]
let ``two roles for one name are refused carrying both`` () =
    let two = summed [ port "x" 1.0f; Patch.parameterPort "x" Frequency 1.0f ]
    same [ PortRolesDiffer("x", 0, Level, 1, Frequency) ] (faultsOf (compiled two))

    let three = summed [ Patch.parameterPort "x" Factor 1.0f; port "y" 1.0f; port "x" 1.0f; Patch.parameterPort "x" Frequency 1.0f ]

    same
        [ PortRolesDiffer("x", 0, Level, 1, Factor)
          PortRolesDiffer("x", 0, Level, 2, Frequency) ]
        (faultsOf (compiled three))

    Assert.True((compiled (summed [ Patch.parameterPort "x" Frequency 1.0f; Patch.parameterPort "x" Frequency 1.0f ])).IsOk)

/// <summary>
/// The plan lists each port with its role, the first node's of the name.
/// </summary>
[<Fact>]
let ``the plan carries the role of each port`` () =
    let patch = summed [ Patch.parameterPort "b" Frequency 440.0f; port "a" 2.0f ]

    same
        [ { PortName = "a"; PortRole = Level; PortDefault = 2.0f }
          { PortName = "b"; PortRole = Frequency; PortDefault = 440.0f } ]
        (Plan.ports (planOf (compiled patch)))

/// <summary>
/// Ports of the same name that differ in role only are two nodes, and the roles are listed and disagreements named by node.
/// </summary>
[<Fact>]
let ``the roles of a table are named by node`` () =
    let nodes =
        [ node (Prim.ParameterPort("a", Level, real32 1.0f)) []
          node (Prim.ParameterPort("a", Frequency, real32 1.0f)) []
          node (Prim.ParameterPort("a", Frequency, real32 2.0f)) []
          node (Prim.ParameterPort("b", Factor, real32 1.0f)) [] ]

    same [ "a", (0, Level), (1, Frequency); "a", (0, Level), (2, Frequency) ] (Ports.roleDisagreements nodes)
    same [] (Ports.roleDisagreements [ node (Prim.Constant(real32 1.0f)) [] ])
    same 2 (List.length (Patch.nodes (Operators.alongside (port "a" 1.0f) (Patch.parameterPort "a" Frequency 1.0f))))

/// <summary>
/// An event's value is admitted inside the closed range of the port's role at the rate: a frequency to half the rate, a level any finite single; an infinity and a not-a-number never.
/// </summary>
[<Fact>]
let ``a port admits the values in the range of its role`` () =
    let rate = rateOf 48000
    let frequency = { PortName = "f"; PortRole = Frequency; PortDefault = 440.0f }
    let level = { PortName = "l"; PortRole = Level; PortDefault = 1.0f }

    for value in [ 0.0f; -0.0f; 440.0f; 24000.0f; -24000.0f ] do
        Assert.True(Ports.admits rate frequency value, string value)

    for value in [ 24000.5f; -24001.0f; Single.MaxValue; nanf; infinityf; -infinityf ] do
        Assert.False(Ports.admits rate frequency value, string value)

    for value in [ 0.0f; Single.MaxValue; Single.MinValue; 1.0e-40f ] do
        Assert.True(Ports.admits rate level value, string value)

    for value in [ nanf; infinityf; -infinityf ] do
        Assert.False(Ports.admits rate level value, string value)

    Assert.True(Ports.admits (rateOf 96000) frequency 48000.0f)
    Assert.False(Ports.admits (rateOf 8000) frequency 4000.5f)
