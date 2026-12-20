module Fonia.Patch.Tests.FlowPatchHashTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value written by hand or stored.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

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
/// The bytes of an unsigned 64-bit number written by hand, least significant first.
/// </summary>
/// <param name="value">The bits of the number.</param>
/// <returns>The eight bytes.</returns>
let private quad value = List.init 8 (fun index -> byte (value + 0UL >>> (8 * index)))

let private sweep =
    Fonia.Flow.Flow.between
        (Fonia.Flow.Units.hertz 220.0)
        (Fonia.Flow.Units.hertz 1760.0)
        (Fonia.Flow.Units.seconds 0.05)
        Fonia.Flow.Ease.smooth

let private cut =
    Fonia.Flow.Flow.between
        (Fonia.Flow.Units.hertz 2600.0)
        (Fonia.Flow.Units.hertz 480.0)
        (Fonia.Flow.Units.seconds 0.3)
        Fonia.Flow.Ease.smooth

/// <summary>
/// The patch of a constant flow in hertz.
/// </summary>
/// <param name="value">The frequency.</param>
/// <returns>The patch with no input and one output.</returns>
let private constantFlow value =
    Patch.flow (Fonia.Flow.Flow.expression (Fonia.Flow.Flow.constant (Fonia.Flow.Units.hertz value)))

let private flowConstantPatch = constantFlow 220.0

let private flowSweepSaw =
    Operators.sequence
        (Patch.flow (Fonia.Flow.Flow.expression sweep))
        (Patch.saw (NodeKey.named "saw") Tuning.Driven)

let private flowSweptFilter =
    let saw = Patch.saw (NodeKey.named "saw") (Tuning.Steady (Real64.ofNumber 220.0))
    let cutFlow = Patch.flow (Fonia.Flow.Flow.expression cut)
    let filter = Patch.stateVariableFilter (NodeKey.named "state-variable") LowPassOutput 4.0
    Operators.sequence (Operators.alongside saw cutFlow) filter

let private flowInTwoPlaces =
    let sweepFlow = Patch.flow (Fonia.Flow.Flow.expression sweep)

    Operators.sequence
        (Operators.split sweepFlow (Operators.alongside (Patch.sine (NodeKey.named "sine") Tuning.Driven) (Patch.saw (NodeKey.named "saw") Tuning.Driven)))
        Patch.add

/// <summary>
/// The hashes of four patches with a flow, made by the oracle's Python from the specification alone, are the code's.
/// </summary>
[<Fact>]
let ``patches with a flow have the hashes the oracle's Python gives`` () =
    let stored =
        [ "flow-constant", flowConstantPatch, "a178697b576f419571452cfd4233f9aefb8b13d46e82ca7dbeddec828f386441"
          "flow-sweep-saw", flowSweepSaw, "3264518e51b5e5562bce08145809bc58336f1733c0cd54b548c0e9facfc27e2d"
          "flow-swept-filter", flowSweptFilter, "5c4d1a5a925d6fcd7710a41a21acd8030071e26ba00d5b18a736c38547916410"
          "flow-in-two-places", flowInTwoPlaces, "07a7ea7a41bcae8effa765f16d7212165e5a64fc6d7da2518da53faf8d9aa808" ]

    for name, patch, hash in stored do
        same (name, hash) (name, PatchHash.hash patch)

/// <summary>
/// A flow of a constant encodes as written in the specification, byte for byte.
/// </summary>
[<Fact>]
let ``a flow of a constant encodes byte for byte as the specification says`` () =
    let expected =
        header
        @ word 0u
        @ word 1u
        @ [ 31uy ]
        @ word 10u
        @ [ 1uy; 0uy ]
        @ quad 0x406B800000000000UL
        @ word 0u
        @ word 1u
        @ word 0u

    same (List.toArray expected) (PatchHash.encode flowConstantPatch)

/// <summary>
/// A flow written twice alongside is one node, and the flow feeding two oscillators is four nodes.
/// </summary>
[<Fact>]
let ``the same flow twice alongside is one node and a shared flow makes four nodes`` () =
    let sweepFlow = Patch.flow (Fonia.Flow.Flow.expression sweep)
    same 1 (List.length (Patch.nodes (Operators.alongside sweepFlow sweepFlow)))
    same 4 (List.length (Patch.nodes flowInTwoPlaces))

/// <summary>
/// A flow differing by one bit, and a flow of minus zero against plus zero, encode differently.
/// </summary>
[<Fact>]
let ``a flow differing by one bit and a flow of minus zero encode differently`` () =
    let one = constantFlow 220.0
    let changed = constantFlow (BitConverter.Int64BitsToDouble(BitConverter.DoubleToInt64Bits 220.0 ^^^ 1L))
    same false (PatchHash.encode one = PatchHash.encode changed)
    same false (PatchHash.hash one = PatchHash.hash changed)
    same false (PatchHash.encode (constantFlow 0.0) = PatchHash.encode (constantFlow (-0.0)))
    same false (PatchHash.hash (constantFlow 0.0) = PatchHash.hash (constantFlow (-0.0)))
