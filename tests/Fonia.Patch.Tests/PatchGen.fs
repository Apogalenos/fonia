module Fonia.Patch.Tests.PatchGen

open FsCheck.FSharp
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport

/// <summary>
/// The leaves of the generated patches: every one has at most two inputs and two outputs, and each that owns memory is
/// named by the label, so that patches generated under different labels never share a key.
/// </summary>
/// <param name="label">The label of the patch being generated.</param>
/// <returns>The leaves to choose from.</returns>
let private leaves label =
    [ Patch.wire
      Patch.wires 2
      Patch.constant 1.0f
      Patch.constant -0.0f
      Patch.parameterPort "p" Level 0.5f
      Patch.parameterPort "q" Level -2.0f
      Patch.noise (NoiseKey.ofSeed 1UL 0UL)
      Patch.gain 2.0f
      Patch.multiply
      Patch.add
      Patch.amplitudeModulate 0.5f
      Patch.sine (key label) (steady 440.0)
      Patch.operator (key label) (steady 220.0) 1.0f
      Patch.delay (key label) (2.0 / 48000.0)
      Patch.saw (key label) (steady 110.0)
      Patch.envelope []
      Patch.empty ]

/// <summary>
/// A generator of patches built by the five operators from the leaves, down to a depth; the patch's nodes that own
/// memory are named from the label, so patches of different labels share no key.
/// </summary>
/// <param name="label">The label, extended by `l`, `r` or `b` for the parts.</param>
/// <param name="depth">The depth of operators above the leaves.</param>
/// <returns>The generator.</returns>
let rec patchOf label depth =
    let leaf = Gen.elements (leaves label)

    match depth with
    | 0 -> leaf
    | _ ->
        let part suffix = patchOf (label + suffix) (depth - 1)
        let two combine = Gen.map2 combine (part "l") (part "r")

        let through =
            Gen.oneof
                [ Gen.choose (1, 4) |> Gen.map (fun samples -> LoopThrough.Delay(real64 (float samples / 48000.0)))
                  Gen.constant (LoopThrough.ModulatedDelay(real64 (2.0 / 48000.0), real64 (9.0 / 48000.0))) ]

        let fedBack = Gen.map2 (fun closing body -> Operators.recursion (key label) closing body) through (part "b")

        Gen.frequency
            [ 3, leaf
              2, two Operators.sequence
              2, two Operators.alongside
              1, two Operators.split
              1, two Operators.merge
              1, fedBack ]

/// <summary>
/// A generator of patches with one input, none of which owns more than a name from the label.
/// </summary>
/// <param name="label">The label.</param>
/// <returns>The generator.</returns>
let private unitOf label =
    let single =
        Gen.elements
            [ Patch.wire
              Patch.gain 2.0f
              Patch.operator (key label) (steady 220.0) 1.0f
              Patch.delay (key label) (3.0 / 48000.0) ]

    Gen.frequency
        [ 3, single
          1, Gen.map2 Operators.sequence single (Gen.elements [ Patch.gain 0.5f; Patch.wire ])
          1, Gen.map (fun extra -> Operators.alongside Patch.wire extra) (Gen.elements [ Patch.constant 2.0f; Patch.sine (key (label + "s")) (steady 1.0) ]) ]

/// <summary>
/// A generator of patches with exactly the given number of inputs, made of one input patches side by side, or of a
/// source when there are none.
/// </summary>
/// <param name="label">The label.</param>
/// <param name="inputs">The number of inputs.</param>
/// <returns>The generator.</returns>
let withInputs label inputs =
    match inputs with
    | 0 -> Gen.elements [ Patch.empty; Patch.constant 3.0f; Patch.sine (key label) (steady 330.0) ]
    | _ ->
        List.init inputs (fun index -> unitOf $"{label}{index}")
        |> List.reduce (Gen.map2 Operators.alongside)
