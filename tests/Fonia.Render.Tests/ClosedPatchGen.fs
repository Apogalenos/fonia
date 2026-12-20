module Fonia.Render.Tests.ClosedPatchGen

open FsCheck.FSharp
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Render.Tests.RenderSupport

let private delays = Gen.elements [ 1; 2; 3; 4; 7; 31; 32; 33; 127; 128; 129; 200 ]

let private gains = Gen.elements [ 0.5f; 0.75f; -0.5f; 0.25f; 0.99f ]

/// <summary>
/// The sources of the echo patches: patches with no input and one output, each keyed by the label.
/// </summary>
/// <param name="label">The label that keys what owns memory.</param>
/// <returns>The generator.</returns>
let private sources label =
    Gen.elements
        [ sineOf label 440.0
          Patch.noise (NoiseKey.ofSeed 3UL 1UL)
          Patch.saw (key label) (steady 220.0)
          impulse
          Patch.constant 0.5f ]

/// <summary>
/// A generator of patches with no input and one output made of sources, feedback delays of many lengths, delays that feed
/// forward and sums, to a depth; nodes that own memory are keyed by the label, so no two share a key.
/// </summary>
/// <param name="label">The label, extended for each part.</param>
/// <param name="depth">The depth.</param>
/// <returns>The generator.</returns>
let rec echoed label depth =
    match depth with
    | 0 -> sources label
    | _ ->
        let inner suffix = echoed (label + suffix) (depth - 1)

        Gen.frequency
            [ 1, sources label
              3, Gen.map3 (fun samples gain source -> echoOf (label + "e") samples gain source) delays gains (inner "i")
              2, Gen.map2 (fun left right -> Operators.sequence (Operators.alongside left right) Patch.add) (inner "l") (inner "r")
              1, Gen.map2 (fun samples source -> Operators.sequence source (Patch.delay (key (label + "d")) (float samples / 48000.0))) delays (inner "x") ]

let wave1 =
    Fonia.Patch.Tests.PatchGen.patchOf "p" 3
    |> Gen.filter (fun patch -> Patch.inputCount patch = 0 && Patch.outputCount patch >= 1 && Patch.outputCount patch <= 2)
