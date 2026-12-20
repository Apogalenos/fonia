module Fonia.Patch.Tests.AudioInputPortTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.PlanSupport

let private input = Patch.parameterPort "bus-in" AudioInput 0.0f

/// <summary>
/// A port of the role audio input encodes with role byte 13, and the hash of its patch is the oracle's Python's.
/// </summary>
[<Fact>]
let ``a port of the audio input role has the encoding and the hash the oracle's Python gives`` () =
    same "9bc53b78ed43d4d0ccae99fa25f1abb6ef36fe19d44034a394f7567eabceb99b" (PatchHash.hash input)

/// <summary>
/// The role admits every finite single and is measured in no unit, as the level's range is.
/// </summary>
[<Fact>]
let ``the audio input role is unitless and admits every finite single`` () =
    let rate = rateOf 48000
    let specification = Parameter.specification rate AudioInput

    same Unitless specification.Unit
    same InStep specification.Storage
    same (-(float Single.MaxValue)) specification.Range.Lowest
    same (float Single.MaxValue) specification.Range.Highest

/// <summary>
/// A patch of one audio input compiles to a plan with one port of that role and the name the maker gave it.
/// </summary>
[<Fact>]
let ``a patch of one audio input compiles to a plan with one port of that role`` () =
    let plan = planOf (compiled input)

    match Plan.ports plan with
    | [ only ] ->
        same "bus-in" only.PortName
        same AudioInput only.PortRole
    | other -> failwith $"the plan has %A{other}"

/// <summary>
/// The role is not the level's: the same name and default with another role is another patch.
/// </summary>
[<Fact>]
let ``the audio input role changes the hash of a port of the same name and default`` () =
    let level = Patch.parameterPort "bus-in" Level 0.0f

    Assert.NotEqual<string>(PatchHash.hash level, PatchHash.hash input)
