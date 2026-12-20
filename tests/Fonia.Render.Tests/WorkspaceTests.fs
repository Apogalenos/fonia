module Fonia.Render.Tests.WorkspaceTests

open System
open Xunit
open Fonia.Patch
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// A workspace has the plan's number of slots, each of the plan's length.
/// </summary>
[<Fact>]
let ``a workspace has the slots of its plan`` () =
    for name, patch in everyPrimitive do
        let plan = planOfPatch patch
        let workspace = workspaceOf plan
        same (name, Plan.slotCount plan) (name, Workspace.slotCount workspace)
        same (name, Plan.slotLength plan) (name, Workspace.slotLength workspace)

/// <summary>
/// A workspace filled with a value holds that value in every sample of every slot.
/// </summary>
[<Fact>]
let ``a workspace filled with a value holds it in every sample`` () =
    let plan = planOfPatch (Operators.sequence (sineOf "a" 440.0) (Patch.gain 0.5f))
    let workspace = workspaceFilledWith sentinel plan

    for slot in 0 .. Workspace.slotCount workspace - 1 do
        same (Array.create (Workspace.slotLength workspace) (BitConverter.SingleToUInt32Bits sentinel)) (bitsOf (Workspace.slotContents slot workspace))

/// <summary>
/// A workspace holds an envelope for each envelope step of the plan.
/// </summary>
[<Fact>]
let ``a workspace holds an envelope for each envelope step`` () =
    let count name = everyPrimitive |> List.find (fun (each, _) -> each = name) |> snd |> planOfPatch |> workspaceOf |> Workspace.envelopeCount
    same 1 (count "envelope")
    same 1 (count "multiply")
    same 0 (count "sine")

/// <summary>
/// The workspace's contract: a step writes every slot whole before it reads it, so a workspace filled with a not-a-number of a
/// known payload gives the same output and the same state as one of zeros, and the payload is never in the output.
/// </summary>
[<Fact>]
let ``a step never reads a slot before it writes it`` () =
    for name, patch in everyPrimitive do
        let plan = planOfPatch patch

        for length in [ 1; 5; 64; 128; 300 ] do
            let first, second, state = stepBlock plan (workspaceFilledWith 0.0f plan) (initialOf plan) length
            let sentinelFirst, sentinelSecond, sentinelState = stepBlock plan (workspaceFilledWith sentinel plan) (initialOf plan) length
            same (name, length, bitsOf first) (name, length, bitsOf sentinelFirst)
            same (name, length, bitsOf second) (name, length, bitsOf sentinelSecond)
            Assert.True(State.equal state sentinelState, $"{name} {length}: the state differs")
            Assert.DoesNotContain(BitConverter.SingleToUInt32Bits sentinel, bitsOf sentinelFirst)

/// <summary>
/// A workspace used for a step and then used again, dirty, gives the same result as a fresh one: what it held before means nothing.
/// </summary>
[<Fact>]
let ``a dirty workspace gives what a fresh one gives`` () =
    for name, patch in everyPrimitive do
        let plan = planOfPatch patch
        let dirty = workspaceOf plan
        let _ = stepBlock plan dirty (initialOf plan) 100
        let reused, _, reusedState = stepBlock plan dirty (initialOf plan) 100
        let fresh, _, freshState = stepBlock plan (workspaceOf plan) (initialOf plan) 100
        same (name, bitsOf fresh) (name, bitsOf reused)
        Assert.True(State.equal freshState reusedState, $"{name}: the state differs")

/// <summary>
/// A workspace of another plan's size is refused by value, never used.
/// </summary>
[<Fact>]
let ``a workspace made for another plan is refused`` () =
    let small = planOfPatch (Patch.constant 1.0f)
    let large = planOfPatch (Operators.sequence (Operators.alongside (sineOf "a" 440.0) (sineOf "b" 330.0)) Patch.multiply)
    let output = Array.zeroCreate 8

    match Stepping.run large (workspaceOf small) (initialOf large) (Span<float32>(output)) (Span<float32>(output)) with
    | Error WorkspaceDoesNotFit -> ()
    | other -> Assert.Fail $"expected WorkspaceDoesNotFit, got %A{other}"
