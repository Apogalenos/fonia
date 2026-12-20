module Fonia.Render.Tests.DelayCallTests

open System
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.DelayRingSupport
open Fonia.Render.Tests.RenderSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// What a state shows: its clock, its cells bit for bit and the samples each of its rings can reach, bit for bit.
/// </summary>
/// <param name="state">The state.</param>
/// <returns>The facts.</returns>
let private shown state =
    State.clock state,
    State.cells state |> List.map (fun (Phase.Phase steps) -> steps),
    State.rings state |> List.map (fun ring -> DelayRing.written ring, bitsOf (DelayRing.contents ring))

let private voices =
    [ "feedback delay of 200", echoOf "echo" 200 0.5f (sineOf "f" 440.0)
      "feedback delay of 3", echoOf "echo" 3 0.5f (sineOf "f" 440.0)
      "feedback delay of 1", echoOf "echo" 1 0.75f (sineOf "f" 440.0)
      "two delays", Operators.sequence (Operators.alongside (delayedSine "a" 5) (delayedSine "b" 130)) Patch.add
      "a delay of 1000", delayedSine "long" 1000 ]

/// <summary>
/// From one state, two calls of different lengths return two states, each of which is what a fresh run of its own call gives; the state they started from is not changed by either, and each can be continued twice with the same result.
/// </summary>
[<Fact>]
let ``two calls from one state do not affect each other or the state they started from`` () =
    let differences =
        [ for name, patch in voices do
              let plan = planOfPatch patch
              let workspace = workspaceOf plan
              let _, _, start = stepBlock plan workspace (initialOf plan) 211
              let shownStart = shown start

              for firstLength, secondLength in [ 1, 300; 129, 77; 384, 5; 4096, 130 ] do
                  let firstOut, _, first = stepBlock plan workspace start firstLength
                  let _, _, second = stepBlock plan workspace start secondLength
                  let firstOutAgain, _, firstAgain = stepBlock plan workspace start firstLength

                  if shown start <> shownStart then yield $"{name}: the state given changed ({firstLength}, {secondLength})"
                  if bitsOf firstOut <> bitsOf firstOutAgain || shown first <> shown firstAgain then yield $"{name}: the first call is not repeatable ({firstLength}, {secondLength})"

                  let shownFirst = shown first
                  let shownSecond = shown second
                  let onwardOut, _, onward = stepBlock plan workspace first 150
                  let _, _, onwardSecond = stepBlock plan workspace second 150
                  let onwardOutAgain, _, onwardAgain = stepBlock plan workspace first 150

                  if shown first <> shownFirst then yield $"{name}: the first state changed by its continuation ({firstLength}, {secondLength})"
                  if shown second <> shownSecond then yield $"{name}: the second state changed by the first's continuation ({firstLength}, {secondLength})"
                  if bitsOf onwardOut <> bitsOf onwardOutAgain || shown onward <> shown onwardAgain then yield $"{name}: the continuation is not repeatable ({firstLength}, {secondLength})"
                  if shown onwardSecond = shown onward && firstLength <> secondLength then yield $"{name}: two different calls ended in the same state ({firstLength}, {secondLength})" ]

    same [] differences

/// <summary>
/// A call refused before anything is written leaves the state it was given as it was, and a call from that state afterwards gives what the same call gives from a state made again by the same history.
/// </summary>
[<Fact>]
let ``a refused call leaves the state it was given as it was`` () =
    let plan = planOfPatch (Operators.sequence (Patch.parameterPort "x" Level 0.25f) (Patch.delay (key "d") (float 3 / 48000.0)))
    let workspace = workspaceOf plan
    let ports = PortBlocks.defaults 100 plan

    let call state length =
        let first = Array.create length sentinel

        match Stepping.runWith plan workspace ports state (Span<float32>(first)) (Span<float32>()) with
        | Ok next -> Some(first, next)
        | Error PortsDoNotFit -> None
        | Error other -> failwith $"a call of the test was refused for another reason: %A{other}"

    let history () =
        match call (initialOf plan) 50 with
        | Some(_, state) -> state
        | None -> failwith "a call of the test was refused"

    let start = history ()
    let shownStart = shown start

    same None (call start 101 |> Option.map snd |> Option.map shown)
    same None (call start 400 |> Option.map snd |> Option.map shown)
    same shownStart (shown start)

    match call start 7, call (history ()) 7 with
    | Some(out, next), Some(outAgain, nextAgain) ->
        same (bitsOf outAgain) (bitsOf out)
        same (shown nextAgain) (shown next)
    | _ -> Assert.Fail "a call that fits was refused"

/// <summary>
/// A ring made ready for a call and abandoned after a part of its writes leaves the ring it was made from as it was, and a new call from that ring is right.
/// </summary>
[<Fact>]
let ``a ring made ready for a call and abandoned leaves the ring it was made from as it was`` () =
    let given = writeAll Cut (Array.init 100 (fun index -> float32 index + 0.5f)) (ringOf 8 20)
    let shownGiven = DelayRing.written given, bitsOf (DelayRing.contents given)
    let abandoned = DelayRing.beginWriting 64 given

    same Stored (DelayRing.writeInPlace Verbatim (ReadOnlySpan<float32>(Array.create 40 7.0f)) abandoned)
    same shownGiven (DelayRing.written given, bitsOf (DelayRing.contents given))

    let history = Array.init 100 (fun index -> float32 index + 0.5f)

    let next = DelayRing.beginWriting 5 given
    same Stored (DelayRing.writeInPlace Verbatim (ReadOnlySpan<float32>(Array.create 5 3.0f)) next)

    match DelayRing.freeze next with
    | ValueSome frozen -> Assert.True(agreesWithPlain (Array.append history (Array.create 5 3.0f)) frozen)
    | ValueNone -> Assert.Fail "a ring written as promised was not frozen"
