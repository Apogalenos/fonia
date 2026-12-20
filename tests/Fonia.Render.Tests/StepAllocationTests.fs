[<Xunit.Collection("allocation")>]
module Fonia.Render.Tests.StepAllocationTests

open System
open Xunit
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.RenderSupport
open Fonia.Render.Tests.EffectSupport
open Fonia.Tests.Allocation

/// <summary>
/// The bytes of an array of a number of elements of a size each on a 64-bit runtime: a header of 24 bytes, rounded up to eight.
/// </summary>
/// <param name="elementBytes">The size of one element.</param>
/// <param name="count">The number of elements.</param>
/// <returns>The bytes.</returns>
let private arrayBytes elementBytes count = (24L + int64 elementBytes * int64 count + 7L) / 8L * 8L

/// <summary>
/// The bytes of the result of a call, which holds the new state: measured, since its layout is the runtime's.
/// </summary>
/// <param name="state">A state.</param>
/// <returns>The bytes.</returns>
let private resultBytes state =
    bytesOf (fun () -> GC.KeepAlive(Result<State, StepFault>.Ok state))

let private stateRecord = 40L

let private cases =
    let bank = everyPrimitive |> List.find (fun (name, _) -> name = "bank") |> snd

    [ "constant", 0, Patch.constant 0.5f
      "sine", 0, sineOf "a" 440.0
      "noise", 0, Patch.noise (NoiseKey.ofSeed 7UL 3UL)
      "product of two sines", 0, Operators.sequence (Operators.alongside (sineOf "a" 300.0) (sineOf "b" 40.0)) Patch.multiply
      "bank of two partials", 2, bank
      "bank then an operator", 2, Operators.sequence bank (Patch.operator (key "operator") (steady 330.0) 0.25f)
      "feedback delay of 200", 0, echoOf "echo" 200 0.5f (sineOf "f" 440.0)
      "feedback delay of 3", 0, echoOf "echo" 3 0.5f (sineOf "f" 440.0)
      "feedback delay of 1", 0, echoOf "echo" 1 0.75f (sineOf "f" 440.0)
      "two delays", 0, Operators.sequence (Operators.alongside (delayedSine "a" 5) (delayedSine "b" 130)) Patch.add
      "a biquad and a one-pole", 0, Operators.sequence (sineOf "a" 440.0) (Operators.sequence (Patch.biquad (key "q") (Lowpass(1000.0, 0.7071))) (Patch.onePole (key "p") 1000.0f))
      "a shaper, a quantiser and a hold", 0, Operators.sequence (sineOf "a" 440.0) (Operators.sequence (Patch.shaper CubicCurve) (Operators.sequence (Patch.quantiser 6) (Patch.hold (key "h") (float 5 / 48000.0))))
      "a compressor", 0, Operators.sequence (sineOf "a" 440.0) (compressorOf "c")
      "a state-variable filter at a constant cut-off", 0, Operators.sequence (sineOf "a" 440.0) (steadyFilterOf "v" LowPassOutput 0.7071 9600.0f)
      "a swept state-variable filter", 0, Operators.sequence (sineOf "a" 440.0) (sweptFilterOf "v" BandPassOutput 5.0 480.0 21120.0)
      "a branching follower", 0, Operators.sequence (sineOf "a" 440.0) (Patch.levelFollower (key "f") Branching 0.001f 0.05f)
      "a vibrato", 0, Operators.sequence (sineOf "a" 440.0) (vibratoOf "v" 32.0f 160.0f 2.0)
      "a flanger", 0, Operators.sequence (sineOf "a" 440.0) (flangerOf "f" 32.0f 160.0f 0.5f)
      "a flanger near one sample", 0, Operators.sequence (sineOf "a" 440.0) (flangerOf "f" 1.0f 4.0f 0.5f)
      "a recording through an echo", 0, echoOf "echo" 200 0.5f (Patch.sampleSource (Clip.ofSamples 48000 (Array.init 1000 (fun index -> float32 index)))) ]

/// <summary>
/// A step allocates the next state, the rings of its call and what the lists of a bank's partials hold, and nothing else: the
/// bytes measured equal the formula of `CallAllocationSupport`, from the first state and from a state after some blocks.
/// </summary>
/// <remarks>
/// The figure counts every allocation of the code. The project sets TieredCompilation to false so that no object is kept on the stack by the optimiser's profile-guided escape analysis (PITFALLS T-022). The test proves that the code allocates exactly what is counted when nothing is elided; under the default tiering the optimiser may keep some of these objects on the stack, so the engine then allocates the same or less, never more.
/// </remarks>
[<Fact>]
let ``a step allocates what the formula counts and nothing else`` () =
    let differences =
        [ for name, bankPartials, patch in cases do
              let plan = planOfPatch patch
              let workspace = workspaceOf plan
              let cap = Plan.innerBlockCap plan

              for length in List.distinct [ 1; min 7 cap; cap ] do
                  let first = Array.zeroCreate length
                  let second = Array.zeroCreate length
                  let initial = initialOf plan
                  let _, _, middle = stepBlock plan workspace initial length
                  let _, _, later = stepBlock plan workspace middle length

                  for label, state in [ "first", initial; "after one block", middle; "after two blocks", later ] do
                      let expected = CallAllocationSupport.callBytes bankPartials length state

                      let actual =
                          bytesOf (fun () ->
                              GC.KeepAlive(Stepping.run plan workspace state (Span<float32>(first)) (Span<float32>(second))))

                      if expected <> actual then
                          yield $"{name}, a block of {length}, {label}: expected {expected} bytes but got {actual}" ]

    same [] differences

let private noDelayCases =
    [ "constant", Patch.constant 0.5f
      "noise", Patch.noise (NoiseKey.ofSeed 7UL 3UL)
      "sine", sineOf "a" 440.0
      "product of two sines", Operators.sequence (Operators.alongside (sineOf "a" 300.0) (sineOf "b" 40.0)) Patch.multiply
      "a biquad and a one-pole", Operators.sequence (sineOf "a" 440.0) (Operators.sequence (Patch.biquad (key "q") (Lowpass(1000.0, 0.7071))) (Patch.onePole (key "p") 1000.0f)) ]

/// <summary>
/// A call over a voice with no delay line allocates its one result, the one record of its next state and the one array of its cells,
/// and nothing else, whatever the number of inner blocks it is cut into.
/// </summary>
/// <remarks>
/// The figure is counted from the source of the step written in place: the call copies the cells of the state it is given into one array
/// made for the call, every inner block reads and writes that array by the plan's offsets, and what is returned is that array under one
/// record; a plan with no cell has no array (the empty array is shared) and a plan with no ring has no array of rings. The
/// project sets TieredCompilation to false (PITFALLS T-022).
/// </remarks>
[<Fact>]
let ``a call over a voice with no delay line allocates one record and one array of cells for any number of inner blocks`` () =
    let differences =
        [ for name, patch in noDelayCases do
              let plan = planOfPatch patch
              let workspace = workspaceOf plan
              let cap = Plan.innerBlockCap plan
              let initial = initialOf plan
              let cells = List.length (State.cells initial)
              let expected = resultBytes initial + stateRecord + (if cells > 0 then arrayBytes 4 cells else 0L)

              for length in List.distinct [ 1; cap; cap + 1; 3 * cap; 3 * cap + 5 ] do
                  let first = Array.zeroCreate length
                  let second = Array.zeroCreate length
                  let _, _, later = stepBlock plan workspace initial length
                  let _, _, onward = stepBlock plan workspace later length

                  for label, state in [ "first", initial; "after one call", later; "after two calls", onward ] do
                      let actual =
                          bytesOf (fun () ->
                              GC.KeepAlive(Stepping.run plan workspace state (Span<float32>(first)) (Span<float32>(second))))

                      if expected <> actual then
                          yield $"{name}, a call of {length}, {label}: expected {expected} bytes but got {actual}" ]

    same [] differences

/// <summary>
/// A call of no samples returns the very state it was given and allocates nothing, for a voice with cells, a voice with delay lines and a voice with neither.
/// </summary>
/// <remarks>
/// A state is a value that is never changed, so a call that renders nothing has nothing to copy: the same record comes back (the figure is
/// counted from the source: the match on the length is made before the call copies anything, and the result is a struct). The
/// project sets TieredCompilation to false (PITFALLS T-022).
/// </remarks>
[<Fact>]
let ``a call of no samples returns the state it was given and allocates nothing`` () =
    let differences =
        [ for name, _, patch in cases do
              let plan = planOfPatch patch
              let workspace = workspaceOf plan
              let initial = initialOf plan
              let _, _, later = stepBlock plan workspace initial 5

              for label, state in [ "first", initial; "after a call", later ] do
                  let returned =
                      match Stepping.run plan workspace state Span<float32>.Empty Span<float32>.Empty with
                      | Ok next -> Some next
                      | Error _ -> None

                  let actual =
                      bytesOf (fun () ->
                          GC.KeepAlive(Stepping.run plan workspace state Span<float32>.Empty Span<float32>.Empty))

                  match returned with
                  | Some next when Object.ReferenceEquals(next, state) && actual = 0L -> ()
                  | Some next -> yield $"{name}, {label}: same state {Object.ReferenceEquals(next, state)}, {actual} bytes"
                  | None -> yield $"{name}, {label}: refused" ]

    same [] differences
