module Fonia.Render.Tests.DrivenOscillatorStepTests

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

let private pitch = Patch.parameterPort "pitch" Frequency 440.25f

let private modulator = Patch.noise (NoiseKey.ofSeed 1UL 2UL)

/// <summary>
/// A frequency port of its own for an oscillator, so that the oscillators of the patch of all five run at different frequencies and their cells hold different phases.
/// </summary>
/// <param name="name">The port's name.</param>
/// <param name="hertz">The default frequency.</param>
/// <returns>The patch of the port.</returns>
let private portAt name hertz = Patch.parameterPort name Frequency hertz

let private pairs =
    [ "sine", Operators.sequence pitch (Patch.sine (key "o") Tuning.Driven), Patch.sine (key "o") (steady 440.25)
      "saw",
      Operators.sequence (portAt "saw" 523.5f) (Patch.saw (key "o") Tuning.Driven),
      Patch.saw (key "o") (steady 523.5)
      "triangle",
      Operators.sequence (portAt "triangle" 777.125f) (Patch.triangle (key "o") Tuning.Driven),
      Patch.triangle (key "o") (steady 777.125)
      "pulse",
      Operators.sequence (portAt "pulse" 331.75f) (Patch.pulse (key "o") 0.25 Tuning.Driven),
      Patch.pulse (key "o") 0.25 (steady 331.75)
      "operator",
      Operators.sequence (Operators.alongside modulator (portAt "operator" 261.625f)) (Patch.operator (key "o") Tuning.Driven 2.0f),
      Operators.sequence modulator (Patch.operator (key "o") (steady 261.625) 2.0f) ]

let private everyOscillator =
    let sum first second = Operators.sequence (Operators.alongside first second) Patch.add

    let driven =
        [ for _, played, _ in pairs -> played ]
        |> List.reduce sum

    let held =
        [ for _, _, steadyPatch in pairs -> steadyPatch ]
        |> List.reduce sum

    "all five", driven, held

/// <summary>
/// One call of the step with lent blocks, the first output returned.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="blocks">The lent blocks.</param>
/// <param name="state">The state before the call.</param>
/// <param name="length">The samples of the call.</param>
/// <returns>The state after, or the fault, and the first output.</returns>
let private called plan blocks state length =
    let first = Array.create length sentinel
    let second = Array.create length sentinel
    Stepping.runWith plan (workspaceOf plan) blocks state (Span<float32>(first)) (Span<float32>(second)), first

/// <summary>
/// The stepped frequency signal of the tests: runs of 37 samples cycling through values inside, at and beyond the range.
/// </summary>
/// <param name="clock">The sample's index in the whole signal.</param>
/// <returns>The frequency.</returns>
let private stepped clock =
    [| 220.0f; 5000.5f; -1234.5f; 24000.0f; 30000.0f; 0.0f; -24000.0f; nanf |][(clock / 37) % 8]

/// <summary>
/// Blocks lent to a plan with one port, filled with the stepped signal from a start sample.
/// </summary>
/// <param name="start">The index of the first sample in the whole signal.</param>
/// <param name="capacity">The samples of each block.</param>
/// <param name="plan">The plan.</param>
/// <returns>The blocks.</returns>
let private lentStepped start capacity plan =
    let blocks = PortBlocks.defaults capacity plan
    let block = PortBlocks.written 0 blocks

    for index in 0 .. block.Length - 1 do
        block[index] <- stepped (start + index)

    blocks

/// <summary>
/// A driven oscillator fed by a port whose default is a constant gives the bits of the steady oscillator of that frequency at every call length, the calls longer than the inner block's cap crossing inner blocks.
/// </summary>
[<Fact>]
let ``a driven oscillator fed the default equals the steady oscillator bit for bit`` () =
    for name, driven, held in pairs @ [ everyOscillator ] do
        let drivenPlan = planOfPatch driven
        let heldPlan = planOfPatch held

        for length in [ 1; 4; 5; 127; 128; 129; 300; 1000 ] do
            let blocks = PortBlocks.defaults length drivenPlan

            match called drivenPlan blocks (initialOf drivenPlan) length with
            | Ok _, found ->
                let first = Array.create length sentinel
                let second = Array.create length sentinel

                match Stepping.run heldPlan (workspaceOf heldPlan) (initialOf heldPlan) (Span<float32>(first)) (Span<float32>(second)) with
                | Ok _ -> if bitsOf found <> bitsOf first then Assert.Fail $"{name} at {length} samples differs from the steady oscillator"
                | Error fault -> Assert.Fail $"{name}: the steady step was refused: %A{fault}"
            | Error fault, _ -> Assert.Fail $"{name}: the driven step was refused: %A{fault}"

/// <summary>
/// A driven oscillator fed a stepped signal in one call gives the block of the primitive written over the whole signal, at the rate of the plan: the inner blocks of the step change nothing.
/// </summary>
[<Fact>]
let ``a driven sine over a stepped signal equals the primitive over the whole signal`` () =
    let plan = planOfPatch (Operators.sequence pitch (Patch.sine (key "o") Tuning.Driven))
    let length = 700
    let frequencies = Array.init length stepped
    let expected = Array.create length sentinel

    SineOscillator.fillDrivenNumbers (rateOf 48000) (ReadOnlyMemory<float32> frequencies) Phase.zero (Span<float32> expected)
    |> ignore

    match called plan (lentStepped 0 length plan) (initialOf plan) length with
    | Ok _, found -> same (bitsOf expected) (bitsOf found)
    | Error fault, _ -> Assert.Fail $"the step was refused: %A{fault}"

/// <summary>
/// Whatever the cuts of the call, the pieces carried through the state give the bits of the whole call, for each oscillator over a stepped signal.
/// </summary>
[<Fact>]
let ``a call cut anywhere gives the bits of the whole call for every driven oscillator`` () =
    let total = 700

    for name, driven, _ in pairs @ [ everyOscillator ] do
        let plan = planOfPatch driven

        let whole =
            match called plan (lentStepped 0 total plan) (initialOf plan) total with
            | Ok _, found -> bitsOf found
            | Error fault, _ -> failwith $"{name}: the whole call was refused: %A{fault}"

        for cuts in [ [ 1 ]; [ 7 ]; [ 128 ]; [ 127; 129; 128; 1 ]; [ 300; 400 ]; [ 129 ]; [ 3; 250; 2 ]; [ 36; 1; 37 ] ] do
            let rec go position pending state collected =
                match position >= total, pending with
                | true, _ -> List.rev collected |> Array.concat
                | false, [] -> go position [ total ] state collected
                | false, cut :: rest ->
                    let length = min cut (total - position)

                    match called plan (lentStepped position length plan) state length with
                    | Ok next, found -> go (position + length) rest next (bitsOf found :: collected)
                    | Error fault, _ -> failwith $"{name}: a piece was refused: %A{fault}"

            same whole (go 0 cuts (initialOf plan) [])
