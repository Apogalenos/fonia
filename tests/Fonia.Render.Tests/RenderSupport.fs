module Fonia.Render.Tests.RenderSupport

open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render

/// <summary>
/// A sine of a steady frequency, a patch with no input and one output.
/// </summary>
/// <param name="name">The name that keys it.</param>
/// <param name="hertz">The frequency.</param>
/// <returns>The patch.</returns>
let sineOf name hertz = Patch.sine (key name) (steady hertz)

/// <summary>
/// A source followed by a delay of stated samples, a patch with no input and one output.
/// </summary>
/// <param name="name">The name that keys the nodes.</param>
/// <param name="samples">The delay in samples at 48000 hertz.</param>
/// <returns>The patch.</returns>
let delayedSine name samples =
    Operators.sequence (sineOf name 440.0) (Patch.delay (key (name + "d")) (float samples / 48000.0))

/// <summary>
/// The plan of a patch compiled at 48000 hertz for 1000 samples, which must pass.
/// </summary>
/// <param name="patch">The patch.</param>
/// <returns>The plan.</returns>
let planOfPatch patch = planOf (compiled patch)

/// <summary>
/// The first state of a plan, which must be made.
/// </summary>
/// <param name="plan">The plan.</param>
/// <returns>The state.</returns>
let initialOf plan =
    match Fonia.Render.State.initial plan with
    | Ok state -> state
    | Error fault -> failwith $"a state of the test is refused: %A{fault}"

/// <summary>
/// A workspace for a plan, which must be made.
/// </summary>
/// <param name="plan">The plan.</param>
/// <returns>The workspace.</returns>
let workspaceOf plan =
    match Workspace.make plan with
    | Ok workspace -> workspace
    | Error fault -> failwith $"a workspace of the test is refused: %A{fault}"

/// <summary>
/// A workspace for a plan, every sample of which is a stated value, which must be made.
/// </summary>
/// <param name="value">The value of every sample.</param>
/// <param name="plan">The plan.</param>
/// <returns>The workspace.</returns>
let workspaceFilledWith value plan =
    match Workspace.filledWith value plan with
    | Ok workspace -> workspace
    | Error fault -> failwith $"a workspace of the test is refused: %A{fault}"

/// <summary>
/// Steps once over a block of a stated length, from a state, into two output blocks filled with the sentinel first.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="workspace">The workspace.</param>
/// <param name="state">The state before.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The first output, the second output and the state after.</returns>
let stepBlock plan workspace state length =
    let first = Array.create length DelayRingSupport.sentinel
    let second = Array.create length DelayRingSupport.sentinel

    match Stepping.run plan workspace state (System.Span<float32>(first)) (System.Span<float32>(second)) with
    | Ok next -> first, second, next
    | Error fault -> failwith $"a step of the test is refused: %A{fault}"

/// <summary>
/// Renders a number of samples from the first state in blocks whose lengths are taken in turn from a list and repeated, the last
/// one cut short.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="total">The number of samples.</param>
/// <param name="cuts">The lengths of the blocks, each at least one.</param>
/// <returns>The first output, the second output and the state after the last block.</returns>
let renderCuts plan total cuts =
    let workspace = workspaceOf plan
    let first = Array.create total DelayRingSupport.sentinel
    let second = Array.create total DelayRingSupport.sentinel

    let rec go position pending state =
        match position >= total, pending with
        | true, _ -> state
        | false, [] -> go position cuts state
        | false, cut :: rest ->
            let length = min cut (total - position)

            match
                Stepping.run
                    plan
                    workspace
                    state
                    (System.Span<float32>(first, position, length))
                    (System.Span<float32>(second, position, length))
            with
            | Ok next -> go (position + length) rest next
            | Error fault -> failwith $"a step of the test is refused: %A{fault}"

    let final = go 0 cuts (initialOf plan)
    first, second, final

let impulse = Patch.ramp (lineBetween 0L 1.0 1L 0.0)

/// <summary>
/// A feedback delay of decision D6: read, gain, sum, write; a patch of one input and one output.
/// </summary>
/// <param name="name">The name that keys the delay.</param>
/// <param name="samples">The delay in samples at 48000 hertz.</param>
/// <param name="gain">The loop gain.</param>
/// <returns>The patch.</returns>
let feedbackOf name samples gain =
    let body = Operators.sequence (Operators.alongside (Patch.gain gain) Patch.wire) Patch.add
    Operators.recursion (key name) (LoopThrough.Delay(real64 (float samples / 48000.0))) body

/// <summary>
/// A source through a feedback delay.
/// </summary>
/// <param name="name">The name that keys the delay.</param>
/// <param name="samples">The delay.</param>
/// <param name="gain">The loop gain.</param>
/// <param name="source">The patch with no input and one output.</param>
/// <returns>The patch.</returns>
let echoOf name samples gain source = Operators.sequence source (feedbackOf name samples gain)

let everyPrimitive =
    let oneSegment =
        [ { TimedSegment.StartTime = real64 0.0
            EndTime = real64 (float 400 / 48000.0)
            Movement = Movement.Exponential(real64 1.0, real64 -3.0) } ]

    let bank =
        Patch.bank
            (key "bank")
            [ for steps, hertz in [ 0u, 220.0; 0x40000000u, 331.0 ] ->
                  { PartialSpec.Tuning = steady hertz
                    Loudness = Loudness.Moving(lineBetween 0L 0.5 300L 0.0)
                    StartSteps = steps } ]

    [ "constant", Patch.constant 0.5f
      "ramp", Patch.ramp (lineBetween 0L 0.0 700L 1.0)
      "noise", Patch.noise (NoiseKey.ofSeed 7UL 3UL)
      "envelope", Patch.envelope oneSegment
      "sine", sineOf "sine" 440.0
      "saw", Patch.saw (key "saw") (steady 110.0)
      "pulse", Patch.pulse (key "pulse") 0.25 (steady 110.0)
      "triangle", Patch.triangle (key "triangle") (steady 110.0)
      "bank", bank
      "gain", Operators.sequence (sineOf "g" 440.0) (Patch.gain 0.5f)
      "ramped gain", Operators.sequence (sineOf "r" 440.0) (Patch.rampedGain (lineBetween 0L 1.0 500L 0.0))
      "operator", Operators.sequence (sineOf "m" 220.0) (Patch.operator (key "operator") (steady 330.0) 0.25f)
      "multiply", Operators.sequence (Operators.alongside (sineOf "x" 300.0) (Patch.envelope oneSegment)) Patch.multiply
      "add", Operators.sequence (Operators.alongside (sineOf "y" 300.0) (Patch.noise (NoiseKey.ofSeed 1UL 0UL))) Patch.add
      "amplitude modulation", Operators.sequence (Operators.alongside (sineOf "c" 300.0) (sineOf "d" 5.0)) (Patch.amplitudeModulate 0.5f)
      "delay", delayedSine "e" 37
      "echo", echoOf "echo" 200 0.5f (sineOf "f" 440.0) ]

/// <summary>
/// The textbook feedback loop of decision D6 in one array: read the line, multiply by the gain, add the source, write the cut
/// value; the output is the sum, not cut.
/// </summary>
/// <param name="delay">The delay in samples.</param>
/// <param name="gain">The loop gain.</param>
/// <param name="source">The input.</param>
/// <returns>The output.</returns>
let textbookLoop delay gain source =
    let line = Array.zeroCreate (Array.length source)
    let output = Array.zeroCreate (Array.length source)

    for index in 0 .. Array.length source - 1 do
        let read = if index >= delay then line[index - delay] else 0.0f
        let sum = Array.item index source + read * gain
        output[index] <- sum
        line[index] <- if abs sum < CutOff.limit then 0.0f else sum

    output

/// <summary>
/// Renders a patch of no input and one output at a stated rate for a number of samples, in blocks of 4096, which must compile.
/// </summary>
/// <param name="rate">The rate in hertz.</param>
/// <param name="length">The number of samples.</param>
/// <param name="patch">The patch.</param>
/// <returns>The first output.</returns>
let renderedAtRate rate length patch =
    match Compile.compile (specificationOf { draftFor patch with RateHertz = rate; LengthSamples = int64 length }) with
    | Error faults -> failwith $"the patch of the test is refused at {rate} hertz: %A{faults}"
    | Ok plan ->
        let first, _, _ = renderCuts plan length [ 4096 ]
        first
