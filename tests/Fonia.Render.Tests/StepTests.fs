module Fonia.Render.Tests.StepTests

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
/// The samples of a list of numbers.
/// </summary>
/// <param name="numbers">The numbers.</param>
/// <returns>The samples.</returns>
let private samplesOfFloats numbers = numbers |> List.map float32 |> Array.ofList

/// <summary>
/// The first output of one step over a patch from the first state, in a block of a stated length.
/// </summary>
/// <param name="patch">The patch.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The first output and the state after.</returns>
let private firstBlock patch length =
    let plan = planOfPatch patch
    let first, _, state = stepBlock plan (workspaceOf plan) (initialOf plan) length
    first, state

/// <summary>
/// A constant is written into the whole output block and the clock moves on by the length of the block.
/// </summary>
[<Fact>]
let ``a constant fills the output and the clock moves on`` () =
    let first, state = firstBlock (Patch.constant 0.5f) 10
    same (Array.create 10 0.5f) first
    same 10L (int64 (State.clock state))

/// <summary>
/// A gain, a ring product, a sum and an amplitude modulation of constants give the numbers worked out by hand.
/// </summary>
[<Fact>]
let ``gain, product, sum and modulation of constants give the numbers worked out by hand`` () =
    let pair a b = Operators.alongside (Patch.constant a) (Patch.constant b)
    let gained, _ = firstBlock (Operators.sequence (Patch.constant 2.0f) (Patch.gain 0.25f)) 7
    let product, _ = firstBlock (Operators.sequence (pair 3.0f 0.5f) Patch.multiply) 7
    let summed, _ = firstBlock (Operators.sequence (pair 1.5f 0.25f) Patch.add) 7
    let modulated, _ = firstBlock (Operators.sequence (pair 1.0f 0.5f) (Patch.amplitudeModulate 0.5f)) 7
    same (Array.create 7 0.5f) gained
    same (Array.create 7 1.5f) product
    same (Array.create 7 1.75f) summed
    same (Array.create 7 1.25f) modulated

/// <summary>
/// A ramp from zero at the clock 0 to nine at the clock 9 gives the clock itself, and holds nine after.
/// </summary>
[<Fact>]
let ``a ramp is evaluated from the absolute clock`` () =
    let first, _ = firstBlock (Patch.ramp (lineBetween 0L 0.0 9L 9.0)) 12
    same (samplesOfFloats [ 0.0; 1.0; 2.0; 3.0; 4.0; 5.0; 6.0; 7.0; 8.0; 9.0; 9.0; 9.0 ]) first

/// <summary>
/// A second step continues from the state of the first: the clock goes on, so the ramp is the same as in one block.
/// </summary>
[<Fact>]
let ``a second step continues from the clock of the first`` () =
    let plan = planOfPatch (Patch.ramp (lineBetween 0L 0.0 9L 9.0))
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 5
    let two, _, final = stepBlock plan workspace state 7
    same (samplesOfFloats [ 0.0; 1.0; 2.0; 3.0; 4.0 ]) one
    same (samplesOfFloats [ 5.0; 6.0; 7.0; 8.0; 9.0; 9.0; 9.0 ]) two
    same 12L (int64 (State.clock final))

/// <summary>
/// A sine is the sine oscillator's own block, and its phase is carried to the next block.
/// </summary>
[<Fact>]
let ``a sine is the kernel's block and carries its phase`` () =
    let plan = planOfPatch (sineOf "a" 440.0)
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let pitch = Pitch.held (rateOf 48000) (440.0 * 1.0<hertz>)
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    let phase = SineOscillator.fillLanes pitch Phase.zero 0L<sample> (Span<float32>(expectedOne))
    SineOscillator.fillLanes pitch phase 100L<sample> (Span<float32>(expectedTwo)) |> ignore
    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// A plan with two outputs fills both blocks, each from its own slot; with one output the second block is not touched.
/// </summary>
[<Fact>]
let ``two outputs fill two blocks and one output leaves the second alone`` () =
    let plan = planOfPatch (Operators.alongside (Patch.constant 1.0f) (Patch.constant 2.0f))
    let first, second, _ = stepBlock plan (workspaceOf plan) (initialOf plan) 9
    same (Array.create 9 1.0f) first
    same (Array.create 9 2.0f) second
    let single = planOfPatch (Patch.constant 1.0f)
    let _, untouched, _ = stepBlock single (workspaceOf single) (initialOf single) 9
    same (Array.create 9 sentinel |> bitsOf) (bitsOf untouched)

/// <summary>
/// A delay of three samples on a ramp gives the ramp three samples late, positive zero before: the line is zero before the first write.
/// </summary>
[<Fact>]
let ``a delay of three on a ramp gives the ramp three samples late`` () =
    let patch = Operators.sequence (Patch.ramp (lineBetween 0L 0.0 9L 9.0)) (Patch.delay (key "d") (float 3 / 48000.0))
    let first, state = firstBlock patch 16
    same (samplesOfFloats [ 0.0; 0.0; 0.0; 0.0; 1.0; 2.0; 3.0; 4.0; 5.0; 6.0; 7.0; 8.0; 9.0; 9.0; 9.0; 9.0 ]) first
    same 16L (int64 (State.clock state))

/// <summary>
/// A feedback delay of one sample and a gain of one half on an impulse gives one half to the power of the sample, exactly, until the
/// cut-off at the sample 102 (section 6 of the reference renders): 2 to the minus 101 is the last non-zero sample.
/// </summary>
[<Fact>]
let ``the impulse response of a feedback of one sample is the powers of one half until the cut-off`` () =
    let first, _ = firstBlock (echoOf "e" 1 0.5f impulse) 128
    let expected = Array.init 128 (fun index -> if index <= 101 then BitConverter.Int32BitsToSingle((127 - index) <<< 23) else 0.0f)
    same (bitsOf expected) (bitsOf first)

/// <summary>
/// A feedback delay on a noise stream equals the textbook loop written in the test, bit for bit, for delays around a block, in one
/// block and in blocks of 33.
/// </summary>
[<Fact>]
let ``a feedback delay on noise equals the textbook loop`` () =
    let noiseKey = NoiseKey.ofSeed 5UL 2UL
    let length = 700
    let source = Array.init length (fun index -> NoiseSample.sampleAt noiseKey (uint64 index))

    for delay in [ 1; 2; 3; 31; 32; 33; 127; 128; 129; 300 ] do
        let plan = planOfPatch (echoOf "e" delay 0.75f (Patch.noise noiseKey))
        let expected = bitsOf (textbookLoop delay 0.75f source)
        let whole, _, _ = renderCuts plan length [ length ]
        let cut, _, _ = renderCuts plan length [ 33 ]
        same (delay, expected) (delay, bitsOf whole)
        same (delay, expected) (delay, bitsOf cut)

/// <summary>
/// A feed-forward delay on noise is the noise shifted by the delay, zero before: nothing is cut, since a noise sample is a multiple
/// of 2 to the minus 23.
/// </summary>
[<Fact>]
let ``a delay on noise is the noise shifted`` () =
    let noiseKey = NoiseKey.ofSeed 5UL 2UL

    for delay in [ 1; 3; 127; 128; 129; 400 ] do
        let plan = planOfPatch (Operators.sequence (Patch.noise noiseKey) (Patch.delay (key "d") (float delay / 48000.0)))
        let first, _, _ = renderCuts plan 600 [ 600 ]
        let expected = Array.init 600 (fun index -> if index < delay then 0.0f else NoiseSample.sampleAt noiseKey (uint64 (index - delay)))
        same (delay, bitsOf expected) (delay, bitsOf first)

/// <summary>
/// The block of one step is cut into inner blocks and the cut cannot be seen: one block of 10 over a delay of 3 is the same as blocks
/// of 3, 3, 3 and 1 and of ones.
/// </summary>
[<Fact>]
let ``cutting the block into inner blocks cannot be seen`` () =
    let patch = Operators.sequence (Patch.ramp (lineBetween 0L 0.0 9L 9.0)) (Patch.delay (key "d") (float 3 / 48000.0))
    let plan = planOfPatch patch
    let whole, _, wholeState = renderCuts plan 10 [ 10 ]

    for cuts in [ [ 3; 3; 3; 1 ]; [ 1 ]; [ 2 ]; [ 4; 6 ]; [ 7; 3 ] ] do
        let cut, _, state = renderCuts plan 10 cuts
        same (cuts, bitsOf whole) (cuts, bitsOf cut)
        Assert.True(State.equal wholeState state, $"state differs for {cuts}")

/// <summary>
/// The state the step was given is unchanged after it, and stepping twice from the same state gives the same samples and state.
/// </summary>
[<Fact>]
let ``the old state is unchanged and stepping twice gives the same result`` () =
    for name, patch in everyPrimitive do
        let plan = planOfPatch patch
        let workspace = workspaceOf plan
        let _, _, middle = stepBlock plan workspace (initialOf plan) 150
        let _, _, copy = stepBlock plan workspace (initialOf plan) 150
        let one, _, first = stepBlock plan workspace middle 90
        Assert.True(State.equal copy middle, $"{name}: the old state changed")
        let two, _, second = stepBlock plan workspace middle 90
        same (name, bitsOf one) (name, bitsOf two)
        Assert.True(State.equal first second, $"{name}: two steps from one state differ")

/// <summary>
/// A state made for another plan is refused by value.
/// </summary>
[<Fact>]
let ``a state made for another plan is refused`` () =
    let plan = planOfPatch (sineOf "a" 440.0)
    let other = planOfPatch (Patch.constant 1.0f)
    let output = Array.zeroCreate 8

    match Stepping.run plan (workspaceOf plan) (initialOf other) (Span<float32>(output)) (Span<float32>(output)) with
    | Error StateDoesNotFit -> ()
    | other -> Assert.Fail $"expected StateDoesNotFit, got %A{other}"

/// <summary>
/// Two envelopes in one patch are each their own: each step reads the envelope made from its own segments, in the order of the steps.
/// </summary>
[<Fact>]
let ``two envelopes in one patch are each their own`` () =
    let falling = [ { TimedSegment.StartTime = real64 0.0; EndTime = real64 (float 50 / 48000.0); Movement = Movement.Straight(real64 1.0, real64 0.0) } ]
    let rising = [ { TimedSegment.StartTime = real64 (float 10 / 48000.0); EndTime = real64 (float 90 / 48000.0); Movement = Movement.Straight(real64 0.25, real64 4.0) } ]
    let patch = Operators.sequence (Operators.alongside (Patch.envelope falling) (Patch.envelope rising)) Patch.multiply
    let first, _ = firstBlock patch 100

    let blockOf segments =
        match Envelope.ofSegments segments with
        | Ok envelope ->
            let block = Array.zeroCreate 100
            Envelope.fillLanes envelope 0L<sample> (Span<float32>(block))
            block
        | Error faults -> failwith $"an envelope of the test is refused: %A{faults}"

    let one = blockOf [ StraightSegment(0L, 1.0, 50L, 0.0) ]
    let other = blockOf [ StraightSegment(10L, 0.25, 90L, 4.0) ]
    same (bitsOf (Array.map2 (*) one other)) (bitsOf first)

/// <summary>
/// A delay off every feedback path keeps a value below the cut-off and a subnormal value as they are, and a delay in a loop
/// writes zero in their place.
/// </summary>
[<Fact>]
let ``a delay off a feedback path writes verbatim and a delay in a loop is cut`` () =
    let tiny = BitConverter.Int32BitsToSingle 0x00000400
    let belowCutOff = BitConverter.Int32BitsToSingle 0x0C000000
    let forward value = Operators.sequence (Patch.constant value) (Patch.delay (key "f") (float 3 / 48000.0))
    let looped value = Operators.sequence (Patch.constant value) (feedbackOf "loop" 3 1.0f)

    let kept, _ = firstBlock (forward tiny) 6
    let keptBelow, _ = firstBlock (forward belowCutOff) 6
    let cut, _ = firstBlock (looped tiny) 6
    let cutBelow, _ = firstBlock (looped belowCutOff) 6

    same (Array.append (Array.create 3 0.0f) (Array.create 3 tiny)) kept
    same (Array.append (Array.create 3 0.0f) (Array.create 3 belowCutOff)) keptBelow
    same (Array.create 6 tiny) cut
    same (Array.create 6 belowCutOff) cutBelow
