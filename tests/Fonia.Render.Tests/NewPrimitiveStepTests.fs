module Fonia.Render.Tests.NewPrimitiveStepTests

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
open Fonia.Render.Tests.EffectSupport

let private noiseKey = NoiseKey.ofSeed 3UL 4UL
let private total = 1000
let private cuts = [ 100; 60; 1; 33; 7; 250 ]

/// <summary>
/// The first output of a patch rendered in blocks of the stated lengths taken in turn.
/// </summary>
/// <param name="patch">The patch.</param>
/// <param name="lengths">The lengths of the blocks, each at least one.</param>
/// <returns>The samples.</returns>
let private rendered patch lengths =
    let first, _, _ = renderCuts (planOfPatch patch) total lengths
    first

/// <summary>
/// The noise of the tests as a block of its own, written by the kernel.
/// </summary>
let private noiseBlock () =
    let block = Array.zeroCreate total
    Noise.fillLanes noiseKey 0UL<sample> (Span<float32>(block))
    block

/// <summary>
/// The noise through one node of one source.
/// </summary>
/// <param name="prim">The primitive.</param>
/// <returns>The patch with no input and one output.</returns>
let private throughOne prim =
    Operators.sequence (Patch.noise noiseKey) (settled { Draft.Inputs = 1; Outputs = [ 1 ]; Nodes = [ node (Prim.Input 0) []; node prim [ 0 ] ] })

/// <summary>
/// Whether the node's blocks, rendered in several cuts and in one, are the kernel's own block over the noise, bit for bit.
/// </summary>
/// <param name="name">What the node is, for the failure.</param>
/// <param name="prim">The primitive.</param>
/// <param name="kernel">The kernel applied to the noise and to a target of the same length.</param>
let private agrees name prim kernel =
    let expected = Array.zeroCreate total
    kernel (noiseBlock ()) expected
    let patch = throughOne prim

    for lengths in [ cuts; [ total ]; [ 1 ] ] do
        same (name, bitsOf expected) (name, bitsOf (rendered patch lengths))

let private rate = rateOf 48000

/// <summary>
/// A value a maker must give.
/// </summary>
/// <param name="made">The maker's result.</param>
/// <returns>The value.</returns>
let private ok made =
    match made with
    | Ok value -> value
    | Error fault -> failwith $"a maker of the test refused: %A{fault}"

/// <summary>
/// Each filter and each curve renders as the kernel's own block over the same signal, whatever the cuts of the render.
/// </summary>
[<Fact>]
let ``each new node of one source renders as its kernel's own block`` () =
    let kind = Peaking(1000.0, 0.7, 6.0)
    let coefficients = ok (BiquadCoefficients.make rate kind)
    agrees "biquad" (Prim.Biquad(key "q", BiquadResponse.ofKind kind)) (fun source target ->
        Biquad.fill coefficients Biquad.initial (ReadOnlySpan<float32>(source)) (Span<float32>(target)) |> ignore)

    let pole = ok (OnePole.create 0.9f)
    agrees "one-pole" (Prim.OnePole(key "p", real32 (BitConverter.UInt32BitsToSingle 0x44493947u))) (fun source target ->
        OnePole.apply pole 0.0f (ReadOnlySpan<float32>(source)) (Span<float32>(target)) |> ignore)

    for curve in [ HyperbolicTangentCurve; RationalCurve; CubicCurve; HardClipCurve ] do
        agrees $"shaper %A{curve}" (Prim.Shaper curve) (fun source target -> Shaper.apply curve (ReadOnlySpan<float32>(source)) (Span<float32>(target)))

    let quantiser = Quantiser.ofBitDepth (ok (BitDepth.create 6))
    agrees "quantiser" (Prim.Quantiser 6) (fun source target -> Quantiser.apply quantiser (ReadOnlySpan<float32>(source)) (Span<float32>(target)))

    let period = ok (HoldPeriod.create 5)
    agrees "hold" (Prim.Hold(key "h", real64 (float 5 / 48000.0))) (fun source target ->
        Hold.apply period Hold.start (ReadOnlyMemory<float32>(source)) (Span<float32>(target)) |> ignore)

    let smoothing seconds = Smoothing.create rate (ok (TimeConstant.create seconds))
    let settings = { FollowerAttack = smoothing 0.002f; FollowerRelease = smoothing 0.02f }
    agrees "decoupled follower" (Prim.LevelFollower(key "d", Decoupled, real32 0.002f, real32 0.02f)) (fun source target ->
        LevelFollower.applyDecoupled settings LevelFollower.startDecoupled (ReadOnlySpan<float32>(source)) (Span<float32>(target)) |> ignore)
    agrees "branching follower" (Prim.LevelFollower(key "b", Branching, real32 0.002f, real32 0.02f)) (fun source target ->
        LevelFollower.applyBranching settings LevelFollower.startBranching (ReadOnlySpan<float32>(source)) (Span<float32>(target)) |> ignore)

    let curve = GainCurve.make (ok (Threshold.create -20.0f)) (Finite(ok (Ratio.create 4.0f))) (ok (KneeWidth.create 6.0f))
    agrees "gain curve" (Prim.GainCurve(real32 -20.0f, RatioSetting.finite 4.0f, real32 6.0f)) (fun source target ->
        GainCurve.reductions curve (ReadOnlySpan<float32>(source)) (Span<float32>(target)))
    agrees "decibel level" Prim.DecibelLevel (fun source target -> GainCurve.levels (ReadOnlySpan<float32>(source)) (Span<float32>(target)))
    agrees "decibel gain" Prim.DecibelGain (fun source target -> GainCurve.gains (ReadOnlySpan<float32>(source)) (Span<float32>(target)))

/// <summary>
/// A modulated delay renders as the interpolation of the written signal at the position the driving signal gives, held within the range, read from what
/// was written before: a loop over plain arrays, with a driving signal that leaves the range at both ends.
/// </summary>
[<Fact>]
let ``a modulated delay reads the written signal at the held position`` () =
    let least, greatest = 32.0f, 160.0f
    let range = ok (DelayRange.create least greatest)
    let line = lineBetween 0L (float 20.0 / 48000.0) 1000L (float 170.0 / 48000.0)
    let driving = rendered (Patch.ramp line) [ total ]
    let signal = noiseBlock ()

    let at index =
        match index >= 0 with
        | true -> signal[index]
        | false -> 0.0f

    let expected =
        Array.init total (fun index ->
            let position = FractionalRead.position range (Duration.narrowedPosition rate driving[index])
            let nearer = at (index - position.WholeSamples)
            let further = at (index - position.WholeSamples - 1)
            FractionalRead.interpolate nearer further position.FractionOfSample)

    let patch =
        settled
            { Draft.Inputs = 0
              Outputs = [ 2 ]
              Nodes =
                [ node (Prim.Noise noiseKey) []
                  node (Prim.Ramp line) []
                  node (Prim.ModulatedDelay(key "m", real64 (float least / 48000.0), real64 (float greatest / 48000.0))) [ 0; 1 ] ] }

    for lengths in [ cuts; [ total ]; [ 1 ]; [ 31; 32; 33 ]; [ 161; 160 ] ] do
        same (bitsOf expected) (bitsOf (rendered patch lengths))

/// <summary>
/// An impulse through a modulated delay at a constant fractional position gives the two weights of the interpolation, worked out by hand, and nothing else.
/// </summary>
[<Fact>]
let ``an impulse through a modulated delay comes out as the two weights of the position`` () =
    for position, first, second in [ 40.25f, 0.75f, 0.25f; 40.5f, 0.5f, 0.5f; 40.0f, 1.0f, 0.0f; 32.0f, 1.0f, 0.0f ] do
        let whole = int position

        let patch =
            Operators.sequence
                (Operators.alongside impulse (Patch.constant (float32 (float (position * 1.0f) / 48000.0))))
                (Patch.modulatedDelay (key "m") (float 32 / 48000.0) (float 160 / 48000.0))

        for lengths in [ [ total ]; [ 1 ]; [ 31 ]; [ 32 ]; [ 33 ]; cuts ] do
            let output = rendered patch lengths

            let expected =
                Array.init total (fun index ->
                    match index - whole with
                    | 0 -> first
                    | 1 -> second
                    | _ -> 0.0f)

            same (position, lengths, bitsOf expected) (position, lengths, bitsOf output)

/// <summary>
/// The loop of a flanger with a constant position and a feedback of one half answers an impulse with the impulse, then one half, one quarter and so on,
/// each a whole delay later: the feedback is the line's own read, in the same instant, as the specification says.
/// </summary>
[<Fact>]
let ``a flanger's feedback returns the impulse halved at each delay`` () =
    let patch = Operators.sequence impulse (steadyFlangerOf "f" 32.0f 160.0f 40.0f 0.5f)

    for lengths in [ [ total ]; [ 1 ]; [ 32 ]; [ 33 ]; [ 31; 41 ]; cuts ] do
        let output = rendered patch lengths

        let expected =
            Array.init total (fun index ->
                match index with
                | 0 -> 1.0f
                | _ when index % 40 = 0 -> pown 0.5f (index / 40 - 1)
                | _ -> 0.0f)

        same (lengths, bitsOf expected) (lengths, bitsOf output)

/// <summary>
/// A constant through a one-pole of a cut-off whose pole is one half at 48000 hertz (5295.2544 Hz) rises as one minus two to the power of minus the number of samples, in exact float32 arithmetic.
/// </summary>
[<Fact>]
let ``a step through a one-pole of the cut-off of the pole one half rises by the closed form`` () =
    let patch = Operators.sequence (Patch.constant 1.0f) (Patch.onePole (key "p") (BitConverter.UInt32BitsToSingle 0x45A57A09u))

    for lengths in [ [ total ]; [ 1 ]; cuts ] do
        let output = rendered patch lengths
        same (List.init 23 (fun index -> 1.0f - pown 0.5f (index + 1))) (output |> Array.take 23 |> List.ofArray)

/// <summary>
/// A hold is the signal's sample at the start of each group of its period, taken from the same signal rendered alone, at every cut.
/// </summary>
[<Fact>]
let ``a hold repeats the first sample of each group`` () =
    let signal = noiseBlock ()

    for period in [ 1; 2; 3; 5; 7; 64 ] do
        let expected = Array.init total (fun index -> signal[index - index % period])
        let patch = Operators.sequence (Patch.noise noiseKey) (Patch.hold (key "h") (float period / 48000.0))

        for lengths in [ [ total ]; [ 1 ]; [ 6 ]; [ 8 ]; cuts ] do
            same (period, lengths, bitsOf expected) (period, lengths, bitsOf (rendered patch lengths))

/// <summary>
/// Constants through the curves give the values worked out by hand: a hard clip of two is one, the cubic of a half is eleven sixteenths, two bits take
/// 0.3 to a half, and a level of one is zero decibels.
/// </summary>
[<Fact>]
let ``constants through the curves give the hand values`` () =
    let through value prim = rendered (Operators.sequence (Patch.constant value) (settled { Draft.Inputs = 1; Outputs = [ 1 ]; Nodes = [ node (Prim.Input 0) []; node prim [ 0 ] ] })) [ 64 ]

    same (List.replicate total 1.0f) (through 2.0f (Prim.Shaper HardClipCurve) |> List.ofArray)
    same 0.6875f (through 0.5f (Prim.Shaper CubicCurve)).[63]
    same 0.5f (through 0.3f (Prim.Quantiser 2)).[63]
    same 0.0f (through 1.0f Prim.DecibelLevel).[63]
    same 1.0f (through 0.0f Prim.DecibelGain).[63]

/// <summary>
/// The low-pass of the cookbook has a gain of one at zero frequency: a constant through it settles on the constant.
/// </summary>
[<Fact>]
let ``a step through a low-pass settles on one`` () =
    let patch = Operators.sequence (Patch.constant 1.0f) (Patch.biquad (key "q") (Lowpass(1000.0, 0.7071)))
    let output = rendered patch cuts
    Assert.True(output |> Array.skip 900 |> Array.forall (fun sample -> abs (sample - 1.0f) < 1.0e-5f))

/// <summary>
/// The state after a block holds a filter's memory: a second block from it continues the first, and the first state is not changed.
/// </summary>
[<Fact>]
let ``a filter's memory is carried in the state between blocks`` () =
    let patch = Operators.sequence (Patch.noise noiseKey) (Patch.biquad (key "q") (Lowpass(1000.0, 0.7071)))
    let plan = planOfPatch patch
    let workspace = workspaceOf plan
    let initial = initialOf plan
    let head, _, middle = stepBlock plan workspace initial 100
    let tail, _, final = stepBlock plan workspace middle 60
    let whole, _, _ = stepBlock plan (workspaceOf plan) initial 160
    same (bitsOf whole) (bitsOf (Array.append head tail))
    Assert.False(State.equal initial middle)
    Assert.False(State.equal middle final)
    Assert.True(State.equal initial (initialOf plan))
    same 100L (int64 (State.clock middle))

/// <summary>
/// The first state of a plan has a ring for each modulated delay, of the capacity the plan names, and the cells the plan's offsets name.
/// </summary>
[<Fact>]
let ``the first state has the rings and the cells of the new nodes`` () =
    let plan = planOfPatch (Operators.sequence (Patch.noise noiseKey) (Operators.sequence (Patch.onePole (key "p") 0.5f) (Patch.hold (key "h") (float 3 / 48000.0))))
    let state = initialOf plan
    same 3 (List.length (State.cells state))
    same 0 (List.length (State.rings state))

    let delayed = planOfPatch (Operators.sequence impulse (steadyFlangerOf "f" 32.0f 160.0f 40.0f 0.5f))
    same [ 161 ] (Plan.rings delayed)
    same 1 (List.length (State.rings (initialOf delayed)))
    same 0 (List.length (State.cells (initialOf delayed)))
