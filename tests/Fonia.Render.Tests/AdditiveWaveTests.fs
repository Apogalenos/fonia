module Fonia.Render.Tests.AdditiveWaveTests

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

let private rate = rateOf 48000

let private quarter = 0x40000000u
let private half = 0x80000000u
let private threeQuarter = 0xC0000000u
let private tenth = uint32 (0.1 * 4294967296.0)

let private total = 1000
let private cuts = [ 100; 60; 1; 33; 7; 250 ]

/// <summary>
/// Fails the test when two numbers differ by more than a tolerance.
/// </summary>
/// <param name="tolerance">The largest difference allowed.</param>
/// <param name="expected">The value written by hand.</param>
/// <param name="actual">The value the code produced.</param>
/// <param name="label">What is measured, for the failure.</param>
let private within tolerance expected actual label =
    match abs (expected - actual) <= tolerance with
    | true -> ()
    | false -> Xunit.Assert.Fail $"{label}: expected {expected} but got {actual}"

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
/// Fails the test when two phases differ in their steps.
/// </summary>
/// <param name="expected">The phase written by hand.</param>
/// <param name="actual">The phase the code produced.</param>
let private samePhase expected actual =
    let (Phase.Phase expectedSteps) = expected
    let (Phase.Phase actualSteps) = actual
    same expectedSteps actualSteps

/// <summary>
/// Fills the scalar and the lane forms of a shape at a steady frequency into two blocks and fails the test when they differ.
/// </summary>
/// <param name="shape">The shape.</param>
/// <param name="frequency">The frequency in hertz.</param>
/// <param name="length">The length of the block.</param>
let private agreeSteady shape frequency length =
    let numbers = Array.zeroCreate length
    let lanes = Array.zeroCreate length
    let held = PartialFrequency.Steady(frequency * 1.0<hertz>)
    let phase = AdditiveWave.fillNumbers shape rate held Phase.zero 0L<sample> (Span<float32>(numbers))
    let lanePhase = AdditiveWave.fillLanes shape rate held Phase.zero 0L<sample> (Span<float32>(lanes))
    same (bitsOf numbers) (bitsOf lanes)
    samePhase phase lanePhase

/// <summary>
/// Fills the driven scalar and lane forms of a shape into two blocks and fails the test when they differ.
/// </summary>
/// <param name="shape">The shape.</param>
/// <param name="length">The length of the block.</param>
let private agreeDriven shape length =
    let frequencies = ReadOnlyMemory<float32>(Array.create length 220.0f)
    let numbers = Array.zeroCreate length
    let lanes = Array.zeroCreate length
    let phase = AdditiveWave.fillDrivenNumbers shape rate frequencies Phase.zero (Span<float32>(numbers))
    let lanePhase = AdditiveWave.fillDrivenLanes shape rate frequencies Phase.zero (Span<float32>(lanes))
    same (bitsOf numbers) (bitsOf lanes)
    samePhase phase lanePhase

/// <summary>
/// Fills the sweeping scalar and lane forms of a shape into two blocks and fails the test when they differ.
/// </summary>
/// <param name="shape">The shape.</param>
/// <param name="length">The length of the block.</param>
let private agreeSweeping shape length =
    let ramp = rampOf 0L 110.0 100L 440.0
    let numbers = Array.zeroCreate length
    let lanes = Array.zeroCreate length
    let sweeping = PartialFrequency.Sweeping ramp
    let phase = AdditiveWave.fillNumbers shape rate sweeping Phase.zero 0L<sample> (Span<float32>(numbers))
    let lanePhase = AdditiveWave.fillLanes shape rate sweeping Phase.zero 0L<sample> (Span<float32>(lanes))
    same (bitsOf numbers) (bitsOf lanes)
    samePhase phase lanePhase

/// <summary>
/// The additive coefficients and the taper are the note's closed forms.
/// </summary>
[<Fact>]
let ``the additive coefficients and taper are the note's closed forms`` () =
    let pi = Math.PI
    within 1.0e-12 (-2.0 / pi) (AdditiveWave.sawCoefficient 1) "saw partial 1 coefficient"
    within 1.0e-12 (-2.0 / (pi * 3.0)) (AdditiveWave.sawCoefficient 3) "saw partial 3 coefficient"
    within 1.0e-9 (8.0 / (pi * pi)) (AdditiveWave.triangleCoefficient 0) "triangle partial 1 coefficient"
    within 1.0e-9 (-8.0 / (pi * pi * 9.0)) (AdditiveWave.triangleCoefficient 1) "triangle partial 3 coefficient"
    within 1.0e-9 (8.0 / (pi * pi * 25.0)) (AdditiveWave.triangleCoefficient 2) "triangle partial 5 coefficient"
    within 1.0e-12 1.0 (AdditiveWave.taperWeight 0.30) "taper at 0.30"
    within 1.0e-12 1.0 (AdditiveWave.taperWeight 0.40) "taper at 0.40"
    within 1.0e-12 0.5 (AdditiveWave.taperWeight 0.425) "taper at 0.425"
    within 1.0e-12 0.0 (AdditiveWave.taperWeight 0.45) "taper at 0.45"
    within 1.0e-12 0.0 (AdditiveWave.taperWeight 0.60) "taper at 0.60"

/// <summary>
/// The additive saw, triangle and pulse sums are the note's closed forms at their phases, which is the proof that no step
/// residual is added: the sum is the definition.
/// </summary>
[<Fact>]
let ``the additive sums match the note's closed forms at their phases`` () =
    within 1.0e-4 (-0.5) (AdditiveWave.number AdditiveShape.AdditiveSaw rate 20.0 quarter) "saw at a quarter should be -0.5"
    within 1.0e-3 1.0 (AdditiveWave.number AdditiveShape.AdditiveTriangle rate 20.0 quarter) "triangle at a quarter should be 1"
    within 1.0e-3 (-1.0) (AdditiveWave.number AdditiveShape.AdditiveTriangle rate 20.0 threeQuarter) "triangle at three quarters should be -1"
    within 1.0e-3 0.0 (AdditiveWave.number AdditiveShape.AdditiveTriangle rate 20.0 0u) "triangle at zero should be 0"
    within 1.0e-3 0.0 (AdditiveWave.number AdditiveShape.AdditiveTriangle rate 20.0 half) "triangle at a half should be 0"
    within 0.01 1.0 (AdditiveWave.number (AdditiveShape.AdditivePulse quarter) rate 20.0 tenth) "pulse duty 0.25 at phase 0.1 should be 1"
    within 0.006 (-1.0) (AdditiveWave.number (AdditiveShape.AdditivePulse quarter) rate 20.0 half) "pulse duty 0.25 at phase 0.5 should be -1"

/// <summary>
/// An additive saw is the kernel's own block, and its phase is carried to the next block.
/// </summary>
[<Fact>]
let ``an additive saw is the kernel's block and carries its phase`` () =
    let shape = AdditiveShape.AdditiveSaw
    let plan = planOfPatch (Patch.additiveSaw (key "additive-saw") (steady 110.0))
    let workspace = workspaceOf plan
    let one, _, state = stepBlock plan workspace (initialOf plan) 100
    let two, _, _ = stepBlock plan workspace state 60
    let frequency = PartialFrequency.Steady(110.0 * 1.0<hertz>)
    let expectedOne = Array.zeroCreate 100
    let expectedTwo = Array.zeroCreate 60
    let phase = AdditiveWave.fillNumbers shape rate frequency Phase.zero 0L<sample> (Span<float32>(expectedOne))
    AdditiveWave.fillNumbers shape rate frequency phase 100L<sample> (Span<float32>(expectedTwo)) |> ignore
    same (bitsOf expectedOne) (bitsOf one)
    same (bitsOf expectedTwo) (bitsOf two)

/// <summary>
/// An additive oscillator renders the same in several cuts as in one, however the render is cut.
/// </summary>
[<Fact>]
let ``an additive oscillator renders the same in any cut`` () =
    let patches =
        [ Patch.additiveSaw (key "additive-saw") (steady 220.0)
          Patch.additiveTriangle (key "additive-triangle") (steady 220.0)
          Patch.additivePulse (key "additive-pulse") 0.25 (steady 220.0) ]

    for patch in patches do
        same (bitsOf (rendered patch [ total ])) (bitsOf (rendered patch cuts))
        same (bitsOf (rendered patch [ 1 ])) (bitsOf (rendered patch cuts))

/// <summary>
/// A driven additive oscillator is the kernel's driven block over the frequency signal.
/// </summary>
[<Fact>]
let ``a driven additive oscillator is the kernel's driven block`` () =
    let plan = planOfPatch (Operators.sequence (Patch.constant 220.0f) (Patch.additiveSaw (key "additive-saw") Tuning.Driven))
    let workspace = workspaceOf plan
    let one, _, _ = stepBlock plan workspace (initialOf plan) 100
    let frequencies = ReadOnlyMemory<float32>(Array.create 100 220.0f)
    let expected = Array.zeroCreate 100
    AdditiveWave.fillDrivenNumbers AdditiveShape.AdditiveSaw rate frequencies Phase.zero (Span<float32>(expected)) |> ignore
    same (bitsOf expected) (bitsOf one)

/// <summary>
/// The lane form is bit for bit the scalar form at every block length around the lane width.
/// </summary>
[<Fact>]
let ``the additive lane form is bit for bit the scalar form across block lengths`` () =
    for length in [ 0; 1; 3; 4; 7; 8; 9; 15; 16; 17; 31; 32; 33; 64; 100 ] do
        agreeSteady AdditiveShape.AdditiveSaw 220.0 length

/// <summary>
/// The lane form is bit for bit the scalar form across every shape and across partial counts around the lane width.
/// </summary>
[<Fact>]
let ``the additive lane form is bit for bit the scalar form across shapes and partial counts`` () =
    let shapes =
        [ AdditiveShape.AdditiveSaw
          AdditiveShape.AdditiveTriangle
          AdditiveShape.AdditivePulse 0x40000000u ]

    let frequencies = [ 21600.0; 10800.0; 7200.0; 5400.0; 3600.0; 3085.0; 2700.0; 2400.0; 1800.0; 1440.0; 1350.0; 1270.0; 1080.0; 540.0; 220.0; 110.0; 40.0 ]

    for shape in shapes do
        for frequency in frequencies do
            agreeSteady shape frequency 33

/// <summary>
/// The driven lane form is bit for bit the driven scalar form at every block length and every shape.
/// </summary>
[<Fact>]
let ``the driven additive lane form is bit for bit the scalar form`` () =
    let shapes =
        [ AdditiveShape.AdditiveSaw
          AdditiveShape.AdditiveTriangle
          AdditiveShape.AdditivePulse 0x40000000u ]

    for shape in shapes do
        for length in [ 0; 1; 3; 4; 7; 8; 9; 15; 16; 17; 33 ] do
            agreeDriven shape length

/// <summary>
/// The sweeping lane form is bit for bit the sweeping scalar form at every block length and every shape.
/// </summary>
[<Fact>]
let ``the sweeping additive lane form is bit for bit the scalar form`` () =
    let shapes =
        [ AdditiveShape.AdditiveSaw
          AdditiveShape.AdditiveTriangle
          AdditiveShape.AdditivePulse 0x40000000u ]

    for shape in shapes do
        for length in [ 0; 1; 3; 4; 7; 8; 9; 15; 16; 17; 33 ] do
            agreeSweeping shape length
