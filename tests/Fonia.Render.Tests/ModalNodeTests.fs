module Fonia.Render.Tests.ModalNodeTests

open System
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Patch
open Fonia.Patch.Tests.DraftSupport
open Fonia.Patch.Tests.PlanSupport
open Fonia.Render
open Fonia.Render.Tests.RenderSupport
open Fonia.Tests.StringOracle

let private count = 6000

/// <summary>
/// A mode of the tests.
/// </summary>
/// <param name="frequency">The frequency in hertz.</param>
/// <param name="decay">The seconds to fall by sixty decibels.</param>
/// <param name="gain">The gain.</param>
/// <returns>The specification.</returns>
let private mode frequency decay gain =
    { ModeSpecification.ResonanceFrequency = frequency
      ResonanceDecaySeconds = decay
      ResonanceGain = gain }

let private modes =
    [ mode 220.0f 0.8f 1.0f
      mode 612.0f 0.5f -0.7f
      mode 1189.0f 0.35f 0.5f
      mode 1964.0f 0.2f 0.3f
      mode 3011.0f 0.1f -0.2f ]

/// <summary>
/// The pattern of a single-precision number, so that a comparison is bit for bit.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

/// <summary>
/// A noise burst of the tests, exact in single precision, and nothing after it.
/// </summary>
/// <param name="length">The length.</param>
/// <returns>The samples.</returns>
let private burst length =
    Array.init length (fun index ->
        match index < 64 with
        | false -> 0.0f
        | true ->
            let word = ((int64 index * 2654435761L + 12345L) % 4294967296L) >>> 8
            float32 (float (2L * word - 16777216L) / 16777216.0))

/// <summary>
/// The bank of a list of modes, or a failure of the test.
/// </summary>
/// <param name="list">The modes.</param>
/// <returns>The bank.</returns>
let private bankOf list =
    match ModalBank.create rate list with
    | Ok bank -> bank
    | Error faults -> failwith $"a bank of the test is refused: %A{faults}"

/// <summary>
/// The plan of a burst through a bank of modes, for a length.
/// </summary>
/// <param name="length">The samples.</param>
/// <param name="list">The modes.</param>
/// <returns>The plan.</returns>
let private planOfBank length list =
    let patch = Operators.sequence (Patch.sampleSource (Clip.ofSamples 48000 (burst length))) (Patch.modalBank (key "body") list)
    planOf (Compile.compile (specificationOf { draftFor patch with LengthSamples = int64 length }))

/// <summary>
/// The patterns of the cells of a state.
/// </summary>
/// <param name="state">The state.</param>
/// <returns>The patterns.</returns>
let private patternsOfCells state = State.cells state |> List.map (fun (Phase.Phase steps) -> steps)

/// <summary>
/// The patch's output is the kernel's block over the same burst, bit for bit, and its cells are the kernel's state (the real parts, then the imaginary parts), whatever the cuts of the render.
/// </summary>
[<Fact>]
let ``a modal bank node renders as its kernel's own block and leaves the kernel's own state`` () =
    let bank = bankOf modes
    let expected, expectedState = ModalBank.fill bank (burst count) (ModalBank.silent bank)
    let real, imaginary = ModalBank.parts expectedState
    let plan = planOfBank count modes

    for cuts in [ [ count ]; [ 1 ]; [ 64; 33; 1; 127; 7 ]; [ 128 ]; [ 129; 3 ]; [ 4096; 1; 2 ] ] do
        let block, _, final = renderCuts plan count cuts
        same (Array.map bitsOf expected) (Array.map bitsOf block)
        same (List.ofArray (Array.map bitsOf real) @ List.ofArray (Array.map bitsOf imaginary)) (patternsOfCells final)

/// <summary>
/// Struck by a burst in a patch, each resonance is found at the frequency and the decay asked, to a twentieth of a cent and to half of a percent.
/// </summary>
[<Fact>]
let ``a bank struck in a patch rings each resonance at its frequency and its decay`` () =
    let list = [ mode 220.0f 0.5f 1.0f; mode 523.25f 1.2f 1.0f; mode 1111.0f 0.3f 1.0f; mode 2400.0f 2.0f 1.0f; mode 5000.0f 0.8f 1.0f ]
    let length = 96000
    let click = Operators.sequence (Patch.ramp (lineBetween 0L 1.0 1L 0.0)) (Patch.modalBank (key "struck") list)
    let plan = planOf (Compile.compile (specificationOf { draftFor click with LengthSamples = int64 length }))
    let block, _, _ = renderCuts plan length [ 128; 31 ]

    for each in list do
        let omega = 2.0 * Math.PI * float each.ResonanceFrequency / float rate
        let neper = 6.9078 / (float each.ResonanceDecaySeconds * float rate)
        let found = measuredOmega block omega neper
        Assert.True(abs (cents found omega) < 0.05, $"the mode of {each.ResonanceFrequency} hertz sounds {cents found omega} cent away")
        let fitted = -6.9078 / decayRate block found
        Assert.True(abs (fitted / float each.ResonanceDecaySeconds - 1.0) < 0.005, $"the mode of {each.ResonanceFrequency} hertz falls by sixty decibels in {fitted} seconds")

/// <summary>
/// A bank outside its ranges is refused by compile with a typed refusal that names the node and the mode, and a bank of no modes likewise.
/// </summary>
[<Fact>]
let ``a bank the node does not allow is refused by compile`` () =
    let compiledWith list =
        Compile.compile (specificationOf (draftFor (Operators.sequence (Patch.constant 0.0f) (Patch.modalBank (key "body") list))))

    let refusals list =
        match compiledWith list with
        | Ok _ -> []
        | Error faults -> faults |> List.choose (fun each -> match each with | ModalRefused(_, found) -> Some found | _ -> None)

    same [ [ NoModes ] ] (refusals [])
    same [ [ ModeFrequencyOutsideRange(1, 24000.0f, 24000.0f) ] ] (refusals [ mode 100.0f 1.0f 1.0f; mode 24000.0f 1.0f 1.0f ])
    same [ [ ModeDecayOutsideRange(0, 21.0f) ] ] (refusals [ mode 100.0f 21.0f 1.0f ])
    same [ [ ModeGainNotFinite 0 ] ] (refusals [ mode 100.0f 1.0f Single.NaN ])
    same true (Result.isOk (compiledWith modes))

/// <summary>
/// A bank is in the plan as cells and as one step, and it does not shorten the block of the plan.
/// </summary>
[<Fact>]
let ``a bank holds two cells a mode and leaves the inner block of the plan as it was`` () =
    let plan = planOfBank 1000 modes
    same (2 * List.length modes) (List.length (Plan.initialCells plan))
    same Plan.largestInnerBlock (Plan.innerBlockCap plan)
