module Fonia.Render.Tests.PickupNodeTests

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
/// A block of numbers played as a patch of no input and one output.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>The patch.</returns>
let private played block = Patch.sampleSource (Clip.ofSamples 48000 block)

/// <summary>
/// The patch of a string of the tests at a pitch, its sound and its pitch side by side.
/// </summary>
/// <param name="length">The length.</param>
/// <param name="hertz">The pitch.</param>
/// <returns>The patch with no input and two outputs: the string's sound and its pitch.</returns>
let private stringAndPitch length hertz =
    let pitch = played (Array.create length (float32 (hertz + 0.0)))
    let sound = Operators.sequence (Operators.alongside (played (burst length)) pitch) (Patch.stringLoop (key "string") ReadCubic 0.05f 0.9995f 55.0f)
    Operators.alongside sound pitch

/// <summary>
/// A pick-up of the tests listening to the string.
/// </summary>
/// <param name="name">The name of the node.</param>
/// <param name="length">The length.</param>
/// <param name="hertz">The pitch.</param>
/// <param name="position">The place along the string.</param>
/// <param name="response">Displacement or velocity.</param>
/// <returns>The patch with no input and one output.</returns>
let private heard name length hertz position response =
    Operators.sequence (stringAndPitch length hertz) (Patch.pickup (key name) ReadCubic position response 55.0f)

/// <summary>
/// The first output of a patch rendered in calls of the lengths given.
/// </summary>
/// <param name="length">The samples.</param>
/// <param name="cuts">The lengths of the calls.</param>
/// <param name="patch">The patch.</param>
/// <returns>The samples and the state after.</returns>
let private rendered length cuts patch =
    let plan = planOf (Compile.compile (specificationOf { draftFor patch with LengthSamples = int64 length }))
    let first, _, final = renderCuts plan length cuts
    first, final, plan

/// <summary>
/// The pick-up node renders as its kernel's own block over the sound of the string and its pitch, bit for bit, and leaves the kernel's own pick-up in the cells, in any cut.
/// </summary>
[<Fact>]
let ``a pick-up node renders as its kernel's own block and leaves the kernel's own pick-up`` () =
    let sound, _, _ = rendered count [ count ] (Operators.sequence (stringAndPitch count 330.0) Patch.wire)

    for response in [ Displacement; Velocity ] do
        let setting, capacity =
            match Pickup.setting rate ReadCubic 0.22f response 55.0f with
            | Ok made -> made
            | Error faults -> failwith $"a setting of the test is refused: %A{faults}"

        let fresh = match Pickup.create capacity with | Ok each -> each | Error fault -> failwith $"%A{fault}"

        let expected, expectedState =
            match Pickup.fill setting sound (Array.create count 330.0f) fresh with
            | Ok made -> made
            | Error fault -> failwith $"a call of the test is refused: %A{fault}"

        let line, written, last = Pickup.parts expectedState
        let cells = [ yield! Array.map bitsOf line; uint32 written; uint32 (uint64 written >>> 32); bitsOf last ]

        for cuts in [ [ count ]; [ 1 ]; [ 64; 33; 1; 127; 7 ]; [ 128 ]; [ 4096; 1; 2 ] ] do
            let block, final, _ = rendered count cuts (heard "pickup" count 330.0 0.22f response)
            same (Array.map bitsOf expected) (Array.map bitsOf block)
            let stateCells = State.cells final |> List.map (fun (Phase.Phase steps) -> steps)
            same cells (List.skip (List.length stateCells - List.length cells) stateCells)

/// <summary>
/// Two pick-ups on one string mixed in phase are the sum of the two, and mixed out of phase are the difference, bit for bit.
/// </summary>
[<Fact>]
let ``two pick-ups out of phase are the difference of the two bit for bit`` () =
    let near = heard "near" count 330.0 0.12f Displacement
    let far = heard "far" count 330.0 0.31f Displacement
    let first, _, _ = rendered count [ 128; 7 ] near
    let second, _, _ = rendered count [ 128; 7 ] far
    let together = Operators.sequence (Operators.alongside near far) Patch.add
    let apart = Operators.sequence (Operators.alongside near (Operators.sequence far (Patch.gain -1.0f))) Patch.add
    let inPhase, _, _ = rendered count [ 100; 3 ] together
    let outOfPhase, _, _ = rendered count [ 100; 3 ] apart
    same (Array.map2 (+) first second |> Array.map bitsOf) (Array.map bitsOf inPhase)
    same (Array.map2 (-) first second |> Array.map bitsOf) (Array.map bitsOf outOfPhase)
    same true (first <> second)

/// <summary>
/// The string heard at a quarter of its length has no fourth, eighth or twelfth harmonic and the others in the proportion of the comb, to within a twentieth of the string's own amplitude of that harmonic.
/// </summary>
[<Fact>]
let ``a string heard at a quarter of its length lacks the harmonics that have a node there`` () =
    let length = 40000
    let hertz = 250.0
    let sound, _, _ = rendered length [ 128 ] (Operators.sequence (stringAndPitch length hertz) Patch.wire)
    let picked, _, _ = rendered length [ 128 ] (heard "quarter" length hertz 0.25f Displacement)
    let fundamental, neper = pole ReadCubic 0.05 0.9995 hertz

    for harmonic in 1..8 do
        let omega = fundamental * float harmonic
        let window block = (demodulated block omega 3000 8000).Magnitude
        let ratio = window picked / window sound
        let expected = abs (2.0 * Math.Sin(Math.PI * float harmonic * 0.25))
        Assert.True(abs (ratio - expected) < 0.05, $"harmonic {harmonic}: {ratio} against {expected}, decay {neper}")

/// <summary>
/// A place outside nought to one and a lowest pitch outside its range are refused by compile with a typed refusal.
/// </summary>
[<Fact>]
let ``a pick-up the node does not allow is refused by compile`` () =
    let compiledWith position lowest =
        Compile.compile (specificationOf (draftFor (Operators.sequence (Operators.alongside (Patch.constant 0.0f) (Patch.constant 220.0f)) (Patch.pickup (key "p") ReadCubic position Displacement lowest))))

    let refusals position lowest =
        match compiledWith position lowest with
        | Ok _ -> []
        | Error faults -> faults |> List.choose (fun each -> match each with | PickupRefused(_, found) -> Some found | _ -> None)

    same [ [ PositionOutsideRange 1.0f ] ] (refusals 1.0f 55.0f)
    same [ [ PositionOutsideRange 0.0f ] ] (refusals 0.0f 55.0f)
    same [ [ PickupLowestPitchOutsideRange(2.0f, 8.0f, 12000.0f) ] ] (refusals 0.5f 2.0f)
    same true (Result.isOk (compiledWith 0.5f 55.0f))

/// <summary>
/// A pick-up leaves the inner block of the plan as it was.
/// </summary>
[<Fact>]
let ``a pick-up does not shorten the inner block of the plan`` () =
    let _, _, plan = rendered 1000 [ 1000 ] (heard "p" 1000 3520.0 0.05f Displacement)
    same Plan.largestInnerBlock (Plan.innerBlockCap plan)
