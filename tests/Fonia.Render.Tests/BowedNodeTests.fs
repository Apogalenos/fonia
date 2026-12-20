module Fonia.Render.Tests.BowedNodeTests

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
open Fonia.Vectors

let private count = 5000

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The pattern of a single-precision number, so that a comparison is bit for bit.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

/// <summary>
/// A block of numbers played as a patch of no input and one output.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>The patch.</returns>
let private played block = Patch.sampleSource (Clip.ofSamples 48000 block)

/// <summary>
/// The bow's velocity of the tests: a slow swell with a wobble, from nothing.
/// </summary>
/// <param name="length">The length.</param>
/// <returns>The samples.</returns>
let private velocities length =
    Array.init length (fun index -> float32 (min 1.0 (float index / 1500.0) * (1.0 + 0.2 * Math.Sin(float index / 300.0))))

/// <summary>
/// The bow's grip of the tests: steady with a slow breathing.
/// </summary>
/// <param name="length">The length.</param>
/// <returns>The samples.</returns>
let private grips length =
    Array.init length (fun index -> float32 (0.3 + 0.1 * Math.Sin(float index / 700.0)))

/// <summary>
/// A pitch that holds.
/// </summary>
/// <param name="length">The length.</param>
/// <param name="hertz">The pitch.</param>
/// <returns>The samples.</returns>
let private still length hertz = Array.create length (float32 (hertz + 0.0))

/// <summary>
/// A pitch that glides in a straight line between two samples.
/// </summary>
/// <param name="length">The length.</param>
/// <param name="from">The pitch before.</param>
/// <param name="until">The pitch after.</param>
/// <returns>The samples.</returns>
let private glide length from until =
    Array.init length (fun index ->
        float32 (from + (until - from) * float (min index (length - 1)) / float (length - 1)))

/// <summary>
/// A bowed string driven by three patches.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The loss.</param>
/// <param name="decay">The decay.</param>
/// <param name="lowest">The lowest pitch.</param>
/// <param name="place">The place of the bow.</param>
/// <param name="contrast">The contrast.</param>
/// <param name="slip">The slip.</param>
/// <param name="velocity">The patch that gives the bow's velocity.</param>
/// <param name="grip">The patch that gives the bow's grip.</param>
/// <param name="pitch">The patch that gives the pitch.</param>
/// <returns>The patch with no input and one output.</returns>
let private bowedOf read loss decay lowest place contrast slip velocity grip pitch =
    Operators.sequence
        (Operators.alongside (Operators.alongside velocity grip) pitch)
        (Patch.bowedString (key "bow") read loss decay lowest place contrast slip)

/// <summary>
/// The plan of a patch rendered for a length.
/// </summary>
/// <param name="length">The samples the render is for.</param>
/// <param name="patch">The patch.</param>
/// <returns>The plan.</returns>
let private planFor length patch =
    planOf (Compile.compile (specificationOf { draftFor patch with LengthSamples = int64 length }))

/// <summary>
/// A call of the kernel over a fresh string, which must be accepted.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The loss.</param>
/// <param name="decay">The decay.</param>
/// <param name="lowest">The lowest pitch.</param>
/// <param name="place">The place.</param>
/// <param name="contrast">The contrast.</param>
/// <param name="slip">The slip.</param>
/// <param name="bowing">The velocities.</param>
/// <param name="pressing">The grips.</param>
/// <param name="pitches">The pitches.</param>
/// <returns>The block and the string after it.</returns>
let private kernel read loss decay lowest place contrast slip bowing pressing pitches =
    match BowedString.setting rate read loss decay lowest place contrast slip with
    | Error faults -> failwith $"a setting of the test is refused: %A{faults}"
    | Ok(setting, capacity) ->
        match BowedString.create capacity with
        | Error fault -> failwith $"a string of the test is refused: %A{fault}"
        | Ok fresh ->
            match BowedString.fill setting bowing pressing pitches fresh with
            | Ok result -> result
            | Error fault -> failwith $"a call of the test is refused: %A{fault}"

/// <summary>
/// The cells a bowed string occupies in the state, as patterns.
/// </summary>
/// <param name="held">The string.</param>
/// <returns>The patterns, in the order of the cells.</returns>
let private cellsOfString held =
    let line, written, last, beforeLast = BowedString.parts held

    [ yield! Array.map bitsOf line
      uint32 written
      uint32 (uint64 written >>> 32)
      bitsOf last
      bitsOf beforeLast ]

/// <summary>
/// The patterns of the cells of a state.
/// </summary>
/// <param name="state">The state.</param>
/// <returns>The patterns.</returns>
let private patternsOfCells state = State.cells state |> List.map (fun (Phase.Phase steps) -> steps)

/// <summary>
/// A render of a plan in calls of the lengths given, taken in turn.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="length">The samples.</param>
/// <param name="cuts">The lengths of the calls.</param>
/// <returns>The first output and the state after it.</returns>
let private renderCutsFirst plan length cuts =
    let first, _, final = renderCuts plan length cuts
    first, final

let private cutsToTry = [ [ count ]; [ 1 ]; [ 64; 33; 1; 127; 7 ]; [ 128 ]; [ 129; 3 ]; [ 4096; 1; 2 ] ]

/// <summary>
/// The patch renders as the kernel's own block and leaves the kernel's own string in its cells, whatever the cuts of the render, for each read and for a pitch that holds, glides and jumps at every sample.
/// </summary>
[<Fact>]
let ``a bowed string node renders as its kernel's own block and leaves the kernel's own string`` () =
    let jumping = Array.init count (fun index -> if index % 2 = 0 then 150.0f else 1900.0f)

    for read, loss, decay, lowest, place, contrast, slip, pitches in
        [ ReadCubic, 0.1f, 0.995f, 55.0f, 0.12f, 0.3f, 0.1f, still count 196.0
          ReadLinear, 0.05f, 0.99f, 100.0f, 0.2f, 0.6f, 1.0f, still count 440.5
          ReadCubic, 0.1f, 0.999f, 110.0f, 0.08f, 0.0f, 0.01f, glide count 220.0 660.0
          ReadLinear, 0.25f, 1.0f, 30.0f, 0.5f, 1.0f, 1000.0f, jumping ] do
        let bowing = velocities count
        let pressing = grips count
        let expected, expectedString = kernel read loss decay lowest place contrast slip bowing pressing pitches

        let plan =
            planFor count (bowedOf read loss decay lowest place contrast slip (played bowing) (played pressing) (played pitches))

        for cuts in cutsToTry do
            let block, final = renderCutsFirst plan count cuts
            same (Array.map bitsOf expected) (Array.map bitsOf block)
            same (cellsOfString expectedString) (patternsOfCells final)

/// <summary>
/// Through the patch the waves stay within the bound the decay and the grip give, at a decay of 0.99, a grip of 0.3 and a pitch that jumps at every sample, with a bow far faster than any the grip could hold.
/// </summary>
[<Fact>]
let ``a bowed string node stays within the bound of its grip and decay`` () =
    let pitches = Array.init count (fun index -> if index % 2 = 0 then 120.0f else 2400.0f)
    let plan = planFor count (bowedOf ReadLinear 0.25f 0.99f 55.0f 0.13f 0.2f 0.05f (played (Array.create count 5.0f)) (played (Array.create count 0.3f)) (played pitches))
    let block, _ = renderCutsFirst plan count [ 128 ]
    let slack = 1.0f + 64.0f * 5.96e-8f / 0.01f
    let peak = block |> Array.map abs |> Array.max
    Assert.True(peak <= 2.0f * 0.3f / 0.01f * slack, $"peak {peak}")
    Assert.True(peak > 0.05f, $"the string did not sound: {peak}")

/// <summary>
/// A place, a contrast or a slip the node does not allow is refused by compile with a typed refusal that names the node, listed beside a setting of the string, and the edges are accepted.
/// </summary>
[<Fact>]
let ``a place, contrast or slip the node does not allow is refused and the edges are accepted`` () =
    let compiledWith loss place contrast slip =
        let patch =
            bowedOf ReadCubic loss 0.99f 55.0f place contrast slip (played (Array.create 10 0.5f)) (played (Array.create 10 0.5f)) (played (still 10 220.0))

        Compile.compile (specificationOf (draftFor patch))

    for place, contrast, slip in [ 0.03125f, 0.0f, 0.0009765625f; 0.5f, 1.0f, 1024.0f ] do
        Assert.True(Result.isOk (compiledWith 0.1f place contrast slip), $"place {place} contrast {contrast} slip {slip} was refused")

    let refusals result =
        match result with
        | Ok _ -> []
        | Error faults -> faults |> List.choose (fun each -> match each with | StringRefused(_, found) -> Some found | _ -> None)

    same [ [ PlaceOutsideRange(0.6f, 0.03125f, 0.5f) ] ] (refusals (compiledWith 0.1f 0.6f 0.5f 1.0f))
    same [ [ ContrastOutsideRange(1.5f, 0.0f, 1.0f) ] ] (refusals (compiledWith 0.1f 0.1f 1.5f 1.0f))
    same [ [ SlipOutsideRange(0.0f, 0.0009765625f, 1024.0f) ] ] (refusals (compiledWith 0.1f 0.1f 0.5f 0.0f))
    same [ [ LossOutsideRange 0.3f; PlaceOutsideRange(0.0f, 0.03125f, 0.5f) ] ] (refusals (compiledWith 0.3f 0.0f 0.5f 1.0f))

/// <summary>
/// A bowed string has a hash tag of its own, 36, its three numbers are part of the hash, and its cells are two rings and four words.
/// </summary>
[<Fact>]
let ``a bowed string is encoded under tag thirty-six and has the cells of two rings`` () =
    let plain = PatchHash.encode (Patch.stringLoop (key "bow") ReadCubic 0.1f 0.99f 55.0f)
    let bowed place contrast slip = Patch.bowedString (key "bow") ReadCubic 0.1f 0.99f 55.0f place contrast slip
    let first = PatchHash.encode (bowed 0.1f 0.5f 1.0f)
    let tagAt = Array.findIndex ((=) 32uy) plain
    same (32uy, 36uy) (plain[tagAt], first[tagAt + 9])
    same (Array.length plain + 9 + 12 + 4) (Array.length first)
    Assert.True(PatchHash.hash (bowed 0.1f 0.5f 1.0f) <> PatchHash.hash (bowed 0.2f 0.5f 1.0f))
    Assert.True(PatchHash.hash (bowed 0.1f 0.5f 1.0f) <> PatchHash.hash (bowed 0.1f 0.6f 1.0f))
    Assert.True(PatchHash.hash (bowed 0.1f 0.5f 1.0f) <> PatchHash.hash (bowed 0.1f 0.5f 2.0f))
    let alone = planFor 1000 (bowedOf ReadCubic 0.1f 0.999f 55.0f 0.1f 0.5f 1.0f (played (still 1000 0.5)) (played (still 1000 0.3)) (played (still 1000 3520.0)))
    same Plan.largestInnerBlock (Plan.innerBlockCap alone)
    same (2 * 877 + 4) (List.length (Plan.initialCells alone))
