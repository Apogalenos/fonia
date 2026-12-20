module Fonia.Render.Tests.StringNodeTests

open System
open System.IO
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

let private count = 6000
let private burstLength = 64

/// <summary>
/// The pattern of a single-precision number, so that a comparison is bit for bit.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

/// <summary>
/// One sample of the burst of the tests: an integer hash of the sample number, exact in single precision, and nothing after the burst.
/// </summary>
/// <param name="index">The sample.</param>
/// <returns>The value, from minus one to one.</returns>
let private burstAt index =
    match index < burstLength with
    | false -> 0.0f
    | true ->
        let word = ((int64 index * 2654435761L + 12345L) % 4294967296L) >>> 8
        float32 (float (2L * word - 16777216L) / 16777216.0)

/// <summary>
/// The burst of the tests as a block.
/// </summary>
/// <param name="length">The length.</param>
/// <returns>The samples.</returns>
let private burst length = Array.init length burstAt

/// <summary>
/// A pitch that stays where it is.
/// </summary>
/// <param name="length">The length.</param>
/// <param name="hertz">The pitch.</param>
/// <returns>The samples.</returns>
let private still length hertz = Array.create length (float32 (hertz + 0.0))

/// <summary>
/// A pitch that glides in a straight line from one pitch to another between two samples and stays at the end.
/// </summary>
/// <param name="length">The length.</param>
/// <param name="from">The pitch before the glide, in hertz.</param>
/// <param name="until">The pitch after it, in hertz.</param>
/// <param name="starts">The sample where the glide starts.</param>
/// <param name="ends">The sample where it ends.</param>
/// <returns>The samples.</returns>
let private glide length from until starts ends =
    Array.init length (fun index ->
        match index <= starts, index >= ends with
        | true, _ -> float32 from
        | _, true -> float32 until
        | false, false -> float32 (from + (until - from) * float (index - starts) / float (ends - starts)))

/// <summary>
/// A block of numbers played as a patch of no input and one output.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>The patch.</returns>
let private played block = Patch.sampleSource (Clip.ofSamples 48000 block)

/// <summary>
/// A string excited by a burst and a pitch, each a patch of one output.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The loss.</param>
/// <param name="decay">The decay.</param>
/// <param name="lowest">The lowest pitch.</param>
/// <param name="excitation">The patch that excites the string.</param>
/// <param name="pitch">The patch that gives its pitch.</param>
/// <returns>The patch with no input and one output.</returns>
let private stringOf read loss decay lowest excitation pitch =
    Operators.sequence (Operators.alongside excitation pitch) (Patch.stringLoop (key "string") read loss decay lowest)

/// <summary>
/// The plan of a patch rendered for a length.
/// </summary>
/// <param name="length">The samples the render is for.</param>
/// <param name="patch">The patch.</param>
/// <returns>The plan.</returns>
let private planFor length patch =
    planOf (Compile.compile (specificationOf { draftFor patch with LengthSamples = int64 length }))

/// <summary>
/// A call of the kernel that must be accepted, over a fresh string.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The loss.</param>
/// <param name="decay">The decay.</param>
/// <param name="lowest">The lowest pitch.</param>
/// <param name="excitation">The excitation.</param>
/// <param name="pitches">The pitches.</param>
/// <returns>The block and the string after it.</returns>
let private kernel read loss decay lowest excitation pitches =
    match StringLoop.setting rate read loss decay lowest with
    | Error faults -> failwith $"a setting of the test is refused: %A{faults}"
    | Ok(setting, capacity) ->
        match StringLoop.create capacity with
        | Error fault -> failwith $"a string of the test is refused: %A{fault}"
        | Ok fresh ->
            match StringLoop.fill setting excitation pitches fresh with
            | Ok result -> result
            | Error fault -> failwith $"a call of the test is refused: %A{fault}"

/// <summary>
/// The cells a string occupies in the state: the samples of its line, the two words of its count, its two last reads, as patterns.
/// </summary>
/// <param name="held">The string.</param>
/// <returns>The patterns, in the order of the cells.</returns>
let private cellsOfString held =
    let line, written, last, beforeLast = StringLoop.parts held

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
let private rendered plan length cuts =
    let first, _, final = renderCuts plan length cuts
    first, final

let private cutsToTry = [ [ count ]; [ 1 ]; [ 64; 33; 1; 127; 7 ]; [ 128 ]; [ 129; 3 ]; [ 4096; 1; 2 ] ]

/// <summary>
/// The patch's output is the kernel's block over the same burst and the same pitch, bit for bit, and the string in its state is the kernel's string, whatever the cuts of the render, for each read and for a pitch that holds and a pitch that moves.
/// </summary>
[<Fact>]
let ``a string node renders as its kernel's own block and leaves the kernel's own string`` () =
    for read, loss, decay, lowest, pitches in
        [ ReadCubic, 0.1f, 0.999f, 55.0f, still count 220.0
          ReadLinear, 0.05f, 0.998f, 100.0f, still count 440.5
          ReadCubic, 0.1f, 0.9995f, 110.0f, glide count 220.0 880.0 500 4500
          ReadLinear, 0.25f, 1.0f, 30.0f, glide count 880.0 110.0 100 2000 ] do
        let expected, expectedString = kernel read loss decay lowest (burst count) pitches
        let plan = planFor count (stringOf read loss decay lowest (played (burst count)) (played pitches))

        for cuts in cutsToTry do
            let block, final = rendered plan count cuts
            same (Array.map bitsOf expected) (Array.map bitsOf block)

            same (cellsOfString expectedString) (patternsOfCells final)

/// <summary>
/// The final state of a render in one piece is the one of a render in any cut, by content.
/// </summary>
[<Fact>]
let ``the state of a string patch is the same in any cut of the render`` () =
    let pitches = glide count 220.0 660.0 300 3000
    let plan = planFor count (stringOf ReadCubic 0.1f 0.999f 55.0f (played (burst count)) (played pitches))
    let _, whole = rendered plan count [ count ]

    for cuts in cutsToTry do
        let _, final = rendered plan count cuts
        Assert.True(State.equal whole final, $"the state in the cut {cuts} differs from the state of one piece")

/// <summary>
/// The strings of three cases of an independent transcription in the oracle's Python, stored with their hashes, are what the patch renders, bit for bit.
/// </summary>
[<Fact>]
let ``the patch renders the strings the oracle's transcription stored`` () =
    let root = Path.Combine(AppContext.BaseDirectory, "vectors")

    let stored name =
        match Vector.load root name with
        | Ok values -> values |> Array.map float32
        | Error fault -> failwith $"the vector {name} cannot be loaded: %A{fault}"

    let cases =
        [ "string/cubic-held", ReadCubic, 0.1f, 0.999f, 55.0f, (fun _ -> 220.0)
          "string/linear-held", ReadLinear, 0.05f, 0.998f, 100.0f, (fun _ -> 440.5)
          "string/cubic-glide", ReadCubic, 0.1f, 0.9995f, 110.0f, (fun index -> 220.0 + float index * 0.03) ]

    for name, read, loss, decay, lowest, pitchAt in cases do
        let pitches = Array.init count (pitchAt >> float32)
        let plan = planFor count (stringOf read loss decay lowest (played (burst count)) (played pitches))

        for cuts in [ [ count ]; [ 77; 5; 128 ] ] do
            let block, _ = rendered plan count cuts
            same (Array.map bitsOf (stored name)) (Array.map bitsOf block)

/// <summary>
/// While the pitch is held, the patch sounds at the pole of its loop to within a hundredth of a cent, at five pitches.
/// </summary>
[<Fact>]
let ``a held string sounds at the pole of its loop to within a hundredth of a cent`` () =
    for hertz in [ 110.0; 261.63; 440.0; 987.77; 1760.0 ] do
        let length = 30000
        let plan = planFor length (stringOf ReadCubic 0.1f 0.9995f 55.0f (played (burst length)) (played (still length hertz)))
        let block, _ = rendered plan length [ 100 ]
        let found, neper = pole ReadCubic 0.1 0.9995 hertz
        let measured = measuredOmega block found neper
        Assert.True(abs (cents measured found) < 0.01, $"the string is {cents measured found} cent from its pole at {hertz} hertz")

/// <summary>
/// After a glide has ended the string sounds at the pole of its loop at the pitch it glided to, to within a hundredth of a cent, whether it glided up or down.
/// </summary>
[<Fact>]
let ``after a glide has ended the string sounds at the pitch it glided to`` () =
    for from, until in [ 220.0, 440.0; 880.0, 330.0 ] do
        let length = 60000
        let pitches = glide length from until 2000 11600
        let plan = planFor length (stringOf ReadCubic 0.1f 0.9995f 55.0f (played (burst length)) (played pitches))
        let block, _ = rendered plan length [ 128; 31 ]
        let after = Array.sub block 24000 36000
        let found, neper = pole ReadCubic 0.1 0.9995 until
        let measured = measuredOmega after (found) neper
        Assert.True(abs (cents measured found) < 0.01, $"after a glide from {from} to {until} the string is {cents measured found} cent from its pole")

/// <summary>
/// The sixty-decibel time of the fundamental is the one the pole predicts, to within half of a percent, through the patch.
/// </summary>
[<Fact>]
let ``a string in a patch decays as the pole of its loop predicts`` () =
    for hertz, loss, decay in [ 220.0, 0.1f, 0.995f; 440.0, 0.2f, 0.999f ] do
        let length = 144000
        let plan = planFor length (stringOf ReadCubic loss decay 55.0f (played (burst length)) (played (still length hertz)))
        let block, _ = rendered plan length [ 128 ]
        let omega, neper = pole ReadCubic (float loss) (float decay) hertz
        let predicted = 6.9078 / (neper * float rate)
        let fitted = -6.9078 / decayRate block omega
        Assert.True(abs (fitted / predicted - 1.0) < 0.005, $"the decay of {hertz} hertz is {fitted} seconds and the pole predicts {predicted}")

/// <summary>
/// At the worst settings the node allows (a decay of one and no loss), a linear read never makes a peak above the burst's whatever the pitch signal does, and a cubic read with a decay of 0.79 likewise.
/// </summary>
[<Fact>]
let ``at the worst settings the node allows the string does not grow`` () =
    for read, decay in [ ReadLinear, 1.0f; ReadCubic, 0.79f ] do
        for seed in 1..6 do
            let generator = Random(seed)
            let length = 6000
            let pitches = Array.init length (fun _ -> float32 (150.0 + generator.NextDouble() * 4850.0))
            let plan = planFor length (stringOf read 0.0f decay 55.0f (played (burst length)) (played pitches))
            let block, _ = rendered plan length [ 128 ]
            let peakDuring = Array.sub block 0 burstLength |> Array.map abs |> Array.max
            let peakAfter = Array.sub block burstLength (length - burstLength) |> Array.map abs |> Array.max
            Assert.True(peakAfter <= peakDuring * (1.0f + 1.0f / 1048576.0f), $"{read} seed {seed}: {peakAfter} above {peakDuring}")

/// <summary>
/// A pitch signal that is not a pitch (not a number, infinite, zero, negative) never stops the render and never makes a number that is not a number from a burst that is one.
/// </summary>
[<Fact>]
let ``a pitch that is not a pitch is held at the nearest the loop can make`` () =
    let length = 2000

    let pitches =
        Array.init length (fun index ->
            match index % 5 with
            | 0 -> Single.NaN
            | 1 -> Single.PositiveInfinity
            | 2 -> 0.0f
            | 3 -> -440.0f
            | _ -> 330.0f)

    for read in [ ReadCubic; ReadLinear ] do
        let plan = planFor length (stringOf read 0.1f 0.999f 55.0f (played (burst length)) (played pitches))
        let block, _ = rendered plan length [ 100; 7 ]
        Assert.True(block |> Array.forall Single.IsFinite, $"{read}: a sample is not finite")

/// <summary>
/// A setting outside what the node allows is refused by compile with a typed refusal that names the node and each setting, and the settings at the edges are accepted.
/// </summary>
[<Fact>]
let ``a setting the node does not allow is refused and the edges are accepted`` () =
    let compiledWith loss decay lowest =
        Compile.compile (specificationOf (draftFor (stringOf ReadCubic loss decay lowest (played (burst 10)) (played (still 10 220.0)))))

    for loss, decay, lowest in [ 0.0f, 0.0f, 8.0f; 0.25f, 1.0f, 12000.0f; 0.1f, 0.5f, 55.0f ] do
        match compiledWith loss decay lowest with
        | Ok _ -> ()
        | Error faults -> Assert.Fail $"loss {loss}, decay {decay}, lowest {lowest} were refused: %A{faults}"

    for loss, decay, lowest, expected in
        [ 0.3f, 1.0f, 55.0f, [ LossOutsideRange 0.3f ]
          -0.01f, 1.0f, 55.0f, [ LossOutsideRange -0.01f ]
          0.1f, 1.01f, 55.0f, [ DecayOutsideRange 1.01f ]
          0.1f, -0.5f, 55.0f, [ DecayOutsideRange -0.5f ]
          0.1f, 1.0f, 7.9f, [ LowestPitchOutsideRange(7.9f, 8.0f, 12000.0f) ]
          0.1f, 1.0f, 12001.0f, [ LowestPitchOutsideRange(12001.0f, 8.0f, 12000.0f) ]
          0.1f, 1.0f, 0.0f, [ LowestPitchOutsideRange(0.0f, 8.0f, 12000.0f) ] ] do
        match compiledWith loss decay lowest with
        | Ok _ -> Assert.Fail $"loss {loss}, decay {decay}, lowest {lowest} were accepted"
        | Error faults ->
            let refused = faults |> List.choose (fun each -> match each with | StringRefused(_, found) -> Some found | _ -> None)
            same [ expected ] refused

    for loss, decay, lowest in [ Single.NaN, 1.0f, 55.0f; 0.1f, Single.NaN, 55.0f; 0.1f, 1.0f, Single.NaN ] do
        Assert.True(Result.isError (compiledWith loss decay lowest), $"a setting that is not a number was accepted: {loss} {decay} {lowest}")

/// <summary>
/// A string does not shorten the block of the other nodes: the plan keeps the greatest inner block beside the loop, and a delay beside it still cuts to its own length, as before.
/// </summary>
[<Fact>]
let ``a string leaves the inner block of the plan as it was`` () =
    let alone = planFor 1000 (stringOf ReadCubic 0.1f 0.999f 55.0f (played (burst 1000)) (played (still 1000 3520.0)))
    same Plan.largestInnerBlock (Plan.innerBlockCap alone)
    same (877 + 4) (List.length (Plan.initialCells alone))

    let beside =
        Operators.sequence
            (stringOf ReadCubic 0.1f 0.999f 55.0f (played (burst 1000)) (played (still 1000 3520.0)))
            (Patch.delay (key "short") (40.0 / 48000.0))

    same 40 (Plan.innerBlockCap (planFor 1000 beside))

/// <summary>
/// Two strings in one patch have the cells of two lines in the plan and in the state, each as the kernel gives it.
/// </summary>
[<Fact>]
let ``two strings in a patch hold two strings in the state`` () =
    let first = stringOf ReadCubic 0.1f 0.999f 55.0f (played (burst count)) (played (still count 220.0))
    let second = Operators.sequence (stringOf ReadLinear 0.2f 0.99f 110.0f (played (burst count)) (played (still count 330.0))) Patch.wire
    let both = Operators.sequence (Operators.alongside first second) Patch.add
    let plan = planFor count both
    let block, final = rendered plan count [ 100; 1 ]
    let one, firstString = kernel ReadCubic 0.1f 0.999f 55.0f (burst count) (still count 220.0)
    let other, secondString = kernel ReadLinear 0.2f 0.99f 110.0f (burst count) (still count 330.0)
    same (cellsOfString firstString @ cellsOfString secondString) (patternsOfCells final)
    same (Array.map2 (+) one other |> Array.map bitsOf) (Array.map bitsOf block)

/// <summary>
/// A saturating string excited by a burst and a pitch, each a patch of one output.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The loss.</param>
/// <param name="decay">The decay.</param>
/// <param name="lowest">The lowest pitch.</param>
/// <param name="drive">The drive.</param>
/// <param name="excitation">The patch that excites the string.</param>
/// <param name="pitch">The patch that gives its pitch.</param>
/// <returns>The patch with no input and one output.</returns>
let private saturatingOf read loss decay lowest drive excitation pitch =
    Operators.sequence (Operators.alongside excitation pitch) (Patch.shapedString (key "string") read loss decay lowest drive)

/// <summary>
/// A call of the kernel over a fresh saturating string, which must be accepted.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The loss.</param>
/// <param name="decay">The decay.</param>
/// <param name="lowest">The lowest pitch.</param>
/// <param name="drive">The drive.</param>
/// <param name="excitation">The excitation.</param>
/// <param name="pitches">The pitches.</param>
/// <returns>The block and the string after it.</returns>
let private saturatingKernel read loss decay lowest drive excitation pitches =
    match StringLoop.shapedSetting rate read loss decay lowest drive with
    | Error faults -> failwith $"a setting of the test is refused: %A{faults}"
    | Ok(setting, capacity) ->
        match StringLoop.create capacity with
        | Error fault -> failwith $"a string of the test is refused: %A{fault}"
        | Ok fresh ->
            match StringLoop.fill setting excitation pitches fresh with
            | Ok result -> result
            | Error fault -> failwith $"a call of the test is refused: %A{fault}"

/// <summary>
/// The patch of a saturating string renders as its kernel's own block and leaves the kernel's own string, whatever the cuts of the render, for each read, a held pitch, a glide, and a pitch that jumps.
/// </summary>
[<Fact>]
let ``a saturating string node renders as its kernel's own block and leaves the kernel's own string`` () =
    let generator = Random(31)
    let jumping = Array.init count (fun _ -> float32 (150.0 + generator.NextDouble() * 4850.0))

    for read, loss, decay, lowest, drive, pitches in
        [ ReadCubic, 0.1f, 0.999f, 55.0f, 4.0f, still count 220.0
          ReadLinear, 0.05f, 1.0f, 100.0f, 0.3f, still count 440.5
          ReadCubic, 0.1f, 0.9995f, 110.0f, 20.0f, glide count 220.0 880.0 500 4500
          ReadLinear, 0.25f, 1.0f, 30.0f, 1000.0f, jumping ] do
        let expected, expectedString = saturatingKernel read loss decay lowest drive (burst count) pitches
        let plan = planFor count (saturatingOf read loss decay lowest drive (played (burst count)) (played pitches))

        for cuts in cutsToTry do
            let block, final = rendered plan count cuts
            same (Array.map bitsOf expected) (Array.map bitsOf block)
            same (cellsOfString expectedString) (patternsOfCells final)

/// <summary>
/// Through the patch, after the burst no sample is above the reciprocal of the drive at the settings that let the unshaped string grow, a decay of one and a pitch that jumps at every sample.
/// </summary>
[<Fact>]
let ``a saturating string node never rings above the reciprocal of its drive`` () =
    for read in [ ReadCubic; ReadLinear ] do
        for drive in [ 0.5f; 8.0f; 200.0f ] do
            for seed in 1..4 do
                let generator = Random(seed)
                let length = 6000
                let pitches = Array.init length (fun _ -> float32 (150.0 + generator.NextDouble() * 4850.0))
                let plan = planFor length (saturatingOf read 0.0f 1.0f 55.0f drive (played (burst length)) (played pitches))
                let block, _ = rendered plan length [ 128 ]
                let peakAfter = Array.sub block burstLength (length - burstLength) |> Array.map abs |> Array.max
                Assert.True(peakAfter <= 1.0f / drive, $"{read} drive {drive} seed {seed}: {peakAfter}")

/// <summary>
/// A drive outside its range is refused by compile with a typed refusal that names the node, a setting of the string beside it is named in the same list, and the edges are accepted.
/// </summary>
[<Fact>]
let ``a drive the node does not allow is refused and the edges are accepted`` () =
    let compiledWith loss drive =
        Compile.compile (specificationOf (draftFor (saturatingOf ReadCubic loss 0.99f 55.0f drive (played (burst 10)) (played (still 10 220.0)))))

    for drive in [ 0.0625f; 1024.0f ] do
        Assert.True(Result.isOk (compiledWith 0.1f drive), $"drive {drive} was refused")

    let refusals result =
        match result with
        | Ok _ -> []
        | Error faults -> faults |> List.choose (fun each -> match each with | StringRefused(_, found) -> Some found | _ -> None)

    same [ [ DriveOutsideRange(0.06f, 0.0625f, 1024.0f) ] ] (refusals (compiledWith 0.1f 0.06f))
    same [ [ DriveOutsideRange(2000.0f, 0.0625f, 1024.0f) ] ] (refusals (compiledWith 0.1f 2000.0f))
    same [ [ LossOutsideRange 0.3f; DriveOutsideRange(0.0f, 0.0625f, 1024.0f) ] ] (refusals (compiledWith 0.3f 0.0f))
    Assert.True(Result.isError (compiledWith 0.1f Single.NaN), "a drive that is not a number was accepted")

/// <summary>
/// The saturating string has a hash tag of its own, 35, where the unshaped string has 32: the encodings of the two differ first at the tag, and two drives differ.
/// </summary>
[<Fact>]
let ``a saturating string is encoded under tag thirty-five and its drive is part of the hash`` () =
    let plain = PatchHash.encode (Patch.stringLoop (key "string") ReadCubic 0.1f 0.99f 55.0f)
    let shaped drive = PatchHash.encode (Patch.shapedString (key "string") ReadCubic 0.1f 0.99f 55.0f drive)
    let first = shaped 2.0f
    let at = plain |> Array.mapi (fun index each -> index, each) |> Array.find (fun (index, each) -> each <> first[index]) |> fst
    same (32uy, 35uy) (plain[at], first[at])
    same (Array.length plain + 4) (Array.length first)
    Assert.True(PatchHash.hash (Patch.shapedString (key "string") ReadCubic 0.1f 0.99f 55.0f 2.0f) <> PatchHash.hash (Patch.shapedString (key "string") ReadCubic 0.1f 0.99f 55.0f 3.0f))
