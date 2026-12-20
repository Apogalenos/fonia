module Fonia.Kernels.Tests.StringLoopTests

open System
open System.Numerics
open Xunit
open Fonia.Kernels
open Fonia.Tests.StringOracle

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
/// The patterns of a block.
/// </summary>
/// <param name="block">The block.</param>
/// <returns>The patterns.</returns>
let private patterns block = Array.map bitsOf block

let private rate = 48000.0f

/// <summary>
/// A setting at the rate of the tests.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The side tap of the loss filter.</param>
/// <param name="decay">The decay.</param>
/// <returns>The setting.</returns>
let private settingOf read loss decay =
    { Rate = rate
      Read = read
      Loss = loss
      Decay = decay
      Shape = Unshaped }

/// <summary>
/// A silent string, or a failure of the test.
/// </summary>
/// <param name="capacity">The capacity.</param>
/// <returns>The string.</returns>
let private silent capacity =
    match StringLoop.create capacity with
    | Ok state -> state
    | Error fault -> failwith $"a string of the test is refused: %A{fault}"

/// <summary>
/// A call that must be accepted.
/// </summary>
/// <param name="setting">The setting.</param>
/// <param name="excitation">The excitation.</param>
/// <param name="pitches">The pitches.</param>
/// <param name="state">The string.</param>
/// <returns>The block and the string after it.</returns>
let private filled setting excitation pitches state =
    match StringLoop.fill setting excitation pitches state with
    | Ok result -> result
    | Error fault -> failwith $"a call of the test is refused: %A{fault}"

/// <summary>
/// An impulse of one at the first sample.
/// </summary>
/// <param name="count">The length of the block.</param>
/// <returns>The block.</returns>
let private impulse count = Array.init count (fun index -> if index = 0 then 1.0f else 0.0f)

/// <summary>
/// A block of one pitch.
/// </summary>
/// <param name="count">The length of the block.</param>
/// <param name="hertz">The pitch.</param>
/// <returns>The block.</returns>
let private held count hertz = Array.create count hertz

/// <summary>
/// What the naive loop carries from one sample to the next: the outputs, the last first, and the two last reads.
/// </summary>
type private Naive =
    {
        /// <summary>The outputs, the last first.</summary>
        History: float32 list
        /// <summary>The last read.</summary>
        Last: float32
        /// <summary>The read before the last.</summary>
        BeforeLast: float32
    }

/// <summary>
/// One sample of the loop written out in the most direct way, with the operations in the order the specification states.
/// </summary>
/// <param name="setting">The setting.</param>
/// <param name="capacity">The capacity of the line.</param>
/// <param name="previous">What the loop carries.</param>
/// <param name="excitation">The excitation of the sample.</param>
/// <param name="pitch">The pitch of the sample in hertz.</param>
/// <returns>The output and what the loop carries.</returns>
let private naiveStep setting capacity previous excitation pitch =
    let period = setting.Rate / pitch
    let reach = max 2.0f (min (float32 (capacity - 4)) (period - 1.0f))
    let whole = int (floor reach)
    let at back = List.tryItem (back - 1) previous.History |> Option.defaultValue 0.0f

    let read =
        match setting.Read with
        | ReadCubic ->
            let first = whole - 1
            let delay = reach - float32 first
            let h0 = ((delay - 1.0f) * (delay - 2.0f) * (delay - 3.0f)) / -6.0f
            let h1 = (delay * (delay - 2.0f) * (delay - 3.0f)) / 2.0f
            let h2 = (delay * (delay - 1.0f) * (delay - 3.0f)) / -2.0f
            let h3 = (delay * (delay - 1.0f) * (delay - 2.0f)) / 6.0f
            ((h0 * at first + h1 * at (first + 1)) + h2 * at (first + 2)) + h3 * at (first + 3)
        | ReadLinear ->
            let delay = reach - float32 whole
            (1.0f - delay) * at whole + delay * at (whole + 1)

    let middle = 1.0f - 2.0f * setting.Loss
    let filtered = (setting.Loss * read + middle * previous.Last) + setting.Loss * previous.BeforeLast

    let fed =
        match setting.Shape with
        | Unshaped -> filtered
        | Saturating drive -> HyperbolicTangent.number (drive * filtered) / drive

    let output = CutOff.scalar (excitation + setting.Decay * fed)

    output,
    { History = output :: previous.History
      Last = read
      BeforeLast = previous.Last }

/// <summary>
/// A block rendered by the naive loop.
/// </summary>
/// <param name="setting">The setting.</param>
/// <param name="capacity">The capacity of the line.</param>
/// <param name="excitation">The excitation.</param>
/// <param name="pitches">The pitches.</param>
/// <returns>The block.</returns>
let private naive setting capacity excitation pitches =
    let start =
        { History = []
          Last = 0.0f
          BeforeLast = 0.0f }

    Array.zip excitation pitches
    |> Array.mapFold (fun carried (excitation, pitch) -> naiveStep setting capacity carried excitation pitch) start
    |> fst

/// <summary>
/// Random samples between minus one and one.
/// </summary>
/// <param name="seed">The seed.</param>
/// <param name="count">The count.</param>
/// <returns>The samples.</returns>
let private noise seed count =
    let generator = Random(int seed)
    Array.init count (fun _ -> float32 (generator.NextDouble() * 2.0 - 1.0))

/// <summary>
/// The pitch of a gliding string at a sample.
/// </summary>
/// <param name="count">The length.</param>
/// <returns>The pitches.</returns>
let private gliding count =
    Array.init count (fun index -> float32 (220.0 * Math.Pow(2.0, float index / 700.0)))

let private capacity = 1024

let private pitchRows = [ 110.0f; 261.63f; 440.0f; 987.77f; 1760.0f; 2637.02f; 3520.0f ]

/// <summary>
/// The estimator that measures a pitch is itself exact to a thousandth of a cent on a sinusoid whose frequency is known.
/// </summary>
[<Fact>]
let ``the pitch estimator is exact on a sinusoid of known frequency`` () =
    for hertz in pitchRows do
        let omega = 2.0 * Math.PI * float hertz / float rate
        let signal = Array.init 30000 (fun index -> float32 (Math.Cos(omega * float index) * Math.Exp(-0.00002 * float index)))
        let found = measuredOmega signal (omega * 1.00001) 0.00002
        Assert.True(abs (cents found omega) < 0.001, $"the estimator is off by {cents found omega} cent at {hertz} hertz")

/// <summary>
/// The loop's own resonance, found from its closed-form response, is the pitch asked to within a twentieth of a cent, for every fraction of a sample the rows make.
/// </summary>
[<Fact>]
let ``the cubic loop resonates at the pitch asked to within a twentieth of a cent`` () =
    for hertz in pitchRows do
        let found, _, _ = resonance ReadCubic (float hertz)
        let asked = 2.0 * Math.PI * float hertz / float rate
        Assert.True(abs (cents found asked) < 0.05, $"the loop resonates {cents found asked} cent away from {hertz} hertz")

/// <summary>
/// What the kernel renders sounds at the loop's own pole, the damped mode, to within a hundredth of a cent.
/// </summary>
[<Fact>]
let ``the rendered string sounds at the pole of its loop to within a hundredth of a cent`` () =
    for hertz in pitchRows do
        let setting = settingOf ReadCubic 0.1f 0.9995f
        let block, _ = filled setting (impulse 30000) (held 30000 hertz) (silent capacity)
        let found, neper = pole ReadCubic 0.1 0.9995 (float hertz)
        let measured = measuredOmega block found neper
        Assert.True(abs (cents measured found) < 0.01, $"the string is {cents measured found} cent from its pole at {hertz} hertz")

/// <summary>
/// The damped mode is the pitch asked to within a twentieth of a cent up to 1760 hertz, and within one and a half cent at 3520 hertz, at a loss of a tenth and a decay of 0.9995: damping moves the sounding frequency of a loop a little, more the higher it sounds.
/// </summary>
[<Fact>]
let ``damping moves the pitch of the loop by less than a twentieth of a cent up to 1760 hertz`` () =
    for hertz in pitchRows do
        let found, _ = pole ReadCubic 0.1 0.9995 (float hertz)
        let asked = 2.0 * Math.PI * float hertz / float rate
        let bound = if hertz <= 1760.0f then 0.05 else 1.5
        Assert.True(abs (cents found asked) < bound, $"the pole of {hertz} hertz is {cents found asked} cent from the pitch asked")

/// <summary>
/// The time the fundamental takes to fall by sixty decibels equals the one the loop's pole predicts, to within half of a percent.
/// </summary>
[<Fact>]
let ``the decay of the fundamental is the one the loop's pole predicts to within half of a percent`` () =
    for hertz, loss, decay in [ 220.0f, 0.1f, 0.995f; 440.0f, 0.2f, 0.999f; 1760.0f, 0.1f, 0.999f ] do
        let setting = settingOf ReadCubic loss decay
        let block, _ = filled setting (impulse 144000) (held 144000 hertz) (silent capacity)
        let omega, neper = pole ReadCubic (float loss) (float decay) (float hertz)
        let predicted = 6.9078 / (neper * float rate)
        let fitted = -6.9078 / decayRate block omega
        Assert.True(abs (fitted / predicted - 1.0) < 0.005, $"the decay of {hertz} hertz is {fitted} seconds and the pole predicts {predicted}")

/// <summary>
/// The kernel is the specification's loop, bit for bit, whatever the read, the pitch's motion and the length.
/// </summary>
[<Fact>]
let ``the string equals the loop written out naively bit for bit`` () =
    for read in [ ReadCubic; ReadLinear ] do
        for count in [ 0; 1; 5; 300; 1500 ] do
            let setting = settingOf read 0.13f 0.99f
            let excitation = noise 7 count

            for pitches in [ held count 440.0f; gliding count; Array.init count (fun index -> if index % 2 = 0 then 10.0f else 30000.0f) ] do
                let block, _ = filled setting excitation pitches (silent capacity)
                same (patterns (naive setting capacity excitation pitches)) (patterns block)

/// <summary>
/// A call of no samples gives back the string it was given.
/// </summary>
[<Fact>]
let ``a block of no samples leaves the string as it was`` () =
    let setting = settingOf ReadCubic 0.1f 0.99f
    let _, played = filled setting (noise 3 100) (held 100 330.0f) (silent capacity)
    let block, after = filled setting [||] [||] played
    same 0 (Array.length block)
    same true (StringLoop.equal played after)

/// <summary>
/// The same render in one piece and cut into calls of every length from one to a hundred and thirty gives the same samples and the same string.
/// </summary>
[<Fact>]
let ``any cut of a render into calls gives the same samples and the same string`` () =
    let setting = settingOf ReadCubic 0.1f 0.998f
    let count = 600
    let excitation = noise 11 count
    let pitches = gliding count
    let whole, wholeState = filled setting excitation pitches (silent capacity)

    for length in 1..130 do
        let starts = [ 0..length .. count - 1 ]

        let pieces, finalState =
            starts
            |> List.fold
                (fun (made, state) start ->
                    let size = min length (count - start)
                    let block, next = filled setting (Array.sub excitation start size) (Array.sub pitches start size) state
                    block :: made, next)
                ([], silent capacity)

        same (patterns whole) (patterns (pieces |> List.rev |> Array.concat))
        same true (StringLoop.equal wholeState finalState)

/// <summary>
/// Four strings in the lanes of one vector are four strings rendered one at a time, bit for bit, at the lengths around every width, over several calls that carry the state.
/// </summary>
[<Fact>]
let ``four strings together equal four strings one at a time bit for bit`` () =
    let pitchesOf count lane =
        match lane with
        | 0 -> held count 110.0f
        | 1 -> held count 331.0f
        | 2 -> gliding count
        | _ -> held count 12000.0f

    for read in [ ReadCubic; ReadLinear ] do
        for count in [ 0; 1; 3; 4; 5; 7; 8; 9; 127; 128; 129; 1000 ] do
            let setting = settingOf read 0.1f 0.997f
            let excitations = Array.init 4 (fun lane -> noise (lane + 1) count)
            let pitches = Array.init 4 (pitchesOf count)
            let starts = Array.init 4 (fun _ -> silent capacity)

            let singles =
                Array.init 4 (fun lane ->
                    let first, state = filled setting excitations[lane] pitches[lane] starts[lane]
                    let second, after = filled setting excitations[lane] pitches[lane] state
                    first, second, after)

            match StringLoop.fillFour setting excitations pitches starts with
            | Error fault -> Assert.Fail $"four strings are refused: %A{fault}"
            | Ok(firstBlocks, firstStates) ->
                match StringLoop.fillFour setting excitations pitches firstStates with
                | Error fault -> Assert.Fail $"four strings are refused the second time: %A{fault}"
                | Ok(secondBlocks, secondStates) ->
                    for lane in 0..3 do
                        let first, second, after = singles[lane]
                        same (patterns first) (patterns firstBlocks[lane])
                        same (patterns second) (patterns secondBlocks[lane])
                        same true (StringLoop.equal after secondStates[lane])

/// <summary>
/// After the excitation has stopped, the linear read never makes a new peak, whatever the pitch does from sample to sample, at the greatest decay and every loss.
/// </summary>
[<Fact>]
let ``with the linear read no sample exceeds the peak the excitation made, whatever the pitch does`` () =
    for seed in 1..20 do
        for loss in [ 0.0f; 0.1f; 0.25f ] do
            let generator = Random(seed)
            let count = 6000
            let excitation = Array.init count (fun index -> if index < 100 then float32 (generator.NextDouble() * 2.0 - 1.0) else 0.0f)
            let pitches = Array.init count (fun _ -> float32 (150.0 + generator.NextDouble() * 4850.0))
            let block, _ = filled (settingOf ReadLinear loss 1.0f) excitation pitches (silent capacity)
            let peakDuring = Array.sub block 0 100 |> Array.map abs |> Array.max
            let peakAfter = Array.sub block 100 (count - 100) |> Array.map abs |> Array.max
            Assert.True(peakAfter <= peakDuring * (1.0f + 1.0f / 1048576.0f), $"seed {seed}, loss {loss}: {peakAfter} above {peakDuring}")

/// <summary>
/// With a decay of 0.79 the cubic read has the same guarantee, because the decay times the greatest sum of the taps' magnitudes, 1.25, is below one.
/// </summary>
[<Fact>]
let ``with the cubic read and a decay of 0.79 no sample exceeds the peak the excitation made`` () =
    for seed in 1..20 do
        for loss in [ 0.0f; 0.1f; 0.25f ] do
            let generator = Random(seed)
            let count = 6000
            let excitation = Array.init count (fun index -> if index < 100 then float32 (generator.NextDouble() * 2.0 - 1.0) else 0.0f)
            let pitches = Array.init count (fun _ -> float32 (150.0 + generator.NextDouble() * 4850.0))
            let block, _ = filled (settingOf ReadCubic loss 0.79f) excitation pitches (silent capacity)
            let peakDuring = Array.sub block 0 100 |> Array.map abs |> Array.max
            let peakAfter = Array.sub block 100 (count - 100) |> Array.map abs |> Array.max
            Assert.True(peakAfter <= peakDuring * (1.0f + 1.0f / 1048576.0f), $"seed {seed}, loss {loss}: {peakAfter} above {peakDuring}")

/// <summary>
/// With the cubic read at a decay of one, a jump of the pitch makes a peak that stays below two and a half times the excitation's, at the periods and fractions the rows make; the outside calculation found 2.08 at worst.
/// </summary>
[<Fact>]
let ``with the cubic read at the greatest decay a jump of the pitch keeps the peak below two and a half times the excitation's`` () =
    for hertz in [ 3430.0f; 1758.0f; 880.0f; 220.0f ] do
        for loss in [ 0.0f; 0.25f ] do
            let count = 60000
            let period = int (float rate / float hertz)
            let generator = Random(5)
            let excitation = Array.init count (fun index -> if index < period then float32 (generator.NextDouble() * 2.0 - 1.0) else 0.0f)
            let pitches = Array.init count (fun index -> if (index / 1000) % 2 = 0 then hertz * 0.77f else hertz * 1.43f)
            let block, _ = filled (settingOf ReadCubic loss 1.0f) excitation pitches (silent capacity)
            let peakDuring = excitation |> Array.map abs |> Array.max
            let peakAll = block |> Array.map abs |> Array.max
            Assert.True(peakAll <= peakDuring * 2.5f, $"{hertz} hertz, loss {loss}: {peakAll} against {peakDuring}")

/// <summary>
/// A string left to ring for ten seconds at the slowest loss never stores a number below the cut-off.
/// </summary>
[<Fact>]
let ``a string left to ring for ten seconds never holds a subnormal number`` () =
    let setting = settingOf ReadCubic 0.25f 0.999f
    let block, _ = filled setting (impulse 480000) (held 480000 440.0f) (silent capacity)

    for sample in block do
        Assert.True(sample = 0.0f || abs sample >= CutOff.limit, $"{sample} is below the cut-off")

/// <summary>
/// A line too short to hold four taps and a fraction is refused, and so are blocks of different lengths.
/// </summary>
[<Fact>]
let ``a line below eight samples and blocks of different lengths are refused`` () =
    same (Error(CapacityTooSmall 7)) (StringLoop.create 7 |> Result.map (fun _ -> ()))
    same true (Result.isOk (StringLoop.create 8))

    match StringLoop.fill (settingOf ReadCubic 0.1f 0.99f) (impulse 10) (held 9 440.0f) (silent capacity) with
    | Error(BlocksDiffer(10, 9)) -> ()
    | other -> Assert.Fail $"blocks of different lengths were expected refused: %A{other}"

    match StringLoop.fillFour (settingOf ReadCubic 0.1f 0.99f) (Array.create 4 (impulse 10)) [| held 10 440.0f; held 10 440.0f; held 9 440.0f; held 10 440.0f |] (Array.init 4 (fun _ -> silent capacity)) with
    | Error(BlocksDiffer _) -> ()
    | other -> Assert.Fail $"blocks of different lengths were expected refused: %A{other}"

/// <summary>
/// Four strings whose lines differ in capacity are refused, since the lanes share one ring length.
/// </summary>
[<Fact>]
let ``four strings of different capacities are refused`` () =
    let states = [| silent capacity; silent capacity; silent 512; silent capacity |]

    match StringLoop.fillFour (settingOf ReadCubic 0.1f 0.99f) (Array.create 4 (impulse 10)) (Array.create 4 (held 10 440.0f)) states with
    | Error(CapacitiesDiffer(1024, 512)) -> ()
    | other -> Assert.Fail $"capacities that differ were expected refused: %A{other}"

/// <summary>
/// Four strings that decay until their state falls below the cut-off equal four strings one at a time, so that the vector cut-off is the scalar's.
/// </summary>
[<Fact>]
let ``four strings decaying below the cut-off equal four strings one at a time bit for bit`` () =
    let setting = settingOf ReadCubic 0.25f 0.3f
    let count = 6000
    let excitations = Array.init 4 (fun lane -> noise (lane + 21) count)
    let pitches = Array.init 4 (fun lane -> held count (float32 (6000 + 2000 * lane)))
    match StringLoop.fillFour setting (Array.init 4 (fun lane -> Array.mapi (fun index sample -> if index < 50 then sample else 0.0f) excitations[lane])) pitches (Array.init 4 (fun _ -> silent capacity)) with
    | Error fault -> Assert.Fail $"four strings are refused: %A{fault}"
    | Ok(blocks, _) ->
        for lane in 0..3 do
            let alone, _ =
                filled setting (Array.mapi (fun index sample -> if index < 50 then sample else 0.0f) excitations[lane]) pitches[lane] (silent capacity)

            same (patterns alone) (patterns blocks[lane])
            same true (Array.exists (fun sample -> sample = 0.0f) (Array.sub alone 5000 1000))

/// <summary>
/// A pitch that is not a pitch (not a number, infinite, zero or negative) is held at the nearest the loop can make: nothing throws, every sample is finite, and four strings equal four strings one at a time bit for bit.
/// </summary>
[<Fact>]
let ``a pitch that is not a pitch is held at the nearest the loop can make in both forms`` () =
    let count = 400

    let wild lane =
        Array.init count (fun index ->
            match (index + lane) % 6 with
            | 0 -> Single.NaN
            | 1 -> Single.PositiveInfinity
            | 2 -> 0.0f
            | 3 -> -440.0f
            | 4 -> Single.NegativeInfinity
            | _ -> 330.0f)

    for read in [ ReadCubic; ReadLinear ] do
        let setting = settingOf read 0.1f 0.99f
        let pitches = Array.init 4 wild
        let excitations = Array.init 4 (fun lane -> noise (lane + 3) count)

        match StringLoop.fillFour setting excitations pitches (Array.init 4 (fun _ -> silent capacity)) with
        | Error fault -> Assert.Fail $"four strings are refused: %A{fault}"
        | Ok(blocks, _) ->
            for lane in 0..3 do
                let alone, _ = filled setting excitations[lane] pitches[lane] (silent capacity)
                same true (Array.forall Single.IsFinite alone)
                same (patterns alone) (patterns blocks[lane])

/// <summary>
/// A setting of a saturating string at the rate of the tests.
/// </summary>
/// <param name="read">The read.</param>
/// <param name="loss">The loss.</param>
/// <param name="decay">The decay.</param>
/// <param name="drive">The drive.</param>
/// <returns>The setting.</returns>
let private saturatingOf read loss decay drive =
    { settingOf read loss decay with Shape = Saturating drive }

/// <summary>
/// A burst of sixty-four samples of noise and then silence.
/// </summary>
/// <param name="seed">The seed.</param>
/// <param name="count">The length.</param>
/// <returns>The block.</returns>
let private burstOf seed count =
    noise seed count |> Array.mapi (fun index sample -> if index < 64 then sample else 0.0f)

/// <summary>
/// A pitch that jumps at random from sample to sample between 150 and 5000 hertz.
/// </summary>
/// <param name="seed">The seed.</param>
/// <param name="count">The length.</param>
/// <returns>The pitches.</returns>
let private wildPitches seed count =
    let generator = Random(seed)
    Array.init count (fun _ -> float32 (150.0 + generator.NextDouble() * 4850.0))

/// <summary>
/// After the burst no sample is above the reciprocal of the drive, in either read, at every decay up to one, every loss and every drive tried, with a pitch that jumps at every sample.
/// </summary>
[<Fact>]
let ``a saturating loop never exceeds the reciprocal of its drive after the excitation`` () =
    for read in [ ReadCubic; ReadLinear ] do
        for drive in [ 0.5f; 1.0f; 4.0f; 16.0f; 100.0f; 1024.0f ] do
            for decay in [ 0.5f; 0.95f; 1.0f ] do
                for loss in [ 0.0f; 0.25f ] do
                    let count = 12000
                    let block, _ = filled (saturatingOf read loss decay drive) (burstOf 5 count) (wildPitches 9 count) (silent capacity)
                    let bound = 1.0f / drive
                    let peak = Array.sub block 64 (count - 64) |> Array.map abs |> Array.max
                    Assert.True(peak <= bound, $"{read} drive {drive} decay {decay} loss {loss}: {peak} is above {bound}")

/// <summary>
/// During the burst a sample is within the excitation's magnitude plus the reciprocal of the drive.
/// </summary>
[<Fact>]
let ``a saturating loop is within the excitation plus the reciprocal of its drive at every sample`` () =
    for drive in [ 1.0f; 8.0f ] do
        let count = 2000
        let excitation = noise 3 count
        let block, _ = filled (saturatingOf ReadCubic 0.1f 1.0f drive) excitation (wildPitches 4 count) (silent capacity)
        Array.iteri (fun index sample -> Assert.True(abs sample <= abs excitation[index] + 1.0f / drive, $"sample {index} is {sample}")) block

/// <summary>
/// With a large burst the saturating loop is held where the linear loop is not, so that the bound is the shaper's and not the loop's own.
/// </summary>
[<Fact>]
let ``a loud burst makes a linear loop ring above the bound that the saturating loop keeps`` () =
    let count = 6000
    let excitation = burstOf 7 count
    let pitches = held count 220.0f
    let linear, _ = filled (settingOf ReadCubic 0.1f 0.999f) excitation pitches (silent capacity)
    let saturated, _ = filled (saturatingOf ReadCubic 0.1f 0.999f 8.0f) excitation pitches (silent capacity)
    let after block = Array.sub block 64 (count - 64) |> Array.map abs |> Array.max
    same true (after linear > 0.25f)
    same true (after saturated <= 0.125f)

/// <summary>
/// The saturating loop is the naive transcription of the specification, bit for bit, in both reads and with a pitch that glides.
/// </summary>
[<Fact>]
let ``a saturating loop equals the naive transcription bit for bit`` () =
    for read in [ ReadCubic; ReadLinear ] do
        for drive in [ 0.25f; 3.0f; 40.0f ] do
            let setting = saturatingOf read 0.1f 0.998f drive
            let count = 1500
            let excitation = noise 11 count
            let pitches = gliding count
            let block, _ = filled setting excitation pitches (silent capacity)
            same (patterns (naive setting capacity excitation pitches)) (patterns block)

/// <summary>
/// An excitation of the opposite sign gives the opposite block, exactly, since every operation of the loop and the curve is odd.
/// </summary>
[<Fact>]
let ``a saturating loop is odd`` () =
    let count = 3000
    let excitation = noise 13 count
    let setting = saturatingOf ReadCubic 0.1f 0.999f 6.0f
    let positive, _ = filled setting excitation (gliding count) (silent capacity)
    let negative, _ = filled setting (Array.map (fun sample -> -sample) excitation) (gliding count) (silent capacity)
    same (Array.map (fun sample -> -sample) positive |> Array.map (fun sample -> sample + 0.0f)) (Array.map (fun sample -> sample + 0.0f) negative)

/// <summary>
/// For a signal small against the reciprocal of the drive the saturating loop is the unshaped loop to within a hundred-thousandth of the burst's peak.
/// </summary>
[<Fact>]
let ``a quiet saturating loop sounds as the unshaped loop`` () =
    let count = 4000
    let excitation = burstOf 17 count |> Array.map (fun sample -> sample * 1.0e-3f)
    let pitches = held count 330.0f
    let linear, _ = filled (settingOf ReadCubic 0.1f 0.999f) excitation pitches (silent capacity)
    let saturated, _ = filled (saturatingOf ReadCubic 0.1f 0.999f 1.0f) excitation pitches (silent capacity)
    let worst = Array.map2 (fun left right -> abs (left - right)) linear saturated |> Array.max
    Assert.True(worst <= 1.0e-8f, $"the two loops differ by {worst}")

/// <summary>
/// A saturating loop in pieces of every length from one to a hundred and thirty equals the loop in one piece, in its blocks and its string.
/// </summary>
[<Fact>]
let ``a saturating loop in any cut equals the loop in one piece`` () =
    let setting = saturatingOf ReadCubic 0.1f 0.999f 5.0f
    let count = 520
    let excitation = noise 19 count
    let pitches = gliding count
    let whole, wholeState = filled setting excitation pitches (silent capacity)

    for piece in 1..130 do
        let starts = [ 0..piece..count - 1 ]

        let blocks, last =
            starts
            |> List.fold
                (fun (collected, carried) start ->
                    let length = min piece (count - start)
                    let block, next = filled setting (Array.sub excitation start length) (Array.sub pitches start length) carried
                    block :: collected, next)
                ([], silent capacity)

        same (patterns whole) (patterns (blocks |> List.rev |> Array.concat))
        same true (StringLoop.equal wholeState last)

/// <summary>
/// Four saturating strings in the lanes equal four strings one at a time, bit for bit, at every length around the width, with a drive that is no power of two.
/// </summary>
[<Fact>]
let ``four saturating strings equal four strings one at a time bit for bit`` () =
    let pitchesOf count lane =
        match lane with
        | 0 -> held count 110.0f
        | 1 -> held count 331.0f
        | 2 -> gliding count
        | _ -> wildPitches 23 count

    for read in [ ReadCubic; ReadLinear ] do
        for count in [ 0; 1; 3; 4; 5; 7; 8; 9; 127; 128; 129; 1000 ] do
            let setting = saturatingOf read 0.1f 0.997f 7.3f
            let excitations = Array.init 4 (fun lane -> noise (lane + 1) count)
            let pitches = Array.init 4 (pitchesOf count)
            let starts = Array.init 4 (fun _ -> silent capacity)
            let singles = Array.init 4 (fun lane -> filled setting excitations[lane] pitches[lane] starts[lane])

            match StringLoop.fillFour setting excitations pitches starts with
            | Error fault -> Assert.Fail $"four strings are refused: %A{fault}"
            | Ok(blocks, states) ->
                for lane in 0..3 do
                    let alone, after = singles[lane]
                    same (patterns alone) (patterns blocks[lane])
                    same true (StringLoop.equal after states[lane])

/// <summary>
/// A drive outside one sixteenth to 1024, or not a number, is refused with the range, beside every other fault, and the edges are accepted.
/// </summary>
[<Fact>]
let ``a drive outside its range is refused and the edges are accepted`` () =
    let made loss drive = StringLoop.shapedSetting rate ReadCubic loss 0.99f 55.0f drive

    for drive in [ 0.0625f; 1.0f; 1024.0f ] do
        match made 0.1f drive with
        | Ok(setting, _) -> same (Saturating drive) setting.Shape
        | Error found -> Assert.Fail $"drive {drive} was refused: %A{found}"

    for drive in [ 0.06f; 0.0f; -1.0f; 1025.0f; Single.PositiveInfinity ] do
        same (Error [ DriveOutsideRange(drive, 0.0625f, 1024.0f) ]) (made 0.1f drive)

    match made 0.1f Single.NaN with
    | Error [ DriveOutsideRange(found, _, _) ] -> same true (Single.IsNaN found)
    | other -> Assert.Fail $"a drive that is not a number was expected refused: %A{other}"

    same (Error [ LossOutsideRange 0.3f; DriveOutsideRange(0.0f, 0.0625f, 1024.0f) ]) (made 0.3f 0.0f)

/// <summary>
/// The plain setting is unshaped, so that the loop it makes is the loop of before.
/// </summary>
[<Fact>]
let ``the plain setting leaves the loop unshaped`` () =
    match StringLoop.setting rate ReadCubic 0.1f 0.99f 55.0f with
    | Ok(setting, _) -> same Unshaped setting.Shape
    | Error found -> Assert.Fail $"refused: %A{found}"
