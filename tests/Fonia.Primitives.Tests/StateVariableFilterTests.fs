module Fonia.Primitives.Tests.StateVariableFilterTests

open System
open System.IO
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.StoredVectors
open Fonia.Vectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by the stored file or by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let private fortyEight =
    match SampleRate.create 48000 with
    | Ok rate -> rate
    | Error fault -> failwith $"the rate was refused: %A{fault}"

let private responses = [ LowPassOutput; BandPassOutput; HighPassOutput ]

/// <summary>
/// The gains of a request that must be accepted.
/// </summary>
/// <param name="cutOff">The cut-off in hertz.</param>
/// <param name="quality">The quality.</param>
/// <returns>The gains at 48000 Hz.</returns>
let private accepted cutOff quality =
    match StateVariableFilter.gains fortyEight cutOff quality with
    | Ok gains -> gains
    | Error faults -> failwith $"a cut-off of {cutOff} Hz and a quality of {quality} was refused: %A{faults}"

/// <summary>
/// The parameters of the two stored sets: the cut-off and the quality.
/// </summary>
/// <returns>Set a and set b.</returns>
let private sets () =
    let stored = rows 8 "filters/svf-coefficients"
    [ stored[0][0], stored[0][1]; stored[3][0], stored[3][1] ]

/// <summary>
/// The four stored inputs of 512 samples (impulse, step, sweep, noise), each rounded once to float32.
/// </summary>
/// <returns>The four blocks.</returns>
let private inputs () =
    [ "impulse"; "step"; "sweep"; "noise" ]
    |> List.map (fun name -> (rows 512 $"signals/{name}-512")[0] |> Array.map float32)

let private allInputs = inputs ()

/// <summary>
/// The kernel run over a block in one piece from a state.
/// </summary>
/// <param name="response">The response written.</param>
/// <param name="gains">The gains.</param>
/// <param name="state">The state before the block.</param>
/// <param name="source">The block read.</param>
/// <returns>The block written and the state after it.</returns>
let private runBlock response gains state source =
    let target = Array.create (Array.length source) -99.0f
    let next = StateVariableFilter.fill response gains state (ReadOnlySpan<float32> source) (Span<float32> target)
    target, next

/// <summary>
/// The kernel run over a block cut into pieces of stated lengths, the state of each carried to the next.
/// </summary>
/// <param name="response">The response written.</param>
/// <param name="gains">The gains.</param>
/// <param name="pieces">The lengths of the pieces, in order; the last piece takes what remains.</param>
/// <param name="source">The block read.</param>
/// <returns>The block written and the state after it.</returns>
let private runInPieces response gains pieces source =
    let cuts = pieces |> List.scan (+) 0 |> List.map (fun cut -> min cut (Array.length source))
    let bounds = (cuts @ [ Array.length source ]) |> List.pairwise

    let folded =
        bounds
        |> List.fold
            (fun (written, state) (start, stop) ->
                let part, next = runBlock response gains state source[start..stop - 1]
                part :: written, next)
            ([], StateVariableFilter.initial)

    Array.concat (List.rev (fst folded)), snd folded

/// <summary>
/// The bit patterns of a block.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The bit patterns of the two numbers of a state.
/// </summary>
/// <param name="state">The state.</param>
/// <returns>The patterns of the first and the second.</returns>
let private statePatterns state =
    BitConverter.SingleToUInt32Bits state.Integrator1, BitConverter.SingleToUInt32Bits state.Integrator2

/// <summary>
/// The five gains of a set as numbers, in the order warp, damping and the three weights.
/// </summary>
/// <param name="gains">The gains.</param>
/// <returns>The five numbers widened to float64.</returns>
let private fiveOf gains =
    [| gains.Warp; gains.Damping; gains.Weight1; gains.Weight2; gains.Weight3 |] |> Array.map float

let private gainBounds =
    [|
        [| 3.392e-08; 1.686e-07; 2.701e-07; 5.219e-08; 5.681e-09 |]
        [| 3.567e-07; 3.974e-08; 3.661e-07; 4.821e-07; 4.809e-07 |]
    |]

/// <summary>
/// The gains of the two stored sets are within their analysed bounds of the stored columns.
/// </summary>
/// <remarks>
/// The stored `filters/svf-coefficients` holds g = tan(pi f0 / fs) (column 2) for each response, and the numerators of the
/// bilinear form, whose first coefficients are the weights: with d0 = 1 + g k + g^2 = 1 + g (g + k), the high-pass's b0 is
/// 1 / d0 (weight 1), the band-pass's g / d0 (weight 2) and the low-pass's g^2 / d0 (weight 3); k is 1 / Q. The analysed
/// bounds (`python tools/hashes/filter_hashes.py bounds-svf-gains`, written before the first run) are relative errors times
/// the values. g: the tangent kernel's 3.84 units (each at most 2^-23 of the value) plus the narrowing of q (2^-24 of q,
/// carried by 2 pi q / sin(2 pi q)): 5.18e-7 (set a) and 5.34e-7 (set b). k = 1 / Q as float32 (1) / float32 Q: two
/// roundings, 2^-23. Weight 1 = 1 / (1 + g (g + k)): the first-order carry of the errors of g and k (the logarithmic
/// derivatives g (2 g + k) / d and g k / d) plus four roundings (the sum, the product, the 1 +, the division). Weight 2 =
/// g w1: the error of g, of w1 and one rounding. Weight 3 = g w2 likewise. The stored values are rounded doubles, 4e-16 of
/// each value is added. The kernel's value of the warp is also checked to be the tangent kernel's, bit for bit.
/// </remarks>
[<Fact>]
let ``the gains of the two sets are within their analysed bounds of the stored columns`` () =
    let stored = rows 8 "filters/svf-coefficients"

    sets ()
    |> List.iteri (fun set (cutOff, quality) ->
        let gains = accepted cutOff quality
        let low, band, high = stored[3 * set], stored[3 * set + 1], stored[3 * set + 2]
        let expected = [| low[2]; 1.0 / quality; high[3]; band[3]; low[3] |]
        let produced = fiveOf gains

        for position in 0..4 do
            let distance = abs (produced[position] - expected[position])

            if not (distance <= gainBounds[set][position]) then
                Assert.Fail $"set {set} gain {position}: the engine gives {produced[position]}, the store {expected[position]}, the distance {distance} is above {gainBounds[set][position]}"

        same (BitConverter.SingleToUInt32Bits(Tangent.number (float32 (cutOff / 48000.0)))) (BitConverter.SingleToUInt32Bits gains.Warp))

/// <summary>
/// The gains of the stored requests give their stored float32 hash bit for bit.
/// </summary>
/// <remarks>
/// `svf-gains.input` holds binary64 values (the rate, then the cut-off and the quality of each of 49 requests: the two
/// parameter sets, a cut-off of zero and of 0.45 of the rate, the least and the greatest quality, and 43 cut-offs from 100 Hz
/// in steps of 500 Hz) and `svf-gains.sha256` the
/// SHA-256 of the five float32 gains of each request as little-endian patterns, from `tools/hashes/filter_hashes.py svf`.
/// </remarks>
[<Fact>]
let ``the gains of the stored requests give their stored hash bit for bit`` () =
    let directory = Path.Combine(AppContext.BaseDirectory, "vectors", "hashes")
    let bytes = File.ReadAllBytes(Path.Combine(directory, "svf-gains.input"))
    let values = Array.init (bytes.Length / 8) (fun index -> BitConverter.ToDouble(bytes, 8 * index))
    same 48000.0 values[0]
    let requests = values |> Array.skip 1 |> Array.chunkBySize 2
    same 49 requests.Length

    let produced =
        requests
        |> Array.collect (fun request ->
            let gains = accepted request[0] request[1]
            [| gains.Warp; gains.Damping; gains.Weight1; gains.Weight2; gains.Weight3 |])

    StoredHash.expectHash ((File.ReadAllText(Path.Combine(directory, "svf-gains.sha256"))).Trim()) produced

let private outputBounds =
    [|
        [| 8.837e-07; 7.521e-06; 8.734e-06; 3.537e-06 |]
        [| 7.558e-07; 4.950e-06; 6.888e-06; 2.950e-06 |]
        [| 1.291e-06; 7.389e-06; 9.811e-06; 4.246e-06 |]
        [| 5.842e-06; 6.399e-06; 3.204e-05; 2.126e-05 |]
        [| 5.685e-06; 6.160e-06; 3.124e-05; 2.036e-05 |]
        [| 5.843e-06; 6.556e-06; 3.300e-05; 2.186e-05 |]
    |]

/// <summary>
/// Every output of both sets is within its analysed bound of the stored float64 output.
/// </summary>
/// <remarks>
/// The stored `filters/svf-a` and `svf-b` hold, at row 4 o + i, the output o (low-pass, band-pass, high-pass) on input i,
/// from float64 coefficients of the bilinear form. The bounds are the table `outputBounds`, written before the first run by
/// `python tools/hashes/filter_hashes.py bounds-svf`; four sources add. (A) The coefficients: the weights and the damping
/// the engine runs on differ from the exact ones by their relative bounds (the remarks of the gains' test); the sixteen
/// corners (each of weight 1, 2, 3 and k at plus and minus its bound, taken as independent, which includes the real
/// correlation) run in float64 on the signal, the largest distance of any from the stored output. (B) The input rounded
/// once to float32, 2^-24 max|x| times the sum of the absolute impulse response of the output. (C) The thirteen operations
/// of the step, each rounded to float32, 2^-24 of the largest magnitude it takes on the input, carried to the output by that
/// operation's own response (found by running the recursion in float64 with a unit injected there) and added. (D) The
/// cut-off of ADR-0009 in the two states, 2 times 2^-100 times the sum of the absolute responses of the two state writes.
/// The output is itself the result of an operation, so no further narrowing is added. The error of the coefficients is
/// first order in the corners. No bound was changed after a run of the engine.
/// </remarks>
[<Fact>]
let ``every output of both sets is within its analysed bound of the stored float64 output`` () =
    let stored = [ rows 512 "filters/svf-a"; rows 512 "filters/svf-b" ]

    sets ()
    |> List.iteri (fun set (cutOff, quality) ->
        let gains = accepted cutOff quality

        responses
        |> List.iteri (fun output response ->
            allInputs
            |> List.iteri (fun position signal ->
                let produced, _ = runBlock response gains StateVariableFilter.initial signal

                let reference = stored[set][4 * output + position]

                let distance =
                    Array.zip produced reference
                    |> Array.map (fun (engine, reference) -> abs (float engine - reference))
                    |> Array.max

                let bound = outputBounds[3 * set + output][position]

                if not (distance <= bound) then
                    Assert.Fail $"set {set} output {output} on input {position}: the distance {distance} from the stored output is above {bound}")))

/// <summary>
/// The twelve outputs of each set give the stored float32 hash bit for bit.
/// </summary>
/// <remarks>
/// The input is `filter-signals.input` (the four inputs as float32 patterns) and the hash of each set, `svf-a.sha256` and
/// `svf-b.sha256`, covers the twelve outputs in the stored order (output by output, each of the four inputs), made by
/// `tools/hashes/filter_hashes.py svf` in explicit float32 at every operation and independent of the engine.
/// </remarks>
[<Fact>]
let ``the twelve outputs of each set give their stored hash bit for bit`` () =
    let directory = Path.Combine(AppContext.BaseDirectory, "vectors", "hashes")
    let bytes = File.ReadAllBytes(Path.Combine(directory, "filter-signals.input"))
    let words = Array.init (bytes.Length / 4) (fun index -> BitConverter.ToSingle(bytes, 4 * index))
    let signals = words |> Array.chunkBySize 512
    same 4 signals.Length

    List.zip [ "a"; "b" ] (sets ())
    |> List.iter (fun (name, (cutOff, quality)) ->
        let gains = accepted cutOff quality

        let produced =
            responses
            |> List.toArray
            |> Array.collect (fun response -> signals |> Array.collect (fun signal -> fst (runBlock response gains StateVariableFilter.initial signal)))

        StoredHash.expectHash ((File.ReadAllText(Path.Combine(directory, $"svf-{name}.sha256"))).Trim()) produced)

let private cuts = [ 0; 1; 2; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 63; 64; 65; 100; 127; 128; 129; 255; 256; 257; 511; 512 ]

/// <summary>
/// A block cut at any pinned place gives the same bits and the same final state as the block in one piece, for every
/// response of both sets on the sweep and the noise.
/// </summary>
[<Fact>]
let ``a block cut at any pinned place gives the same output and the same final state`` () =
    for (cutOff, quality) in sets () do
        let gains = accepted cutOff quality

        for response in responses do
            for signal in [ allInputs[2]; allInputs[3] ] do
                let whole, final = runBlock response gains StateVariableFilter.initial signal

                for cut in cuts do
                    let cutOutput, cutFinal = runInPieces response gains [ 0; cut ] signal
                    same (patternsOf whole) (patternsOf cutOutput)
                    same (statePatterns final) (statePatterns cutFinal)

/// <summary>
/// A block cut into many pieces of any lengths gives the same bits and the same final state as the block in one piece.
/// </summary>
[<Property(MaxTest = 200)>]
let ``a block cut into pieces of any lengths gives the same output and the same final state`` () =
    let pieces = Gen.choose (0, 8) |> Gen.bind (fun count -> Gen.listOfLength count (Gen.choose (0, 70)))
    let chosen = Gen.zip (Gen.choose (0, 1)) (Gen.zip (Gen.choose (0, 2)) (Gen.zip (Gen.choose (2, 3)) pieces))

    Prop.forAll (Arb.fromGen chosen) (fun (set, (output, (input, lengths))) ->
        let cutOff, quality = (sets ())[set]
        let gains = accepted cutOff quality
        let response = responses[output]
        let whole, final = runBlock response gains StateVariableFilter.initial allInputs[input]
        let cutOutput, cutFinal = runInPieces response gains (0 :: lengths) allInputs[input]
        patternsOf whole = patternsOf cutOutput && statePatterns final = statePatterns cutFinal)

/// <summary>
/// A block of no samples writes nothing and gives back the same state; a block of any pinned length is the head of the long
/// block.
/// </summary>
[<Fact>]
let ``blocks of no samples and of every pinned length are the heads of the long block`` () =
    for (cutOff, quality) in sets () do
        let gains = accepted cutOff quality

        for response in responses do
            let start = { Integrator1 = 0.25f; Integrator2 = -0.5f }
            let nothing, unchanged = runBlock response gains start [||]
            same 0 nothing.Length
            same (statePatterns start) (statePatterns unchanged)
            let whole, _ = runBlock response gains StateVariableFilter.initial allInputs[3]

            for length in cuts do
                let prefix = allInputs[3][0 .. length - 1]
                let head, _ = runBlock response gains StateVariableFilter.initial prefix
                same (patternsOf whole[0 .. length - 1]) (patternsOf head)

/// <summary>
/// The target may be the source: the answer is the same bits.
/// </summary>
[<Fact>]
let ``the target may be the source`` () =
    for (cutOff, quality) in sets () do
        let gains = accepted cutOff quality

        for response in responses do
            let separate, final = runBlock response gains StateVariableFilter.initial allInputs[3]
            let inPlace = Array.copy allInputs[3]
            let next = StateVariableFilter.fill response gains StateVariableFilter.initial (ReadOnlySpan<float32> inPlace) (Span<float32> inPlace)
            same (patternsOf separate) (patternsOf inPlace)
            same (statePatterns final) (statePatterns next)

/// <summary>
/// At a cut-off of zero the warp is zero and the filter is the identity on the high-pass output and silence on the other
/// two, worked out by hand: the first weight is one, the other two are zero, so each integrator keeps its state.
/// </summary>
[<Fact>]
let ``at a cut-off of zero the high-pass is the input and the other outputs are silent`` () =
    let gains = accepted 0.0 0.7071067811865476
    same (0.0f, 1.0f, 0.0f, 0.0f) (gains.Warp, gains.Weight1, gains.Weight2, gains.Weight3)

    for signal in allInputs do
        let high, _ = runBlock HighPassOutput gains StateVariableFilter.initial signal
        same (patternsOf signal) (patternsOf high)

        for response in [ LowPassOutput; BandPassOutput ] do
            let silent, _ = runBlock response gains StateVariableFilter.initial signal
            same (Array.zeroCreate 512) (patternsOf silent)

/// <summary>
/// The cut-off's range is closed at zero and at 0.45 of the rate and the faults are typed: a cut-off beyond it and a
/// quality beyond its range are refused, both reported, the gain is not a parameter.
/// </summary>
[<Fact>]
let ``the cut-off and the quality are checked and every refusal is reported`` () =
    accepted 0.0 1.0 |> ignore
    accepted 21600.0 1.0 |> ignore
    accepted 1000.0 BiquadCoefficients.leastQuality |> ignore
    accepted 1000.0 BiquadCoefficients.greatestQuality |> ignore

    match StateVariableFilter.gains fortyEight (Math.BitIncrement 21600.0) 1.0 with
    | Error [ CutOffOutsideRange(_, highest) ] -> same 21600.0 highest
    | other -> Assert.Fail $"a cut-off above the range gave %A{other}"

    for quality in [ 0.0; -1.0; Double.NaN; 1.0e300; Math.BitDecrement BiquadCoefficients.leastQuality; Math.BitIncrement BiquadCoefficients.greatestQuality ] do
        match StateVariableFilter.gains fortyEight 1000.0 quality with
        | Error [ QualityOutsideRange(_, least, greatest) ] -> same (BiquadCoefficients.leastQuality, BiquadCoefficients.greatestQuality) (least, greatest)
        | other -> Assert.Fail $"a quality of {quality} gave %A{other}"

    match StateVariableFilter.gains fortyEight -1.0 0.0 with
    | Error [ CutOffOutsideRange _; QualityOutsideRange _ ] -> ()
    | other -> Assert.Fail $"two faults gave %A{other}"

/// <summary>
/// Any cut-off and quality in the ranges give finite gains and a bounded response to a bounded input, the filter being
/// stable whatever the movement; the three outputs on noise stay finite.
/// </summary>
[<Property(MaxTest = 300)>]
let ``any request in the ranges gives finite gains and finite outputs on noise`` () =
    let cutOff = Gen.choose (0, 21600000) |> Gen.map (fun thousandths -> float thousandths / 1000.0)
    let quality = Gen.choose (1, 1000000) |> Gen.map (fun thousandths -> float thousandths / 1000.0)

    Prop.forAll (Arb.fromGen (Gen.zip cutOff quality)) (fun (cutOff, quality) ->
        let gains = accepted cutOff quality
        let finiteGains = fiveOf gains |> Array.forall Double.IsFinite

        let finiteOutputs =
            responses
            |> List.forall (fun response -> fst (runBlock response gains StateVariableFilter.initial allInputs[3]) |> Array.forall Single.IsFinite)

        finiteGains && finiteOutputs)

let private firstExactZero =
        [| 719; 719; 719; 447; 447; 447 |]

/// <summary>
/// A decaying response reaches exact zero at the expected sample and stays there, leaving both states exactly zero.
/// </summary>
/// <remarks>
/// The table `firstExactZero` holds the first sample from which each output is exactly zero on the stored impulse of 4096
/// samples, rows the sets a then b each with the low-pass, the band-pass and the high-pass, from the independent
/// evaluation, written before the first run by `python tools/hashes/filter_hashes.py zero-indices`: the float32 recursion
/// with the cut-off of ADR-0009 at each state write. After that index every output is exactly positive zero and both
/// states are positive zero.
/// </remarks>
[<Fact>]
let ``a decaying response reaches exact zero at the expected sample and stays there`` () =
    let impulse = (rows 4096 "signals/impulse-4096")[0] |> Array.map float32

    sets ()
    |> List.iteri (fun set (cutOff, quality) ->
        let gains = accepted cutOff quality

        responses
        |> List.iteri (fun output response ->
            let produced, final = runBlock response gains StateVariableFilter.initial impulse
            let lastNonZero = produced |> Array.map BitConverter.SingleToUInt32Bits |> Array.tryFindIndexBack (fun bits -> bits <> 0u)
            same (Some(firstExactZero[3 * set + output] - 1)) lastNonZero
            same (0u, 0u) (statePatterns final)))

/// <summary>
/// After every sample, each state is positive zero or at least 2^-100 in magnitude, never a smaller number.
/// </summary>
[<Fact>]
let ``after every sample a state is exactly zero or not below the cut-off of ADR-0009`` () =
    let impulse = (rows 4096 "signals/impulse-4096")[0] |> Array.map float32

    for (cutOff, quality) in sets () do
        let gains = accepted cutOff quality

        impulse
        |> Array.fold
            (fun state sample ->
                let _, next = runBlock BandPassOutput gains state [| sample |]

                for value in [ next.Integrator1; next.Integrator2 ] do
                    if BitConverter.SingleToUInt32Bits value <> 0u && not (abs value >= CutOff.limit) then
                        Assert.Fail $"a state of {value} is below the cut-off"

                next)
            StateVariableFilter.initial
        |> ignore

/// <summary>
/// The kernel is a function of its arguments: the same state and block give the same bits twice, and the given state is
/// not changed; a silent input from a silent state gives silence.
/// </summary>
[<Fact>]
let ``the same arguments give the same bits, the given state is not changed and silence stays silence`` () =
    for (cutOff, quality) in sets () do
        let gains = accepted cutOff quality

        for response in responses do
            let start = { Integrator1 = 0.125f; Integrator2 = 0.0625f }
            let first, firstNext = runBlock response gains start allInputs[2]
            let second, secondNext = runBlock response gains start allInputs[2]
            same (patternsOf first) (patternsOf second)
            same (statePatterns firstNext) (statePatterns secondNext)
            same (statePatterns { Integrator1 = 0.125f; Integrator2 = 0.0625f }) (statePatterns start)
            let silent, final = runBlock response gains StateVariableFilter.initial (Array.zeroCreate 64)
            same (Array.zeroCreate 64) (patternsOf silent)
            same (0u, 0u) (statePatterns final)
            let damaged, _ = runBlock response gains StateVariableFilter.initial [| Single.NaN; Single.PositiveInfinity; 1.0f; Single.NegativeInfinity |]
            same 4 damaged.Length
