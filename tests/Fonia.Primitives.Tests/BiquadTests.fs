module Fonia.Primitives.Tests.BiquadTests

open System
open System.IO
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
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

let private kinds =
    [ (fun cutOff quality _ -> Lowpass(cutOff, quality))
      (fun cutOff quality _ -> Highpass(cutOff, quality))
      (fun cutOff quality _ -> BandpassSkirt(cutOff, quality))
      (fun cutOff quality _ -> BandpassPeak(cutOff, quality))
      (fun cutOff quality _ -> Notch(cutOff, quality))
      (fun cutOff quality _ -> Allpass(cutOff, quality))
      (fun cutOff quality gainDb -> Peaking(cutOff, quality, gainDb))
      (fun cutOff _ gainDb -> Lowshelf(cutOff, gainDb))
      (fun cutOff _ gainDb -> Highshelf(cutOff, gainDb)) ]

let private names = [ "lowpass"; "highpass"; "bandpass-skirt"; "bandpass-peak"; "notch"; "allpass"; "peaking"; "lowshelf"; "highshelf" ]

let private fortyEight =
    match SampleRate.create 48000 with
    | Ok rate -> rate
    | Error fault -> failwith $"the rate was refused: %A{fault}"

/// <summary>
/// The eighteen stored vectors, as the kind, the name of its stored vector, the coefficients and the four stored outputs.
/// </summary>
/// <returns>One tuple per vector, in the stored order: each kind with set a and then set b.</returns>
let private vectors () =
    let parameters = rows 8 "filters/biquad-coefficients"

    List.zip kinds names
    |> List.indexed
    |> List.collect (fun (place, (kind, name)) ->
        [ 0; 1 ]
        |> List.map (fun set ->
            let row = parameters[2 * place + set]
            let setName = if set = 0 then "a" else "b"

            match BiquadCoefficients.make fortyEight (kind row[0] row[1] row[2]) with
            | Ok coefficients -> place, $"{name}-{setName}", coefficients, rows 512 $"filters/biquad-{name}-{setName}"
            | Error faults -> failwith $"{name}-{setName} was refused: %A{faults}"))

/// <summary>
/// The four stored inputs of 512 samples (impulse, step, sweep, noise), each rounded once to float32.
/// </summary>
/// <returns>The four blocks.</returns>
let private inputs () =
    [ "impulse"; "step"; "sweep"; "noise" ]
    |> List.map (fun name -> (rows 512 $"signals/{name}-512")[0] |> Array.map float32)

let private allInputs = inputs ()

let private allVectors = vectors ()

/// <summary>
/// The kernel run over a block in one piece from a state.
/// </summary>
/// <param name="coefficients">The coefficients.</param>
/// <param name="state">The state before the block.</param>
/// <param name="source">The block read.</param>
/// <returns>The block written and the state after it.</returns>
let private runBlock coefficients state source =
    let target = Array.create (Array.length source) -99.0f
    let next = Biquad.fill coefficients state (ReadOnlySpan<float32> source) (Span<float32> target)
    target, next

/// <summary>
/// The kernel run over a block cut into pieces of stated lengths, the state of each carried to the next.
/// </summary>
/// <param name="coefficients">The coefficients.</param>
/// <param name="pieces">The lengths of the pieces, in order; the last piece takes what remains.</param>
/// <param name="source">The block read.</param>
/// <returns>The block written and the state after it.</returns>
let private runInPieces coefficients pieces source =
    let cuts = pieces |> List.scan (+) 0 |> List.map (fun cut -> min cut (Array.length source))
    let bounds = (cuts @ [ Array.length source ]) |> List.pairwise

    let folded =
        bounds
        |> List.fold
            (fun (written, state) (start, stop) ->
                let part, next = runBlock coefficients state source[start..stop - 1]
                part :: written, next)
            ([], Biquad.initial)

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
    BitConverter.DoubleToInt64Bits state.FirstState, BitConverter.DoubleToInt64Bits state.SecondState

let private outputBounds =
    [|
        [| 1.079e-07; 4.810e-07; 6.929e-07; 2.885e-07 |]
        [| 1.347e-06; 1.276e-06; 7.993e-06; 4.602e-06 |]
        [| 2.677e-07; 4.702e-07; 8.011e-07; 5.064e-07 |]
        [| 1.360e-06; 1.296e-06; 7.695e-06; 4.857e-06 |]
        [| 1.088e-07; 3.484e-07; 6.010e-07; 3.422e-07 |]
        [| 1.251e-06; 1.221e-06; 7.877e-06; 4.986e-06 |]
        [| 1.538e-07; 4.927e-07; 8.499e-07; 4.839e-07 |]
        [| 4.171e-07; 4.069e-07; 2.626e-06; 1.662e-06 |]
        [| 2.489e-07; 5.651e-07; 8.919e-07; 5.783e-07 |]
        [| 5.018e-07; 5.047e-07; 2.671e-06; 1.744e-06 |]
        [| 3.782e-07; 1.011e-06; 1.686e-06; 1.041e-06 |]
        [| 8.843e-07; 8.902e-07; 5.251e-06; 3.378e-06 |]
        [| 3.053e-07; 7.591e-07; 1.456e-06; 7.177e-07 |]
        [| 3.821e-07; 3.778e-07; 1.243e-06; 9.713e-07 |]
        [| 2.539e-07; 9.907e-07; 9.295e-07; 5.237e-07 |]
        [| 2.985e-07; 3.661e-07; 5.581e-07; 5.659e-07 |]
        [| 8.914e-07; 8.914e-07; 1.072e-06; 1.220e-06 |]
        [| 2.830e-07; 3.724e-07; 5.611e-07; 5.312e-07 |]
    |]

/// <summary>
/// Every output of every stored vector is within its analysed bound of the stored float64 output.
/// </summary>
/// <remarks>
/// The bounds are the table `outputBounds`, 18 rows of four (the inputs impulse, step, sweep, noise), written before the
/// first run by `python tools/hashes/filter_hashes.py bounds-biquads`. Five sources add, for each vector and input. (A) The
/// coefficients: the engine's coefficients differ from the stored ones by the corners of the box of S01 (the relative errors
/// of g and A, whose derivation is in the remarks of BiquadCoefficientsTests); the nine corner filters run in float64 on
/// the signal, and the largest distance of any from the stored output. (B) The input rounded once to float32: 2^-24 of each
/// sample, carried by the filter's impulse response, 2^-24 max|x| sum|h|. (C) The nine operations of the recursion, each
/// rounded to 2^-53 of its result, and each product also carrying a formation error of the coefficient of 1e-12 times its
/// multiplicand (the allowance of S01), each injected at its operation and carried to the output by that operation's own
/// response (found by running the recursion with a unit there): the sum over operations of the error times the sum of
/// the absolute response. (D) The cut-off of ADR-0009 in the two states a sample, below 2^-100 each: 2 times 2^-100 times
/// the sum of the absolute responses of the two state operations. (E) The output narrowed once to float32: 2^-24 of the
/// largest magnitude of the output including (A) to (D). A corner is the largest deviation to first order. No bound
/// was changed after a run of the engine.
/// </remarks>
[<Fact>]
let ``the kernel is within its analysed bound of the stored output on every input of the eighteen vectors`` () =
    let signals = allInputs

    allVectors
    |> List.iteri (fun index (_, name, coefficients, stored) ->
        signals
        |> List.iteri (fun position signal ->
            let output, _ = runBlock coefficients Biquad.initial signal

            let distance =
                Array.zip output stored[position]
                |> Array.map (fun (engine, reference) -> abs (float engine - reference))
                |> Array.max

            if not (distance <= outputBounds[index][position]) then
                Assert.Fail $"{name} on input {position}: the distance {distance} from the stored output is above {outputBounds[index][position]}"))

/// <summary>
/// Each vector's four outputs give the stored float32 hash bit for bit.
/// </summary>
/// <remarks>
/// The input is `filter-signals.input` (the four inputs as float32 patterns, one after another) and the hash of each
/// vector is `biquad-&lt;name&gt;.sha256`, made by `tools/hashes/filter_hashes.py biquads` in explicit float64 and float32
/// at every operation; it shares no code with the engine. The coefficients are those of `BiquadCoefficients.make`, whose own
/// hash is proved by its tests.
/// </remarks>
[<Fact>]
let ``the four outputs of each vector give their stored hash bit for bit`` () =
    let directory = Path.Combine(AppContext.BaseDirectory, "vectors", "hashes")
    let bytes = File.ReadAllBytes(Path.Combine(directory, "filter-signals.input"))
    let words = Array.init (bytes.Length / 4) (fun index -> BitConverter.ToSingle(bytes, 4 * index))
    same 2048 words.Length
    let signals = words |> Array.chunkBySize 512

    allVectors
    |> List.iter (fun (_, name, coefficients, _) ->
        let produced = signals |> Array.collect (fun signal -> fst (runBlock coefficients Biquad.initial signal))
        let expected = (File.ReadAllText(Path.Combine(directory, $"biquad-{name}.sha256"))).Trim()
        StoredHash.expectHash expected produced)

/// <summary>
/// The stored inputs of the hash are the stored signals rounded to float32.
/// </summary>
[<Fact>]
let ``the stored input of the hash is the four signals rounded to float32`` () =
    let bytes = File.ReadAllBytes(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", "filter-signals.input"))
    let words = Array.init (bytes.Length / 4) (fun index -> BitConverter.ToUInt32(bytes, 4 * index))
    same (inputs () |> Array.concat |> patternsOf) (Array.map BitConverter.SingleToUInt32Bits (Array.map BitConverter.UInt32BitsToSingle words))
    same (inputs () |> Array.concat |> patternsOf) words

let private cuts = [ 0; 1; 2; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 63; 64; 65; 100; 127; 128; 129; 255; 256; 257; 511; 512 ]

/// <summary>
/// A block cut anywhere gives the same bits and the same final state as the block in one piece, at every pinned cut and
/// for the sweep and the noise of every vector.
/// </summary>
[<Fact>]
let ``a block cut at any pinned place gives the same output and the same final state`` () =
    let signals = allInputs

    for (_, _, coefficients, _) in allVectors do
        for signal in [ signals[2]; signals[3] ] do
            let whole, final = runBlock coefficients Biquad.initial signal

            for cut in cuts do
                let cutOutput, cutFinal = runInPieces coefficients [ 0; cut ] signal
                same (patternsOf whole) (patternsOf cutOutput)
                same (statePatterns final) (statePatterns cutFinal)

/// <summary>
/// A block cut into many pieces of any lengths gives the same bits and the same final state as the block in one piece.
/// </summary>
[<Property(MaxTest = 200)>]
let ``a block cut into pieces of any lengths gives the same output and the same final state`` () =
    let signals = allInputs
    let pieces = Gen.choose (0, 8) |> Gen.bind (fun count -> Gen.listOfLength count (Gen.choose (0, 70)))
    let chosen = Gen.zip (Gen.choose (0, 17)) (Gen.zip (Gen.choose (2, 3)) pieces)

    Prop.forAll (Arb.fromGen chosen) (fun (index, (input, lengths)) ->
        let _, _, coefficients, _ = allVectors[index]
        let whole, final = runBlock coefficients Biquad.initial signals[input]
        let cutOutput, cutFinal = runInPieces coefficients (0 :: lengths) signals[input]
        patternsOf whole = patternsOf cutOutput && statePatterns final = statePatterns cutFinal)

/// <summary>
/// A block of no samples writes nothing and gives back the same state; a block of one sample is the first sample of the
/// block in one piece; a block of any length is the head of the longer block.
/// </summary>
[<Fact>]
let ``blocks of no samples, of one sample and of every pinned length are the heads of the long block`` () =
    let signals = allInputs

    for (_, _, coefficients, _) in allVectors do
        let start = { FirstState = 0.25; SecondState = -0.5 }
        let nothing, unchanged = runBlock coefficients start [||]
        same 0 nothing.Length
        same (statePatterns start) (statePatterns unchanged)
        let whole, _ = runBlock coefficients Biquad.initial signals[3]

        for length in cuts do
            let prefix = signals[3][0 .. length - 1]
            let head, _ = runBlock coefficients Biquad.initial prefix
            same (patternsOf whole[0 .. length - 1]) (patternsOf head)

/// <summary>
/// The target may be the source: the answer is the same bits.
/// </summary>
[<Fact>]
let ``the target may be the source`` () =
    let signals = allInputs

    for (_, _, coefficients, _) in allVectors do
        let separate, final = runBlock coefficients Biquad.initial signals[3]
        let inPlace = Array.copy signals[3]
        let next = Biquad.fill coefficients Biquad.initial (ReadOnlySpan<float32> inPlace) (Span<float32> inPlace)
        same (patternsOf separate) (patternsOf inPlace)
        same (statePatterns final) (statePatterns next)

let private firstExactZero =
        [| 710; 442; 751; 444; 717; 443; 718; 435; 718; 435; 719; 441; 1059; 258; 906; 80; 611; 104 |]

/// <summary>
/// A decaying response reaches exact zero at the stored index, stays there, and leaves both states exactly zero.
/// </summary>
/// <remarks>
/// The table `firstExactZero` holds, for each vector, the first sample from which the impulse response is exactly zero,
/// from the independent evaluation, written before the first run by `python tools/hashes/filter_hashes.py zero-indices`: the
/// recursion in float64 with the cut-off of ADR-0009 at each state write, the output narrowed to float32, on the stored
/// impulse of 4096 samples. After that index every output is exactly positive zero and both states are positive zero.
/// </remarks>
[<Fact>]
let ``a decaying response reaches exact zero at the expected sample and stays there`` () =
    let impulse = (rows 4096 "signals/impulse-4096")[0] |> Array.map float32

    allVectors
    |> List.iteri (fun index (_, _, coefficients, _) ->
        let output, final = runBlock coefficients Biquad.initial impulse
        let nonZero = output |> Array.map BitConverter.SingleToUInt32Bits |> Array.tryFindIndexBack (fun bits -> bits <> 0u)
        same (Some(firstExactZero[index] - 1)) nonZero
        same (0L, 0L) (statePatterns final))

/// <summary>
/// After every sample, each state is positive zero or at least 2^-100 in magnitude, never a smaller number.
/// </summary>
[<Fact>]
let ``after every sample a state is exactly zero or not below the cut-off of ADR-0009`` () =
    let impulse = (rows 4096 "signals/impulse-4096")[0] |> Array.map float32
    let limit = Math.Pow(2.0, -100.0)

    for (_, name, coefficients, _) in allVectors do
        impulse
        |> Array.fold
            (fun state sample ->
                let _, next = runBlock coefficients state [| sample |]

                for value in [ next.FirstState; next.SecondState ] do
                    if BitConverter.DoubleToInt64Bits value <> 0L && not (abs value >= limit) then
                        Assert.Fail $"{name}: a state of {value} is below the cut-off"

                next)
            Biquad.initial
        |> ignore

/// <summary>
/// The kernel is a function of its arguments: the same state and block give the same bits twice, and the given state is
/// not changed.
/// </summary>
[<Fact>]
let ``the same arguments give the same bits and the given state is not changed`` () =
    let signals = allInputs

    for (_, _, coefficients, _) in allVectors do
        let start = { FirstState = 0.125; SecondState = 0.0625 }
        let first, firstNext = runBlock coefficients start signals[2]
        let second, secondNext = runBlock coefficients start signals[2]
        same (patternsOf first) (patternsOf second)
        same (statePatterns firstNext) (statePatterns secondNext)
        same (statePatterns { FirstState = 0.125; SecondState = 0.0625 }) (statePatterns start)

/// <summary>
/// A silent input from a silent state gives silence and keeps the state; a not-a-number or an infinity in the input does
/// not throw and gives a state that is not a number or infinite.
/// </summary>
[<Fact>]
let ``silence stays silence and a damaged input does not throw`` () =
    for (_, _, coefficients, _) in allVectors do
        let output, final = runBlock coefficients Biquad.initial (Array.zeroCreate 64)
        same (Array.zeroCreate 64) (patternsOf output)
        same (0L, 0L) (statePatterns final)
        let damaged, _ = runBlock coefficients Biquad.initial [| Single.NaN; Single.PositiveInfinity; 1.0f; Single.NegativeInfinity |]
        same 4 damaged.Length
