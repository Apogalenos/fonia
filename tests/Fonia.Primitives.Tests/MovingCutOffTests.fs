[<Xunit.Collection("allocation")>]
module Fonia.Primitives.Tests.MovingCutOffTests

open System
open System.IO
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.MovingReference
open Fonia.Primitives.Tests.StoredVectors
open Fonia.Tests.Allocation
open Fonia.Vectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand, by a stored file or by the fixed filter.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

let private fortyEight =
    match SampleRate.create 48000 with
    | Ok rate -> rate
    | Error fault -> failwith $"the rate was refused: %A{fault}"

let private responses = [ LowPassOutput; BandPassOutput; HighPassOutput ]

let private rampQuality = 0.7071067811865476

let private edgeQuality = 10.0

let private highest = float32 BiquadCoefficients.highestCutOffFraction

/// <summary>
/// The damping of a quality that must be accepted.
/// </summary>
/// <param name="quality">The quality.</param>
/// <returns>The damping.</returns>
let private dampingOf quality =
    match StateVariableDamping.create quality with
    | Ok damping -> damping
    | Error faults -> failwith $"a quality of {quality} was refused: %A{faults}"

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
/// The moving filter run over a block in one piece from a state, with a scratch block of the same length.
/// </summary>
/// <param name="response">The response written.</param>
/// <param name="quality">The quality.</param>
/// <param name="state">The state before the block.</param>
/// <param name="cutOffs">The cut-off of each sample as a fraction of the rate.</param>
/// <param name="source">The block read.</param>
/// <returns>The block written, the scratch block after the call and the state after the block.</returns>
let private runBlock response quality state cutOffs source =
    let target = Array.create (Array.length source) -99.0f
    let scratch = Array.create (Array.length cutOffs) -77.0f

    let next =
        MovingStateVariableFilter.fill response (dampingOf quality) state (ReadOnlySpan<float32> cutOffs) (Span<float32> scratch) (ReadOnlySpan<float32> source) (Span<float32> target)

    target, scratch, next

/// <summary>
/// The moving filter run over a block cut into pieces whose lengths repeat in a cycle, the state of each carried to the next.
/// </summary>
/// <param name="response">The response written.</param>
/// <param name="quality">The quality.</param>
/// <param name="lengths">The lengths of the pieces, repeated in order until the block is used; each at least one.</param>
/// <param name="cutOffs">The cut-off of each sample as a fraction of the rate.</param>
/// <param name="source">The block read.</param>
/// <returns>The block written and the state after it.</returns>
let private runInPieces response quality lengths cutOffs source =
    let total = Array.length source

    let cuts =
        Seq.initInfinite (fun position -> List.item (position % List.length lengths) lengths)
        |> Seq.scan (+) 0
        |> Seq.takeWhile (fun cut -> cut < total)
        |> Seq.toList

    let folded =
        (cuts @ [ total ])
        |> List.pairwise
        |> List.fold
            (fun (written, state) (start, stop) ->
                let part, _, next = runBlock response quality state (Array.sub cutOffs start (stop - start)) (Array.sub source start (stop - start))
                part :: written, next)
            ([], StateVariableFilter.initial)

    Array.concat (List.rev (fst folded)), snd folded

/// <summary>
/// The noise of the spike over the first samples, as float32.
/// </summary>
/// <param name="count">The number of samples.</param>
/// <returns>The samples.</returns>
let private noise count = Array.init count noiseAt

let private rampNoise = noise signalLength

let private edgeNoise = noise edgeLength

/// <summary>
/// The three outputs of a run, one after the other, from a function that makes one response.
/// </summary>
/// <param name="run">The function from a response to the block it writes.</param>
/// <returns>The low-pass, the band-pass and the high-pass outputs concatenated.</returns>
let private threeOutputs run = responses |> List.toArray |> Array.collect run

/// <summary>
/// The stored hash of a case.
/// </summary>
/// <param name="name">The name of the file, without its extension.</param>
/// <returns>The hash in lower-case hexadecimal.</returns>
let private storedHash name =
    (File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"{name}.sha256"))).Trim()

let private pieceCycles =
    [
        [ 9600 ]
        [ 1 ]
        [ 31 ]
        [ 32 ]
        [ 33 ]
        [ 127 ]
        [ 128 ]
        [ 129 ]
        [ 2399; 1; 2401 ]
        [ 5; 7; 4800; 11 ]
        [ 4799; 4800; 1 ]
    ]

/// <summary>
/// The three movements of the spike on noise give the stored hash of the three outputs bit for bit, in one piece and cut at every pinned place.
/// </summary>
/// <remarks>
/// The input is the noise of the spike of P0.S21 (a counter hashed with an integer finaliser, exact in float32) and the
/// cut-off the spike's ramp up, ramp down or step (200 Hz and 8000 Hz, a ramp over 4800 samples from sample 2400), each
/// sample's fraction of the rate the quotient in float64 narrowed once; the quality is 0.7071067811865476. The hash
/// `svf-moving-ramp-up|ramp-down|step.sha256` covers the low-pass, the band-pass and the high-pass outputs one after the
/// other and is made by `tools/hashes/filter_hashes.py moving` in explicit float32 at every operation (the tangent
/// kernel's written polynomial, the weights from each sample's warp), independent of the engine. No bound: bit for bit.
/// </remarks>
[<Fact>]
let ``the three movements give their stored hash bit for bit however the block is cut`` () =
    for (movement, name) in [ RampUp, "ramp-up"; RampDown, "ramp-down"; Step, "step" ] do
        let cutOffs = Array.init signalLength (fractionAt movement)

        for lengths in pieceCycles do
            let produced =
                threeOutputs (fun response -> fst (runInPieces response rampQuality lengths cutOffs rampNoise))

            StoredHash.expectHash (storedHash $"svf-moving-{name}") produced

/// <summary>
/// A cut-off driven to both edges of its range and beyond, with every special value, gives the stored hash bit for bit however the block is cut.
/// </summary>
/// <remarks>
/// The cut-off runs from -0.3 to 0.8 of the rate over 2048 samples and every 256th sample is, in order, a not-a-number,
/// plus infinity, minus infinity, minus zero, 1e30, -1e30, the float32 above 0.45 and 0.45; the quality is 10; the input
/// is the first 2048 samples of the noise. The hash `svf-moving-edges.sha256` is made by `filter_hashes.py moving` with the
/// held cut-off written as: positive zero unless the value is above zero, and 0.45 above 0.45.
/// </remarks>
[<Fact>]
let ``a cut-off driven to both edges and beyond gives its stored hash bit for bit however the block is cut`` () =
    let cutOffs = edgeFractions ()

    for lengths in [ [ 2048 ]; [ 1 ]; [ 3 ]; [ 4 ]; [ 5 ]; [ 255; 1; 256 ]; [ 31; 33; 64 ]; [ 129; 127 ] ] do
        let produced =
            threeOutputs (fun response -> fst (runInPieces response edgeQuality lengths cutOffs edgeNoise))

        StoredHash.expectHash (storedHash "svf-moving-edges") produced

/// <summary>
/// A block cut into pieces of any lengths gives the same output and the same final state as the block in one piece, on the ramp and on the edges.
/// </summary>
/// <remarks>
/// No bound: bit for bit. The generated lengths are from 1 to 700; the pinned cuts are in the hash tests.
/// </remarks>
[<Property(MaxTest = 200)>]
let ``a block cut into pieces of any lengths gives the same output and the same final state`` () =
    let rampCutOffs = Array.init signalLength (fractionAt RampUp)
    let edges = edgeFractions ()

    let whole =
        responses
        |> List.map (fun response ->
            let ramp, _, rampState = runBlock response rampQuality StateVariableFilter.initial rampCutOffs rampNoise
            let edge, _, edgeState = runBlock response edgeQuality StateVariableFilter.initial edges edgeNoise
            patternsOf ramp, statePatterns rampState, patternsOf edge, statePatterns edgeState)

    Prop.forAll (Arb.fromGen (Gen.listOf (Gen.choose (1, 700)))) (fun generated ->
        let lengths = if List.isEmpty generated then [ 9600 ] else generated

        let pieces =
            responses
            |> List.map (fun response ->
                let ramp, rampState = runInPieces response rampQuality lengths rampCutOffs rampNoise
                let edge, edgeState = runInPieces response edgeQuality lengths edges edgeNoise
                patternsOf ramp, statePatterns rampState, patternsOf edge, statePatterns edgeState)

        whole = pieces)

/// <summary>
/// The fixed filter is the moving filter with a constant cut-off block: the same output and the same final state bit for bit, from a state of rest and from another.
/// </summary>
/// <remarks>
/// No bound: bit for bit. The requests are the two stored sets, a cut-off of zero, of 0.45 of the rate and one beyond the
/// second set, the least and the greatest quality and a quality of ten; the inputs are the four stored signals of 512
/// samples; the constant block is the quotient of the cut-off by the rate in float64 narrowed once, as the fixed filter
/// narrows it. The two forms differ by how the warp is made (the scalar tangent against its four-lane form) and the
/// weights are made in the same order, so a difference is a defect of the moving form.
/// </remarks>
[<Fact>]
let ``the fixed filter is the moving filter with a constant cut-off block bit for bit`` () =
    let signals =
        [ "impulse"; "step"; "sweep"; "noise" ]
        |> List.map (fun name -> (rows 512 $"signals/{name}-512")[0] |> Array.map float32)

    let stored = rows 8 "filters/svf-coefficients"

    let requests =
        [
            stored[0][0], stored[0][1]
            stored[3][0], stored[3][1]
            0.0, 0.7071067811865476
            21600.0, 1.0
            1000.0, BiquadCoefficients.leastQuality
            1000.0, BiquadCoefficients.greatestQuality
            5000.0, 10.0
        ]

    let starts = [ StateVariableFilter.initial; { Integrator1 = 0.25f; Integrator2 = -0.5f } ]

    for (cutOff, quality) in requests do
        let gains =
            match StateVariableFilter.gains fortyEight cutOff quality with
            | Ok gains -> gains
            | Error faults -> failwith $"a cut-off of {cutOff} Hz and a quality of {quality} was refused: %A{faults}"

        let constant = Array.create 512 (float32 (cutOff / 48000.0))

        for response in responses do
            for start in starts do
                for signal in signals do
                    let fixedTarget = Array.create 512 -99.0f
                    let fixedNext = StateVariableFilter.fill response gains start (ReadOnlySpan<float32> signal) (Span<float32> fixedTarget)
                    let movingTarget, _, movingNext = runBlock response quality start constant signal
                    same (patternsOf fixedTarget) (patternsOf movingTarget)
                    same (statePatterns fixedNext) (statePatterns movingNext)

/// <summary>
/// The held cut-off is, by hand: positive zero for a not-a-number, a zero of either sign and anything below; the value itself up to 0.45; 0.45 above.
/// </summary>
/// <remarks>
/// No bound: the expected patterns are written here, positive zero 0x00000000 and 0.45 as the float32 nearest, 0x3EE66666.
/// </remarks>
[<Fact>]
let ``the held cut-off is zero for anything not above zero and 0.45 for anything above it`` () =
    let zero = 0u
    let top = 0x3EE66666u
    same top (BitConverter.SingleToUInt32Bits highest)

    let cases =
        [
            Single.NaN, zero
            -0.0f, zero
            0.0f, zero
            -1.0f, zero
            Single.NegativeInfinity, zero
            -1.0e30f, zero
            -Single.Epsilon, zero
            Single.PositiveInfinity, top
            1.0e30f, top
            0.5f, top
            BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits highest + 1), top
            highest, top
            Single.Epsilon, BitConverter.SingleToUInt32Bits Single.Epsilon
            1.0e-10f, BitConverter.SingleToUInt32Bits 1.0e-10f
            0.25f, BitConverter.SingleToUInt32Bits 0.25f
            0.3f, BitConverter.SingleToUInt32Bits 0.3f
            BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits highest - 1), BitConverter.SingleToUInt32Bits(BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits highest - 1))
        ]

    for (fraction, expected) in cases do
        same expected (BitConverter.SingleToUInt32Bits(MovingStateVariableFilter.heldCutOff fraction))

/// <summary>
/// A cut-off block beyond the range gives the bits of the block at the edge it passed: above 0.45 or not a number as stated.
/// </summary>
/// <remarks>
/// No bound: bit for bit. Constant blocks of 512 on the stored noise: 0.5, plus infinity, 1e30 and the float32 above 0.45
/// give the bits of a block of 0.45; minus one, minus infinity, minus zero and a not-a-number give those of a block of
/// zero; for the three responses.
/// </remarks>
[<Fact>]
let ``a block beyond the range gives the bits of the block at the edge`` () =
    let signal = (rows 512 "signals/noise-512")[0] |> Array.map float32
    let above = BitConverter.Int32BitsToSingle(BitConverter.SingleToInt32Bits highest + 1)

    for response in responses do
        let atTop, _, topState = runBlock response 1.0 StateVariableFilter.initial (Array.create 512 highest) signal
        let atZero, _, zeroState = runBlock response 1.0 StateVariableFilter.initial (Array.create 512 0.0f) signal

        for beyond in [ 0.5f; Single.PositiveInfinity; 1.0e30f; above ] do
            let produced, _, state = runBlock response 1.0 StateVariableFilter.initial (Array.create 512 beyond) signal
            same (patternsOf atTop) (patternsOf produced)
            same (statePatterns topState) (statePatterns state)

        for beyond in [ -1.0f; Single.NegativeInfinity; -0.0f; Single.NaN ] do
            let produced, _, state = runBlock response 1.0 StateVariableFilter.initial (Array.create 512 beyond) signal
            same (patternsOf atZero) (patternsOf produced)
            same (statePatterns zeroState) (statePatterns state)

/// <summary>
/// A not-a-number cut-off is held at zero: the high-pass is the input, the other two outputs are silent and the state is untouched.
/// </summary>
/// <remarks>
/// Worked out by hand: at a held cut-off of zero the warp is zero, the first weight is one, the other two are zero, so each
/// integrator keeps its state and the high-pass is the input minus a damping times a band that stays zero.
/// </remarks>
[<Fact>]
let ``a not-a-number cut-off gives the lowest cut-off whatever the input`` () =
    let signal = (rows 512 "signals/sweep-512")[0] |> Array.map float32
    let nan = Array.create 512 Single.NaN

    let high, _, highState = runBlock HighPassOutput 1.0 StateVariableFilter.initial nan signal
    same (patternsOf signal) (patternsOf high)
    same (0u, 0u) (statePatterns highState)

    for response in [ LowPassOutput; BandPassOutput ] do
        let silent, _, state = runBlock response 1.0 StateVariableFilter.initial nan signal
        same (Array.zeroCreate 512) (patternsOf silent)
        same (0u, 0u) (statePatterns state)

let private lengthsToTry = [ 0; 1; 2; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 70 ]

/// <summary>
/// After a call the scratch holds the warp of each sample, the tangent of the held cut-off, and nothing beyond the block is touched.
/// </summary>
/// <remarks>
/// No bound: bit for bit against `Tangent.number (heldCutOff q)`, the scalar form, on slices of the edge block from
/// several offsets (the offsets around every special value of the edge block, so that a not-a-number, the infinities, minus zero, 1e30 and the two values at 0.45 fall at every lane of four), for every pinned length
/// around the lane width of four; a scratch block longer than the block keeps its sentinel, and the cut-off block is not
/// changed.
/// </remarks>
[<Fact>]
let ``the scratch holds the warp of every sample and the cut-off block is not changed`` () =
    let edges = edgeFractions ()

    let aroundSpecials = [ for special in 0..256..1792 do for back in 0..3 -> max 0 (special - back) ]

    for offset in [ 0; 1; 2; 3; 250; 253; 254; 255; 256; 1000 ] @ aroundSpecials do
        for length in lengthsToTry do
            let cutOffs = edges[offset .. offset + length - 1]
            let before = patternsOf cutOffs
            let scratch = Array.create (length + 3) -77.0f
            let target = Array.create length -99.0f
            let source = edgeNoise[offset .. offset + length - 1]

            MovingStateVariableFilter.fill LowPassOutput (dampingOf 1.0) StateVariableFilter.initial (ReadOnlySpan<float32> cutOffs) (Span<float32> scratch) (ReadOnlySpan<float32> source) (Span<float32> target)
            |> ignore

            let expected = cutOffs |> Array.map (MovingStateVariableFilter.heldCutOff >> Tangent.number)
            same (patternsOf expected) (patternsOf scratch[0 .. length - 1])
            same [| for _ in 1..3 -> BitConverter.SingleToUInt32Bits -77.0f |] (patternsOf scratch[length..])
            same before (patternsOf cutOffs)

/// <summary>
/// The scalar form of the held warp is its lane form bit for bit, on every special value at every lane.
/// </summary>
/// <remarks>
/// No bound: bit for bit. The edge block cut at the offsets around every special value and at the pinned lengths is
/// passed through `mapNumbers` (the scalar form) and through `mapLanes` (four lanes with the tail) of the same body.
/// </remarks>
[<Fact>]
let ``the scalar form of the held warp is the lane form bit for bit`` () =
    let edges = edgeFractions ()
    let aroundSpecials = [ for special in 0..256..1792 do for back in 0..3 -> max 0 (special - back) ]

    for offset in [ 0; 1; 2; 3 ] @ aroundSpecials do
        for length in lengthsToTry do
            let block = edges[offset .. offset + length - 1]
            let byNumbers = Array.create length -99.0f
            let byLanes = Array.create length -99.0f
            BlockApplication.mapNumbers MovingStateVariableFilter.HeldWarp (ReadOnlySpan<float32> block) (Span<float32> byNumbers)
            BlockApplication.mapLanes MovingStateVariableFilter.HeldWarp (ReadOnlySpan<float32> block) (Span<float32> byLanes)
            same (patternsOf byNumbers) (patternsOf byLanes)

/// <summary>
/// As many samples are processed as the shortest of the four blocks holds, and nothing is written beyond it.
/// </summary>
/// <remarks>
/// No bound: bit for bit against the run over the first sixty samples alone; each of the four blocks is the shortest once.
/// </remarks>
[<Fact>]
let ``as many samples are processed as the shortest block holds`` () =
    let cutOffs = Array.init 100 (fun index -> float32 index / 250.0f)
    let source = edgeNoise[0..99]
    let expected, _, expectedState = runBlock LowPassOutput 2.0 StateVariableFilter.initial cutOffs[0..59] source[0..59]

    for shortest in 0..3 do
        let lengthOf position = if position = shortest then 60 else 100
        let target = Array.create (lengthOf 3) -99.0f
        let scratch = Array.create (lengthOf 1) -77.0f

        let next =
            MovingStateVariableFilter.fill LowPassOutput (dampingOf 2.0) StateVariableFilter.initial (ReadOnlySpan<float32>(cutOffs, 0, lengthOf 0)) (Span<float32> scratch) (ReadOnlySpan<float32>(source, 0, lengthOf 2)) (Span<float32> target)

        same (patternsOf expected) (patternsOf target[0..59])
        same (statePatterns expectedState) (statePatterns next)
        same (Array.create (lengthOf 3 - 60) (BitConverter.SingleToUInt32Bits -99.0f)) (patternsOf target[60..])
        same (Array.create (lengthOf 1 - 60) (BitConverter.SingleToUInt32Bits -77.0f)) (patternsOf scratch[60..])

/// <summary>
/// The target may be the source: the answer is the same bits.
/// </summary>
/// <remarks>
/// No bound: bit for bit, on the ramp and on the edges, for the three responses.
/// </remarks>
[<Fact>]
let ``the target may be the source`` () =
    let rampCutOffs = Array.init signalLength (fractionAt RampUp)

    for (cutOffs, signal, quality) in [ rampCutOffs, rampNoise, rampQuality; edgeFractions (), edgeNoise, edgeQuality ] do
        for response in responses do
            let separate, _, final = runBlock response quality StateVariableFilter.initial cutOffs signal
            let inPlace = Array.copy signal
            let scratch = Array.zeroCreate (Array.length signal)

            let next =
                MovingStateVariableFilter.fill response (dampingOf quality) StateVariableFilter.initial (ReadOnlySpan<float32> cutOffs) (Span<float32> scratch) (ReadOnlySpan<float32> inPlace) (Span<float32> inPlace)

            same (patternsOf separate) (patternsOf inPlace)
            same (statePatterns final) (statePatterns next)

/// <summary>
/// The quality is checked as the fixed filter checks it, and the damping is the fixed filter's, bit for bit.
/// </summary>
/// <remarks>
/// No bound: bit for bit against the damping of `StateVariableFilter.gains` at 1000 Hz for eight qualities; the range is
/// from 0.001 to 1000 inclusive, and each refusal carries the quality and the two ends.
/// </remarks>
[<Fact>]
let ``the damping is checked and is the damping of the fixed filter`` () =
    for quality in [ BiquadCoefficients.leastQuality; 0.5; 0.7071067811865476; 1.0; 3.0; 10.0; 999.9; BiquadCoefficients.greatestQuality ] do
        match StateVariableFilter.gains fortyEight 1000.0 quality, StateVariableDamping.create quality with
        | Ok gains, Ok(StateVariableDamping.Damping damping) -> same (BitConverter.SingleToUInt32Bits gains.Damping) (BitConverter.SingleToUInt32Bits damping)
        | other -> Assert.Fail $"a quality of {quality} gave %A{other}"

    for quality in [ 0.0; -1.0; Double.NaN; 1.0e300; Math.BitDecrement BiquadCoefficients.leastQuality; Math.BitIncrement BiquadCoefficients.greatestQuality ] do
        match StateVariableDamping.create quality with
        | Error [ QualityOutsideRange(_, least, greatest) ] -> same (BiquadCoefficients.leastQuality, BiquadCoefficients.greatestQuality) (least, greatest)
        | other -> Assert.Fail $"a quality of {quality} gave %A{other}"

/// <summary>
/// Any cut-off block, whatever it holds, gives finite outputs and a finite state on noise, and silence from rest stays silence.
/// </summary>
/// <remarks>
/// No bound: the filter is stable at every cut-off in its range and the cut-off is held in it. The generated blocks of 512
/// mix values from -1 to 1 with the special values (not-a-number, both infinities, minus zero, plus and minus 1e30).
/// </remarks>
[<Property(MaxTest = 300)>]
let ``any cut-off block gives finite outputs and silence stays silence`` () =
    let special = Gen.elements [ Single.NaN; Single.PositiveInfinity; Single.NegativeInfinity; -0.0f; 1.0e30f; -1.0e30f ]
    let ordinary = Gen.choose (-1000, 1000) |> Gen.map (fun thousandths -> float32 thousandths / 1000.0f)
    let value = Gen.frequency [ 3, ordinary; 1, special ]
    let signal = (rows 512 "signals/noise-512")[0] |> Array.map float32

    Prop.forAll (Arb.fromGen (Gen.arrayOfLength 512 value)) (fun cutOffs ->
        responses
        |> List.forall (fun response ->
            let produced, _, state = runBlock response 0.5 StateVariableFilter.initial cutOffs signal
            let silent, _, rest = runBlock response 0.5 StateVariableFilter.initial cutOffs (Array.zeroCreate 512)

            Array.forall Single.IsFinite produced
            && Single.IsFinite state.Integrator1
            && Single.IsFinite state.Integrator2
            && Array.forall (fun bits -> bits = 0u) (patternsOf silent)
            && statePatterns rest = (0u, 0u)))

/// <summary>
/// A call allocates nothing once its blocks exist: the scratch is lent, not made.
/// </summary>
/// <remarks>
/// No bound: the bytes the thread allocates over each reading of 200 calls on 2048 samples, the least of three after one
/// unread window of 200 calls, are exactly zero, for the three responses.
/// </remarks>
[<Fact>]
let ``a call allocates no memory once the blocks exist`` () =
    let cutOffs = edgeFractions ()
    let scratch = Array.zeroCreate edgeLength
    let target = Array.zeroCreate edgeLength
    let damping = dampingOf edgeQuality

    for response in responses do
        let call () =
            MovingStateVariableFilter.fill response damping StateVariableFilter.initial (ReadOnlySpan<float32> cutOffs) (Span<float32> scratch) (ReadOnlySpan<float32> edgeNoise) (Span<float32> target)
            |> ignore

        same 0L (bytesOverRuns 200 call)

let private spikeFigures =
    [
        RampUp, 100.0, 1.10e-5, 5.0e-8, 1.970e-5
        RampUp, 2000.0, 3.57e-3, 5.0e-6, 3.302e-6
        RampDown, 100.0, 3.04e-4, 5.0e-7, 1.970e-5
        RampDown, 2000.0, 7.02e-3, 5.0e-6, 3.351e-6
        Step, 100.0, 9.57e-2, 5.0e-5, 1.970e-5
        Step, 2000.0, 1.25e-2, 5.0e-5, 2.752e-6
    ]

/// <summary>
/// The largest absolute difference between two blocks.
/// </summary>
/// <param name="left">The first block.</param>
/// <param name="right">The second block.</param>
/// <returns>The largest distance.</returns>
let private widest left right =
    Array.map2 (fun first second -> abs (first - second)) left right |> Array.max

/// <summary>
/// The spike's figures against the continuous-time system are reproduced, and the engine is within its analysed bound of them.
/// </summary>
/// <remarks>
/// The spike (`docs/spikes/filters-under-ramps.md`, "Against the continuous-time system") printed, to three significant
/// digits, the largest difference of its double-precision trapezoidal low-pass from the continuous-time filter (the
/// fourth-order Runge-Kutta method at 32 steps per sample): 1.10e-5, 3.57e-3, 3.04e-4, 7.02e-3, 9.57e-2 and 1.25e-2 for
/// the ramp up, the ramp down and the step on a sine of 100 Hz and of 2 kHz. Three claims, each with its bound written
/// before the run. (A) The double-precision mirror written here reproduces each figure within half a unit of the last
/// digit printed (5e-8, 5e-6, 5e-7, 5e-6, 5e-5 and 5e-5): it is the same recursion and the same system, so a larger
/// difference is a defect of the mirror. (B) The engine's low-pass (float32, the engine's tangent, the held cut-off, the
/// quality 1/sqrt 2) is within the analysed bound of the mirror: 1.970e-5 for the sine of 100 Hz in every movement, and
/// 3.302e-6, 3.351e-6 and 2.752e-6 for the sine of 2 kHz in the ramp up, the ramp down and the step. The bounds are first
/// order and come from `python tools/hashes/filter_hashes.py bounds-moving`, written before the first run: each of the ten
/// operations that reach the low-pass is rounded once, 2^-24 of the magnitude it takes (the input's narrowing is added to
/// the first), the three weights carry their relative errors (the tangent kernel's 3.84 units, the narrowing of the
/// cut-off and the damping, at the worst cut-off of 200 to 8000 Hz) at their products, and each injection is propagated by
/// the time-varying double-precision recursion to every later output (all the samples of one operation side by side) and
/// the absolute responses summed; the largest sum is taken, with one per cent for the second order. (C) The engine's figure
/// is within half a unit of the printed one plus the bound of (B). The bound of the 100 Hz rows is no tighter than the
/// first two figures themselves (1.1e-5 against 1.97e-5), so for them (C) only excludes a gross defect; (A) and (B) carry
/// the proof.
/// </remarks>
[<Fact>]
let ``the spike's figures against the continuous system are reproduced and the engine is within its bound`` () =
    let quality = 1.0 / Math.Sqrt 2.0
    let damping = 1.0 / quality

    for (movement, hertz, printed, half, bound) in spikeFigures do
        let truth = continuousLowPass movement hertz damping
        let samples = Array.init signalLength (fun index -> sineAt hertz (float index))
        let mirror = doubleLowPass movement damping samples
        let mirrorFigure = widest truth mirror

        if not (abs (mirrorFigure - printed) <= half) then
            Assert.Fail $"{movement} {hertz} Hz: the mirror's figure {mirrorFigure} is not within {half} of the printed {printed}"

        let cutOffs = Array.init signalLength (fractionAt movement)
        let engine, _, _ = runBlock LowPassOutput quality StateVariableFilter.initial cutOffs (Array.map float32 samples)
        let engineWide = Array.map float engine

        let distance = widest engineWide mirror

        if not (distance <= bound) then
            Assert.Fail $"{movement} {hertz} Hz: the engine is {distance} from the mirror, above its bound {bound}"

        let engineFigure = widest truth engineWide

        if not (abs (engineFigure - printed) <= half + bound) then
            Assert.Fail $"{movement} {hertz} Hz: the engine's figure {engineFigure} is not within {half + bound} of the printed {printed}"
