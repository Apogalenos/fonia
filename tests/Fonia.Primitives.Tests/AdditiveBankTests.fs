module Fonia.Primitives.Tests.AdditiveBankTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.StoredVectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The two forms of filling a block.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37 ]

let private unit' = Math.Pow(2.0, -23.0)

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// The rate of a number of hertz.
/// </summary>
/// <param name="hertz">The hertz, positive.</param>
/// <returns>The rate.</returns>
let private rateOf hertz =
    match SampleRate.create hertz with
    | Ok rate -> rate
    | Error error -> failwith $"a rate of the test is refused: %A{error}"

/// <summary>
/// A ramp that must be valid.
/// </summary>
/// <param name="startSample">The clock of the start.</param>
/// <param name="startValue">The value at the start.</param>
/// <param name="endSample">The clock of the end.</param>
/// <param name="endValue">The value at the end.</param>
/// <returns>The ramp.</returns>
let private rampOf startSample startValue endSample endValue =
    match Ramp.create (startSample * 1L<sample>) startValue (endSample * 1L<sample>) endValue with
    | Ok ramp -> ramp
    | Error error -> failwith $"a ramp of the test is refused: %A{error}"

/// <summary>
/// A partial at a steady frequency and a constant level.
/// </summary>
/// <param name="frequency">The frequency in hertz.</param>
/// <param name="level">The level.</param>
/// <param name="start">The start phase in steps.</param>
/// <returns>The partial.</returns>
let private steady frequency level start =
    { Frequency = Steady(frequency * 1.0<hertz>)
      Level = Constant level
      StartPhase = Phase.ofSteps start }

/// <summary>
/// A block of a bank by one of the two forms, with fresh scratch blocks.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="bank">The bank.</param>
/// <param name="phases">The state: the phases at the first sample.</param>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block and the phases after it.</returns>
let private blockOf form bank phases clock length =
    let target = Array.create length -99.0f
    let sines = Array.create length -77.0f
    let levels = Array.create length -88.0f

    let next =
        match form with
        | ByNumbers -> AdditiveBank.fillNumbers bank phases (clock * 1L<sample>) (Span<float32> sines) (Span<float32> levels) (Span<float32> target)
        | ByLanes -> AdditiveBank.fillLanes bank phases (clock * 1L<sample>) (Span<float32> sines) (Span<float32> levels) (Span<float32> target)

    target, next

/// <summary>
/// The bound on any sample of a sum of partials of the levels given, analysed before the test is run. Each term is a sine
/// within 2.4 units in the last place of the true sine of the integer phase (at most 2.4 times 2 to the power -23 of a
/// value no larger than one, P1.S08), times a level that is the float32 nearest the wanted amplitude (relative error at most
/// 2 to the power -24), the product rounded once (at most 2 to the power -24 of the term): 3.4 times 2 to the power -23 of the
/// amplitude. The sum is the left fold of the order written in the kernel's remarks: the first term is added to zero and is
/// exact, and each of the later ones rounds the running sum once, at most 2 to the power -24 of its magnitude, which is at
/// most the sum of the amplitudes so far. Second order terms are below 5e-5 of the whole for the largest bank here and
/// are covered by the factor 1.001. The reference's own error and the reference sum's are below 1e-12.
/// </summary>
/// <param name="amplitudes">The amplitudes of the partials, in the order of the sum.</param>
/// <returns>The largest error of any sample.</returns>
let private sumBound amplitudes =
    let partials = amplitudes |> List.sumBy (fun amplitude -> 3.4 * unit' * abs amplitude)
    let running = amplitudes |> List.scan (fun total amplitude -> total + abs amplitude) 0.0 |> List.tail |> List.tail
    1.001 * (partials + Math.Pow(2.0, -24.0) * List.sum running) + 1e-12

/// <summary>
/// The worst distance of a block from the stored values, in units of a bound.
/// </summary>
/// <param name="bound">The largest distance allowed.</param>
/// <param name="block">The block.</param>
/// <param name="stored">The stored values, one for each sample.</param>
/// <returns>The largest ratio of a distance to the bound, and its index.</returns>
let private worstRatio bound block stored =
    Array.zip block stored |> Array.mapi (fun index (made, wanted) -> abs (float made - wanted) / bound, index) |> Array.max

/// <summary>
/// The stored additive sums are matched within the analysed bound by both forms: the table of partials gives the bank, the
/// stored sum the reference, at 8 partials of 48000 Hz and 20 partials of 44101 Hz of alternating start phase.
/// </summary>
[<Fact>]
let ``the bank is within the analysed bound of the stored additive sums`` () =
    for name in [ "a"; "b" ] do
        let partials = rows 4 $"oscillators/additive-{name}-partials"
        let stored = rows 2 $"oscillators/additive-{name}" |> Array.map (fun row -> row[1])
        let rate = rateOf (int (Array.item 3 partials[0]))

        let bank =
            { Rate = rate
              Partials = [ for row in partials -> steady row[0] (float32 row[1]) (uint32 row[2]) ] }

        let bound = sumBound [ for row in partials -> row[1] ]

        for form in [ ByNumbers; ByLanes ] do
            let block, _ = blockOf form bank [] 0L stored.Length
            let ratio, index = worstRatio bound block stored
            Assert.True(ratio <= 1.0, $"additive {name}: {ratio} of the bound at sample {index}")

/// <summary>
/// The bank of the harmonics of a stored saw: the harmonic k at the increment k times the saw's, at the level of minus two
/// over pi k, from the start phase k times the vector's first, up to some harmonics beyond the last below half the rate.
/// </summary>
/// <param name="rate">The rate.</param>
/// <param name="increment">The saw's increment.</param>
/// <param name="first">The saw's phase at its first sample.</param>
/// <param name="beyond">How many harmonics past the last audible one to put in the bank.</param>
/// <returns>The bank and the amplitudes of the harmonics that are audible.</returns>
let private sawBank rate increment first beyond =
    let last = int ((pown 2L 31 - 1L) / increment)
    let hertz = float rate / 4294967296.0

    let partial harmonic =
        steady (float (int64 harmonic * increment) * hertz) (float32 (-(2.0 / Math.PI) / float harmonic)) (uint32 ((int64 harmonic * first) % 4294967296L))

    { Rate = rateOf rate
      Partials = [ for harmonic in 1 .. last + beyond -> partial harmonic ] },
    [ for harmonic in 1..last -> 2.0 / Math.PI / float harmonic ]

let private sawVectors =
    [ for rate in [ 44100; 48000; 96000 ] do
          for kind in [ "divisor"; "incommensurate" ] do
              for target in [ 110; 1000; 4000; 8000 ] do
                  let table = rows 3 $"shapes/saw/{rate}/{kind}-{target}"
                  let head = table[0]
                  yield $"{rate}/{kind}-{target}", rate, int64 (Array.item 1 head), int64 (Array.item 0 head), Array.map (Array.item 2) table ]

/// <summary>
/// With the levels of minus two over pi k the bank is the stored saw: the additive sum truncated below half the rate, at an
/// exact-divisor pitch and at an incommensurate one, within the same kind of bound, with some harmonics beyond the limit in
/// the bank that must contribute nothing.
/// </summary>
[<Fact>]
let ``the bank of harmonics is the stored saw within the analysed bound`` () =
    same 24 sawVectors.Length

    for name, rate, increment, first, stored in sawVectors do
        let bank, amplitudes = sawBank rate increment first 3
        let bound = sumBound amplitudes

        for form in [ ByNumbers; ByLanes ] do
            let block, _ = blockOf form bank [] 0L stored.Length
            let ratio, index = worstRatio bound block stored
            Assert.True(ratio <= 1.0, $"saw {name}: {ratio} of the bound at sample {index}")

/// <summary>
/// Planted wrong answers on the saw: the sign of the sum flipped, a middle harmonic left out, and a harmonic at
/// half the rate or beyond let through (the bank's own rule is that it is silent, so the plant adds it by hand). The same
/// bound refuses each.
/// </summary>
[<Fact>]
let ``the saw check refuses a flipped sign, a missing harmonic and an extra one`` () =
    let name, rate, increment, first, stored = sawVectors |> List.find (fun (name, _, _, _, _) -> name = "44100/divisor-1000")
    let bank, amplitudes = sawBank rate increment first 3
    let bound = sumBound amplitudes
    let block, _ = blockOf ByLanes bank [] 0L stored.Length
    same true (fst (worstRatio bound block stored) <= 1.0)
    same true (fst (worstRatio bound (Array.map (fun value -> -value) block) stored) > 1.0)

    let without = { bank with Partials = bank.Partials |> List.indexed |> List.filter (fun (index, _) -> index <> amplitudes.Length / 2) |> List.map snd }
    let missing, _ = blockOf ByLanes without [] 0L stored.Length
    same true (fst (worstRatio bound missing stored) > 1.0)

    let extra = steady (float (int64 (amplitudes.Length + 1) * increment) * float rate / 4294967296.0 * 0.9) (float32 (-(2.0 / Math.PI) / float (amplitudes.Length + 1))) 0u
    let letThrough, _ = blockOf ByLanes { bank with Partials = [ extra ] } [] 0L stored.Length
    same true (Array.exists (fun value -> value <> 0.0f) letThrough)
    same true (fst (worstRatio bound (Array.map2 (+) block letThrough) stored) > 1.0)
    same true (name = "44100/divisor-1000")

/// <summary>
/// The sum of a bank is the left fold, in the order of the partials, of the blocks the partials give alone: the first is added
/// to positive zero, each later one is added to the running sum by one float32 addition per sample. The bits are those of a
/// fold written by hand.
/// </summary>
[<Fact>]
let ``the sum is the left fold of the partials in their order`` () =
    let partials = [ for harmonic in 1..30 -> steady (float harmonic * 1000.25) (float32 (1.0 / float harmonic)) (if harmonic % 2 = 0 then 0x80000000u else 0u) ]
    let bank = { Rate = rateOf 48000; Partials = partials }
    let alone partial = fst (blockOf ByLanes { bank with Partials = [ partial ] } [] 37L 513)
    let fold order = order |> List.map alone |> List.fold (fun total block -> Array.map2 (+) total block) (Array.zeroCreate 513)

    for form in [ ByNumbers; ByLanes ] do
        same (patternsOf (fold partials)) (patternsOf (fst (blockOf form bank [] 37L 513)))

    same false (patternsOf (fold partials) = patternsOf (fold (List.rev partials)))

/// <summary>
/// A planted wrong answer: the same blocks added in a balanced tree, which is another sum with other bits. The left fold's
/// check refuses it.
/// </summary>
[<Fact>]
let ``the fold check refuses a sum in a balanced tree`` () =
    let partials = [ for harmonic in 1..30 -> steady (float harmonic * 1000.25) (float32 (1.0 / float harmonic)) 0u ]
    let bank = { Rate = rateOf 48000; Partials = partials }
    let blocks = partials |> List.map (fun partial -> fst (blockOf ByLanes { bank with Partials = [ partial ] } [] 37L 513))

    let rec tree =
        function
        | [ only ] -> only
        | many ->
            let half = List.length many / 2
            Array.map2 (+) (tree (List.take half many)) (tree (List.skip half many))

    same false (patternsOf (tree blocks) = patternsOf (fst (blockOf ByLanes bank [] 37L 513)))

/// <summary>
/// A partial at exactly half the rate, above it, at a negative frequency of that size, or with no meaning contributes
/// exactly zero, and one just below half the rate does not.
/// </summary>
[<Fact>]
let ``a partial at or above half the rate contributes exactly zero`` () =
    let rate = rateOf 48000
    let sound frequency = { Rate = rate; Partials = [ steady frequency 1.0f 0x10000000u ] }

    for frequency in [ 24000.0; 24000.5; 30000.0; 47999.0; 48000.0; 1e9; -24000.0; -30000.0; Double.NaN; Double.PositiveInfinity ] do
        for form in [ ByNumbers; ByLanes ] do
            same (Array.create 20 0u) (patternsOf (fst (blockOf form (sound frequency) [] 0L 20)))

    for frequency in [ 23999.5; -23999.5; 1.0; 0.0 ] do
        same true (fst (blockOf ByLanes (sound frequency) [] 0L 20) |> Array.exists (fun value -> value <> 0.0f))

/// <summary>
/// A partial that sweeps across half the rate steps: its terms are present up to the last sample whose frequency is below
/// the limit and exactly zero from the next, while its phase goes on as the oscillator carries it, at the increments of the
/// frequencies it had.
/// </summary>
[<Fact>]
let ``a partial that sweeps across half the rate steps to zero and its phase goes on`` () =
    let rate = rateOf 44101
    let sweep = rampOf 0L 20000.0 1000L 30000.0

    let bank =
        { Rate = rate
          Partials =
            [ { Frequency = Sweeping sweep
                Level = Constant 1.0f
                StartPhase = Phase.ofSteps 0x12345678u } ] }

    for form in [ ByNumbers; ByLanes ] do
        let block, next = blockOf form bank [] 0L 400
        same true (block[.. 205] |> Array.forall (fun value -> value <> 0.0f))
        same (Array.create 194 0u) (patternsOf block[206..])

        let steps =
            [ for index in 0..399 ->
                  let (Phase.Phase steps) = PhaseIncrement.ofFrequency rate (Ramp.valueAt sweep (int64 index * 1L<sample>) * 1.0<hertz>)
                  steps ]
            |> List.fold (+) 0x12345678u

        same [ Phase.ofSteps steps ] next

/// <summary>
/// The state: no phases is every partial at its start phase, a shorter list starts the missing partials from theirs, the
/// empty bank is silence with no state, and the phases returned are the start plus the length times the increment.
/// </summary>
[<Fact>]
let ``the state is the phases of the partials and a missing one is the start phase`` () =
    let bank = { Rate = rateOf 48000; Partials = [ steady 440.0 1.0f 0x10000000u; steady 1000.0 0.5f 0u; steady -300.0 0.25f 0x80000000u ] }
    same [ for partial in bank.Partials -> partial.StartPhase ] (AdditiveBank.startPhases bank)

    for form in [ ByNumbers; ByLanes ] do
        let whole, wholeEnd = blockOf form bank (AdditiveBank.startPhases bank) 0L 37
        let fromNothing, nothingEnd = blockOf form bank [] 0L 37
        same (patternsOf whole) (patternsOf fromNothing)
        same wholeEnd nothingEnd
        let increment hertz = (let (Phase.Phase steps) = PhaseIncrement.ofFrequency (rateOf 48000) (hertz * 1.0<hertz>) in steps)
        same [ for hertz, start in [ 440.0, 0x10000000u; 1000.0, 0u; -300.0, 0x80000000u ] -> Phase.ofSteps (start + 37u * increment hertz) ] wholeEnd

        let partly, partlyEnd = blockOf form bank [ Phase.ofSteps 0x10000000u ] 0L 37
        same (patternsOf whole) (patternsOf partly)
        same wholeEnd partlyEnd

        let empty, emptyEnd = blockOf form { bank with Partials = [] } [ Phase.zero ] 0L 9
        same (Array.create 9 0u) (patternsOf empty)
        same List.empty<Phase> emptyEnd

/// <summary>
/// A moving level is the sine times the ramp's value at the clock of each sample, rounded once to single precision, and a
/// negative level is the sine of the opposite sign, bit for bit.
/// </summary>
[<Fact>]
let ``a moving level multiplies the sine by the ramp at each clock`` () =
    let rate = rateOf 48000
    let level = rampOf 20L 0.0 120L 1.0

    let alone level =
        { Rate = rate
          Partials =
            [ { Frequency = Steady 700.0<hertz>
                Level = level
                StartPhase = Phase.zero } ] }

    for form in [ ByNumbers; ByLanes ] do
        let unit', _ = blockOf form (alone (Constant 1.0f)) [] 5L 150
        let moved, _ = blockOf form (alone (Moving level)) [] 5L 150
        let expected = Array.mapi (fun index sine -> sine * float32 (Ramp.valueAt level ((5L + int64 index) * 1L<sample>))) unit'
        same (patternsOf expected) (patternsOf moved)
        let negative, _ = blockOf form (alone (Constant -1.0f)) [] 5L 150
        same (patternsOf (Array.map (fun value -> 0.0f + -value) unit')) (patternsOf negative)

/// <summary>
/// The vector form equals the scalar form bit for bit, on every pinned length, for a bank of steady, sweeping and moving
/// partials of both signs.
/// </summary>
[<Fact>]
let ``both forms agree on every pinned length`` () =
    let bank =
        { Rate = rateOf 44101
          Partials =
            [ steady 440.0 1.0f 0u
              steady 21000.0 -0.5f 0x30000000u
              { Frequency = Sweeping(rampOf 3L 100.0 30L 23000.0)
                Level = Moving(rampOf 0L 1.0 40L 0.0)
                StartPhase = Phase.ofSteps 77u }
              steady 25000.0 1.0f 0u ] }

    for length in lengths do
        let numbers, numbersEnd = blockOf ByNumbers bank [] 11L length
        let lanes, lanesEnd = blockOf ByLanes bank [] 11L length
        same (patternsOf numbers) (patternsOf lanes)
        same numbersEnd lanesEnd

/// <summary>
/// A bank rendered in blocks cut anywhere, the phases carried from one block to the next and the clock advanced, gives the
/// same bits and the same final phases as the whole, in both forms.
/// </summary>
[<Property(MaxTest = 500)>]
let ``blocks cut anywhere give the same bits and the same phases as the whole`` () =
    let bank =
        { Rate = rateOf 44101
          Partials =
            [ steady 440.0 1.0f 0u
              steady 21000.0 -0.5f 0x30000000u
              { Frequency = Sweeping(rampOf 3L 100.0 300L 23000.0)
                Level = Moving(rampOf 0L 1.0 400L 0.0)
                StartPhase = Phase.ofSteps 77u } ] }

    let cases = Gen.zip (Gen.choose (0, 200)) (Gen.listOf (Gen.choose (0, 40))) |> Arb.fromGen

    Prop.forAll cases (fun (length, cuts) ->
        [ ByNumbers; ByLanes ]
        |> List.forall (fun form ->
            let whole, wholeEnd = blockOf form bank [] 0L length

            let sizes = cuts |> List.scan (fun start size -> min length (start + size)) 0 |> List.pairwise |> List.map (fun (start, finish) -> finish - start)
            let sizes = sizes @ [ length - List.sum sizes ]

            let pieces, last, _ =
                sizes
                |> List.fold
                    (fun (done', phases, clock) size ->
                        let block, next = blockOf form bank phases clock size
                        done' @ [ block ], next, clock + int64 size)
                    ([], [], 0L)

            patternsOf whole = patternsOf (Array.concat pieces) && (length = 0 || wholeEnd = last)))

/// <summary>
/// A planted wrong answer: every block begins its partials over from their start phases, forgetting the state. The cut check
/// refuses it.
/// </summary>
[<Fact>]
let ``the cut check refuses a bank that forgets its phases`` () =
    let bank = { Rate = rateOf 48000; Partials = [ steady 440.0 1.0f 0u; steady 1001.0 0.5f 0u ] }
    let whole, _ = blockOf ByLanes bank [] 0L 40
    let first, _ = blockOf ByLanes bank [] 0L 20
    let second, _ = blockOf ByLanes bank [] 20L 20
    same false (patternsOf whole = patternsOf (Array.append first second))
    let firstHalf, next = blockOf ByLanes bank [] 0L 20
    let secondHalf, _ = blockOf ByLanes bank next 20L 20
    same (patternsOf whole) (patternsOf (Array.append firstHalf secondHalf))
