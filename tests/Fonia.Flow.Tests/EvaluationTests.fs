module Fonia.Flow.Tests.EvaluationTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport
open Fonia.Flow.Tests.ExpressionGenerators
open Fonia.Flow.Tests.Meaning

let private vibratoOnAGlide =
    Modulated(move 220.0 440.0 1.0 Ease.smooth, TwoToThe(Scaled(Sine(level 5.0, n 1.0), n 50.0), n 1200.0))

let private edgeLegs =
    [ 0.0; 1200.0; -1200.0; 2400.0; 600.0; -600.0; nan; infinity; -infinity; 153599.0; 153600.0; -151200.0; -151201.0; 1e300; -1e300 ]
    |> List.map (fun cents -> legOf (level cents) 0.001)

let private storedCases =
    [ "constant", level 3.0, 48000, 0L, 0L, 300
      "linear-move", move 250.0 5000.0 1.2 Ease.linear, 44100, 0L, 0L, 60000
      "smooth-move-late-block", move 250.0 5000.0 1.2 Ease.smooth, 48000, 0L, 57000L, 2000
      "cubic-both-held-before-start", move 0.1 0.3 0.5 Ease.cubicInOut, 96000, 5L, 0L, 70000
      "steps-move", move -1.0 1.0 0.25 (stepsOf 7), 44100, 0L, 0L, 12000
      "steady-sine", Sine(level 0.25, n 1.0), 48000, 0L, 100000L, 5000
      "negative-sine", Sine(level -440.0, n 0.5), 44100, 0L, 0L, 3000
      "modulated-clamped",
      Clamp(n -0.5, n 0.75, Modulated(move 0.0 2.0 0.1 Ease.smooth, Sine(level 3.0, n 1.0))),
      48000, 0L, 0L, 6000
      "morph-between-moves",
      Morph(move 0.0 1.0 0.1 Ease.linear, level 10.0, move 20.0 40.0 0.1 Ease.smooth),
      44100, 0L, 0L, 6000
      "morph-selects-a-side-exactly",
      Morph(move -1.0 2.0 0.05 Ease.linear, level 5.0, level nan),
      48000, 0L, 0L, 3000
      "thirds-at-44101",
      Sequence(
          [ legOf (move 0.0 1.0 1.0 Ease.linear) (1.0 / 3.0)
            legOf (level 2.0) (1.0 / 3.0)
            legOf (move 3.0 4.0 0.2 Ease.smooth) (1.0 / 3.0) ],
          level 9.0
      ),
      44101, 0L, 0L, 50000
      "leg-shorter-than-a-sample",
      Sequence([ legOf (level 1.0) 0.00001; legOf (move 5.0 6.0 0.01 Ease.linear) 0.01 ], level 7.0),
      44100, 0L, 0L, 1000
      "brief-without-the-sine-kernel",
      Add(Scaled(Sine(level 0.25, n 1.0), n 120.0), move 250.0 5000.0 1.2 Ease.smooth),
      48000, 0L, 40000L, 6000
      "nested-sequence-at-a-half-sample",
      Sequence([ legOf (level 1.0) 0.125 ], Sequence([ legOf (level 2.0) 0.125 ], level 3.0)),
      100, 0L, 0L, 40
      "twotothe-constant-folded", TwoToThe(level 600.0, n 1200.0), 48000, 0L, 0L, 300
      "twotothe-vibrato-on-a-glide", vibratoOnAGlide, 48000, 0L, 0L, 20000
      "twotothe-octaves-move", TwoToThe(move -2.0 2.0 0.5 Ease.linear, n 1.0), 44100, 0L, 0L, 30000
      "twotothe-semitones-steps", TwoToThe(move -24.0 24.0 0.25 (stepsOf 7), n 12.0), 44100, 0L, 0L, 12000
      "twotothe-edges", TwoToThe(Sequence(edgeLegs, level 300.0), n 1200.0), 4000, 0L, 0L, 80
      "twotothe-sweep-wide", TwoToThe(move -130.0 130.0 1.0 Ease.linear, n 1.0), 8000, 0L, 0L, 8000
      "twotothe-sweep-cents", TwoToThe(move -3600.0 3600.0 1.0 Ease.linear, n 1200.0), 8000, 0L, 0L, 8000
      "twotothe-late-block", vibratoOnAGlide, 48000, 0L, 30000L, 5000
      "twotothe-nested", TwoToThe(TwoToThe(move -1.0 1.0 0.1 Ease.linear, n 1.0), n 1.0), 48000, 0L, 0L, 6000 ]

/// <summary>
/// Each stored case, evaluated by the vector form and by the scalar one, hashes to what the independent evaluation in
/// Python hashed, and equals the flow's meaning written out in the test, bit for bit.
/// </summary>
[<Fact>]
let ``each stored flow evaluates to the hash the independent evaluation made and to its meaning`` () =
    same 23 storedCases.Length

    for name, flow, rate, start, first, length in storedCases do
        let plan = planOf rate flow
        let expected = storedHash $"flow-plan-{name}"
        same (expected, name) (hashOf (evaluated true 256 plan start first length), name)
        same (expected, name) (hashOf (evaluated false 256 plan start first length), name)
        same (expected, name) (hashOf (block (rateOf rate) flow start first length), name)

/// <summary>
/// A sequence whose last flow is a sequence, with durations that put an end at a half sample, is read as its normal form:
/// at 100 Hz the legs of 0.125 s end at 12.5 and 25 samples, so the joined sequence rounds the first end to 12 (halves to
/// even) and the second, from the exact sum, to 25, and sample 24 is in the second leg; the nested sequence read from its
/// own start would end its leg at 12 + 12 = 24 and give the last flow at sample 24. The plan, both forms, and the meaning
/// of the oracle (which normalises first) give the first; the meaning of the raw nested form gives the second.
/// </summary>
[<Fact>]
let ``a nested sequence at a half sample rounds its ends once from the exact sum`` () =
    let flow = Sequence([ legOf (level 1.0) 0.125 ], Sequence([ legOf (level 2.0) 0.125 ], level 3.0))
    let plan = planOf 100 flow

    let byHand =
        [| for sample in 0..39 ->
               match sample with
               | below when below < 12 -> 1.0f
               | below when below < 25 -> 2.0f
               | _ -> 3.0f |]

    same (patternsOf byHand) (patternsOf (evaluated true 64 plan 0L 0L 40))
    same (patternsOf byHand) (patternsOf (evaluated false 64 plan 0L 0L 40))
    same (patternsOf byHand) (patternsOf (block (rateOf 100) flow 0L 0L 40))
    same 2.0f (meaning (rateOf 100) (Sequences.normalise flow) 24L)
    same 3.0f (meaning (rateOf 100) flow 24L)

/// <summary>
/// The vector form equals the scalar one bit for bit at every block length that exercises a path: none, one, one less
/// and one more than each width, and a length that is a multiple of no width.
/// </summary>
[<Fact>]
let ``the vector form equals the scalar form at every block length`` () =
    for name, flow, rate, start, first, _ in storedCases do
        let plan = planOf rate flow

        for length in [ 0; 1; 3; 4; 5; 7; 8; 9; 127; 128; 129; 1001 ] do
            let vector = patternsOf (evaluated true 256 plan start first length)
            same (name, length, patternsOf (evaluated false 256 plan start first length)) (name, length, vector)
            same (name, length, patternsOf (block (rateOf rate) flow start first length)) (name, length, vector)

/// <summary>
/// A block longer than the scratch holds is done in stretches and gives the same bits as one whole stretch.
/// </summary>
[<Fact>]
let ``the size of the scratch does not change the bits`` () =
    for name, flow, rate, start, first, _ in storedCases do
        let plan = planOf rate flow
        let whole = patternsOf (evaluated true 2048 plan start first 1500)

        for capacity in [ 1; 3; 7; 256; 1499 ] do
            same (name, capacity, whole) (name, capacity, patternsOf (evaluated true capacity plan start first 1500))

/// <summary>
/// The join belongs to the later leg, once: at 100 samples a second a leg of three samples cuts a move of four, the next
/// leg starts at its own zero, and the last flow starts where the legs end. The values are written out by hand.
/// </summary>
[<Fact>]
let ``the join's sample belongs to the later leg and a leg is read from its own start`` () =
    let flow =
        Sequence([ legOf (move 0.0 10.0 0.04 Ease.linear) 0.03; legOf (move 100.0 200.0 0.02 Ease.linear) 0.02 ], level 7.0)

    let plan = planOf 100 flow
    let expected = [| 0.0f; 2.5f; 5.0f; 100.0f; 150.0f; 7.0f; 7.0f; 7.0f |]
    same expected (evaluated true 256 plan 0L 0L 8)
    same expected (evaluated false 256 plan 0L 0L 8)
    same expected.[3..] (evaluated true 256 plan 0L 3L 5)
    same [| 5.0f; 100.0f |] (evaluated true 256 plan 0L 2L 2)

/// <summary>
/// A move reaches its finish exactly at its last sample and keeps it: the values are written out by hand in float32.
/// </summary>
[<Fact>]
let ``a move is exact at both ends and keeps its finish`` () =
    let low = 0.1f
    let high = 0.3f
    let plan = planOf 100 (move 0.1 0.3 0.02 Ease.linear)
    same [| low; low + (high - low) * 0.5f; high; high; high |] (evaluated true 256 plan 0L 0L 5)
    same [| high |] (evaluated true 256 (planOf 100 (move 0.1 0.3 0.0 Ease.linear)) 0L 0L 1)

/// <summary>
/// A sample before the flow's start holds the value at the start.
/// </summary>
[<Fact>]
let ``a sample before the start holds the value at the start`` () =
    let plan = planOf 100 (move 10.0 20.0 0.04 Ease.linear)
    same [| 10.0f; 10.0f; 10.0f; 10.0f; 10.0f; 10.0f; 12.5f |] (evaluated true 256 plan 5L 0L 7)
    same [| 10.0f; 10.0f |] (evaluated true 256 plan 5L -3L 2)

/// <summary>
/// A morph by a weight at nought or below is the first flow, and at one or above the second, bit for bit, whatever the
/// other holds: a not-a-number, an infinity, the other sign of a zero.
/// </summary>
[<Fact>]
let ``a morph at nought and one selects a side exactly`` () =
    for other in [ nan; infinity; -infinity; -0.0 ] do
        for weight, side in [ 0.0, 5.0; -3.0, 5.0; -0.0, 5.0; 1.0, 6.0; 7.0, 6.0 ] do
            let flow = if weight <= 0.0 then Morph(level weight, level 5.0, level other) else Morph(level weight, level other, level 6.0)
            same [| float32 side; float32 side |] (evaluated true 256 (planOf 48000 flow) 0L 0L 2)

    same [| Single.PositiveInfinity |] (evaluated true 256 (planOf 48000 (Morph(move 0.0 1.0 0.001 Ease.linear, level 5.0, level infinity))) 0L 100L 1)
    same [| 0x7FC00000u |] (patternsOf (evaluated true 256 (planOf 48000 (Morph(move 0.0 1.0 1.0 Ease.linear, level 5.0, level nan))) 0L 24000L 1))

/// <summary>
/// A clamp is the comparison written out: below the low bound the low bound, above the high bound the high bound, a
/// not-a-number and a zero unchanged; bounds the wrong way round are what the comparisons give.
/// </summary>
[<Fact>]
let ``a clamp is the comparisons written out`` () =
    let at bounds value = (evaluated true 256 (planOf 48000 (Clamp(n (fst bounds), n (snd bounds), level value))) 0L 0L 1)[0]
    same -1.0f (at (-1.0, 1.0) -5.0)
    same 1.0f (at (-1.0, 1.0) 5.0)
    same 0.5f (at (-1.0, 1.0) 0.5)
    same (BitConverter.SingleToUInt32Bits -0.0f) (BitConverter.SingleToUInt32Bits (at (0.0, 1.0) -0.0))
    same (BitConverter.SingleToUInt32Bits canonicalNan) (BitConverter.SingleToUInt32Bits (at (0.0, 1.0) nan))
    same 2.0f (at (2.0, 1.0) 1.5)
    same 2.0f (at (2.0, 1.0) 0.5)

/// <summary>
/// A not-a-number leaves as the one canonical quiet not-a-number whatever payload and sign it had, and the sign of a
/// zero is kept.
/// </summary>
[<Fact>]
let ``a not-a-number leaves canonical and a zero keeps its sign`` () =
    let payload = BitConverter.UInt64BitsToDouble 0x7FF8000000000123UL
    let negative = BitConverter.UInt64BitsToDouble 0xFFF8000000000001UL

    for value in [ payload; negative; nan ] do
        same [| 0x7FC00000u |] (patternsOf (evaluated true 256 (planOf 48000 (level value)) 0L 0L 1))

    same [| 0x80000000u |] (patternsOf (evaluated true 256 (planOf 48000 (level -0.0)) 0L 0L 1))
    same [| 0x7FC00000u |] (patternsOf (evaluated false 256 (planOf 48000 (Add(level infinity, level -infinity))) 0L 0L 1))

/// <summary>
/// A fold gives the bits of the evaluation it replaces, the sign of a zero included: minus zero and minus zero make minus
/// zero, a minus zero held by a clamp stays minus zero, a minus zero times a positive is minus zero; a blend of minus zero with itself is plus zero, since minus zero plus the plus zero of a difference of equals is plus zero.
/// </summary>
[<Fact>]
let ``a fold keeps the sign of a zero`` () =
    let bitsOf flow = patternsOf (evaluated true 256 (planOf 48000 flow) 0L 0L 1)
    same [| 0x80000000u |] (bitsOf (Add(level -0.0, level -0.0)))
    same [| 0x00000000u |] (bitsOf (Add(level -0.0, level 0.0)))
    same [| 0x80000000u |] (bitsOf (Scaled(level -0.0, n 2.0)))
    same [| 0x80000000u |] (bitsOf (Clamp(n -1.0, n 1.0, level -0.0)))
    same [| 0x80000000u |] (bitsOf (Modulated(level 3.0, level -0.0)))
    same [| 0x00000000u |] (bitsOf (Morph(level 0.5, level -0.0, level -0.0)))

/// <summary>
/// A sine whose phase is not finite gives not a number, and a sine of a frequency of zero is zero.
/// </summary>
[<Fact>]
let ``a sine is not a number where its phase is not finite`` () =
    same [| 0x7FC00000u |] (patternsOf (evaluated true 256 (planOf 48000 (Sine(level infinity, n 1.0))) 0L 5L 1))
    same [| 0x7FC00000u |] (patternsOf (evaluated true 256 (planOf 48000 (Sine(level nan, n 1.0))) 0L 5L 1))
    same [| 0.0f; 0.0f |] (evaluated true 256 (planOf 48000 (Sine(level 0.0, n 1.0))) 0L 0L 2)

let private anyDuration = Gen.map Number.ofFloat (Gen.elements [ 0.0; -0.0; 0.0001; 0.002; 0.01; 1.0 / 3.0; 0.05 ])

/// <summary>
/// A flow of at most the given depth that has a plan at any rate: any value, a sine of a steady frequency, any ease, legs
/// of short durations; the values are the awkward floats, not-a-number, the infinities and both zeros among them.
/// </summary>
/// <param name="depth">The greatest depth.</param>
/// <returns>The generator.</returns>
let rec private flowOf depth =
    let leaf =
        Gen.oneof
            [ Gen.map Constant anyNumber
              Gen.map Constant anyNumber
              Gen.map4 (fun a b c e -> Move(a, b, c, e)) anyNumber anyNumber anyDuration anyEase
              Gen.map2 (fun frequency amplitude -> Sine(Constant frequency, amplitude)) anyNumber anyNumber ]

    match depth with
    | 0 -> leaf
    | _ ->
        let inner = flowOf (depth - 1)
        let stretch = Gen.map2 (fun flow duration -> { StretchFlow = flow; StretchDuration = duration }) inner anyDuration

        Gen.frequency
            [ 3, leaf
              1, Gen.map2 (fun first second -> Add(first, second)) inner inner
              1, Gen.map2 (fun flow gain -> Modulated(flow, gain)) inner inner
              1, Gen.map2 (fun shape amount -> Scaled(shape, amount)) inner anyNumber
              1, Gen.map3 (fun low high flow -> Clamp(low, high, flow)) anyNumber anyNumber inner
              1, Gen.map2 (fun legs last -> Sequence(legs, last)) (Gen.choose (0, 3) |> Gen.bind (fun count -> Gen.listOfLength count stretch)) inner
              1, Gen.map3 (fun weight first second -> Morph(weight, first, second)) inner inner inner ]

let private anyBlock =
    Gen.map4
        (fun flow rate (start, first) length -> flow, rate, start, first, length)
        (Gen.sized (fun size -> flowOf (min size 4)))
        (Gen.elements [ 44100; 44101; 48000; 96000; 100 ])
        (Gen.elements [ 0L, 0L; 5L, 0L; 100L, 3L; 0L, 700L; 40L, 41L ])
        (Gen.choose (0, 300))

/// <summary>
/// The flows the generator makes are planned in nearly every case, so the property below is about evaluation and not
/// about refusals.
/// </summary>
[<Fact>]
let ``the generated flows nearly all have a plan and reach folds and sequences`` () =
    let drawn = Gen.sample 300 anyBlock
    let planned = drawn |> Array.filter (fun (flow, rate, _, _, _) -> Result.isOk (Plan.compile (rateOf rate) flow))
    same true (planned.Length >= 285)

    let sequences = drawn |> Array.filter (fun (flow, _, _, _, _) -> match flow with | Sequence _ -> true | _ -> false)
    same true (sequences.Length > 5)

/// <summary>
/// For any flow, any rate, any start and any block, both forms equal the flow's meaning written out in the test, one
/// sample at a time, with nothing shared and nothing folded, bit for bit, whatever the numbers: so a fold and a shared
/// node give the bits of the flow they replace.
/// </summary>
[<Property>]
let ``an evaluation equals the flow's meaning bit for bit`` () =
    Prop.forAll (Arb.fromGen anyBlock) (fun (flow, rate, start, first, length) ->
        match Plan.compile (rateOf rate) flow with
        | Error _ -> true
        | Ok plan ->
            let expected = patternsOf (block (rateOf rate) flow start first length)
            patternsOf (evaluated true 64 plan start first length) = expected && patternsOf (evaluated false 64 plan start first length) = expected)

/// <summary>
/// Any cut of a block gives the same bits: a block evaluated whole equals the same samples evaluated in pieces at any
/// cuts, the pieces each by a scratch of their own.
/// </summary>
[<Property>]
let ``any cut of a block gives the same bits`` () =
    Prop.forAll (Arb.fromGen (Gen.zip anyBlock (Gen.listOf (Gen.choose (0, 300))))) (fun ((flow, rate, start, first, length), cuts) ->
        match Plan.compile (rateOf rate) flow with
        | Error _ -> true
        | Ok plan ->
            let points = cuts |> List.map (fun cut -> min cut length) |> List.sort |> List.distinct
            let bounds = (0 :: points) @ [ length ] |> List.distinct
            let whole = patternsOf (evaluated true 64 plan start first length)

            let pieces =
                bounds
                |> List.pairwise
                |> List.map (fun (low, high) -> patternsOf (evaluated true 64 plan start (first + int64 low) (high - low)))
                |> Array.concat

            whole = pieces)

/// <summary>
/// The value at one sample, as the bits of the single float32 a block of one sample gives.
/// </summary>
/// <param name="capacity">The capacity of the scratch lent.</param>
/// <param name="plan">The plan.</param>
/// <param name="start">The sample at which the flow starts.</param>
/// <param name="sample">The sample.</param>
/// <returns>The bits.</returns>
let private bitsAt capacity plan start sample =
    BitConverter.SingleToUInt32Bits(Evaluation.valueAt plan (Evaluation.scratch plan capacity) start sample)

/// <summary>
/// The value at one sample is, bit for bit, what the fill writes at that sample in a block of one, in a longer block that
/// holds it, and what the scalar fill writes, on every stored case at and around its first sample, past its start and before it.
/// </summary>
[<Fact>]
let ``the value at one sample is what the fill writes at that sample`` () =
    for name, flow, rate, start, first, length in storedCases do
        let plan = planOf rate flow
        let whole = patternsOf (evaluated true 256 plan start first length)

        for offset in [ 0; 1; 3; length / 2; length - 1 ] do
            let sample = first + int64 offset
            let expected = whole[offset]
            same (name, offset, expected) (name, offset, bitsAt 1 plan start sample)
            same (name, offset, expected) (name, offset, bitsAt 256 plan start sample)
            same (name, offset, expected) (name, offset, (patternsOf (evaluated true 256 plan start sample 1))[0])
            same (name, offset, expected) (name, offset, (patternsOf (evaluated false 256 plan start sample 1))[0])

        same (name, patternsOf (evaluated true 256 plan start (start - 3L) 1)) (name, [| bitsAt 1 plan start (start - 3L) |])

/// <summary>
/// For any flow, any rate, any start and any sample of any block, the value at one sample equals the fill's element, in
/// either form, and one scratch lent to many samples in turn gives the same bits as a scratch for each.
/// </summary>
[<Property>]
let ``the value at one sample equals the fill's for any flow`` () =
    Prop.forAll (Arb.fromGen anyBlock) (fun (flow, rate, start, first, length) ->
        match Plan.compile (rateOf rate) flow with
        | Error _ -> true
        | Ok plan ->
            let whole = patternsOf (evaluated true 64 plan start first length)
            let lent = Evaluation.scratch plan 7

            [ 0 .. length - 1 ]
            |> List.forall (fun offset ->
                let value = BitConverter.SingleToUInt32Bits(Evaluation.valueAt plan lent start (first + int64 offset))
                value = whole[offset] && value = bitsAt 1 plan start (first + int64 offset)))

/// <summary>
/// The sequence laws on the plan, as properties: the leg of no duration is the identity, to the bit, and a sequence in
/// the last place joins to the sequence of all the legs, for any flows and any rate.
/// </summary>
[<Property>]
let ``the sequence laws hold on the plan for any flows`` () =
    Prop.forAll (Arb.fromGen (Gen.zip3 (flowOf 2) (flowOf 2) (Gen.zip (flowOf 2) (flowOf 2)))) (fun (a, b, (c, d)) ->
        let third = 1.0 / 3.0
        let nested = Sequence([ legOf a third ], Sequence([ legOf b third ], Sequence([ legOf c 0.01 ], d)))
        let flat = Sequence([ legOf a third; legOf b third; legOf c 0.01 ], d)
        let padded = Sequence([ legOf a 0.0; legOf a third; legOf b third; legOf b -0.0; legOf c 0.01 ], d)

        [ 44101; 48000; 96000 ]
        |> List.forall (fun rate ->
            match Plan.compile (rateOf rate) flat, Plan.compile (rateOf rate) nested, Plan.compile (rateOf rate) padded with
            | Ok whole, Ok joined, Ok identity ->
                let bits plan = patternsOf (evaluated true 256 plan 0L 0L 40000)
                bits whole = bits joined && bits whole = bits identity && Plan.legLengths whole = Plan.legLengths joined
            | _ -> true))

/// <summary>
/// The block a plan's evaluation gives in a pool of slots made for no plan in particular, the one pool lent to many evaluations in turn.
/// </summary>
/// <param name="pool">The pool.</param>
/// <param name="plan">The plan.</param>
/// <param name="start">The sample at which the flow starts.</param>
/// <param name="first">The sample of the first element.</param>
/// <param name="length">The count of elements.</param>
/// <returns>The values.</returns>
let private evaluatedIn pool plan start first length =
    let target = Array.create (length + 2) 7.0f
    Evaluation.fill plan pool start first 1 length target
    target[1 .. length]

/// <summary>
/// A tree of distinct moves, as many leaves as given, joined by sums.
/// </summary>
/// <param name="first">The index of the first leaf.</param>
/// <param name="count">The number of leaves, at least one.</param>
/// <returns>The flow, of `2 * count - 1` nodes.</returns>
let rec private moves first count =
    match count with
    | 1 -> move (float first) (float first + 0.5) 1.0 Ease.linear
    | _ -> Add(moves first (count / 2), moves (first + count / 2) (count - count / 2))

/// <summary>
/// Sequences nested as deep as the depth bound allows.
/// </summary>
/// <param name="depth">The nesting.</param>
/// <returns>The flow.</returns>
let rec private nested depth =
    match depth with
    | 0 -> move 0.0 1.0 0.05 Ease.smooth
    | _ -> Sequence([ legOf (nested (depth - 1)) 0.02 ], level (float depth))

let private atTheBound =
    [ "256 nodes in one scope", Clamp(n -1e9, n 1e9, moves 0 128), 48000
      "254 legs of one node", Sequence([ for index in 1..254 -> legOf (move (float index) (float index + 1.0) 0.01 Ease.linear) 0.01 ], level 0.0), 100
      "the deepest nesting", nested (Seq.initInfinite id |> Seq.takeWhile (fun depth -> Result.isOk (Plan.compile (rateOf 48000) (nested depth))) |> Seq.last), 48000 ]

/// <summary>
/// The plans at the bound have the nodes the names say, none has more than the limit, and one pool made for the limit, lent to each in turn and in the reverse order after, gives the bits of the flow's meaning every time: a slot is written before it is read and nothing is carried from one evaluation to the next.
/// </summary>
[<Fact>]
let ``a plan at the bound is evaluated in the one pool of the limit and nothing is carried between plans`` () =
    let pool = Evaluation.pool Plan.nodeLimit 256
    same Plan.nodeLimit (Evaluation.slots pool)

    let planned =
        atTheBound
        |> List.map (fun (name, flow, rate) ->
            match Plan.compile (rateOf rate) flow with
            | Ok plan -> name, flow, rate, plan
            | Error error -> failwith $"{name}: %A{error}")

    same 256 (planned |> List.item 0 |> fun (_, _, _, plan) -> Plan.nodeCount plan)
    same 256 (planned |> List.item 1 |> fun (_, _, _, plan) -> Plan.nodeCount plan)
    same true (planned |> List.forall (fun (_, _, _, plan) -> Plan.nodeCount plan <= Plan.nodeLimit))

    for name, flow, rate, plan in planned @ List.rev planned do
        for first in [ 0L; 3L; 700L ] do
            same (name, patternsOf (block (rateOf rate) flow 0L first 300)) (name, patternsOf (evaluatedIn pool plan 0L first 300))

/// <summary>
/// For any flow that has a plan, the plan has no more nodes than the limit, so it needs no more slots than the pool has, and the pool made for the limit, dirtied by the flow before, gives the flow's meaning bit for bit.
/// </summary>
[<Property>]
let ``no plan needs more slots than the pool of the limit and the pool is never read before it is written`` () =
    let pool = Evaluation.pool Plan.nodeLimit 64

    Prop.forAll (Arb.fromGen anyBlock) (fun (flow, rate, start, first, length) ->
        match Plan.compile (rateOf rate) flow with
        | Error _ -> true
        | Ok plan ->
            let expected = patternsOf (block (rateOf rate) flow start first length)
            Plan.nodeCount plan <= Plan.nodeLimit && patternsOf (evaluatedIn pool plan start first length) = expected)
