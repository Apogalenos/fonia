module Fonia.Flow.Tests.PlanTests

open Xunit
open Fonia.Flow
open Fonia.Primitives
open Fonia.Flow.Tests.EaseSupport
open Fonia.Flow.Tests.Meaning

let private thirds =
    Sequence([ legOf (move 0.0 1.0 1.0 Ease.linear) (1.0 / 3.0); legOf (level 2.0) (1.0 / 3.0); legOf (move 3.0 4.0 0.2 Ease.smooth) (1.0 / 3.0) ], level 9.0)

/// <summary>
/// A leg ends at the exact sum of the durations so far times the rate, rounded once: three thirds of a second end at the
/// rounded second whatever the rate, and the lengths between are written out by hand (a third of 44 101 is 14 700.33, two
/// thirds 29 400.67, the whole 44 101).
/// </summary>
[<Fact>]
let ``three thirds of a second end at the whole second at every rate and the lengths are the differences of the ends`` () =
    for rate, lengths in
        [ 44100, [ 14700L; 14700L; 14700L ]
          44101, [ 14700L; 14701L; 14700L ]
          48000, [ 16000L; 16000L; 16000L ]
          48001, [ 16000L; 16001L; 16000L ]
          96000, [ 32000L; 32000L; 32000L ] ] do
        same (rate, lengths) (rate, Plan.legLengths (planOf rate thirds))
        same (int64 rate) (List.sum lengths)
        same (match Duration.samples (rateOf rate) 1.0 with | Ok count -> int64 count | Error _ -> -1L) (List.sum lengths)

/// <summary>
/// Ties go to even on the exact sum, not on each leg: at four samples a second the legs 0.625, 0.125 and 0.875 end at
/// 2.5, 3.0 and 6.5 samples, so at 2 (the tie to the even one below), 3 and 6 (the tie to the even one below), which are
/// the lengths 2, 1 and 3; four legs of 0.375 end at 1.5, 3.0, 4.5 and 6.0 samples, at 2, 3, 4 and 6.
/// </summary>
[<Fact>]
let ``halves go to even on the exact end of each leg`` () =
    let flow = Sequence([ legOf (level 1.0) 0.625; legOf (level 5.0) 0.125; legOf (level 2.0) 0.875 ], level 3.0)
    same [ 2L; 1L; 3L ] (Plan.legLengths (planOf 4 flow))

    let fours = Sequence([ legOf (level 1.0) 0.375; legOf (level 2.0) 0.375; legOf (level 3.0) 0.375; legOf (level 4.0) 0.375 ], level 5.0)
    same [ 2L; 1L; 1L; 2L ] (Plan.legLengths (planOf 4 fours))

/// <summary>
/// A leg whose two ends fall on one sample has no sample: it is not a leg of the plan, its flow is never read (a
/// different flow in its place gives the same bits), and the ends after it are still the exact sums, so it can move a
/// later end by the part of a sample it holds. At four samples a second the legs 0.1875, 0.0625 and 1.0 end at 0.75,
/// 1.0 and 5.0 samples, at 1, 1 and 5: the middle leg has no sample and the lengths are 1 and 4.
/// </summary>
[<Fact>]
let ``a leg whose ends fall on one sample has no sample and its flow is never read`` () =
    let make middle = Sequence([ legOf (level 1.0) 0.1875; legOf middle 0.0625; legOf (level 2.0) 1.0 ], level 3.0)
    let plan = planOf 4 (make (level 99.0))
    same [ 1L; 4L ] (Plan.legLengths plan)
    same (patternsOf (evaluated true 256 plan 0L 0L 20)) (patternsOf (evaluated true 256 (planOf 4 (make (level -7.0))) 0L 0L 20))
    same (patternsOf (block (rateOf 4) (make (level 99.0)) 0L 0L 20)) (patternsOf (evaluated true 256 plan 0L 0L 20))

/// <summary>
/// There is no drift: two hundred and fifty legs of a tenth of a millisecond end within half a sample of their true end,
/// which at the rates below is the whole of 25 ms, and the ends of the plan are those of the exact sums, where adding the
/// legs' own roundings would be hundreds of samples short.
/// </summary>
[<Fact>]
let ``many short legs end within half a sample of the true time`` () =
    for rate in [ 44100; 44101; 48000; 96000 ] do
        let flow = Sequence(List.replicate 250 (legOf (level 1.0) 0.0001), level 2.0)
        let lengths = Plan.legLengths (planOf rate flow)
        let exact = 250.0 * 0.0001 * float rate
        same true (abs (float (List.sum lengths) - exact) <= 0.5)

/// <summary>
/// Ten thousand legs of a tenth of a millisecond end within half a sample of one second, which the plan's bound on size
/// does not allow to be a plan, so the ends are asked of the function that gives them.
/// </summary>
[<Fact>]
let ``ten thousand legs of a tenth of a millisecond end within half a sample of one second`` () =
    for rate in [ 44100; 44101; 48000; 96000 ] do
        match Boundaries.lengths (rateOf rate) (List.replicate 10000 (n 0.0001)) with
        | Some lengths -> same true (abs (float (List.sum lengths) - float rate) <= 0.5)
        | None -> failwith "too long"

/// <summary>
/// The ends equal the oracle's: each stored case is a rate, the bit patterns of the durations and the ends that Python
/// worked out with exact fractions (fixed cases with ties, thirds and legs that are nothing, then generated ones at
/// 44 100, 44 101, 48 000 and 96 000 Hz); the lengths of the function and those of the plan are their differences, and
/// the test's own exact sums say the same.
/// </summary>
[<Fact>]
let ``the ends of the legs equal the exact fractions of the oracle`` () =
    let lines = System.IO.File.ReadAllLines(System.IO.Path.Combine(System.AppContext.BaseDirectory, "vectors", "hashes", "flow-boundaries.txt"))
    same true (lines.Length >= 129)

    for line in lines do
        let fields = line.Split ' '
        let rate = int fields[0]
        let durations = fields[1].Split ',' |> Array.map (fun text -> Number.ofBits (System.Convert.ToUInt64(text, 16))) |> List.ofArray
        let ends = fields[2].Split ',' |> Array.map int64 |> List.ofArray
        let lengths = List.pairwise (0L :: ends) |> List.map (fun (before, after) -> after - before)
        same (line, ends) (line, Meaning.legEnds (rateOf rate) durations)
        same (line, Some lengths) (line, Boundaries.lengths (rateOf rate) durations)

        let flow = Sequence(durations |> List.mapi (fun index duration -> { StretchFlow = level (float index); StretchDuration = duration }), level -1.0)
        same (line, List.filter (fun length -> length > 0L) lengths) (line, Plan.legLengths (planOf rate flow))

/// <summary>
/// A sequence is associative on the plan: the form with a sequence as the last flow and the form with all the legs plan
/// to the same lengths and give the same bits, at rates where a third of a second is not a whole number of samples.
/// </summary>
[<Fact>]
let ``a sequence of a sequence is the sequence of all the legs on the plan at rates that do not divide`` () =
    let a = move 0.0 1.0 0.5 Ease.linear
    let b = move 10.0 20.0 0.3 Ease.smooth
    let c = level 5.0
    let d = move 1.0 2.0 1.0 Ease.cubicInOut

    for rate in [ 44100; 44101; 48000; 48001; 96000 ] do
        let nested = Sequence([ legOf a (1.0 / 3.0) ], Sequence([ legOf b (1.0 / 3.0); legOf c (1.0 / 3.0) ], d))
        let flat = Sequence([ legOf a (1.0 / 3.0); legOf b (1.0 / 3.0); legOf c (1.0 / 3.0) ], d)
        let left = planOf rate nested
        let right = planOf rate flat
        same (Plan.legLengths right) (Plan.legLengths left)
        same (Plan.nodeCount right) (Plan.nodeCount left)
        same (patternsOf (evaluated true 256 right 0L 0L (2 * rate))) (patternsOf (evaluated true 256 left 0L 0L (2 * rate)))
        same (patternsOf (block (rateOf rate) flat 0L 0L (2 * rate))) (patternsOf (evaluated true 256 left 0L 0L (2 * rate)))

/// <summary>
/// A leg of no duration (plus or minus zero) is the identity of a sequence on the plan, to the bit, at the rates where a
/// third of a second does not divide. A leg of a duration that is not zero is not an identity, even where it is shorter
/// than a sample: it moves the ends after it by what it holds.
/// </summary>
[<Fact>]
let ``a leg of no duration is the identity of a sequence on the plan`` () =
    let b = move 10.0 20.0 0.3 Ease.smooth
    let plain = Sequence([ legOf b (1.0 / 3.0) ], level 5.0)

    for rate in [ 44100; 44101; 48000; 96000 ] do
        let reference = planOf rate plain

        for nothing in [ 0.0; -0.0 ] do
            let before = Sequence([ legOf (level 99.0) nothing; legOf b (1.0 / 3.0) ], level 5.0)
            let after = Sequence([ legOf b (1.0 / 3.0); legOf (level 99.0) nothing ], level 5.0)

            for flow in [ before; after ] do
                let plan = planOf rate flow
                same (Plan.legLengths reference) (Plan.legLengths plan)
                same (patternsOf (evaluated true 256 reference 0L 0L 30000)) (patternsOf (evaluated true 256 plan 0L 0L 30000))

/// <summary>
/// Equal sub-expressions are one node: a move used twice is one ramp and one sum, whether the two are the same value in
/// memory or built apart; a different move is a node of its own.
/// </summary>
[<Fact>]
let ``equal sub-expressions are one node`` () =
    let built () = move 250.0 5000.0 1.2 Ease.smooth
    let shared = built ()
    same 2 (Plan.nodeCount (planOf 48000 (Add(shared, shared))))
    same 2 (Plan.nodeCount (planOf 48000 (Add(built (), built ()))))
    same 3 (Plan.nodeCount (planOf 48000 (Add(built (), move 250.0 5000.0 1.3 Ease.smooth))))
    let wave = Sine(level 0.25, n 1.0)
    same 2 (Plan.nodeCount (planOf 48000 (Modulated(wave, Sine(level 0.25, n 1.0)))))

/// <summary>
/// A constant is folded only where the operation is the one the evaluation does: the fold of two constants, of a
/// constant scaled, of a clamped constant, of a move of no length and of a morph by a constant weight is one node, and a
/// morph at nought or one is the side itself, whatever the other side holds.
/// </summary>
[<Fact>]
let ``constants fold to one node and a morph by a constant weight is its side`` () =
    same 1 (Plan.nodeCount (planOf 48000 (Add(level 1.0, level 2.0))))
    same 1 (Plan.nodeCount (planOf 48000 (Scaled(level 3.0, n 2.0))))
    same 1 (Plan.nodeCount (planOf 48000 (Clamp(n 0.0, n 1.0, level 3.0))))
    same 1 (Plan.nodeCount (planOf 48000 (move 1.0 2.0 0.0 Ease.linear)))
    same 1 (Plan.nodeCount (planOf 48000 (Morph(level 0.0, move 1.0 2.0 1.0 Ease.linear, level nan))))
    same 1 (Plan.nodeCount (planOf 48000 (Morph(level 1.0, level nan, move 1.0 2.0 1.0 Ease.linear))))
    same 4 (Plan.nodeCount (planOf 48000 (Morph(level 0.5, move 1.0 2.0 1.0 Ease.linear, move 3.0 4.0 1.0 Ease.linear))))

/// <summary>
/// The class of a plan is the class of its flow, decided by structure.
/// </summary>
[<Fact>]
let ``a plan keeps the class of its flow`` () =
    same FlowClass.Static (Plan.flowClass (planOf 48000 (level 1.0)))
    same FlowClass.Moving (Plan.flowClass (planOf 48000 (move 1.0 2.0 1.0 Ease.linear)))
    same FlowClass.StaticByLeg (Plan.flowClass (planOf 48000 (Sequence([ legOf (level 1.0) 1.0 ], level 2.0))))

/// <summary>
/// A duration that is not a number, is below zero or is too long for a count of samples is refused where it stands, in
/// a move or in a leg, with the fault of R5; minus zero is zero and is not refused.
/// </summary>
[<Fact>]
let ``a duration R5 refuses is refused by the plan`` () =
    same (Error(DurationRefused TimeNotNumber)) (Plan.compile (rateOf 48000) (move 0.0 1.0 nan Ease.linear))
    same (Error(DurationRefused(TimeNegative -1.0))) (Plan.compile (rateOf 48000) (move 0.0 1.0 -1.0 Ease.linear))
    same (Error(DurationRefused(TimeNegative -2.0))) (Plan.compile (rateOf 48000) (Sequence([ legOf (level 1.0) -2.0 ], level 1.0)))
    same (Error(DurationRefused(TimeTooLong 1.0e300))) (Plan.compile (rateOf 48000) (Sequence([ legOf (level 1.0) 1.0e300 ], level 1.0)))
    same true (Result.isOk (Plan.compile (rateOf 48000) (move 0.0 1.0 -0.0 Ease.linear)))

/// <summary>
/// A flow that is not filled yet has no plan, and a sine whose frequency has no closed phase is refused with the phase's
/// own refusal.
/// </summary>
[<Fact>]
let ``a from-now and an unclosed frequency are refused`` () =
    same (Error FromNowNotFilled) (Plan.compile (rateOf 48000) (FromNow(n 1.0, n 1.0, Ease.linear)))
    same (Error(FrequencyRefused FrequencyModulated)) (Plan.compile (rateOf 48000) (Sine(Modulated(level 1.0, level 2.0), n 1.0)))

/// <summary>
/// The bounds: a depth of 32 is planned and a depth of 33 is refused (a chain of 32 flows is 31 sums over a move), a tree of 4096 nodes is looked at and one of 4097
/// is refused whatever it shares, and a plan of 302 nodes (300 distinct legs, a last flow and the sequence) is refused
/// with its count. The depth counts a constant as one.
/// </summary>
[<Fact>]
let ``the bounds on depth and size refuse with typed errors`` () =
    let chain count = Seq.fold (fun expression _ -> Add(expression, move 1.0 2.0 1.0 Ease.linear)) (move 0.0 1.0 1.0 Ease.linear) [ 2 .. count ]
    same 256 Plan.nodeLimit
    same 32 Plan.depthLimit
    same 4096 Plan.treeLimit
    same true (Result.isOk (Plan.compile (rateOf 48000) (chain 32)))
    same (Error(PlanTooDeep 33)) (Plan.compile (rateOf 48000) (chain 33))
    let deep = Seq.fold (fun expression _ -> Add(expression, level 1.0)) (level 0.0) [ 1 .. 200000 ]
    same (Error(PlanTooDeep 33)) (Plan.compile (rateOf 48000) deep)
    let legs count = [ for index in 1..count -> legOf (level (float index)) 0.01 ]
    same (Error(PlanTooLarge 302)) (Plan.compile (rateOf 100) (Sequence(legs 300, level 0.0)))
    same true (Result.isOk (Plan.compile (rateOf 100) (Sequence(legs 200, level 0.0))))
    same (Error(ExpressionTooLarge 4097)) (Plan.compile (rateOf 100) (Sequence(legs 5000, level 0.0)))
