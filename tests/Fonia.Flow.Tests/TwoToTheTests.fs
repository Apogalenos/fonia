module Fonia.Flow.Tests.TwoToTheTests

open System
open System.IO
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Flow
open Fonia.Flow.Tests.EaseSupport
open Fonia.Flow.Tests.Meaning

let private quietBits = 0x7FC00000u

/// <summary>
/// The value at the first sample of a flow, by the plan of the flow: a constant of the exponent is folded in the plan.
/// </summary>
/// <param name="expression">The expression.</param>
/// <returns>The float32 the evaluation gives.</returns>
let private valueOfPlan expression =
    let plan = planOf 48000 expression
    Evaluation.valueAt plan (Evaluation.scratch plan 1) 0L 0L

/// <summary>
/// The power of a constant exponent given by a move that stays at it, so that the plan holds a ramp and a power node and nothing is folded.
/// </summary>
/// <param name="exponent">The finite exponent.</param>
/// <param name="octave">The octave.</param>
/// <returns>The float32 the evaluation gives.</returns>
let private valueUnfolded exponent octave =
    valueOfPlan (TwoToThe(move exponent exponent 1.0 Ease.linear, n octave))

/// <summary>
/// The power of a constant exponent, folded by the plan.
/// </summary>
/// <param name="exponent">The exponent.</param>
/// <param name="octave">The octave.</param>
/// <returns>The float32 the evaluation gives.</returns>
let private valueFolded exponent octave = valueOfPlan (TwoToThe(level exponent, n octave))

/// <summary>
/// A whole power of two as a float32, written by hand from its exponent field: the bits of 2 to the power e.
/// </summary>
/// <param name="exponent">The whole exponent, from -126 to 127.</param>
/// <returns>The float32.</returns>
let private wholePower exponent = BitConverter.Int32BitsToSingle((exponent + 127) <<< 23)

/// <summary>
/// A whole number of octaves is an exact power of two: nought is one, 1200 cents are two, minus 1200 are a half, 2400 are four, and the same for 12 and 24 semitones and for whole octaves, in the plan folded and not folded, in the vector and the scalar form.
/// </summary>
[<Fact>]
let ``a whole number of octaves is an exact power of two`` () =
    let cases =
        [ 0.0, 1200.0, 1.0f
          1200.0, 1200.0, 2.0f
          -1200.0, 1200.0, 0.5f
          2400.0, 1200.0, 4.0f
          -2400.0, 1200.0, 0.25f
          12.0, 12.0, 2.0f
          24.0, 12.0, 4.0f
          -12.0, 12.0, 0.5f
          1.0, 1.0, 2.0f
          -3.0, 1.0, 0.125f
          127.0, 1.0, wholePower 127
          -126.0, 1.0, wholePower -126
          151200.0, 1200.0, wholePower 126
          -151200.0, 1200.0, wholePower -126 ]

    for exponent, octave, expected in cases do
        same (expected, exponent, octave) (valueFolded exponent octave, exponent, octave)
        same (expected, exponent, octave) (valueUnfolded exponent octave, exponent, octave)
        let plan = planOf 48000 (TwoToThe(move exponent exponent 1.0 Ease.linear, n octave))
        same (Array.create 9 expected) (evaluated true 64 plan 0L 0L 9)
        same (Array.create 9 expected) (evaluated false 64 plan 0L 0L 9)

/// <summary>
/// The sign of a zero exponent does not matter: minus zero cents is exactly one.
/// </summary>
[<Fact>]
let ``minus zero cents is exactly one`` () =
    same 1.0f (valueFolded -0.0 1200.0)
    same 1.0f (valueUnfolded -0.0 1200.0)

/// <summary>
/// The edges the kernel defines, pinned: not a number stays one (the canonical quiet one at the end of an evaluation), plus infinity stays infinity, minus infinity is zero, the last exponent below 128 is finite, 128 is infinity, minus 126 is the smallest normal number, below it is zero, and a number of cents that does not fit a float32 is an infinity of its sign.
/// </summary>
[<Fact>]
let ``not a number, infinities, overflow and underflow are pinned`` () =
    let bits value = BitConverter.SingleToUInt32Bits value
    same quietBits (bits (valueFolded nan 1200.0))
    same (bits Single.PositiveInfinity) (bits (valueFolded infinity 1200.0))
    same 0u (bits (valueFolded -infinity 1200.0))
    let nearTop = valueFolded 153599.0 1200.0
    same true (Single.IsFinite nearTop && nearTop > 3.39e38f)
    same (bits Single.PositiveInfinity) (bits (valueFolded 153600.0 1200.0))
    same (bits (wholePower -126)) (bits (valueFolded -151200.0 1200.0))
    same 0u (bits (valueFolded -151201.0 1200.0))
    same (bits Single.PositiveInfinity) (bits (valueFolded 1e300 1200.0))
    same 0u (bits (valueFolded -1e300 1200.0))
    same (bits Single.PositiveInfinity) (bits (valueUnfolded 153600.0 1200.0))
    same 0u (bits (valueUnfolded -151201.0 1200.0))
    same 0u (bits (valueUnfolded -3.0e38 1.0))

/// <summary>
/// The division is done in single precision before the kernel, in this order and no other: 97886 cents over 1200 is not 97886 times the float32 of a twelve-hundredth (the two exponents, near 81.57, differ in the last place, and the kernel's results differ in about forty units), and the flow is the kernel of the quotient.
/// </summary>
[<Fact>]
let ``the exponent is divided by the octave in single precision and then the kernel is applied`` () =
    let quotient = 97886.0f / 1200.0f
    let product = 97886.0f * float32 (1.0 / 1200.0)
    same true (quotient <> product)
    same true (PowerOfTwo.number quotient <> PowerOfTwo.number product)
    same (PowerOfTwo.number quotient) (valueFolded 97886.0 1200.0)
    same (PowerOfTwo.number quotient) (valueUnfolded 97886.0 1200.0)

    for cents in [ 1.0; 7.0; 33.0; 50.0; 99.0; 700.0; 1199.0; -13.0; -850.0 ] do
        same (PowerOfTwo.number (float32 cents / 1200.0f)) (valueFolded cents 1200.0)
        same (PowerOfTwo.number (float32 cents / 1200.0f)) (valueUnfolded cents 1200.0)

/// <summary>
/// A constant under a power is one node and the class is static; a moving exponent is two nodes; the same power of the same exponent used twice is shared; a different octave is another node; and a folded constant equals the unfolded evaluation bit for bit.
/// </summary>
[<Fact>]
let ``a power of a constant folds to one node and equal powers are shared`` () =
    same 1 (Plan.nodeCount (planOf 48000 (TwoToThe(level 600.0, n 1200.0))))
    same FlowClass.Static (Plan.flowClass (planOf 48000 (TwoToThe(level 600.0, n 1200.0))))
    same 1 (Plan.nodeCount (planOf 48000 (TwoToThe(Add(level 600.0, level 600.0), n 1200.0))))
    same 2 (Plan.nodeCount (planOf 48000 (TwoToThe(move 0.0 1200.0 1.0 Ease.linear, n 1200.0))))
    same FlowClass.Moving (Plan.flowClass (planOf 48000 (TwoToThe(move 0.0 1200.0 1.0 Ease.linear, n 1200.0))))
    let ramp = move 0.0 1200.0 1.0 Ease.linear
    same 3 (Plan.nodeCount (planOf 48000 (Add(TwoToThe(ramp, n 1200.0), TwoToThe(ramp, n 1200.0)))))
    same 4 (Plan.nodeCount (planOf 48000 (Add(TwoToThe(ramp, n 1200.0), TwoToThe(ramp, n 12.0)))))
    same quietBits (BitConverter.SingleToUInt32Bits(valueFolded nan 1.0))

    for exponent in [ 0.0; 0.3; -7.25; 1199.0; 150000.0; -150000.0; 1e30 ] do
        same (valueUnfolded exponent 1200.0) (valueFolded exponent 1200.0)

/// <summary>
/// An octave that is not above zero or not finite as a single-precision number is refused by the plan, with the number as written, wherever the power stands.
/// </summary>
[<Fact>]
let ``an octave that is no size is refused by the plan`` () =
    for octave in [ 0.0; -0.0; -1.0; -1200.0; nan; infinity; -infinity; 1e-50; 1e50 ] do
        same (Error(OctaveRefused(n octave))) (Plan.compile (rateOf 48000) (TwoToThe(level 1.0, n octave)))
        same (Error(OctaveRefused(n octave))) (Plan.compile (rateOf 48000) (Add(level 1.0, Modulated(level 2.0, TwoToThe(move 0.0 1.0 1.0 Ease.linear, n octave)))))
        same (Error(OctaveRefused(n octave))) (Plan.compile (rateOf 48000) (Sequence([ legOf (TwoToThe(level 1.0, n octave)) 1.0 ], level 1.0)))

    for octave in [ 1e-45; 1.0; 12.0; 1200.0; 1e38 ] do
        same true (Result.isOk (Plan.compile (rateOf 48000) (TwoToThe(level 1.0, n octave))))

/// <summary>
/// A sine whose frequency is a power has no closed phase and is refused with its own refusal, alone or in a sum.
/// </summary>
[<Fact>]
let ``a frequency that is a power is refused`` () =
    same (Error(FrequencyRefused FrequencyPowered)) (Plan.compile (rateOf 48000) (Sine(TwoToThe(level 1.0, n 1.0), n 1.0)))
    same (Error(FrequencyRefused FrequencySumNotClosed)) (Plan.compile (rateOf 48000) (Sine(Add(level 440.0, TwoToThe(level 1.0, n 1.0)), n 1.0)))

/// <summary>
/// The moves from where the parameter is now inside a power are found, filled and counted, and the normal form reaches inside a power.
/// </summary>
[<Fact>]
let ``a power reaches its exponent for the moves from now and for the normal form`` () =
    let pending = TwoToThe(FromNow(n 3.0, n 1.0, Linear), n 1200.0)
    same true (Expressions.hasFromNow pending)
    same [ n 3.0 ] (Expressions.fromNowTargets pending)
    same (TwoToThe(Move(n 0.5, n 3.0, n 1.0, Linear), n 1200.0)) (Expressions.filled (n 0.5) pending)
    same false (Expressions.hasFromNow (TwoToThe(level 1.0, n 12.0)))
    same [] (Expressions.fromNowTargets (TwoToThe(level 1.0, n 12.0)))
    same (TwoToThe(level 5.0, n 12.0)) (Sequences.normalise (TwoToThe(Sequence([ legOf (level 1.0) 0.0 ], level 5.0), n 12.0)))

/// <summary>
/// The proven bounds of a power: the exact kernel value for a constant exponent; for a move, the bounds of the exponent over the octave through the power, widened outward by two to the minus 22 of themselves (the kernel is within 1.11 units in the last place); nothing when the top is beyond a float32 or the exponent proves nothing or the octave is no size.
/// </summary>
[<Fact>]
let ``the proven bounds of a power are exact for a constant and widened outward for a move`` () =
    let exact = float (PowerOfTwo.number (600.0f / 1200.0f))
    same (Some(exact, exact)) (Expressions.proven (TwoToThe(level 600.0, n 1200.0)))
    let wide = 1.0 / 4194304.0

    match Expressions.proven (TwoToThe(move -1200.0 1200.0 1.0 Ease.linear, n 1200.0)) with
    | Some(low, high) ->
        same true (low <= 0.5 && low >= 0.5 * (1.0 - 2.0 * wide))
        same true (high >= 2.0 && high <= 2.0 * (1.0 + 2.0 * wide))
    | None -> Assert.Fail "the bounds of the move are proven"

    same None (Expressions.proven (TwoToThe(move 0.0 200.0 1.0 Ease.linear, n 1.0)))
    same None (Expressions.proven (TwoToThe(level nan, n 1.0)))
    same None (Expressions.proven (TwoToThe(Sine(level 1.0, n nan), n 1.0)))
    same None (Expressions.proven (TwoToThe(level 1.0, n 0.0)))
    same None (Expressions.proven (TwoToThe(move 0.0 1.0 1.0 Ease.linear, n nan)))

    match Expressions.proven (TwoToThe(move -1000.0 0.0 1.0 Ease.linear, n 1.0)) with
    | Some(low, high) -> same (0.0, true) (low, high >= 1.0 && high <= 1.0 + 2.0 * wide)
    | None -> Assert.Fail "the bounds of the move are proven"

/// <summary>
/// What the form proves holds: every value of the two stored sweeps lies within the proven bounds of its own expression.
/// </summary>
[<Fact>]
let ``every value of the sweeps lies within the proven bounds`` () =
    let wide = TwoToThe(move -100.0 100.0 1.0 Ease.linear, n 1.0)
    let cents = TwoToThe(move -3600.0 3600.0 1.0 Ease.linear, n 1200.0)

    for expression in [ wide; cents ] do
        let plan = planOf 8000 expression
        let values = evaluated true 256 plan 0L 0L 9000

        match Expressions.proven expression with
        | Some(low, high) -> same [] (values |> Array.filter (fun value -> float value < low || float value > high) |> Array.toList)
        | None -> Assert.Fail "the bounds are proven"

/// <summary>
/// The pair of a stored reference table's line: the bit pattern of the argument of the kernel and the bit pattern of the float32 nearest to the true power, which a script of 50 digits made.
/// </summary>
/// <param name="name">The stored case.</param>
/// <returns>The argument and the nearest power, for each sample.</returns>
let private reference name =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", $"flow-plan-{name}.reference"))
    |> Array.map (fun line ->
        let parts = line.Split ' '
        BitConverter.UInt32BitsToSingle(Convert.ToUInt32(parts[0], 16)), Convert.ToUInt32(parts[1], 16))

/// <summary>
/// The distance in units in the last place between two patterns of non-negative float32 numbers.
/// </summary>
/// <param name="first">The first pattern.</param>
/// <param name="second">The second pattern.</param>
/// <returns>The distance.</returns>
let private apart first second = abs (int64 first - int64 second)

/// <summary>
/// Over the stored sweeps, the flow's values are within one unit in the last place of the float32 nearest to the true power computed at 50 digits. The bound is derived: the kernel's stated error is 1.11 units against the true value, the nearest float32 is within half a unit of it, so two float32 numbers 1.61 units apart or less are at most one apart; outside the kernel's domain the values are zero below minus 126 and infinity from 128, by its own rule.
/// </summary>
[<Fact>]
let ``the flow is within the kernel's stated error of 50-digit arithmetic`` () =
    for name, expression, rate in
        [ "twotothe-sweep-wide", TwoToThe(move -130.0 130.0 1.0 Ease.linear, n 1.0), 8000
          "twotothe-sweep-cents", TwoToThe(move -3600.0 3600.0 1.0 Ease.linear, n 1200.0), 8000 ] do
        let table = reference name
        same 8000 table.Length
        let values = evaluated true 256 (planOf rate expression) 0L 0L 8000
        let rows = Array.zip table values |> Array.map (fun ((argument, nearest), produced) -> argument, nearest, BitConverter.SingleToUInt32Bits produced)
        let below = rows |> Array.filter (fun (argument, _, _) -> argument < -126.0f)
        let beyond = rows |> Array.filter (fun (argument, _, _) -> argument >= 128.0f)
        let inside = rows |> Array.filter (fun (argument, _, _) -> argument >= -126.0f && argument < 128.0f)
        same true (below |> Array.forall (fun (_, _, produced) -> produced = 0u))
        same true (beyond |> Array.forall (fun (_, _, produced) -> produced = BitConverter.SingleToUInt32Bits Single.PositiveInfinity))
        same true (inside.Length > 2000)
        same true (name <> "twotothe-sweep-wide" || (below.Length > 100 && beyond.Length > 50))
        same 0 (inside |> Array.filter (fun (_, nearest, produced) -> apart nearest produced > 1L) |> Array.length)

/// <summary>
/// The typed maker gives the expression written by hand with the octave as given, for cents, semitones and octaves, and a flow in the unit of the octave is a ratio with no unit that can go where a ratio is wanted.
/// </summary>
[<Fact>]
let ``the maker of a ratio gives the power with the octave as given`` () =
    let cents = Flow.sine (hertz 5.0) |> Flow.scale 50.0

    match Flow.ratioIn 1200.0 cents with
    | Ok ratio ->
        same (TwoToThe(Scaled(Sine(Constant(n 5.0), n 1.0), n 50.0), n 1200.0)) (Flow.expression ratio)
        same (Flow.expressionIn UnitName.dimensionless ratio) (Flow.expression ratio)
    | Error fault -> Assert.Fail $"%A{fault}"

    same (Ok(TwoToThe(Constant(n 0.5), n 12.0))) (Flow.ratioIn 12.0 (Flow.constant 0.5) |> Result.map Flow.expression)
    same (Ok(TwoToThe(Constant(n 0.5), n 1.0))) (Flow.ratioIn 1.0 (Flow.constant 0.5) |> Result.map Flow.expression)

/// <summary>
/// An octave that is zero, minus zero, below zero, not a number, an infinity, or one that is zero or infinite as a float32, is refused with a typed fault.
/// </summary>
[<Fact>]
let ``the maker of a ratio refuses an octave that is no size`` () =
    let flow = Flow.constant 1.0
    let refused octave = Flow.ratioIn octave flow |> Result.map Flow.expression

    for octave, fault in
        [ 0.0, OctaveNotAboveZero
          -0.0, OctaveNotAboveZero
          -1200.0, OctaveNotAboveZero
          1e-50, OctaveNotAboveZero
          nan, OctaveNotFinite
          infinity, OctaveNotFinite
          -infinity, OctaveNotFinite
          1e50, OctaveNotFinite ] do
        same (Error fault) (refused octave)

    same true (Result.isOk (refused 1e-45))

/// <summary>
/// The bytes of a power, written by hand: the version, the tag ten, the exponent's node (a constant one), then the octave's eight bytes (1200.0 is 0x4092C00000000000).
/// </summary>
[<Fact>]
let ``a power is the tag ten, the exponent and the octave, written by hand`` () =
    let expected =
        [| 1uy; 10uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy; 0xF0uy; 0x3Fuy; 0uy; 0uy; 0uy; 0uy; 0uy; 0xC0uy; 0x92uy; 0x40uy |]

    same expected (FlowEncoding.encode (TwoToThe(Constant(n 1.0), n 1200.0)))
    same (Ok(TwoToThe(Constant(n 1.0), n 1200.0))) (FlowEncoding.decode expected)
    same (Error(Truncated 11)) (FlowEncoding.decode (Array.take 11 expected))
    same (Error(Truncated 11)) (FlowEncoding.decode (Array.take 18 expected))
    same (Error(TrailingBytes 19)) (FlowEncoding.decode (Array.append expected [| 0uy |]))

/// <summary>
/// Whatever the exponent and the octave, a block cut anywhere gives the bits of the whole: the exponent a move, the cuts at every offset to nine.
/// </summary>
[<Property>]
let ``any cut of a block of a power gives the bits of the whole`` () =
    let plan = planOf 8000 (TwoToThe(Add(move -3600.0 3600.0 0.5 Ease.smooth, Scaled(Sine(level 7.0, n 1.0), n 80.0)), n 1200.0))
    let whole = evaluated true 64 plan 0L 0L 600

    Prop.forAll (Arb.fromGen (Gen.map2 (fun first length -> first, length) (Gen.choose (0, 590)) (Gen.choose (0, 10)))) (fun (first, length) ->
        patternsOf (evaluated true 64 plan 0L (int64 first) length) = patternsOf (Array.sub whole first length)
        && patternsOf (evaluated false 5 plan 0L (int64 first) length) = patternsOf (Array.sub whole first length))
