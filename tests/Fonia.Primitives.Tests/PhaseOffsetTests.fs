module Fonia.Primitives.Tests.PhaseOffsetTests

open System
open System.Numerics
open System.Runtime.Intrinsics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives
open Fonia.Primitives.Tests.ExactSupport

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The offset by the rule on exact integers: the exact value of the single-precision number times 2 to the power 32, the
/// nearest whole number with ties to even, modulo 2 to the power 32; zero when it is not finite.
/// </summary>
/// <param name="turns">The value in turns.</param>
/// <returns>The steps.</returns>
let private exactOffset turns =
    match Single.IsFinite turns with
    | false -> 0u
    | true ->
        let value = fractionOf (float turns)
        modulo32 (nearestEven (value.Numerator * period) value.Denominator)

/// <summary>
/// The offset of the code by the scalar form.
/// </summary>
/// <param name="turns">The value in turns.</param>
/// <returns>The steps.</returns>
let private byNumber turns = PhaseOffset.ofNumber turns

/// <summary>
/// The offset of the code by the vector form, the value in every lane, and every lane equal.
/// </summary>
/// <param name="turns">The value in turns.</param>
/// <returns>The steps of the first lane, after checking the other three.</returns>
let private byLanes (turns: float32) =
    let steps = PhaseOffset.ofLanes (Vector128.Create turns)
    same [ steps.GetElement 0; steps.GetElement 0; steps.GetElement 0 ] [ steps.GetElement 1; steps.GetElement 2; steps.GetElement 3 ]
    steps.GetElement 0

let private pinned =
    [ 0.0f; -0.0f; 1.0f; -1.0f; 0.5f; -0.5f; 0.25f; -0.25f; 0.75f; 0.1f; -0.1f; 0.9f; 1.5f; 2.5f; -2.5f; 3.7f
      MathF.BitDecrement 0.5f; MathF.BitIncrement 0.5f; MathF.BitDecrement 1.0f; MathF.BitIncrement 1.0f
      float32 (Math.Pow(2.0, -32.0)); float32 (Math.Pow(2.0, -33.0)); float32 (3.0 * Math.Pow(2.0, -33.0)); float32 (5.0 * Math.Pow(2.0, -33.0)); float32 (-(3.0 * Math.Pow(2.0, -33.0)))
      float32 (Math.Pow(2.0, -34.0)); float32 (Math.Pow(2.0, -60.0)); 1e-30f; -1e-30f; 1e-45f; -1e-45f; 1.17549435e-38f
      4194304.0f; 4194304.5f; 8388607.0f; 8388607.5f; -8388607.5f; MathF.BitDecrement 8388608.0f; 8388608.0f; 8388609.0f; 16777216.0f; 33554432.0f; 1e10f; -1e10f; 1e30f; 3e38f; -3e38f; Single.MaxValue; Single.MinValue
      Single.PositiveInfinity; Single.NegativeInfinity; Single.NaN; -Single.NaN ]

/// <summary>
/// A planted wrong answer: the processor's conversion of the scaled value to a signed integer, as a careless port would
/// write it, which is not defined beyond the range of the integer.
/// </summary>
/// <param name="turns">The value in turns.</param>
/// <returns>The steps.</returns>
let private processorConversion turns = uint32 (int64 (turns * 4294967296.0f))

/// <summary>
/// A planted wrong answer: the scaled value truncated in place of rounded, within range.
/// </summary>
/// <param name="turns">The value in turns.</param>
/// <returns>The steps.</returns>
let private truncated turns =
    match Single.IsFinite turns with
    | false -> 0u
    | true ->
        let value = fractionOf (float turns)
        modulo32 (BigInteger.Divide(value.Numerator * period, value.Denominator))

/// <summary>
/// A planted wrong answer: the fraction of the value kept in single precision as the value less its truncation, which
/// loses the low bits of a value above 2 to the power 8 turns.
/// </summary>
/// <param name="turns">The value in turns.</param>
/// <returns>The steps.</returns>
let private fractionInSingle turns =
    match Single.IsFinite turns && abs turns < 2147483648.0f with
    | false -> 0u
    | true -> uint32 (int64 ((turns - float32 (int turns)) * 4294967296.0f))

/// <summary>
/// A planted wrong answer: the sign of a negative value dropped, a magnitude only.
/// </summary>
/// <param name="turns">The value in turns.</param>
/// <returns>The steps.</returns>
let private magnitudeOnly turns = exactOffset (abs turns)

/// <summary>
/// The values on which a candidate differs from the exact rule.
/// </summary>
/// <param name="candidate">The function under test.</param>
/// <returns>The values, as bit patterns for the message.</returns>
let private disagreements candidate =
    pinned |> List.filter (fun turns -> candidate turns <> exactOffset turns) |> List.map BitConverter.SingleToUInt32Bits

/// <summary>
/// The offset is the exact rule on every pinned value, by the scalar and the vector form: zero, negative zero, the ties at
/// 2 to the power -33, the halves of a turn, the whole turns, the edge of single precision's integers, values beyond any
/// range, infinities and not-a-numbers.
/// </summary>
[<Fact>]
let ``the offset of a value in turns is the exact rule on every pinned value`` () =
    same true (pinned.Length > 50)
    same [] (pinned |> List.filter (fun turns -> byNumber turns <> exactOffset turns) |> List.map BitConverter.SingleToUInt32Bits)
    same [] (pinned |> List.filter (fun turns -> byLanes turns <> exactOffset turns) |> List.map BitConverter.SingleToUInt32Bits)

/// <summary>
/// The ties by hand: a half step is rounded to the even whole number of steps, in both signs, and one turn and a half
/// turn are 2 to the power 32 and 2 to the power 31 steps.
/// </summary>
[<Fact>]
let ``the ties go to the even step and the turns to their steps`` () =
    let steps k = float32 (Math.Pow(2.0, -33.0)) * float32 k
    same [ 0u; 2u; 2u; 4u; 4u; 6u ] [ for k in [ 1; 3; 5; 7; 9; 11 ] -> byNumber (steps k) ]
    same [ 0u; 0xFFFFFFFEu; 0xFFFFFFFEu ] [ for k in [ 1; 3; 5 ] -> byNumber (-(steps k)) ]
    same [ 0x80000000u; 0x80000000u; 0u; 0u; 0x40000000u; 0xC0000000u ] [ byNumber 0.5f; byNumber -0.5f; byNumber 1.0f; byNumber -3.0f; byNumber 0.25f; byNumber -0.25f ]

/// <summary>
/// Planted wrong answers: the processor's conversion, a truncation, a fraction kept in single precision and the loss of
/// the sign are each refused by the same check.
/// </summary>
[<Fact>]
let ``the check refuses the processor's conversion, a truncation, a single fraction and a lost sign`` () =
    for name, wrong in [ "processor conversion", processorConversion; "truncated", truncated; "single fraction", fractionInSingle; "magnitude only", magnitudeOnly ] do
        if (disagreements wrong).IsEmpty then
            Assert.Fail $"the planted {name} answer passes the check"

let private numbers =
    Gen.frequency
        [ 8, Gen.map BitConverter.UInt32BitsToSingle (Gen.map2 (fun high low -> (uint32 high <<< 16) ||| uint32 low) (Gen.choose (0, 0xFFFF)) (Gen.choose (0, 0xFFFF)))
          4, Gen.map (fun unit -> float32 unit / 4096.0f) (Gen.choose (-100000000, 100000000))
          2, Gen.map (fun unit -> float32 unit * float32 (Math.Pow(2.0, -33.0))) (Gen.choose (-100000, 100000)) ]

/// <summary>
/// For any single-precision number, bit patterns of every kind included, the scalar and the vector form equal the exact
/// rule.
/// </summary>
[<Property(MaxTest = 20000)>]
let ``any single precision number gives the exact offset in both forms`` () =
    Prop.forAll (Arb.fromGen numbers) (fun turns -> byNumber turns = exactOffset turns && byLanes turns = exactOffset turns)

/// <summary>
/// Four different values in the lanes of one vector give each its own offset.
/// </summary>
[<Property(MaxTest = 5000)>]
let ``four different values in one vector give each its own offset`` () =
    Prop.forAll (Arb.fromGen (Gen.zip (Gen.zip numbers numbers) (Gen.zip numbers numbers))) (fun ((first, second), (third, fourth)) ->
        let steps = PhaseOffset.ofLanes (Vector128.Create(first, second, third, fourth))
        [ steps.GetElement 0; steps.GetElement 1; steps.GetElement 2; steps.GetElement 3 ] = [ exactOffset first; exactOffset second; exactOffset third; exactOffset fourth ])
