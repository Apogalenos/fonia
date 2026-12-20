module Fonia.Kernels.Tests.PhaseTests

open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The steps of a phase, read through the total pattern.
/// </summary>
/// <param name="steps">The steps of the phase.</param>
/// <returns>The steps since the start of the period.</returns>
let private stepsOf (Phase.Phase steps) = steps

let private patterns =
    Gen.frequency
        [ 1, Gen.elements [ 0u; 1u; 0x3FFFFFFFu; 0x40000000u; 0x7FFFFFFFu; 0x80000000u; 0xBFFFFFFFu; 0xC0000000u; System.UInt32.MaxValue ]
          9, Gen.map uint32 (Gen.choose (0, System.Int32.MaxValue))
          9, Gen.map (fun low -> uint32 low ||| 0x80000000u) (Gen.choose (0, System.Int32.MaxValue)) ]

/// <summary>
/// Steps made by hand give back the steps that were given.
/// </summary>
[<Fact>]
let ``a phase reads back the steps it was made from`` () =
    for steps in [ 0u; 1u; 0x40000000u; 0x80000000u; System.UInt32.MaxValue ] do
        same steps (stepsOf (Phase.ofSteps steps))

    same 0u (stepsOf Phase.zero)

/// <summary>
/// The quadrant and the remainder of the edges of every quadrant, written out by hand.
/// </summary>
[<Fact>]
let ``the edges of each quadrant are placed exactly`` () =
    let cases =
        [ 0u, First, 0u
          1u, First, 1u
          0x3FFFFFFFu, First, 0x3FFFFFFFu
          0x40000000u, Second, 0u
          0x7FFFFFFFu, Second, 0x3FFFFFFFu
          0x80000000u, Third, 0u
          0xBFFFFFFFu, Third, 0x3FFFFFFFu
          0xC0000000u, Fourth, 0u
          System.UInt32.MaxValue, Fourth, 0x3FFFFFFFu ]

    for steps, quadrant, remainder in cases do
        same quadrant (Phase.quadrant (Phase.ofSteps steps))
        same remainder (Phase.remainder (Phase.ofSteps steps))

/// <summary>
/// A quarter, a half and a whole period reached by adding, against the closed form of exact integers.
/// </summary>
[<Fact>]
let ``adding wraps at one whole period`` () =
    let quarter = Phase.ofSteps 0x40000000u
    let half = Phase.add quarter quarter
    same 0x80000000u (stepsOf half)
    same 0u (stepsOf (Phase.add half half))
    same 0u (stepsOf (Phase.add (Phase.ofSteps System.UInt32.MaxValue) (Phase.ofSteps 1u)))
    same System.UInt32.MaxValue (stepsOf (Phase.add (Phase.ofSteps 0u) (Phase.ofSteps System.UInt32.MaxValue)))
    same 0xBFFFFFFFu (stepsOf (Phase.add (Phase.ofSteps 0xC0000000u) (Phase.ofSteps 0xFFFFFFFFu)))

/// <summary>
/// Adding agrees with the sum of the steps taken modulo 2 to the power 32 in unbounded integers.
/// </summary>
[<Property>]
let ``adding is the sum modulo one period`` () =
    Prop.forAll (Arb.fromGen (Gen.zip patterns patterns)) (fun (left, right) ->
        let expected = (bigint left + bigint right) % (bigint 1 <<< 32)
        bigint (stepsOf (Phase.add (Phase.ofSteps left) (Phase.ofSteps right))) = expected)

/// <summary>
/// Taking two to the power k equal steps of one 2 to the power (32 - k)th of a period returns to the start, for each k,
/// whatever the start.
/// </summary>
[<Property>]
let ``a whole number of periods changes nothing`` () =
    Prop.forAll (Arb.fromGen (Gen.zip patterns (Gen.choose (1, 16)))) (fun (start, exponent) ->
        let step = Phase.ofSteps (1u <<< (32 - exponent))

        let arrived = Seq.fold (fun phase _ -> Phase.add step phase) (Phase.ofSteps start) (seq { 1 .. 1 <<< exponent })

        stepsOf arrived = start)

/// <summary>
/// The quadrant's number and the remainder rebuild the steps, and the remainder stays below a quarter.
/// </summary>
[<Property>]
let ``the quadrant and the remainder rebuild the phase`` () =
    Prop.forAll (Arb.fromGen patterns) (fun steps ->
        let phase = Phase.ofSteps steps
        let rebuilt = (Quadrant.index (Phase.quadrant phase) <<< 30) ||| Phase.remainder phase
        rebuilt = steps && Phase.remainder phase < 0x40000000u)

/// <summary>
/// The quadrant is the integer quotient of the steps by a quarter of a period.
/// </summary>
[<Property>]
let ``the quadrant is the quotient by a quarter period`` () =
    Prop.forAll (Arb.fromGen patterns) (fun steps ->
        Quadrant.index (Phase.quadrant (Phase.ofSteps steps)) = steps / 0x40000000u)

/// <summary>
/// Two phases made from the same steps are equal.
/// </summary>
[<Fact>]
let ``phases made from the same steps are equal`` () =
    same (Phase.ofSteps 12345u) (Phase.ofSteps 12345u)

/// <summary>
/// The nearest quadrant and the signed offset of the edges of every quadrant and of every eighth, written out by hand.
/// </summary>
[<Fact>]
let ``the nearest quadrant and the offset are placed exactly at the quarters and the eighths`` () =
    let cases =
        [ 0u, First, 0
          1u, First, 1
          0x1FFFFFFFu, First, 0x1FFFFFFF
          0x20000000u, Second, -0x20000000
          0x20000001u, Second, -0x1FFFFFFF
          0x40000000u, Second, 0
          0x5FFFFFFFu, Second, 0x1FFFFFFF
          0x60000000u, Third, -0x20000000
          0x80000000u, Third, 0
          0x9FFFFFFFu, Third, 0x1FFFFFFF
          0xA0000000u, Fourth, -0x20000000
          0xC0000000u, Fourth, 0
          0xDFFFFFFFu, Fourth, 0x1FFFFFFF
          0xE0000000u, First, -0x20000000
          0xFFFFFFFFu, First, -1 ]

    for steps, quadrant, offset in cases do
        same quadrant (Phase.nearestQuadrant (Phase.ofSteps steps))
        same offset (Phase.offsetFromNearestQuadrant (Phase.ofSteps steps))

/// <summary>
/// The start of the nearest quadrant and the offset rebuild the steps, and the offset is at most an eighth of a period.
/// </summary>
[<Property>]
let ``the nearest quadrant and the offset rebuild the phase`` () =
    Prop.forAll (Arb.fromGen patterns) (fun steps ->
        let phase = Phase.ofSteps steps
        let start = Quadrant.index (Phase.nearestQuadrant phase) <<< 30
        let offset = Phase.offsetFromNearestQuadrant phase
        start + uint32 offset = steps && offset >= -0x20000000 && offset < 0x20000000)
