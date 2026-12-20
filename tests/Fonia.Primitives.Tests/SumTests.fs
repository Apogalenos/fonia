module Fonia.Primitives.Tests.SumTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Primitives

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// The two forms of summing two blocks.
/// </summary>
type private Form =
    | ByNumbers
    | ByLanes

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// Sums two blocks into a target in one of the two forms.
/// </summary>
/// <param name="form">The form that sums the blocks.</param>
/// <param name="first">The first block.</param>
/// <param name="second">The second block.</param>
/// <param name="target">The block written.</param>
let private write form first second target =
    let one = ReadOnlySpan<float32>(first, 0, Array.length first)
    let two = ReadOnlySpan<float32>(second, 0, Array.length second)
    let written = Span<float32>(target, 0, Array.length target)

    match form with
    | ByNumbers -> Sum.addNumbers one two written
    | ByLanes -> Sum.addLanes one two written

/// <summary>
/// Sums two whole blocks in one of the two forms.
/// </summary>
/// <param name="form">The form that sums the blocks.</param>
/// <param name="first">The first block.</param>
/// <param name="second">The second block.</param>
/// <returns>The block written, as long as the first.</returns>
let private applied form first second =
    let target = Array.create (Array.length first) -99.0f
    write form first second target
    target

let private pinnedLengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 1027 ]

let private halfUlp = BitConverter.UInt32BitsToSingle 0x33800000u

let private tinyAboveHalfUlp = BitConverter.UInt32BitsToSingle 0x33800001u

let private onePlusUlp = BitConverter.UInt32BitsToSingle 0x3F800001u

let private smallestSubnormal = BitConverter.UInt32BitsToSingle 0x00000001u

let private smallestNormal = BitConverter.UInt32BitsToSingle 0x00800000u

/// <summary>
/// A block of hand-written formulas with a few edge values mixed in.
/// </summary>
/// <param name="length">The length of the block.</param>
/// <returns>The first block.</returns>
let private firstOf length =
    Array.init length (fun index ->
        match index % 10 with
        | 0 -> 0.0f
        | 1 -> -0.0f
        | 2 -> 1.0f
        | 3 -> -1.0f
        | 4 -> halfUlp
        | 5 -> 3.0e38f
        | 6 -> -3.0e38f
        | 7 -> smallestSubnormal
        | _ -> float32 (index - 13) * 0.37f)

/// <summary>
/// A second block of hand-written formulas with edge values mixed in, chosen to differ from the first.
/// </summary>
/// <param name="length">The length of the block.</param>
/// <returns>The second block.</returns>
let private secondOf length =
    Array.init length (fun index ->
        match index % 10 with
        | 0 -> -0.0f
        | 1 -> 0.0f
        | 2 -> -1.0f
        | 3 -> 1.0f
        | 4 -> halfUlp
        | 5 -> 3.0e38f
        | 6 -> -3.0e38f
        | 7 -> smallestSubnormal
        | 8 -> 1.0e20f
        | _ -> float32 (index % 7) - 2.5f)

let private nonNaNPattern =
    Gen.map2 (fun high low -> (uint32 high <<< 16) ||| uint32 low) (Gen.choose (0, 0xFFFF)) (Gen.choose (0, 0xFFFF))
    |> Gen.filter (fun bits -> not (Single.IsNaN(BitConverter.UInt32BitsToSingle bits)))
    |> Gen.map BitConverter.UInt32BitsToSingle

let private randomBlocks =
    Gen.choose (0, 70)
    |> Gen.bind (fun length -> Gen.zip (Gen.arrayOfLength length nonNaNPattern) (Gen.arrayOfLength length nonNaNPattern))
    |> Arb.fromGen

/// <summary>
/// The sum of two blocks gives the hand-built bit patterns: the signs of zero, exact cancellation, ties to even,
/// subnormal sums, overflow and absorption, in both forms.
/// </summary>
[<Fact>]
let ``the sum of two blocks gives the hand-built bit patterns in both forms`` () =
    let first =
        [| 0.0f
           0.0f
           -0.0f
           -0.0f
           1.5f
           1.0f
           1.0f
           1.0f
           onePlusUlp
           smallestSubnormal
           smallestSubnormal
           3.0e38f
           -3.0e38f
           Single.PositiveInfinity
           1.0e20f
           1.0e-30f |]

    let second =
        [| 0.0f
           -0.0f
           0.0f
           -0.0f
           -1.5f
           halfUlp
           tinyAboveHalfUlp
           1.5f * halfUlp
           halfUlp
           smallestSubnormal
           smallestNormal
           3.0e38f
           -3.0e38f
           1.0f
           1.0f
           -1.0e-30f |]

    let expected =
        [| 0x00000000u
           0x00000000u
           0x00000000u
           0x80000000u
           0x00000000u
           0x3F800000u
           0x3F800001u
           0x3F800001u
           0x3F800002u
           0x00000002u
           0x00800001u
           0x7F800000u
           0xFF800000u
           0x7F800000u
           0x60AD78ECu
           0x00000000u |]

    for form in [ ByNumbers; ByLanes ] do
        same expected (patternsOf (applied form first second))

/// <summary>
/// With a quiet not-a-number in both operands the result carries the first operand's bit pattern, in both forms.
/// </summary>
[<Fact>]
let ``the first operands not-a-number payload is kept in both forms`` () =
    let first = [| BitConverter.UInt32BitsToSingle 0x7FC00001u |]
    let second = [| BitConverter.UInt32BitsToSingle 0x7FC00002u |]

    for form in [ ByNumbers; ByLanes ] do
        same [| 0x7FC00001u |] (patternsOf (applied form first second))

/// <summary>
/// On every pinned length the scalar form, the lane form and plain array addition give the same bits.
/// </summary>
[<Fact>]
let ``both forms equal plain addition on every pinned length`` () =
    for length in pinnedLengths do
        let first = firstOf length
        let second = secondOf length
        let written = Array.map2 (+) first second
        same (patternsOf written) (patternsOf (applied ByNumbers first second))
        same (patternsOf written) (patternsOf (applied ByLanes first second))

/// <summary>
/// On arbitrary blocks of random non-not-a-number patterns of length zero to seventy, the scalar form, the lane form and
/// plain array addition agree bit for bit.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``the scalar form the lane form and array addition agree bit for bit`` () =
    Prop.forAll randomBlocks (fun (first, second) ->
        let written = Array.map2 (+) first second
        let byNumbers = applied ByNumbers first second
        let byLanes = applied ByLanes first second
        patternsOf byNumbers = patternsOf written
        && patternsOf byLanes = patternsOf written
        && patternsOf byNumbers = patternsOf byLanes)

/// <summary>
/// Writing into either source gives the same bits as writing into a separate target, in both forms and at the pinned
/// lengths of the alias.
/// </summary>
[<Fact>]
let ``writing over either source gives the same bits as writing elsewhere`` () =
    for length in [ 0; 1; 5; 8; 33 ] do
        let first = firstOf length
        let second = secondOf length

        for form in [ ByNumbers; ByLanes ] do
            let elsewhere = applied form first second
            let overFirst = Array.copy first
            let overSecond = Array.copy second
            write form overFirst second overFirst
            write form first overSecond overSecond
            same (patternsOf elsewhere) (patternsOf overFirst)
            same (patternsOf elsewhere) (patternsOf overSecond)

/// <summary>
/// Only as many samples are written as the three spans hold, and the rest of the target keeps its sentinel pattern, in
/// both forms.
/// </summary>
[<Fact>]
let ``only as many samples are written as the shortest of the three spans holds`` () =
    let first = [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f; 6.0f |]
    let second = [| 10.0f; 20.0f; 30.0f; 40.0f; 50.0f |]
    let longer = [| 10.0f; 20.0f; 30.0f; 40.0f; 50.0f; 60.0f |]
    let shorterFirst = [| 1.0f; 2.0f; 3.0f; 4.0f |]

    for form in [ ByNumbers; ByLanes ] do
        let shortSecond = Array.create 6 -99.0f
        write form first second shortSecond
        same (patternsOf [| 11.0f; 22.0f; 33.0f; 44.0f; 55.0f; -99.0f |]) (patternsOf shortSecond)

        let shortFirst = Array.create 6 -99.0f
        write form shorterFirst longer shortFirst
        same (patternsOf [| 11.0f; 22.0f; 33.0f; 44.0f; -99.0f; -99.0f |]) (patternsOf shortFirst)

        let shortTarget = Array.create 6 -99.0f

        match form with
        | ByNumbers -> Sum.addNumbers (ReadOnlySpan<float32> first) (ReadOnlySpan<float32> longer) (Span<float32>(shortTarget, 0, 3))
        | ByLanes -> Sum.addLanes (ReadOnlySpan<float32> first) (ReadOnlySpan<float32> longer) (Span<float32>(shortTarget, 0, 3))

        same (patternsOf [| 11.0f; 22.0f; 33.0f; -99.0f; -99.0f; -99.0f |]) (patternsOf shortTarget)

/// <summary>
/// The sum does not depend on the order of the operands bit for bit on pairs without a not-a-number, in both forms.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``the sum does not depend on the order of two operands without a not-a-number`` () =
    Prop.forAll randomBlocks (fun (first, second) ->
        let straightNumbers = applied ByNumbers first second
        let reversedNumbers = applied ByNumbers second first
        let straightLanes = applied ByLanes first second
        let reversedLanes = applied ByLanes second first
        patternsOf straightNumbers = patternsOf reversedNumbers
        && patternsOf straightLanes = patternsOf reversedLanes)
