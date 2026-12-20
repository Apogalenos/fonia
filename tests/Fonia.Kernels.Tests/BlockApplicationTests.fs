module Fonia.Kernels.Tests.BlockApplicationTests

open System
open System.Runtime.Intrinsics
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
/// A body of two constants: twice the number, plus one.
/// </summary>
[<Struct>]
type DoublePlusOne =
    interface IMapBody with
        /// <summary>Twice the number, plus one.</summary>
        /// <param name="value">The number.</param>
        /// <returns>The result.</returns>
        member _.Number value = value * 2.0f + 1.0f
        /// <summary>The same on four lanes.</summary>
        /// <param name="values">The numbers.</param>
        /// <returns>The results.</returns>
        member _.Lanes values = values * Vector128.Create 2.0f + Vector128.Create 1.0f

/// <summary>
/// A body with a division, so that a reordering would change bits: the number squared over three.
/// </summary>
[<Struct>]
type SquareOverThree =
    interface IMapBody with
        /// <summary>The number squared over three.</summary>
        /// <param name="value">The number.</param>
        /// <returns>The result.</returns>
        member _.Number value = value * value / 3.0f
        /// <summary>The same on four lanes.</summary>
        /// <param name="values">The numbers.</param>
        /// <returns>The results.</returns>
        member _.Lanes values = values * values / Vector128.Create 3.0f

let private lengths = [ 0; 1; 3; 4; 5; 7; 8; 9; 15; 16; 17; 31; 32; 33; 37; 71 ]

/// <summary>
/// A ramp of unequal numbers of both signs.
/// </summary>
/// <param name="length">The number of elements.</param>
/// <returns>The ramp.</returns>
let private ramp length = Array.init length (fun index -> float32 (index - 5) * 0.37f)

/// <summary>
/// Applies a body to a copy of a block with the scalar form.
/// </summary>
/// <param name="body">The body.</param>
/// <param name="source">The numbers.</param>
/// <returns>The block written.</returns>
let private byNumbers body source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapNumbers body (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// Applies a body to a copy of a block with the vector form.
/// </summary>
/// <param name="body">The body.</param>
/// <param name="source">The numbers.</param>
/// <returns>The block written.</returns>
let private byLanes body source =
    let target = Array.zeroCreate (Array.length source)
    BlockApplication.mapLanes body (ReadOnlySpan<float32> source) (Span<float32> target)
    target

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit and tells zeros of different signs apart.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// Both forms give, at each index, the value the body's formula gives, written out by hand, on every length.
/// </summary>
[<Fact>]
let ``each index holds the value the body gives by hand`` () =
    for length in lengths do
        let source = ramp length
        let doubled = source |> Array.map (fun each -> each * 2.0f + 1.0f)
        let squared = source |> Array.map (fun each -> each * each / 3.0f)
        same (patternsOf doubled) (patternsOf (byNumbers (DoublePlusOne()) source))
        same (patternsOf doubled) (patternsOf (byLanes (DoublePlusOne()) source))
        same (patternsOf squared) (patternsOf (byNumbers (SquareOverThree()) source))
        same (patternsOf squared) (patternsOf (byLanes (SquareOverThree()) source))

/// <summary>
/// The vector form equals the scalar form bit for bit on any block of up to 71 numbers.
/// </summary>
[<Property>]
let ``the vector application equals the scalar application`` () =
    let pool = [| 1.0e8f; 1.0f; -1.0e8f; 0.1f; 3.3f; -0.7f; 0.0f; -0.0f; 1.0e-30f; 123456.78f |]

    let blocks = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.arrayOfLength length (Gen.elements pool))

    Prop.forAll (Arb.fromGen blocks) (fun source ->
        patternsOf (byNumbers (SquareOverThree()) source) = patternsOf (byLanes (SquareOverThree()) source))

/// <summary>
/// A block written over itself is the same as one written elsewhere: no element is read after it was written.
/// </summary>
[<Fact>]
let ``a block may be applied over itself`` () =
    for length in lengths do
        let source = ramp length
        let expected = byNumbers (DoublePlusOne()) source
        let inPlace = Array.copy source
        BlockApplication.mapLanes (DoublePlusOne()) (ReadOnlySpan<float32> inPlace) (Span<float32> inPlace)
        same (patternsOf expected) (patternsOf inPlace)
        let inPlaceByNumbers = Array.copy source
        BlockApplication.mapNumbers (DoublePlusOne()) (ReadOnlySpan<float32> inPlaceByNumbers) (Span<float32> inPlaceByNumbers)
        same (patternsOf expected) (patternsOf inPlaceByNumbers)

/// <summary>
/// The target is written for as many elements as both spans hold, and not one beyond.
/// </summary>
[<Fact>]
let ``only as many elements as both spans hold are written`` () =
    for sourceLength, targetLength in [ 9, 5; 5, 9; 3, 0; 0, 3; 4, 4; 17, 8 ] do
        let source = ramp sourceLength
        let expectedValues = Array.init (min sourceLength targetLength) (fun index -> source[index] * 2.0f + 1.0f)
        let written = Array.length expectedValues
        let untouched = Array.create (targetLength - written) -99.0f

        let byNumbers = Array.create targetLength -99.0f
        BlockApplication.mapNumbers (DoublePlusOne()) (ReadOnlySpan<float32> source) (Span<float32> byNumbers)
        same expectedValues byNumbers[.. written - 1]
        same untouched byNumbers[written..]

        let byLanes = Array.create targetLength -99.0f
        BlockApplication.mapLanes (DoublePlusOne()) (ReadOnlySpan<float32> source) (Span<float32> byLanes)
        same expectedValues byLanes[.. written - 1]
        same untouched byLanes[written..]

/// <summary>
/// A phase body of two constants: the steps as a number, and the same on four lanes.
/// </summary>
[<Struct>]
type StepsAsNumber =
    interface IPhaseBody with
        /// <summary>The steps as a float32.</summary>
        /// <param name="steps">The steps.</param>
        /// <returns>The number.</returns>
        member _.Number steps = float32 (steps >>> 8)
        /// <summary>The same on four lanes.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <returns>The numbers.</returns>
        member _.Lanes steps = Vector128.ConvertToSingle(Vector128.ShiftRightLogical(steps, 8).AsInt32())

/// <summary>
/// Blocks of phases are applied over as many elements as both spans hold, by both forms, and nothing beyond is written.
/// </summary>
[<Fact>]
let ``a body on phases writes only as many elements as both spans hold`` () =
    for sourceLength, targetLength in [ 9, 5; 5, 9; 3, 0; 0, 3; 4, 4; 17, 8; 7, 7 ] do
        let source = Array.init sourceLength (fun index -> uint32 (index + 1) * 0x01234567u)
        let written = min sourceLength targetLength
        let expectedValues = Array.init written (fun index -> float32 (source[index] >>> 8))

        let byNumbers = Array.create targetLength -99.0f
        BlockApplication.mapNumbers (StepsAsNumber()) (ReadOnlySpan<uint32> source) (Span<float32> byNumbers)
        same expectedValues byNumbers[.. written - 1]
        same (Array.create (targetLength - written) -99.0f) byNumbers[written..]

        let byLanes = Array.create targetLength -99.0f
        BlockApplication.mapLanes (StepsAsNumber()) (ReadOnlySpan<uint32> source) (Span<float32> byLanes)
        same expectedValues byLanes[.. written - 1]
        same (Array.create (targetLength - written) -99.0f) byLanes[written..]

/// <summary>
/// A body generated from the index, with a division so that a reordering would change bits.
/// </summary>
[<Struct>]
type ThirdsFromOne =
    interface IIndexBody with
        /// <summary>The index over three, plus a quarter.</summary>
        /// <param name="index">The index.</param>
        /// <returns>The value.</returns>
        member _.Number index = float32 index / 3.0f + 0.25f
        /// <summary>The same at four consecutive indices.</summary>
        /// <param name="first">The first index.</param>
        /// <returns>The four values.</returns>
        member _.Lanes first =
            Vector128.Create(float32 first, float32 (first + 1), float32 (first + 2), float32 (first + 3)) / Vector128.Create 3.0f + Vector128.Create 0.25f

/// <summary>
/// A body over a running phase: the phase's top 24 bits over 2 to the power 24, and an increment that depends on the
/// position on a clock, so that a block cut in two must carry the phase and the clock to give the same bits.
/// </summary>
[<Struct>]
type RunningPhase =
    {
        /// The clock of the first sample of the block.
        Clock: int
    }

    interface IUnfoldBody with
        /// <summary>The phase's top 24 bits over 2 to the power 24.</summary>
        /// <param name="steps">The steps.</param>
        /// <returns>The value.</returns>
        member _.Number steps = float32 (int (steps >>> 8)) / 16777216.0f
        /// <summary>The same on four phases.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <returns>The values.</returns>
        member _.Lanes steps = Vector128.ConvertToSingle(Vector128.ShiftRightLogical(steps, 8).AsInt32()) / Vector128.Create 16777216.0f
        /// <summary>An increment that changes with the clock and wraps.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = uint32 (body.Clock + index) * 0x9E3779B1u + 12345u

/// <summary>
/// The blocks that the two forms of unfolding give for a start phase and a clock, and the phase each ends on.
/// </summary>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The scalar block and its last phase, and the vector block and its last phase.</returns>
let private unfolded clock start length =
    let byNumbers = Array.zeroCreate length
    let endOfNumbers = BlockApplication.unfoldNumbers { Clock = clock } (Phase.ofSteps start) (Span<float32> byNumbers)
    let byLanes = Array.zeroCreate length
    let endOfLanes = BlockApplication.unfoldLanes { Clock = clock } (Phase.ofSteps start) (Span<float32> byLanes)
    (byNumbers, endOfNumbers), (byLanes, endOfLanes)

/// <summary>
/// The block and the last phase of unfolding, written out by hand as a running sum of the increments.
/// </summary>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The values and the phase after the last.</returns>
let private unfoldedByHand clock start length =
    let phases = List.scan (fun steps index -> steps + (uint32 (clock + index) * 0x9E3779B1u + 12345u)) start [ 0 .. length - 1 ]
    let values = phases |> List.take length |> List.map (fun steps -> float32 (int (steps >>> 8)) / 16777216.0f)
    Array.ofList values, Phase.ofSteps (List.last phases)

/// <summary>
/// A block generated from the index holds, at each index, the value of the body by hand, in both forms, on every length.
/// </summary>
[<Fact>]
let ``a generated block holds the value of the index in both forms`` () =
    for length in lengths do
        let expected = Array.init length (fun index -> float32 index / 3.0f + 0.25f)
        let byNumbers = Array.create length -99.0f
        BlockApplication.fillNumbers (ThirdsFromOne()) (Span<float32> byNumbers)
        let byLanes = Array.create length -99.0f
        BlockApplication.fillLanes (ThirdsFromOne()) (Span<float32> byLanes)
        same (patternsOf expected) (patternsOf byNumbers)
        same (patternsOf expected) (patternsOf byLanes)

/// <summary>
/// An unfolded block holds the running sum of the increments, by hand, and ends on the phase after the last sample, in
/// both forms, on every length and from a start that wraps.
/// </summary>
[<Fact>]
let ``an unfolded block holds the running sum of the increments and returns the next phase`` () =
    for start in [ 0u; 0xFFFFFF00u; 0x7FFFFFFFu ] do
        for clock in [ 0; 1000; 2147000000 ] do
            for length in lengths do
                let expected, expectedEnd = unfoldedByHand clock start length
                let (byNumbers, endOfNumbers), (byLanes, endOfLanes) = unfolded clock start length
                same (patternsOf expected) (patternsOf byNumbers)
                same (patternsOf expected) (patternsOf byLanes)
                same expectedEnd endOfNumbers
                same expectedEnd endOfLanes

/// <summary>
/// Cutting a block anywhere, and beginning the second with the phase the first returned on the clock where it stopped,
/// gives the same bits and the same last phase as the whole.
/// </summary>
[<Property>]
let ``an unfolded block cut anywhere gives the same bits and the same last phase`` () =
    let cuts = Gen.choose (0, 71) |> Gen.bind (fun length -> Gen.choose (0, length) |> Gen.map (fun cut -> length, cut))

    Prop.forAll (Arb.fromGen (Gen.zip cuts (Gen.choose (0, Int32.MaxValue)))) (fun ((length, cut), start) ->
        let whole = Array.zeroCreate length
        let endOfWhole = BlockApplication.unfoldLanes { Clock = 40 } (Phase.ofSteps (uint32 start)) (Span<float32> whole)
        let head = Array.zeroCreate cut
        let middle = BlockApplication.unfoldLanes { Clock = 40 } (Phase.ofSteps (uint32 start)) (Span<float32> head)
        let tail = Array.zeroCreate (length - cut)
        let endOfTail = BlockApplication.unfoldNumbers { Clock = 40 + cut } middle (Span<float32> tail)
        patternsOf whole = patternsOf (Array.append head tail) && endOfWhole = endOfTail)

/// <summary>
/// A second block that begins again from the first block's start phase, in place of the phase the first returned, is not
/// the whole: the check above would refuse it.
/// </summary>
[<Fact>]
let ``a block that forgets the phase it ended on is not the whole`` () =
    let whole, _ = unfoldedByHand 40 5u 20
    let head, _ = unfoldedByHand 40 5u 8
    let tail, _ = unfoldedByHand 48 5u 12
    same false (patternsOf whole = patternsOf (Array.append head tail))

/// <summary>
/// A body of two blocks that is not symmetric and has a division, so that swapped sources or a reordering would change
/// bits: the first over three, less the second.
/// </summary>
[<Struct>]
type ThirdLessSecond =
    interface IPairBody with
        /// <summary>The first over three, less the second.</summary>
        /// <param name="first">The number of the first block.</param>
        /// <param name="second">The number of the second block.</param>
        /// <returns>The result.</returns>
        member _.Number(first, second) = first / 3.0f - second
        /// <summary>The same on four lanes.</summary>
        /// <param name="first">The numbers of the first block.</param>
        /// <param name="second">The numbers of the second block.</param>
        /// <returns>The results.</returns>
        member _.Lanes(first, second) = first / Vector128.Create 3.0f - second

/// <summary>
/// Applies the pair body to two blocks by the scalar or the vector form, over as many elements as all three blocks hold.
/// </summary>
/// <param name="vector">True for the vector form.</param>
/// <param name="target">The block written; it may be either source.</param>
/// <param name="first">The first block.</param>
/// <param name="second">The second block.</param>
let private zippedInto vector target first second =
    let count = min (min (Array.length first) (Array.length second)) (Array.length target)
    let one = ReadOnlySpan<float32>(first, 0, count)
    let two = ReadOnlySpan<float32>(second, 0, count)
    let written = Span<float32>(target, 0, count)

    match vector with
    | true -> BlockApplication.zipLanes (ThirdLessSecond()) one two written
    | false -> BlockApplication.zipNumbers (ThirdLessSecond()) one two written

/// <summary>
/// Applies the pair body to two blocks, writing a target as long as the shortest of them, by the scalar or the vector form.
/// </summary>
/// <param name="vector">True for the vector form.</param>
/// <param name="first">The first block.</param>
/// <param name="second">The second block.</param>
/// <returns>The block written.</returns>
let private zipped vector first second =
    let target = Array.create (min (Array.length first) (Array.length second)) -99.0f
    zippedInto vector target first second
    target

/// <summary>
/// Each index holds the body of the pair at that index, the first source first, on every pinned length.
/// </summary>
[<Fact>]
let ``each index of a zipped block holds the body of the pair by hand`` () =
    for length in lengths do
        let first = ramp length
        let second = Array.init length (fun index -> float32 (index % 5) - 1.5f)
        let expected = Array.init length (fun index -> first[index] / 3.0f - second[index])

        for vector in [ false; true ] do
            same (patternsOf expected) (patternsOf (zipped vector first second))

/// <summary>
/// The vector form equals the scalar form bit for bit on any two blocks of up to 71 numbers.
/// </summary>
[<Property(MaxTest = 1000)>]
let ``the vector zip equals the scalar zip`` () =
    let pool = [| 1.0e8f; 1.0f; -1.0e8f; 0.1f; 3.3f; -0.7f; 0.0f; -0.0f; 1.0e-30f; 123456.78f |]

    let blocks =
        Gen.choose (0, 71)
        |> Gen.bind (fun length -> Gen.zip (Gen.arrayOfLength length (Gen.elements pool)) (Gen.arrayOfLength length (Gen.elements pool)))

    Prop.forAll (Arb.fromGen blocks) (fun (first, second) -> patternsOf (zipped false first second) = patternsOf (zipped true first second))

/// <summary>
/// Only as many elements are written as the shortest of the three spans holds, and the unused lanes of a tail are never
/// written.
/// </summary>
[<Fact>]
let ``a zip writes only as many elements as the three spans hold`` () =
    let first = ramp 20
    let second = ramp 17

    for vector in [ false; true ] do
        for length in [ 0; 1; 3; 5; 17 ] do
            let target = Array.create 20 -99.0f
            let one = ReadOnlySpan<float32>(first, 0, 20)
            let two = ReadOnlySpan<float32>(second, 0, 17)
            let written = Span<float32>(target, 0, length)

            match vector with
            | true -> BlockApplication.zipLanes (ThirdLessSecond()) one two written
            | false -> BlockApplication.zipNumbers (ThirdLessSecond()) one two written

            same (patternsOf [| for index in 0 .. length - 1 -> first[index] / 3.0f - second[index] |]) (patternsOf target[.. length - 1])
            same (Array.create (20 - length) -99.0f) target[length..]

/// <summary>
/// A block written over either source is the same as one written elsewhere: no element is read after it was written.
/// </summary>
[<Fact>]
let ``a zip may be written over either source`` () =
    let first = ramp 37
    let second = Array.init 37 (fun index -> float32 (index % 5) - 1.5f)
    let elsewhere = zipped true first second

    for vector in [ false; true ] do
        let overFirst = Array.copy first
        let overSecond = Array.copy second
        zippedInto vector overFirst overFirst second
        zippedInto vector overSecond first overSecond
        same (patternsOf elsewhere) (patternsOf overFirst)
        same (patternsOf elsewhere) (patternsOf overSecond)

/// <summary>
/// A body over a flanked phase that packs the low bytes of the steps, of the increment that led to the sample and of the
/// one that leaves it into one whole number, so that every one of the three is seen exactly; the increments follow a
/// clock and wrap.
/// </summary>
[<Struct>]
type PackedFlanks =
    {
        /// The clock of the first sample of the block.
        Clock: int
    }

    interface IUnfoldFlankedBody with
        /// <summary>The three low bytes packed in one number.</summary>
        /// <param name="steps">The steps.</param>
        /// <param name="led">The increment that led to the sample.</param>
        /// <param name="leaving">The increment that leaves the sample.</param>
        /// <returns>The value.</returns>
        member _.Number(steps, led, leaving) = float32 (int (((steps &&& 255u) <<< 16) ||| ((led &&& 255u) <<< 8) ||| (leaving &&& 255u)))
        /// <summary>The same on four phases.</summary>
        /// <param name="steps">The steps of four phases.</param>
        /// <param name="led">The increments that led to the four samples.</param>
        /// <param name="leaving">The increments that leave the four samples.</param>
        /// <returns>The values.</returns>
        member _.Lanes(steps, led, leaving) =
            let mask = Vector128.Create 255u
            Vector128.ConvertToSingle((Vector128.ShiftLeft(steps &&& mask, 16) ||| Vector128.ShiftLeft(led &&& mask, 8) ||| (leaving &&& mask)).AsInt32())
        /// <summary>An increment that changes with the clock and wraps, also before the block.</summary>
        /// <param name="index">The index from the start of the block, minus one for the sample before it.</param>
        /// <returns>The steps.</returns>
        member body.Increment index = uint32 (body.Clock + index) * 0x9E3779B1u + 12345u

/// <summary>
/// The packed block and the last phase of flanked unfolding, written out by hand from the increments of every clock.
/// </summary>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The values and the phase after the last.</returns>
let private flankedByHand clock start length =
    let increment index = uint32 (clock + index) * 0x9E3779B1u + 12345u
    let phases = List.scan (fun steps index -> steps + increment index) start [ 0 .. length - 1 ]

    let values =
        [ for index in 0 .. length - 1 -> float32 (int (((phases[index] &&& 255u) <<< 16) ||| ((increment (index - 1) &&& 255u) <<< 8) ||| (increment index &&& 255u))) ]

    Array.ofList values, Phase.ofSteps (List.last phases)

/// <summary>
/// The blocks that the two forms of flanked unfolding give for a start phase and a clock, and the phase each ends on.
/// </summary>
/// <param name="clock">The clock of the first sample.</param>
/// <param name="start">The steps of the first phase.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The scalar block and its last phase, and the vector block and its last phase.</returns>
let private flanked clock start length =
    let byNumbers = Array.zeroCreate length
    let endOfNumbers = FlankedApplication.unfoldNumbers { Clock = clock } (Phase.ofSteps start) (Span<float32> byNumbers)
    let byLanes = Array.zeroCreate length
    let endOfLanes = FlankedApplication.unfoldLanes { Clock = clock } (Phase.ofSteps start) (Span<float32> byLanes)
    (byNumbers, endOfNumbers), (byLanes, endOfLanes)

/// <summary>
/// A flanked block holds, at each index, the steps, the increment of the index before and the increment of the index, by
/// hand, in both forms, on every length: the first sample sees the increment of the clock before the block.
/// </summary>
[<Fact>]
let ``a flanked block holds the steps and the two increments that flank each sample`` () =
    for length in lengths do
        for start in [ 0u; 0xFFFFFF80u; 0x12345679u ] do
            for clock in [ 0; 40; -3 ] do
                let expected, expectedEnd = flankedByHand clock start length
                let (byNumbers, endOfNumbers), (byLanes, endOfLanes) = flanked clock start length
                same (patternsOf expected) (patternsOf byNumbers)
                same (patternsOf expected) (patternsOf byLanes)
                same expectedEnd endOfNumbers
                same expectedEnd endOfLanes

/// <summary>
/// A flanked block cut anywhere gives the same bits and the same last phase as the whole: the second block reads the
/// increment that led to its first sample from its own clock.
/// </summary>
[<Property>]
let ``a flanked block cut anywhere gives the same bits and the same last phase`` () =
    let cuts = Gen.choose (0, 70) |> Gen.bind (fun length -> Gen.choose (0, length) |> Gen.map (fun cut -> length, cut))

    Prop.forAll (Arb.fromGen (Gen.zip cuts (Gen.choose (0, Int32.MaxValue)))) (fun ((length, cut), start) ->
        let whole = Array.zeroCreate length
        let endOfWhole = FlankedApplication.unfoldLanes { Clock = 40 } (Phase.ofSteps (uint32 start)) (Span<float32> whole)
        let head = Array.zeroCreate cut
        let middle = FlankedApplication.unfoldLanes { Clock = 40 } (Phase.ofSteps (uint32 start)) (Span<float32> head)
        let tail = Array.zeroCreate (length - cut)
        let endOfTail = FlankedApplication.unfoldNumbers { Clock = 40 + cut } middle (Span<float32> tail)
        patternsOf whole = patternsOf (Array.append head tail) && endOfWhole = endOfTail)

/// <summary>
/// A running sum with a state of one float32: the lane c's one-pole has the same shape of state.
/// </summary>
[<Struct>]
type RunningSum =
    | RunningSum

    interface IRecurrenceBody<float32> with
        /// <summary>The sum so far plus the sample, written and kept.</summary>
        /// <param name="state">The sum before the sample.</param>
        /// <param name="value">The sample.</param>
        /// <returns>The new sum, as the number written and as the next state.</returns>
        member _.Step(state, value) =
            let total = state + value
            struct (total, total)

/// <summary>
/// The two last samples, the state of a body that needs two numbers.
/// </summary>
[<Struct>]
type LastTwo =
    {
        /// The sample one back.
        OneBack: float32
        /// The sample two back.
        TwoBack: float32
    }

/// <summary>
/// The two last samples kept in a state of two float32: the sum of a sample and the one two before it.
/// </summary>
[<Struct>]
type TwoBack =
    | TwoBack

    interface IRecurrenceBody<LastTwo> with
        /// <summary>The sample plus the one two samples back, and the two last samples kept.</summary>
        /// <param name="state">The sample one back and the sample two back.</param>
        /// <param name="value">The sample.</param>
        /// <returns>The number written and the next state.</returns>
        member _.Step(state, value) = struct (value + state.TwoBack, { OneBack = value; TwoBack = state.OneBack })

/// <summary>
/// A sum moved by a control block: the state plus the sample times its control value.
/// </summary>
[<Struct>]
type ControlledSum =
    | ControlledSum

    interface IControlledRecurrenceBody<float32> with
        /// <summary>The sum so far plus the sample times the control, written and kept.</summary>
        /// <param name="state">The sum before the sample.</param>
        /// <param name="value">The sample.</param>
        /// <param name="control">The control value.</param>
        /// <returns>The new sum, as the number written and as the next state.</returns>
        member _.Step(state, value, control) =
            let total = state + value * control
            struct (total, total)

/// <summary>
/// A running sum over a block of whole numbers, in one piece or cut where the pieces say.
/// </summary>
/// <param name="start">The state before the block.</param>
/// <param name="pieces">The lengths of the pieces in order; the last takes what remains.</param>
/// <param name="source">The block read.</param>
/// <returns>The block written and the state after it.</returns>
let private summed start pieces source =
    let cuts = pieces |> List.scan (+) 0 |> List.map (fun cut -> min cut (Array.length source))

    (cuts @ [ Array.length source ])
    |> List.pairwise
    |> List.fold
        (fun (written, state) (first, last) ->
            let part = source[first .. last - 1]
            let target = Array.create part.Length -99.0f
            let next = BlockApplication.recurrence RunningSum state (ReadOnlySpan<float32> part) (Span<float32> target)
            Array.append written target, next)
        ([||], start)

/// <summary>
/// A running sum of the whole numbers one to ten gives the triangle numbers and ends in fifty-five, worked out by hand.
/// </summary>
[<Fact>]
let ``a recurrence of a running sum gives the triangle numbers and the last sum`` () =
    let written, final = summed 0.0f [] (Array.init 10 (fun index -> float32 (index + 1)))
    same [| 1.0f; 3.0f; 6.0f; 10.0f; 15.0f; 21.0f; 28.0f; 36.0f; 45.0f; 55.0f |] written
    same 55.0f final

/// <summary>
/// A block of no samples writes nothing and gives the start back, bit for bit; a block of one sample is the start plus it.
/// </summary>
[<Fact>]
let ``a recurrence of no samples gives the start back and one sample gives its sum`` () =
    let written, final = summed -0.0f [] [||]
    same 0 written.Length
    same (BitConverter.SingleToUInt32Bits -0.0f) (BitConverter.SingleToUInt32Bits final)
    let one, last = summed 2.5f [] [| 4.0f |]
    same [| 6.5f |] one
    same 6.5f last

/// <summary>
/// Every length from zero to forty, odd ones among them, gives the head of the long running sum, and the state is the
/// last sum, worked out by hand as n (n + 1) / 2.
/// </summary>
[<Fact>]
let ``a recurrence of every length is the head of the long one`` () =
    for length in 0..40 do
        let written, final = summed 0.0f [] (Array.create length 1.0f)
        same (Array.init length (fun index -> float32 (index + 1))) written
        same (float32 length) final

/// <summary>
/// The state returned by a block is the state a continuation needs: a block cut into any pieces gives the same samples and
/// the same last state as the block in one piece.
/// </summary>
[<Property>]
let ``a recurrence cut anywhere gives the same samples and the same last state`` () =
    let pieces = Gen.choose (0, 8) |> Gen.bind (fun count -> Gen.listOfLength count (Gen.choose (0, 20)))
    let sources = Gen.arrayOfLength 60 (Gen.choose (-8, 8) |> Gen.map float32)

    Prop.forAll (Arb.fromGen (Gen.zip pieces sources)) (fun (lengths, source) -> summed 0.25f [] source = summed 0.25f lengths source)

/// <summary>
/// The target may be the source: each sample is read before it is written.
/// </summary>
[<Fact>]
let ``a recurrence may write over its source`` () =
    let block = Array.init 17 (fun index -> float32 (index % 5))
    let separate, final = summed 0.0f [] block
    let next = BlockApplication.recurrence RunningSum 0.0f (ReadOnlySpan<float32> block) (Span<float32> block)
    same separate block
    same final next

/// <summary>
/// As many samples are processed as both spans hold: a short target stops the state at its length.
/// </summary>
[<Fact>]
let ``a recurrence stops at the shorter of the two spans`` () =
    let source = [| 1.0f; 2.0f; 3.0f; 4.0f; 5.0f |]
    let target = Array.create 3 -99.0f
    let final = BlockApplication.recurrence RunningSum 0.0f (ReadOnlySpan<float32> source) (Span<float32> target)
    same [| 1.0f; 3.0f; 6.0f |] target
    same 6.0f final

/// <summary>
/// A state of two numbers is carried too: the sample plus the one two before it, with the two last samples as state.
/// </summary>
[<Fact>]
let ``a recurrence carries a state of two numbers`` () =
    let source = [| 1.0f; 2.0f; 4.0f; 8.0f; 16.0f |]
    let target = Array.create 5 -99.0f
    let final = BlockApplication.recurrence TwoBack { OneBack = 0.0f; TwoBack = 0.0f } (ReadOnlySpan<float32> source) (Span<float32> target)
    same [| 1.0f; 2.0f; 5.0f; 10.0f; 20.0f |] target
    same (16.0f, 8.0f) (final.OneBack, final.TwoBack)

/// <summary>
/// A controlled recurrence adds each sample times its control value: worked out by hand on ones and the controls 0 to 4.
/// </summary>
[<Fact>]
let ``a controlled recurrence follows its control block and stops at the shortest of the three spans`` () =
    let control = [| 0.0f; 1.0f; 2.0f; 3.0f; 4.0f |]
    let source = Array.create 5 1.0f
    let target = Array.create 5 -99.0f
    let final = BlockApplication.controlledRecurrence ControlledSum 0.0f (ReadOnlySpan<float32> control) (ReadOnlySpan<float32> source) (Span<float32> target)
    same [| 0.0f; 1.0f; 3.0f; 6.0f; 10.0f |] target
    same 10.0f final
    let short = Array.create 5 -99.0f
    let last = BlockApplication.controlledRecurrence ControlledSum 0.0f (ReadOnlySpan<float32> control[0..2]) (ReadOnlySpan<float32> source) (Span<float32> short)
    same [| 0.0f; 1.0f; 3.0f; -99.0f; -99.0f |] short
    same 3.0f last

/// <summary>
/// A controlled recurrence may write over its source, and a cut block carries the state on.
/// </summary>
[<Fact>]
let ``a controlled recurrence may write over its source and carries its state across a cut`` () =
    let control = Array.init 12 (fun index -> float32 (index % 4))
    let source = Array.init 12 (fun index -> float32 (index % 3 + 1))
    let whole = Array.copy source
    let final = BlockApplication.controlledRecurrence ControlledSum 0.0f (ReadOnlySpan<float32> control) (ReadOnlySpan<float32> whole) (Span<float32> whole)
    let head = Array.copy source[0..4]
    let middle = BlockApplication.controlledRecurrence ControlledSum 0.0f (ReadOnlySpan<float32> control[0..4]) (ReadOnlySpan<float32> head) (Span<float32> head)
    let tail = Array.copy source[5..11]
    let last = BlockApplication.controlledRecurrence ControlledSum middle (ReadOnlySpan<float32> control[5..11]) (ReadOnlySpan<float32> tail) (Span<float32> tail)
    same whole (Array.append head tail)
    same final last
