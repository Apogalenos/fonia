module Fonia.Primitives.Tests.NoisePropertyTests

open System
open System.Runtime.Intrinsics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.StoredVectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by the check or by hand.</param>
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

/// <summary>
/// A block of noise, by one of the two forms.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="key">The key of the stream.</param>
/// <param name="start">The absolute index of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private blockOf form key start length =
    let target = Array.create length -99.0f

    match form with
    | ByNumbers -> Noise.fillNumbers key (start * 1UL<sample>) (Span<float32> target)
    | ByLanes -> Noise.fillLanes key (start * 1UL<sample>) (Span<float32> target)

    target

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

let private anyWord =
    Gen.map3
        (fun high low last -> (uint64 high <<< 33) ||| (uint64 low <<< 2) ||| uint64 last)
        (Gen.choose (0, Int32.MaxValue))
        (Gen.choose (0, Int32.MaxValue))
        (Gen.choose (0, 3))

let private anyKey =
    Gen.zip anyWord anyWord
    |> Gen.map (fun (first, second) -> { First = first; Second = second })

/// <summary>
/// A generator of a word below a limit.
/// </summary>
/// <param name="limit">The exclusive upper bound.</param>
/// <returns>The generator.</returns>
let private startBelow limit = anyWord |> Gen.map (fun value -> value % limit)

let private pieceLengths =
    Gen.choose (0, 8)
    |> Gen.bind (fun count -> Gen.arrayOfLength count (Gen.choose (0, 40)) |> Gen.map Array.toList)

/// <summary>
/// A block filled in consecutive pieces from a start.
/// </summary>
/// <param name="form">The form that fills the block.</param>
/// <param name="key">The key of the stream.</param>
/// <param name="start">The absolute index of the first sample.</param>
/// <param name="pieces">The lengths of the pieces in order.</param>
/// <returns>The concatenated pieces.</returns>
let private cutBlock form key start pieces =
    let starts = pieces |> List.scan (fun offset piece -> offset + piece) 0 |> List.take (List.length pieces)

    List.zip starts pieces
    |> List.map (fun (offset, piece) -> blockOf form key (start + uint64 offset) piece)
    |> Array.concat

/// <summary>
/// Both forms of filling a block agree bit for bit on every pinned length and start, for a zero key and for a mixed key.
/// </summary>
[<Fact>]
let ``both forms of filling a block agree on every pinned length and start`` () =
    let keys =
        [ { First = 0UL; Second = 0UL }
          { First = 0x0123456789ABCDEFUL; Second = 0xFEDCBA9876543210UL } ]

    let starts =
        [ 0UL
          1UL
          2UL
          3UL
          4UL
          5UL
          6UL
          7UL
          (1UL <<< 34) - 1UL
          (1UL <<< 34) + 3UL
          UInt64.MaxValue - 36UL ]

    for key in keys do
        for start in starts do
            for length in lengths do
                same (patternsOf (blockOf ByNumbers key start length)) (patternsOf (blockOf ByLanes key start length))

/// <summary>
/// Both forms of filling a block agree bit for bit at any key, start and length from zero to seventy.
/// </summary>
[<Property(MaxTest = 500)>]
let ``both forms of filling a block agree at any key, start and length`` () =
    let start = startBelow (UInt64.MaxValue - 69UL)
    let length = Gen.choose (0, 70)

    Prop.forAll (Arb.fromGen (Gen.zip3 anyKey start length)) (fun (key, start, length) ->
        patternsOf (blockOf ByNumbers key start length) = patternsOf (blockOf ByLanes key start length))

/// <summary>
/// A block started further on is the tail of the long block from zero at every pinned start.
/// </summary>
[<Fact>]
let ``a block started further on is the tail of the long block from zero`` () =
    let key = { First = 0x0123456789ABCDEFUL; Second = 0xFEDCBA9876543210UL }
    let whole = blockOf ByLanes key 0UL 100

    for start in [ 0UL; 1UL; 2UL; 3UL; 4UL; 5UL; 6UL; 7UL; 99UL ] do
        let length = 100 - int start

        for form in [ ByNumbers; ByLanes ] do
            same (patternsOf (Array.skip (int start) whole)) (patternsOf (blockOf form key start length))

/// <summary>
/// A block started further on is the tail of the long block at the pinned starts and the large indices.
/// </summary>
[<Fact>]
let ``a block started further on is the tail of the long block at the large indices`` () =
    let key = { First = 12345UL; Second = 67890UL }

    let starts =
        [ 0UL
          1UL
          2UL
          3UL
          4UL
          5UL
          1UL <<< 32
          (1UL <<< 34) + 1UL
          UInt64.MaxValue - 199UL ]

    for start in starts do
        for form in [ ByNumbers; ByLanes ] do
            let whole = blockOf form key start 100

            for cut in [ 0; 1; 7; 33; 99 ] do
                same (patternsOf (Array.skip cut whole)) (patternsOf (blockOf form key (start + uint64 cut) (100 - cut)))

/// <summary>
/// A block started at any cut equals the tail of the long block, in both forms.
/// </summary>
[<Property(MaxTest = 500)>]
let ``a block started at any cut equals the tail of the long block`` () =
    let start = startBelow (UInt64.MaxValue - 199UL)
    let cut = Gen.choose (0, 100)
    let length = Gen.choose (0, 100)

    Prop.forAll (Arb.fromGen (Gen.zip3 anyKey (Gen.zip start cut) length)) (fun (key, (start, cut), length) ->
        [ ByNumbers; ByLanes ]
        |> List.forall (fun form ->
            let whole = blockOf form key start (cut + length)
            let tail = blockOf form key (start + uint64 cut) length
            patternsOf (Array.skip cut whole) = patternsOf tail))

/// <summary>
/// Any cut of a block into pieces gives the same bits as the whole, in both forms.
/// </summary>
[<Property(MaxTest = 500)>]
let ``any cut of a block into pieces gives the same bits as the whole`` () =
    let start = startBelow (UInt64.MaxValue - 319UL)

    Prop.forAll (Arb.fromGen (Gen.zip3 anyKey start pieceLengths)) (fun (key, start, pieces) ->
        [ ByNumbers; ByLanes ]
        |> List.forall (fun form ->
            let whole = blockOf form key start (List.sum pieces)
            patternsOf whole = patternsOf (cutBlock form key start pieces)))

/// <summary>
/// The pinned cuts of a block give the same bits as the whole, in both forms and at starts zero, two and three.
/// </summary>
[<Fact>]
let ``the pinned cuts of a block give the same bits as the whole`` () =
    let key = { First = 42UL; Second = 99UL }

    let cuts =
        [ [ 0 ]
          [ 1; 1; 1; 1; 1 ]
          [ 3; 4; 5 ]
          [ 4; 4; 4 ]
          [ 7; 9; 17 ]
          [ 33 ]
          [ 1; 31; 32; 1 ] ]

    for start in [ 0UL; 2UL; 3UL ] do
        for pieces in cuts do
            for form in [ ByNumbers; ByLanes ] do
                let whole = blockOf form key start (List.sum pieces)
                same (patternsOf whole) (patternsOf (cutBlock form key start pieces))

/// <summary>
/// The five stored keys give streams that differ from each other in their first 64 samples.
/// </summary>
[<Fact>]
let ``the five stored keys give streams that differ from each other`` () =
    let keys =
        rows 4 "noise/keys"
        |> Array.map (fun row ->
            { First = (uint64 row[0] <<< 32) ||| uint64 row[1]
              Second = (uint64 row[2] <<< 32) ||| uint64 row[3] })

    same 5 (Array.length keys)

    for first in 0 .. Array.length keys - 1 do
        for second in first + 1 .. Array.length keys - 1 do
            let one = blockOf ByLanes (Array.item first keys) 0UL 64 |> patternsOf
            let other = blockOf ByLanes (Array.item second keys) 0UL 64 |> patternsOf
            same true (one <> other)

/// <summary>
/// Two different keys give streams that differ somewhere in their first 256 samples.
/// </summary>
[<Property(MaxTest = 500)>]
let ``two different keys give streams that differ in their first 256 samples`` () =
    Prop.forAll (Arb.fromGen (Gen.zip anyKey anyKey)) (fun (first, second) ->
        Prop.filter
            (first <> second)
            (patternsOf (blockOf ByLanes first 0UL 256) <> patternsOf (blockOf ByLanes second 0UL 256)))

/// <summary>
/// The key of a seed and a stream identifier is the pair of words itself.
/// </summary>
[<Fact>]
let ``the key of a seed and a stream is the pair of words`` () =
    let pairs = [ 0UL, 0UL; 1UL, 0UL; 0UL, 1UL; UInt64.MaxValue, UInt64.MaxValue ]

    for seed, stream in pairs do
        same { First = seed; Second = stream } (NoiseKey.ofSeed seed stream)

/// <summary>
/// The same seed and stream twice give equal keys and equal streams.
/// </summary>
[<Fact>]
let ``the same seed and stream give equal keys and equal streams`` () =
    let key = NoiseKey.ofSeed 0x0123456789ABCDEFUL 0xFEDCBA9876543210UL
    let again = NoiseKey.ofSeed 0x0123456789ABCDEFUL 0xFEDCBA9876543210UL
    same key again
    same (patternsOf (blockOf ByLanes key 0UL 64)) (patternsOf (blockOf ByLanes again 0UL 64))

/// <summary>
/// Two different pairs of seed and stream identifier make two different keys.
/// </summary>
[<Property(MaxTest = 500)>]
let ``two different pairs of seed and stream make two different keys`` () =
    let pairs = Gen.zip (Gen.zip anyWord anyWord) (Gen.zip anyWord anyWord)

    Prop.forAll (Arb.fromGen pairs) (fun ((seed1, stream1), (seed2, stream2)) ->
        Prop.filter ((seed1, stream1) <> (seed2, stream2)) (NoiseKey.ofSeed seed1 stream1 <> NoiseKey.ofSeed seed2 stream2))

/// <summary>
/// The same seed with two different stream identifiers gives streams that differ in their first 256 samples.
/// </summary>
[<Property(MaxTest = 500)>]
let ``the same seed with two streams gives streams that differ in their first 256 samples`` () =
    Prop.forAll (Arb.fromGen (Gen.zip anyWord (Gen.zip anyWord anyWord))) (fun (seed, (first, second)) ->
        Prop.filter
            (first <> second)
            (patternsOf (blockOf ByLanes (NoiseKey.ofSeed seed first) 0UL 256)
             <> patternsOf (blockOf ByLanes (NoiseKey.ofSeed seed second) 0UL 256)))

/// <summary>
/// A sample at an index is the element of a block filled from that index, and its four lanes are the samples from that
/// index on, at the pinned indices including the block boundary at 2 to the power 34.
/// </summary>
[<Fact>]
let ``a sample at an index is the block from it and its four lanes at the pinned indices`` () =
    let key = { First = 0x0123456789ABCDEFUL; Second = 0xFEDCBA9876543210UL }
    let indices = [ for index in [ 0 .. 11 ] -> uint64 index ] @ [ (1UL <<< 34) - 2UL ]

    for index in indices do
        let sample = NoiseSample.sampleAt key index

        for form in [ ByNumbers; ByLanes ] do
            same (patternsOf [| sample |]) (patternsOf (blockOf form key index 1))

        let lanes = NoiseSample.lanesAt key index
        let expected = [| for position in 0 .. 3 -> NoiseSample.sampleAt key (index + uint64 position) |]
        let actual = [| for position in 0 .. 3 -> Vector128.GetElement(lanes, position) |]
        same (patternsOf expected) (patternsOf actual)

/// <summary>
/// A sample at any index is the block from it and its four lanes are the next four samples.
/// </summary>
[<Property(MaxTest = 500)>]
let ``a sample at any index is the block from it and its four lanes`` () =
    let index = startBelow (UInt64.MaxValue - 7UL)

    Prop.forAll (Arb.fromGen (Gen.zip anyKey index)) (fun (key, index) ->
        let sample = NoiseSample.sampleAt key index
        let lanes = NoiseSample.lanesAt key index
        let expected = [| for position in 0 .. 3 -> NoiseSample.sampleAt key (index + uint64 position) |]
        let actual = [| for position in 0 .. 3 -> Vector128.GetElement(lanes, position) |]
        patternsOf [| sample |] = patternsOf (blockOf ByNumbers key index 1)
        && patternsOf [| sample |] = patternsOf (blockOf ByLanes key index 1)
        && patternsOf expected = patternsOf actual)
