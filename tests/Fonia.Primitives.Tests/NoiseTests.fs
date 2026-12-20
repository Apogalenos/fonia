module Fonia.Primitives.Tests.NoiseTests

open System
open System.Numerics
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Kernels
open Fonia.Primitives
open Fonia.Primitives.Tests.StoredVectors

/// <summary>
/// Fails the test when two values differ.
/// </summary>
/// <param name="expected">The value stated by hand or by a stored file.</param>
/// <param name="actual">The value the code produced.</param>
let private same expected actual =
    if expected <> actual then
        Assert.Fail $"expected %A{expected} but got %A{actual}"

/// <summary>
/// Forms a 64-bit word from its high and low 32-bit halves stored as doubles.
/// </summary>
/// <param name="high">The high 32 bits, an exact non-negative integer below 2^32.</param>
/// <param name="low">The low 32 bits, an exact non-negative integer below 2^32.</param>
/// <returns>The word, joined in 64-bit integer arithmetic.</returns>
let private wordOfHalves high low = (uint64 high <<< 32) ||| uint64 low

/// <summary>
/// The key of a stored row of noise/keys.
/// </summary>
/// <param name="index">The key's row in the table, 0 to 4.</param>
/// <returns>The key formed from the four stored halves.</returns>
let private storedKey index =
    let row = (rows 4 "noise/keys")[index]
    NoiseKey.ofSeed (wordOfHalves row[0] row[1]) (wordOfHalves row[2] row[3])

/// <summary>
/// The four 64-bit words of a stored block table row, from a column offset.
/// </summary>
/// <param name="row">The stored row, its words as high and low halves.</param>
/// <param name="offset">The column of the first high half: 0 for the counter, 8 for the output words.</param>
/// <returns>The counter or the output words.</returns>
let private wordsOfRow row offset =
    { Word0 = wordOfHalves (Array.item offset row) (Array.item (offset + 1) row)
      Word1 = wordOfHalves (Array.item (offset + 2) row) (Array.item (offset + 3) row)
      Word2 = wordOfHalves (Array.item (offset + 4) row) (Array.item (offset + 5) row)
      Word3 = wordOfHalves (Array.item (offset + 6) row) (Array.item (offset + 7) row) }

/// <summary>
/// The four words of a block as an array in lane order.
/// </summary>
/// <param name="words">The block's four words.</param>
/// <returns>The words from lane 0 to lane 3.</returns>
let private wordsArray words = [| words.Word0; words.Word1; words.Word2; words.Word3 |]

/// <summary>
/// The stored block table of a key.
/// </summary>
/// <param name="keyIndex">The key's index, 0 to 4.</param>
/// <returns>The eighty rows of noise/blocks-key with that index.</returns>
let private storedBlocks keyIndex = rows 16 $"noise/blocks-key{keyIndex}"

/// <summary>
/// The stored sample table of a key.
/// </summary>
/// <param name="keyIndex">The key's index, 0 to 4.</param>
/// <returns>The eighty rows of noise/samples-key with that index.</returns>
let private storedSampleRows keyIndex = rows 8 $"noise/samples-key{keyIndex}"

/// <summary>
/// Whether a stored block row's counter can be reached by a sample index.
/// </summary>
/// <param name="row">The stored block row.</param>
/// <returns>True when words 1, 2 and 3 are zero and word 0 is below 2^62.</returns>
let private reachableStart row =
    let counter = wordsOfRow row 0
    match counter.Word1, counter.Word2, counter.Word3 with
    | 0UL, 0UL, 0UL -> counter.Word0 < (1UL <<< 62)
    | _ -> false

/// <summary>
/// The 128-bit product of two words by BigInteger.
/// </summary>
/// <param name="left">The first factor.</param>
/// <param name="right">The second factor.</param>
/// <returns>The high and low 64 bits of the product.</returns>
let private wideByBigInteger left right =
    let product = BigInteger(left &&& 0xFFFFFFFFFFFFFFFFUL) * BigInteger(right &&& 0xFFFFFFFFFFFFFFFFUL)
    let mask = (BigInteger.One <<< 64) - BigInteger.One
    struct (uint64 (product >>> 64), uint64 (product &&& mask))

let private wideOperands =
    [ 0UL
      1UL
      2UL
      0xFFFFFFFFUL
      0x100000000UL
      0x7FFFFFFFFFFFFFFFUL
      0x8000000000000000UL
      0xFFFFFFFFFFFFFFFFUL
      0xD2E7470EE14C6C93UL
      0xCA5A826395121157UL
      0x9E3779B97F4A7C15UL
      0xBB67AE8584CAA73BUL ]

let private anyHalf = Gen.choose (0, 0xFFFF)

let private anyWord =
    Gen.zip (Gen.zip anyHalf anyHalf) (Gen.zip anyHalf anyHalf)
    |> Gen.map (fun ((first, second), (third, fourth)) ->
        (uint64 first <<< 48) ||| (uint64 second <<< 32) ||| (uint64 third <<< 16) ||| uint64 fourth)

/// <summary>
/// The wide product matches BigInteger on every ordered pair of the twelve pinned operands.
/// </summary>
[<Fact>]
let ``the wide product matches BigInteger on every pair of the pinned operands`` () =
    for left in wideOperands do
        for right in wideOperands do
            let struct (expectedHigh, expectedLow) = wideByBigInteger left right
            let struct (actualHigh, actualLow) = Philox.multiplyWide left right
            same (left, right, expectedHigh, expectedLow) (left, right, actualHigh, actualLow)

/// <summary>
/// The wide product matches BigInteger on five thousand random pairs of words.
/// </summary>
[<Property(MaxTest = 5000)>]
let ``the wide product matches BigInteger on any two words`` () =
    Prop.forAll (Arb.fromGen (Gen.zip anyWord anyWord)) (fun (left, right) ->
        let struct (expectedHigh, expectedLow) = wideByBigInteger left right
        let struct (actualHigh, actualLow) = Philox.multiplyWide left right
        expectedHigh = actualHigh && expectedLow = actualLow)

/// <summary>
/// Compares every stored block of every key with the block function.
/// </summary>
/// <returns>The number of blocks compared.</returns>
let private compareAllBlocks () =
    [ for keyIndex in 0..4 do
          let key = storedKey keyIndex
          let blocks = storedBlocks keyIndex
          for at in 0 .. blocks.Length - 1 do
              let row = blocks[at]
              let counter = wordsOfRow row 0
              let expected = wordsOfRow row 8
              same (keyIndex, at, counter, expected) (keyIndex, at, counter, Philox.block key counter)
          yield blocks.Length ]
    |> List.sum

/// <summary>
/// The block function equals every one of the stored blocks word for word, four hundred in all.
/// </summary>
[<Fact>]
let ``the block function matches every stored block`` () =
    same 400 (compareAllBlocks ())

/// <summary>
/// The first stored block of key 0 has counter zero, matches the block function, is not all zero, and differs from
/// the block whose counter is one in word 0.
/// </summary>
[<Fact>]
let ``the first stored block of key 0 is not all zero and differs from the next counter`` () =
    let key = storedKey 0
    let firstRow = (storedBlocks 0)[0]
    let storedCounter = wordsOfRow firstRow 0
    let storedWords = wordsOfRow firstRow 8
    let zero = { Word0 = 0UL; Word1 = 0UL; Word2 = 0UL; Word3 = 0UL }
    let one = { Word0 = 1UL; Word1 = 0UL; Word2 = 0UL; Word3 = 0UL }
    same zero storedCounter
    same storedWords (Philox.block key storedCounter)
    same false (storedWords = zero)
    same false (Philox.block key zero = Philox.block key one)
    same false (storedWords = Philox.block key one)

/// <summary>
/// The conversion of every stored block word equals its stored sample bit for bit, and the stored signed integer is
/// the word's top 24 bits as a signed value.
/// </summary>
[<Fact>]
let ``the conversion matches every stored word and sample`` () =
    for keyIndex in 0..4 do
        let blocks = storedBlocks keyIndex
        let samples = storedSampleRows keyIndex
        same blocks.Length samples.Length
        for at in 0 .. blocks.Length - 1 do
            let words = wordsArray (wordsOfRow blocks[at] 8)
            let row = samples[at]
            for lane in 0..3 do
                let word = Array.item lane words
                same (keyIndex, at, lane, int64 (Array.item lane row)) (keyIndex, at, lane, int64 word >>> 40)
                let expected = BitConverter.SingleToUInt32Bits (float32 (Array.item (4 + lane) row))
                let actual = BitConverter.SingleToUInt32Bits (NoiseSample.ofWord word)
                same (keyIndex, at, lane, expected) (keyIndex, at, lane, actual)

let private extremeConversionCases =
    [ 0UL, 0.0f
      0x8000000000000000UL, -1.0f
      0xFFFFFFFFFFFFFFFFUL, -1.1920928955078125e-07f
      0x7FFFFFFFFFFFFFFFUL, 1.0f - 1.1920928955078125e-07f
      0xFFFFFFFFFFUL, 0.0f
      0x10000000000UL, 1.1920928955078125e-07f ]

/// <summary>
/// The conversion of the extreme words gives the six float32 values stated by hand, bit for bit.
/// </summary>
[<Fact>]
let ``the conversion gives the extreme values by hand`` () =
    for word, expected in extremeConversionCases do
        let actual = NoiseSample.ofWord word
        same (word, BitConverter.SingleToUInt32Bits expected) (word, BitConverter.SingleToUInt32Bits actual)

/// <summary>
/// Every word converts to a grid point in the range from minus one to one less 2 to the power minus 23, whole when
/// scaled by 2^23, and equal to the signed top 24 bits when so scaled.
/// </summary>
[<Property>]
let ``every word converts to a grid point in the sample range`` () =
    Prop.forAll (Arb.fromGen anyWord) (fun word ->
        let sample = NoiseSample.ofWord word
        let scaled = float sample * 8388608.0
        sample >= -1.0f
        && sample <= 1.0f - 1.1920928955078125e-07f
        && scaled = Math.Truncate scaled
        && scaled = float (int64 word >>> 40))

/// <summary>
/// Every stored block whose counter is reachable by a sample index gives the four stored samples when read through
/// sampleAt at the indices 4 * c0 to 4 * c0 + 3.
/// </summary>
/// <remarks>
/// A sample index n reaches only counters (n over 4, 0, 0, 0) with the first word below 2^62. The stored cases that
/// no index can reach are those whose counter has a nonzero word 1, 2 or 3, or a word 0 of 2^62 or more (starts 4 to 9
/// of noise.md before the wrap of start 9): their carries from word 0 into word 1, word 2 and word 3 are tested by the
/// block function only. The reachable rows are 37 for each key: all eight blocks of starts 0 to 3 and the five blocks
/// after the wrap of start 9, whose counter is again (0, 0, 0, 0) to (4, 0, 0, 0).
/// </remarks>
[<Fact>]
let ``every stored block reachable by a sample index gives its stored four samples`` () =
    let reached =
        [ for keyIndex in 0..4 do
              let key = storedKey keyIndex
              let blocks = storedBlocks keyIndex
              let samples = storedSampleRows keyIndex
              for at in 0 .. blocks.Length - 1 do
                  let row = blocks[at]
                  if reachableStart row then
                      let start = (wordsOfRow row 0).Word0 * 4UL
                      let stored = samples[at]
                      for lane in 0..3 do
                          let expected = BitConverter.SingleToUInt32Bits (float32 (Array.item (4 + lane) stored))
                          let actual = BitConverter.SingleToUInt32Bits (NoiseSample.sampleAt key (start + uint64 lane))
                          same (keyIndex, at, lane, expected) (keyIndex, at, lane, actual)
                      yield at ]
    same (5 * 37) reached.Length

/// <summary>
/// The patterns of a block, so that the comparison is bit for bit.
/// </summary>
/// <param name="block">The numbers.</param>
/// <returns>Their bit patterns.</returns>
let private patternsOf block = Array.map BitConverter.SingleToUInt32Bits block

/// <summary>
/// A block of noise filled one sample at a time, from an absolute index.
/// </summary>
/// <param name="key">The key of the stream.</param>
/// <param name="start">The absolute index of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private fillByNumbers key start length =
    let target = Array.create length -99.0f
    Noise.fillNumbers key (start * 1UL<sample>) (Span<float32> target)
    target

/// <summary>
/// A block of noise filled four samples at a time, from an absolute index.
/// </summary>
/// <param name="key">The key of the stream.</param>
/// <param name="start">The absolute index of the first sample.</param>
/// <param name="length">The length of the block.</param>
/// <returns>The block.</returns>
let private fillByLanes key start length =
    let target = Array.create length -99.0f
    Noise.fillLanes key (start * 1UL<sample>) (Span<float32> target)
    target

/// <summary>
/// For keys 1 and 4 both forms of filling 2048 samples from index zero equal the stored first streams bit for bit,
/// and the conversion of every stored word equals its stored sample.
/// </summary>
[<Fact>]
let ``both forms fill the stored first streams of keys 1 and 4 bit for bit`` () =
    for keyIndex in [ 1; 4 ] do
        let key = storedKey keyIndex
        let table = rows 6 $"noise/stream-key{keyIndex}-first"
        same 2048 table.Length
        let expected = patternsOf (table |> Array.map (fun row -> float32 (Array.item 5 row)))
        same (keyIndex, expected) (keyIndex, patternsOf (fillByNumbers key 0UL 2048))
        same (keyIndex, expected) (keyIndex, patternsOf (fillByLanes key 0UL 2048))
        for at in 0 .. table.Length - 1 do
            let row = table[at]
            let word = wordOfHalves (Array.item 2 row) (Array.item 3 row)
            let stored = BitConverter.SingleToUInt32Bits (float32 (Array.item 5 row))
            let converted = BitConverter.SingleToUInt32Bits (NoiseSample.ofWord word)
            same (keyIndex, at, stored) (keyIndex, at, converted)

/// <summary>
/// For keys 1 and 4 each stored span of 32 samples equals both forms of filling from the span's stored start index,
/// bit for bit.
/// </summary>
[<Fact>]
let ``both forms fill the stored spans of keys 1 and 4 bit for bit`` () =
    for keyIndex in [ 1; 4 ] do
        let key = storedKey keyIndex
        let table = rows 6 $"noise/stream-key{keyIndex}-spans"
        same 96 table.Length
        for span in table |> Array.chunkBySize 32 do
            let first = Array.item 0 span
            let start = wordOfHalves (Array.item 0 first) (Array.item 1 first)
            let expected = patternsOf (span |> Array.map (fun row -> float32 (Array.item 5 row)))
            same (keyIndex, start, expected) (keyIndex, start, patternsOf (fillByNumbers key start 32))
            same (keyIndex, start, expected) (keyIndex, start, patternsOf (fillByLanes key start 32))

/// <summary>
/// The 65536 samples from index 4 of the sanity key meet the bounds of noise.md check 4 on mean, variance and
/// lag-one correlation, and every sample is in the sample range.
/// </summary>
/// <remarks>
/// The bounds are sanity bounds only: mean within 0.012 of zero, population variance within 0.01 of one third, and
/// lag-one correlation within 0.02 of zero, with the arithmetic in double.
/// </remarks>
[<Fact>]
let ``the stream of the sanity key meets the mean, variance and correlation bounds`` () =
    let key = NoiseKey.ofSeed 0x5DEECE66DUL 0xBUL
    let samples = fillByNumbers key 4UL 65536
    let values = Array.map float samples
    let count = float values.Length
    let mean = Array.sum values / count
    let variance = (values |> Array.sumBy (fun value -> (value - mean) * (value - mean))) / count
    let centred = Array.map (fun value -> value - mean) values
    let lagOne = [ for index in 0 .. Array.length centred - 2 -> centred[index] * centred[index + 1] ] |> List.sum
    let correlation = lagOne / (float (Array.length values - 1) * variance)
    let inRange = samples |> Array.forall (fun sample -> sample >= -1.0f && sample < 1.0f)
    if not (abs mean <= 0.012 && abs (variance - 1.0 / 3.0) <= 0.01 && abs correlation <= 0.02 && inRange) then
        Assert.Fail $"mean {mean}, variance {variance}, correlation {correlation}, all in range {inRange}"
