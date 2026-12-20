module Fonia.Primitives.Tests.NoiseFaultTests

open System
open System.Numerics
open Xunit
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
/// Requires a planted wrong answer to disagree with at least one stored value, stating how many were compared.
/// </summary>
/// <param name="name">The name of the planted wrong answer.</param>
/// <param name="wrong">The number of stored values it disagrees with.</param>
/// <param name="total">The number of stored values compared.</param>
let private refused name wrong total =
    match wrong with
    | 0 -> Assert.Fail $"the planted {name} passed all {total} stored values"
    | _ -> ()

/// <summary>
/// A planted wrong answer of the reference generator, or none.
/// </summary>
type private Fault =
    | NoFault
    | SwappedWords
    | CounterPlusOne
    | NoKeyAdvance
    | NineRounds
    | WrongMultiplier

let private wordModulus = BigInteger.Pow(BigInteger(2), 64)
let private wordMask = wordModulus - BigInteger.One
let private multiplier0 = BigInteger(0xD2E7470EE14C6C93UL)
let private multiplier1 = BigInteger(0xCA5A826395121157UL)
let private advance0 = BigInteger(0x9E3779B97F4A7C15UL)
let private advance1 = BigInteger(0xBB67AE8584CAA73BUL)

/// <summary>
/// An unsigned 64-bit word as an exact non-negative integer.
/// </summary>
/// <param name="word">The word.</param>
/// <returns>The same value as a BigInteger.</returns>
let private bigOfWord word = BigInteger(word &&& UInt64.MaxValue)

/// <summary>
/// The low 64 bits of a non-negative integer.
/// </summary>
/// <param name="value">The integer.</param>
/// <returns>Its remainder modulo 2 to the power 64 as an unsigned 64-bit word.</returns>
let private wordOfBig value = uint64 (value &&& wordMask)

/// <summary>
/// One round of the generator in exact integers.
/// </summary>
/// <param name="multiplier">The multiplier of counter word 0.</param>
/// <param name="key">The key of the round.</param>
/// <param name="counter">The four words of the counter.</param>
/// <returns>The four words after the round.</returns>
let private oneRound multiplier key counter =
    let key0, key1 = key
    let c0, c1, c2, c3 = counter
    let p0 = multiplier * c0
    let p1 = multiplier1 * c2
    let hi0 = p0 >>> 64
    let lo0 = p0 &&& wordMask
    let hi1 = p1 >>> 64
    let lo1 = p1 &&& wordMask
    (hi1 ^^^ c1 ^^^ key0, lo1, hi0 ^^^ c3 ^^^ key1, lo0)

/// <summary>
/// The key of the round after one.
/// </summary>
/// <param name="key">The key of the round.</param>
/// <returns>The key of the next round, each word grown modulo 2 to the power 64.</returns>
let private advanceKey key =
    let key0, key1 = key
    ((key0 + advance0) &&& wordMask, (key1 + advance1) &&& wordMask)

/// <summary>
/// Whether the key advances after each round under a planted wrong answer.
/// </summary>
/// <param name="fault">The planted wrong answer, or none.</param>
/// <returns>True unless the key stays still.</returns>
let private shouldAdvance fault =
    match fault with
    | NoKeyAdvance -> false
    | NoFault | SwappedWords | CounterPlusOne | NineRounds | WrongMultiplier -> true

/// <summary>
/// The number of rounds of one block under a planted wrong answer.
/// </summary>
/// <param name="fault">The planted wrong answer, or none.</param>
/// <returns>The number of rounds.</returns>
let private roundCount fault =
    match fault with
    | NineRounds -> 9
    | NoFault | SwappedWords | CounterPlusOne | NoKeyAdvance | WrongMultiplier -> 10

/// <summary>
/// The multiplier of counter word 0 under a planted wrong answer.
/// </summary>
/// <param name="fault">The planted wrong answer, or none.</param>
/// <returns>The multiplier.</returns>
let private firstMultiplier fault =
    match fault with
    | WrongMultiplier -> multiplier0 ^^^ BigInteger(1 <<< 17)
    | NoFault | SwappedWords | CounterPlusOne | NoKeyAdvance | NineRounds -> multiplier0

/// <summary>
/// Counter word 0 at the start under a planted wrong answer.
/// </summary>
/// <param name="fault">The planted wrong answer, or none.</param>
/// <param name="c0">The stored first word of the counter.</param>
/// <returns>The first word as a BigInteger, plus one when that is the planted wrong answer.</returns>
let private startCounter fault c0 =
    match fault with
    | CounterPlusOne -> (bigOfWord c0 + BigInteger.One) &&& wordMask
    | NoFault | SwappedWords | NoKeyAdvance | NineRounds | WrongMultiplier -> bigOfWord c0

/// <summary>
/// The output words after an exchange of words 0 and 1 under a planted wrong answer.
/// </summary>
/// <param name="fault">The planted wrong answer, or none.</param>
/// <param name="words">The four output words.</param>
/// <returns>The four output words, the first two exchanged when that is the planted wrong answer.</returns>
let private swapped fault words =
    let w0, w1, w2, w3 = words

    match fault with
    | SwappedWords -> (w1, w0, w2, w3)
    | NoFault | CounterPlusOne | NoKeyAdvance | NineRounds | WrongMultiplier -> (w0, w1, w2, w3)

/// <summary>
/// The rounds of one block in exact integers.
/// </summary>
/// <param name="count">The number of rounds.</param>
/// <param name="fault">The planted wrong answer, or none.</param>
/// <param name="multiplier">The multiplier of counter word 0.</param>
/// <param name="key">The key at the start.</param>
/// <param name="counter">The counter at the start.</param>
/// <returns>The four words after the rounds.</returns>
let private applyRounds count fault multiplier key counter =
    [ 1 .. count ]
    |> List.fold
        (fun (currentKey, currentCounter) _ ->
            let nextCounter = oneRound multiplier currentKey currentCounter

            let nextKey =
                match shouldAdvance fault with
                | true -> advanceKey currentKey
                | false -> currentKey

            nextKey, nextCounter)
        (key, counter)
    |> snd

/// <summary>
/// An independent reference of the generator in exact integers, with a planted wrong answer.
/// </summary>
/// <param name="fault">The planted wrong answer, or none.</param>
/// <param name="key">The two words of the key.</param>
/// <param name="counter">The four words of the round counter.</param>
/// <returns>The four output words.</returns>
let private reference fault key counter =
    let key0, key1 = key
    let c0, c1, c2, c3 = counter
    let startKey = bigOfWord key0, bigOfWord key1
    let startWords = startCounter fault c0, bigOfWord c1, bigOfWord c2, bigOfWord c3
    let output = applyRounds (roundCount fault) fault (firstMultiplier fault) startKey startWords
    let w0, w1, w2, w3 = swapped fault output
    wordOfBig w0, wordOfBig w1, wordOfBig w2, wordOfBig w3

let private storedKeys =
    rows 4 "noise/keys"
    |> Array.map (fun row ->
        (uint64 row[0] <<< 32) ||| uint64 row[1],
        (uint64 row[2] <<< 32) ||| uint64 row[3])

let private storedBlocks =
    [ for index in 0 .. 4 do
        let key0, key1 = Array.item index storedKeys
        for row in rows 16 $"noise/blocks-key{index}" do
            let word offset = (uint64 row[offset] <<< 32) ||| uint64 row[offset + 1]
            yield (key0, key1), (word 0, word 2, word 4, word 6), (word 8, word 10, word 12, word 14) ]

let private storedSamples =
    [ for index in 0 .. 4 do
        let blocks = rows 16 $"noise/blocks-key{index}"
        let samples = rows 8 $"noise/samples-key{index}"
        for blockRow, sampleRow in Array.zip blocks samples do
            let word offset = (uint64 blockRow[offset] <<< 32) ||| uint64 blockRow[offset + 1]
            yield! [ word 8, float32 sampleRow[4]
                     word 10, float32 sampleRow[5]
                     word 12, float32 sampleRow[6]
                     word 14, float32 sampleRow[7] ] ]

/// <summary>
/// Whether the reference under a planted wrong answer differs from one stored block.
/// </summary>
/// <param name="fault">The planted wrong answer, or none.</param>
/// <param name="stored">The key, round counter and stored output words of one block.</param>
/// <returns>True when the reference's output differs from the stored output words.</returns>
let private disagreesWith fault stored =
    let key, counter, expected = stored
    reference fault key counter <> expected

/// <summary>
/// The number of stored blocks where the reference under a planted wrong answer differs from the stored words.
/// </summary>
/// <param name="fault">The planted wrong answer, or none.</param>
/// <returns>The number of rows of the 400 stored blocks where the outputs differ.</returns>
let private disagreements fault =
    storedBlocks |> List.filter (disagreesWith fault) |> List.length

/// <summary>
/// The four output words of the kernel block as a tuple.
/// </summary>
/// <param name="key">The two words of the key.</param>
/// <param name="counter">The four words of the round counter.</param>
/// <returns>The four output words.</returns>
let private philoxBlock key counter =
    let key0, key1 = key
    let c0, c1, c2, c3 = counter
    let words = Philox.block { First = key0; Second = key1 } { Word0 = c0; Word1 = c1; Word2 = c2; Word3 = c3 }
    words.Word0, words.Word1, words.Word2, words.Word3

/// <summary>
/// The number of stored samples where a conversion of the stored output word differs from the stored sample.
/// </summary>
/// <param name="convert">The conversion under test.</param>
/// <returns>The number of samples of the 1600 stored samples where the conversion differs.</returns>
let private sampleDisagreements convert =
    storedSamples |> List.filter (fun (word, expected) -> convert word <> expected) |> List.length

/// <summary>
/// A conversion shifted by a given number of bits.
/// </summary>
/// <param name="bits">The shift right of the signed top bits.</param>
/// <param name="word">The unsigned 64-bit word.</param>
/// <returns>The sample the faulty conversion gives.</returns>
let private shifted bits word =
    float32 (int (int64 (word &&& UInt64.MaxValue) >>> bits)) * 1.1920928955078125e-07f

/// <summary>
/// A conversion that takes the top 24 bits without a sign.
/// </summary>
/// <param name="word">The unsigned 64-bit word.</param>
/// <returns>The sample the faulty conversion gives.</returns>
let private unsigned word =
    float32 (int ((word &&& UInt64.MaxValue) >>> 40)) * 1.1920928955078125e-07f

/// <summary>
/// The reference with no fault agrees with all 400 stored blocks and equals the kernel block on each of them.
/// </summary>
[<Fact>]
let ``the reference with no fault is right on the stored blocks`` () =
    let wrong = disagreements NoFault
    let total = List.length storedBlocks
    same 400 total
    same 0 wrong
    let referenceAgrees =
        storedBlocks
        |> List.filter (fun (key, counter, expected) -> reference NoFault key counter = expected)
        |> List.length

    same 400 referenceAgrees
    let kernelAgrees =
        storedBlocks
        |> List.filter (fun (key, counter, expected) -> philoxBlock key counter = expected)
        |> List.length

    same 400 kernelAgrees
    let bothAgree =
        storedBlocks
        |> List.filter (fun (key, counter, _) -> reference NoFault key counter = philoxBlock key counter)
        |> List.length

    same 400 bothAgree

/// <summary>
/// A swapped output word is refused by the stored blocks.
/// </summary>
[<Fact>]
let ``a swapped output word is refused by the stored blocks`` () =
    let wrong = disagreements SwappedWords
    let total = List.length storedBlocks
    same 400 total
    refused "swapped output word" wrong total

/// <summary>
/// A counter with word 0 plus one is refused by the stored blocks.
/// </summary>
[<Fact>]
let ``a counter plus one is refused by the stored blocks`` () =
    let wrong = disagreements CounterPlusOne
    let total = List.length storedBlocks
    same 400 total
    refused "counter plus one" wrong total

/// <summary>
/// A key that never advances is refused by the stored blocks.
/// </summary>
[<Fact>]
let ``a key that never advances is refused by the stored blocks`` () =
    let wrong = disagreements NoKeyAdvance
    let total = List.length storedBlocks
    same 400 total
    refused "key that never advances" wrong total

/// <summary>
/// Nine rounds are refused by the stored blocks.
/// </summary>
[<Fact>]
let ``nine rounds are refused by the stored blocks`` () =
    let wrong = disagreements NineRounds
    let total = List.length storedBlocks
    same 400 total
    refused "nine rounds" wrong total

/// <summary>
/// A multiplier with bit 17 of the first constant flipped is refused by the stored blocks.
/// </summary>
[<Fact>]
let ``a wrong multiplier is refused by the stored blocks`` () =
    let wrong = disagreements WrongMultiplier
    let total = List.length storedBlocks
    same 400 total
    refused "wrong multiplier" wrong total

/// <summary>
/// A conversion shifted by 39 bits is refused by the stored samples.
/// </summary>
[<Fact>]
let ``a conversion shifted by 39 bits is refused by the stored samples`` () =
    let wrong = sampleDisagreements (shifted 39)
    let total = List.length storedSamples
    same 1600 total
    refused "conversion shifted by 39 bits" wrong total

/// <summary>
/// A conversion shifted by 41 bits is refused by the stored samples.
/// </summary>
[<Fact>]
let ``a conversion shifted by 41 bits is refused by the stored samples`` () =
    let wrong = sampleDisagreements (shifted 41)
    let total = List.length storedSamples
    same 1600 total
    refused "conversion shifted by 41 bits" wrong total

/// <summary>
/// An unsigned conversion is refused by the stored samples.
/// </summary>
[<Fact>]
let ``an unsigned conversion is refused by the stored samples`` () =
    let wrong = sampleDisagreements unsigned
    let total = List.length storedSamples
    same 1600 total
    refused "unsigned conversion" wrong total

/// <summary>
/// The NumPy increment of the counter is refused by the stored blocks.
/// </summary>
[<Fact>]
let ``the NumPy counter increment is refused by the stored blocks`` () =
    let differences =
        storedBlocks
        |> List.map (fun ((key0, key1), (c0, c1, c2, c3), expected) ->
            let key = { First = key0; Second = key1 }
            let counter = { Word0 = c0; Word1 = c1; Word2 = c2; Word3 = c3 }
            let block = Philox.block key { counter with Word0 = counter.Word0 + 1UL }
            (block.Word0, block.Word1, block.Word2, block.Word3) <> expected)

    let total = List.length differences
    let wrong = differences |> List.filter id |> List.length
    same 400 total
    refused "NumPy counter increment" wrong total
