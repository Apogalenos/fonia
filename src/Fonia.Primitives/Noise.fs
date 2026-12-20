namespace Fonia.Primitives

open System.Runtime.Intrinsics
open Fonia.Kernels

/// <summary>
/// The key of a stream of noise: two unsigned 64-bit words.
/// </summary>
/// <remarks>
/// A struct, so that the ten rounds of a block, which each advance the key, allocate nothing.
/// </remarks>
[<Struct>]
type NoiseKey =
    {
        /// The first word of the key.
        First: uint64
        /// The second word of the key.
        Second: uint64
    }

module NoiseKey =

    /// <summary>
    /// The key of the stream a seed and a stream identifier name.
    /// </summary>
    /// <param name="seed">The seed of the patch.</param>
    /// <param name="stream">The identifier of the noise source within the patch.</param>
    /// <returns>The key: the seed as its first word and the identifier as its second.</returns>
    /// <remarks>
    /// The pair of words is the key itself, so the same seed and identifier always give the same stream and any two
    /// different pairs give different keys, hence streams that begin with different blocks. The generator's design
    /// makes the streams of different keys independent; nothing here proves it beyond the stored blocks. An identifier
    /// of zero is the stream of a seed alone.
    /// </remarks>
    let ofSeed seed stream = { First = seed; Second = stream }

/// <summary>
/// Four unsigned 64-bit words: the counter of a block of the generator, or its output.
/// </summary>
[<Struct>]
type PhiloxWords =
    {
        /// The word of index 0.
        Word0: uint64
        /// The word of index 1.
        Word1: uint64
        /// The word of index 2.
        Word2: uint64
        /// The word of index 3.
        Word3: uint64
    }

module Philox =

    /// <summary>
    /// The exact 128-bit product of two unsigned 64-bit numbers.
    /// </summary>
    /// <param name="left">The first factor.</param>
    /// <param name="right">The second factor.</param>
    /// <returns>The high and the low 64 bits of the product.</returns>
    /// <remarks>
    /// Four products of 32-bit halves, each below 2 to the power 64, and their carries, in unsigned 64-bit integers
    /// only: the same bits on every processor, with no library multiplication and no 128-bit type, so that a target
    /// without a wide multiply (WebAssembly, the iOS simulator) cannot differ. Addition and multiplication of F#'s
    /// unchecked integers wrap modulo 2 to the power 64, and the sums below cannot reach that.
    /// </remarks>
    let multiplyWide left right =
        let halfMask = 0xFFFFFFFFUL
        let leftLow, leftHigh = left &&& halfMask, left >>> 32
        let rightLow, rightHigh = right &&& halfMask, right >>> 32
        let lowLow = leftLow * rightLow
        let lowHigh = leftLow * rightHigh
        let highLow = leftHigh * rightLow
        let highHigh = leftHigh * rightHigh
        let middle = (lowLow >>> 32) + (lowHigh &&& halfMask) + (highLow &&& halfMask)
        struct (highHigh + (lowHigh >>> 32) + (highLow >>> 32) + (middle >>> 32), (middle <<< 32) ||| (lowLow &&& halfMask))

    /// <summary>
    /// One round: two wide products, mixed with the other words and the key.
    /// </summary>
    /// <param name="key">The key of this round.</param>
    /// <param name="counter">The four words before the round.</param>
    /// <returns>The four words after it.</returns>
    let private round key counter =
        let struct (highFirst, lowFirst) = multiplyWide 0xD2E7470EE14C6C93UL counter.Word0
        let struct (highSecond, lowSecond) = multiplyWide 0xCA5A826395121157UL counter.Word2

        { Word0 = highSecond ^^^ counter.Word1 ^^^ key.First
          Word1 = lowSecond
          Word2 = highFirst ^^^ counter.Word3 ^^^ key.Second
          Word3 = lowFirst }

    /// <summary>
    /// The key of the round after one: each word grows by its constant, wrapping modulo 2 to the power 64.
    /// </summary>
    /// <param name="key">The key of a round.</param>
    /// <returns>The key of the next round.</returns>
    let private advance key =
        { First = key.First + 0x9E3779B97F4A7C15UL
          Second = key.Second + 0xBB67AE8584CAA73BUL }

    /// <summary>
    /// The words after a number of rounds, the key advanced after each.
    /// </summary>
    /// <param name="count">The rounds left.</param>
    /// <param name="key">The key of the next round.</param>
    /// <param name="counter">The four words now.</param>
    /// <returns>The four words after the rounds left.</returns>
    [<TailCall>]
    let rec private rounds count key counter =
        match count with
        | 0 -> counter
        | _ -> rounds (count - 1) (advance key) (round key counter)

    /// <summary>
    /// The block of ten rounds applied to a counter.
    /// </summary>
    /// <param name="key">The key.</param>
    /// <param name="counter">The round counter: it is not incremented first, as NumPy's generator does.</param>
    /// <returns>The four output words.</returns>
    let block key counter = rounds 10 key counter

    /// <summary>
    /// The block whose round counter is the number of the block in word 0 and zero in the others.
    /// </summary>
    /// <param name="key">The key.</param>
    /// <param name="number">The number of the block.</param>
    /// <returns>The four output words.</returns>
    let blockAt key number = block key { Word0 = number; Word1 = 0UL; Word2 = 0UL; Word3 = 0UL }

module NoiseSample =

    /// <summary>
    /// The sample a word converts to: its top 24 bits as a signed integer times 2 to the power -23.
    /// </summary>
    /// <param name="word">The word.</param>
    /// <returns>The sample, in the range -1 to 1 less 2 to the power -23.</returns>
    /// <remarks>
    /// The integer has at most 24 significant bits, so its conversion to single precision is exact on every processor, and
    /// the product with a power of two changes only the exponent: no rounding enters.
    /// </remarks>
    let ofWord word = float32 (int (int64 word >>> 40)) * 1.1920928955078125e-07f

    /// <summary>
    /// The word of an index in a block.
    /// </summary>
    /// <param name="index">The index, 0 to 3.</param>
    /// <param name="words">The block's four words.</param>
    /// <returns>The word.</returns>
    let private wordOf index words =
        match index with
        | 0 -> words.Word0
        | 1 -> words.Word1
        | 2 -> words.Word2
        | _ -> words.Word3

    /// <summary>
    /// The sample at an absolute index of the stream of a key.
    /// </summary>
    /// <param name="key">The key.</param>
    /// <param name="index">The absolute sample index.</param>
    /// <returns>The sample: the word of the index modulo 4 of the block of the index over 4.</returns>
    let sampleAt key index = ofWord (wordOf (int (index &&& 3UL)) (Philox.blockAt key (index >>> 2)))

    /// <summary>
    /// The samples at four consecutive absolute indices.
    /// </summary>
    /// <param name="key">The key.</param>
    /// <param name="first">The absolute index of the first.</param>
    /// <returns>The four samples; a start in the middle of a block reads the end of that block and the beginning of the next.</returns>
    let lanesAt key first =
        let number = first >>> 2
        let offset = int (first &&& 3UL)
        let earlier = Philox.blockAt key number

        let later =
            match offset with
            | 0 -> earlier
            | _ -> Philox.blockAt key (number + 1UL)

        let lane position =
            match offset + position < 4 with
            | true -> ofWord (wordOf (offset + position) earlier)
            | false -> ofWord (wordOf (offset + position - 4) later)

        Vector128.Create(lane 0, lane 1, lane 2, lane 3)

/// <summary>
/// The noise of a stream as a body generated from the index: the key and the absolute index of the block's first sample.
/// </summary>
[<Struct>]
type NoiseBody =
    {
        /// The key of the stream.
        Key: NoiseKey
        /// The absolute index of the first sample of the block.
        Clock: uint64
    }

    interface IIndexBody with
        /// <summary>The sample at an index of the block.</summary>
        /// <param name="index">The index from the start of the block.</param>
        /// <returns>The sample.</returns>
        member body.Number index = NoiseSample.sampleAt body.Key (body.Clock + uint64 index)
        /// <summary>The samples at four consecutive indices.</summary>
        /// <param name="first">The index of the first lane.</param>
        /// <returns>The four samples.</returns>
        member body.Lanes first = NoiseSample.lanesAt body.Key (body.Clock + uint64 first)

module Noise =

    /// <summary>
    /// Fills a block with the noise of a stream from an absolute index, one sample at a time: the oracle of the form of four lanes.
    /// </summary>
    /// <param name="key">The key of the stream.</param>
    /// <param name="clock">The absolute index of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    let fillNumbers key clock target = BlockApplication.fillNumbers { Key = key; Clock = clock / 1UL<sample> } target

    /// <summary>
    /// Fills a block with the noise of a stream from an absolute index, four samples at a time.
    /// </summary>
    /// <param name="key">The key of the stream.</param>
    /// <param name="clock">The absolute index of the first sample.</param>
    /// <param name="target">The block written, from index zero to its length.</param>
    let fillLanes key clock target = BlockApplication.fillLanes { Key = key; Clock = clock / 1UL<sample> } target
