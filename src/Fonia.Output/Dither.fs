namespace Fonia.Output

open Fonia.Primitives

/// <summary>
/// How the word is dithered before it is shortened.
/// </summary>
/// <remarks>
/// Noise-shaped dither is named by ADR-0004 rule G and is not built: it has no case, so no function can be given it and none throws.
/// Specification: docs/spec/output-format.md, rules D1 to D6.
/// </remarks>
type Dither =
    | NoDither
    | Triangular of key: NoiseKey

module Dither =

    /// <summary>
    /// The dither added to the sample at a position in the stream, in steps of the target encoding.
    /// </summary>
    /// <param name="dither">The dither.</param>
    /// <param name="position">The count of samples from the stream's first to this one.</param>
    /// <returns>Zero for none; for the triangular one, half the sum of two samples of the noise stream of the key.</returns>
    let offsetAt dither position =
        match dither with
        | NoDither -> 0.0
        | Triangular key ->
            let first = (position / 1UL<sample>) * 2UL
            let block = Philox.blockAt key (first >>> 2)
            let struct (firstWord, secondWord) =
                match first &&& 2UL with
                | 0UL -> struct (block.Word0, block.Word1)
                | _ -> struct (block.Word2, block.Word3)

            let s1 = NoiseSample.ofWord firstWord
            let s2 = NoiseSample.ofWord secondWord
            (float s1 + float s2) * 0.5

    /// <summary>
    /// The dither an encoding has when none is asked for.
    /// </summary>
    /// <param name="encoding">The encoding.</param>
    /// <param name="key">The noise key of the stream, from which a triangular dither is made.</param>
    /// <returns>Triangular for a 16-bit word, none for every other encoding.</returns>
    let defaultFor encoding key =
        match encoding with
        | Integer16 -> Triangular key
        | FloatingPoint32
        | Integer24Packed
        | Integer24In32
        | Integer32 -> NoDither

    /// <summary>
    /// The noise key of the dither of one channel of a stream.
    /// </summary>
    /// <param name="seed">The seed of the render specification.</param>
    /// <param name="channel">The index of the channel, from zero.</param>
    /// <returns>The key whose first word is the seed and whose second is the constant 0x4449544845520000 plus the channel.</returns>
    /// <remarks>
    /// Two channels of one stream have two keys, so two different offsets at one position (rule D4); the constant, the
    /// ASCII letters of DITHER and two zero bytes, keeps the stream apart from a noise source's small identifiers.
    /// Specification: docs/spec/output-format.md, rule K1.
    /// </remarks>
    let channelKey seed channel =
        NoiseKey.ofSeed seed (0x4449544845520000UL + uint64 channel)
