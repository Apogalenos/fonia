module Fonia.Device.Tests.RingSupport

open System
open Fonia.Device

/// <summary>
/// A ring made, or a failed test when it cannot be.
/// </summary>
/// <param name="channels">The channels.</param>
/// <param name="frames">The length in frames.</param>
/// <returns>The producer's end and the consumer's end.</returns>
let ringOf channels frames =
    match Ring.make channels frames with
    | Ok ends -> ends
    | Error fault -> failwithf "refused with %A" fault

/// <summary>
/// The sample whose bits are a number: exact for any number, and numbering a sample cannot be mistaken for another.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The sample.</returns>
let numbered (number: uint32) = BitConverter.UInt32BitsToSingle number

/// <summary>
/// The number held in a sample's bits.
/// </summary>
/// <param name="sample">The sample.</param>
/// <returns>The number.</returns>
let numberOf sample = BitConverter.SingleToUInt32Bits sample

/// <summary>
/// The numbered samples from a first number.
/// </summary>
/// <param name="first">The first number.</param>
/// <param name="count">The number of samples.</param>
/// <returns>The samples.</returns>
let run first count =
    Array.init count (fun offset -> numbered (first + uint32 offset))

/// <summary>
/// Writes a whole array to a ring.
/// </summary>
/// <param name="writer">The producer's end.</param>
/// <param name="samples">The samples.</param>
/// <returns>The frames written.</returns>
let writeAll writer samples =
    Ring.write writer (ReadOnlySpan<float32>(samples, 0, Array.length samples))

/// <summary>
/// Reads some samples' worth of frames from a ring.
/// </summary>
/// <param name="reader">The consumer's end.</param>
/// <param name="channels">The channels of a frame.</param>
/// <param name="count">The number of samples asked for.</param>
/// <returns>The samples read, as many as there were whole frames.</returns>
let readSome reader channels count =
    let target = Array.zeroCreate<float32> count
    let frames = Ring.read reader (Span<float32>(target))
    Array.sub target 0 (frames * channels)
