module Fonia.Primitives.Tests.ExcitationTests

open System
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
/// The pattern of a single-precision number, so that a comparison is bit for bit.
/// </summary>
/// <param name="number">The number.</param>
/// <returns>The pattern.</returns>
let private bitsOf number = BitConverter.SingleToUInt32Bits number

let private rate = 48000
let private key = NoiseKey.ofSeed 7UL 3UL

/// <summary>
/// The samples of a clip over a range of clocks, with the silence beyond its end.
/// </summary>
/// <param name="clip">The clip.</param>
/// <param name="count">The number of clocks from the first.</param>
/// <returns>The samples.</returns>
let private samplesOf clip count = Array.init count (fun clock -> Clip.sampleAt (int64 clock) clip)

/// <summary>
/// A clip that must have been made.
/// </summary>
/// <param name="made">The result of a maker.</param>
/// <returns>The clip.</returns>
let private clipOf made =
    match made with
    | Ok clip -> clip
    | Error fault -> failwith $"an excitation of the test is refused: %A{fault}"

/// <summary>
/// A burst is the first samples of the key's own stream, each exactly, and silence after them.
/// </summary>
[<Fact>]
let ``a noise burst is the first samples of the stream of its key and silence after`` () =
    for seconds in [ 1.0 / 48000.0; 0.004; 0.02 ] do
        let clip = clipOf (Excitation.noiseBurst key rate seconds)
        let count = int (round (seconds * 48000.0))
        same count (Clip.length clip)
        same rate (Clip.rate clip)

        for index in 0 .. count + 5 do
            let expected = if index < count then NoiseSample.sampleAt key (uint64 index) else 0.0f
            same (bitsOf expected) (bitsOf (Clip.sampleAt (int64 index) clip))

/// <summary>
/// The same key gives the same burst, another key another, and every sample is in the range of the stream.
/// </summary>
[<Fact>]
let ``a noise burst is the same for the same key and differs for another`` () =
    let first = samplesOf (clipOf (Excitation.noiseBurst key rate 0.01)) 480
    let again = samplesOf (clipOf (Excitation.noiseBurst key rate 0.01)) 480
    let other = samplesOf (clipOf (Excitation.noiseBurst (NoiseKey.ofSeed 7UL 4UL) rate 0.01)) 480
    same (Array.map bitsOf first) (Array.map bitsOf again)
    Assert.NotEqual<uint32[]>(Array.map bitsOf first, Array.map bitsOf other)
    same true (first |> Array.forall (fun sample -> sample >= -1.0f && sample < 1.0f))
    same true (first |> Array.exists (fun sample -> sample > 0.5f))
    same true (first |> Array.exists (fun sample -> sample < -0.5f))

/// <summary>
/// A hammer is one raised cosine: sine squared of pi times the sample over the width, within the engine's sine's error, nought at the first sample, the peak at the middle, and silence after.
/// </summary>
[<Fact>]
let ``a hammer is a raised cosine of the width asked`` () =
    for count in [ 2; 3; 5; 48; 97; 480 ] do
        let seconds = float count / 48000.0
        let clip = clipOf (Excitation.hammer rate seconds 0.8f)
        same count (Clip.length clip)

        for index in 0 .. count + 3 do
            let expected = if index < count then 0.8 * Math.Pow(Math.Sin(Math.PI * float index / float count), 2.0) else 0.0
            let found = float (Clip.sampleAt (int64 index) clip)
            Assert.True(abs (found - expected) < 4.0e-7, $"width {count}, sample {index}: {found} against {expected}")

/// <summary>
/// A hammer is symmetric about its middle, never negative, holds the peak at the middle of an even width, and its samples sum to half the width times the peak.
/// </summary>
[<Fact>]
let ``a hammer is symmetric, never negative, peaks at its middle and has the area of a raised cosine`` () =
    for count in [ 4; 48; 96; 480 ] do
        let clip = clipOf (Excitation.hammer rate (float count / 48000.0) 1.0f)
        let samples = samplesOf clip count
        same true (samples |> Array.forall (fun sample -> sample >= 0.0f))
        same 0.0f samples[0]
        same 1.0f samples[count / 2]

        for index in 1 .. count - 1 do
            Assert.True(abs (samples[index] - samples[count - index]) < 4.0e-7f, $"width {count}: samples {index} and {count - index} differ")

        Assert.True(abs (float (Array.sum samples) - float count / 2.0) < 1.0e-4 * float count, $"width {count}: the area is {Array.sum samples}")

/// <summary>
/// A hammer's width sets its brightness: its spectrum at a frequency of one over its width has fallen to nothing and a wider one has lost more at one frequency, to the closed form of the raised cosine.
/// </summary>
[<Fact>]
let ``a wider hammer has less at a high frequency`` () =
    let level count omega =
        let samples = samplesOf (clipOf (Excitation.hammer rate (float count / 48000.0) 1.0f)) count
        let total = samples |> Array.mapi (fun index sample -> System.Numerics.Complex(float sample, 0.0) * System.Numerics.Complex.Exp(System.Numerics.Complex(0.0, -omega * float index))) |> Array.fold (+) System.Numerics.Complex.Zero
        total.Magnitude / (float count / 2.0)

    let omega = 2.0 * Math.PI * 3700.0 / 48000.0
    Assert.True(level 24 omega > level 48 omega, "the narrow hammer is not brighter")
    Assert.True(level 48 omega > level 96 omega, "the wide hammer is not duller")
    Assert.True(abs (level 96 (2.0 * Math.PI * 2.0 / 96.0)) < 1.0e-3, "the raised cosine has not a zero at two over its width")

/// <summary>
/// A width or a rate outside what is allowed is refused with the figure, and the edges are accepted.
/// </summary>
[<Fact>]
let ``a width outside the range or a rate that is not positive is refused`` () =
    same (Error(WidthOutsideRange(0.5, 1, Excitation.longest))) (Excitation.noiseBurst key 1 0.5)
    same (Error(WidthOutsideRange(1.0, 2, Excitation.longest))) (Excitation.hammer 1 1.0 1.0f)
    same (Error(RateBelowOne 0)) (Excitation.noiseBurst key 0 0.01)
    same (Error(RateBelowOne -48000)) (Excitation.hammer -48000 0.01 1.0f)
    same true (Result.isOk (Excitation.noiseBurst key 48000 (1.0 / 48000.0)))
    same true (Result.isOk (Excitation.hammer 48000 (2.0 / 48000.0) 1.0f))
    same true (Result.isOk (Excitation.noiseBurst key 48000 (float Excitation.longest / 48000.0)))

    for seconds in [ Double.NaN; -1.0; Double.PositiveInfinity; 11.0 ] do
        same true (Result.isError (Excitation.noiseBurst key 48000 seconds))
        same true (Result.isError (Excitation.hammer 48000 seconds 1.0f))
