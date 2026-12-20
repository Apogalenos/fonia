module Fonia.Analysis.Tests.SpectrogramTests

open System
open FsCheck.FSharp
open FsCheck.Xunit
open Xunit
open Fonia.Analysis
open Fonia.Analysis.Tests.Support

/// <summary>
/// The magnitudes of a signal for a frame size and a hop given as numbers.
/// </summary>
/// <param name="size">The frame size.</param>
/// <param name="step">The hop in samples.</param>
/// <param name="signal">The samples.</param>
/// <returns>The magnitudes of each frame.</returns>
let private magnitudesOf size step signal = Spectrogram.magnitudes (pointCountOf size) (hopOf step) signal

/// <summary>
/// The number of frames the signal of a length holds, worked by hand from the definition.
/// </summary>
/// <param name="size">The frame size.</param>
/// <param name="step">The hop.</param>
/// <param name="length">The number of samples.</param>
/// <returns>Zero when the signal is shorter than a frame, else one plus the whole hops that fit after the first frame.</returns>
let private framesIn size step length = if length < size then 0 else 1 + (length - size) / step

/// <summary>
/// Every stored frame of the stored noise agrees with NumPy within its bound.
/// </summary>
/// <remarks>
/// The bound per frame is Support.frameBound.
/// </remarks>
[<Fact>]
let ``the framed magnitudes agree with NumPy on the stored noise`` () =
    let signal = stored "spectra/stft/signal"
    let reference = stored "spectra/stft/magnitudes-64-16"
    let actual = magnitudesOf 64 16 signal
    same 59 (Array.length actual)

    actual
    |> Array.iteri (fun frame bins ->
        same 33 (Array.length bins)
        let samples = signal[frame * 16 .. frame * 16 + 63]
        let sampleNorm = samples |> Array.sumBy (fun sample -> sample * sample) |> sqrt
        let bound = frameBound 64 sampleNorm 0.0
        let error = Array.mapi (fun bin magnitude -> magnitude - reference[frame * 33 + bin]) bins |> Array.sumBy (fun difference -> difference * difference) |> sqrt

        if error > bound then
            Assert.Fail $"frame {frame}: error {error} exceeds {bound}")

/// <summary>
/// The number of frames follows the definition at the edges: no samples, one short of a frame, exactly a frame, one
/// more, one short of two frames, exactly two, and a hop larger than the frame.
/// </summary>
[<Fact>]
let ``the number of frames is one plus the whole hops after the first frame`` () =
    let cases =
        [
            (8, 4, 0)
            (8, 4, 7)
            (8, 4, 8)
            (8, 4, 9)
            (8, 4, 11)
            (8, 4, 12)
            (8, 4, 13)
            (8, 1, 20)
            (8, 20, 100)
            (1, 1, 5)
            (2, 3, 10)
        ]

    for size, step, length in cases do
        same (framesIn size step length) (Array.length (magnitudesOf size step (Array.create length 1.0)))

/// <summary>
/// The frame counts of signals of 0, 7, 8, 11 and 12 samples, for frames of 8 and a hop of 4, are 0, 0, 1, 1 and 2.
/// </summary>
[<Fact>]
let ``the frame counts of the shortest signals are the numbers worked by hand`` () =
    same [ 0; 0; 1; 1; 2 ] ([ 0; 7; 8; 11; 12 ] |> List.map (fun length -> Array.length (magnitudesOf 8 4 (Array.create length 1.0))))

/// <summary>
/// Each frame has size / 2 + 1 bins: one point has one bin, two points have two, 1024 points have 513.
/// </summary>
[<Fact>]
let ``each frame has half the size plus one bins`` () =
    for size in [ 1; 2; 4; 1024 ] do
        let frames = magnitudesOf size size (Array.create (2 * size) 1.0)
        same 2 (Array.length frames)
        same [ size / 2 + 1; size / 2 + 1 ] (frames |> Array.map Array.length |> Array.toList)

/// <summary>
/// A signal of ones gives 4 in bin 0, 2 in bin 1 and nothing elsewhere, for the window of eight points.
/// </summary>
[<Fact>]
let ``a constant signal gives the closed form of the window's own spectrum`` () =
    for frame in magnitudesOf 8 4 (Array.create 20 1.0) do
        same 5 (Array.length frame)
        let error = [| 4.0; 2.0; 0.0; 0.0; 0.0 |] |> Array.mapi (fun bin expected -> frame[bin] - expected) |> Array.sumBy (fun difference -> difference * difference) |> sqrt
        let bound = frameBound 8 (sqrt 8.0) 0.0
        if error > bound then Assert.Fail $"error {error} exceeds {bound}" 

/// <summary>
/// A cosine of three cycles per sixteen points gives 4 in bin 3, 2 in bins 2 and 4, and nothing elsewhere.
/// </summary>
[<Fact>]
let ``a cosine on a bin gives its three bins`` () =
    let signal = Array.init 16 (fun at -> Math.Cos(2.0 * Math.PI * float (3 * at % 16) / 16.0))
    let frames = magnitudesOf 16 16 signal
    same 1 (Array.length frames)

    let expected =
        Array.init 9 (fun bin ->
            match bin with
            | 3 -> 4.0
            | 2
            | 4 -> 2.0
            | _ -> 0.0)

    let error = Array.map2 (-) frames[0] expected |> Array.sumBy (fun difference -> difference * difference) |> sqrt
    let bound = frameBound 16 (sqrt 8.0) (16.0 * roundoff)
    if error > bound then Assert.Fail $"error {error} exceeds {bound}" 

/// <summary>
/// A signal of zeros gives zero magnitudes, exactly.
/// </summary>
[<Fact>]
let ``silence has no magnitude`` () =
    for frame in magnitudesOf 16 8 (Array.zeroCreate 64) do
        same (Array.zeroCreate 9) frame

/// <summary>
/// Hops of zero and below are refused with the number, one and the largest integer are accepted.
/// </summary>
[<Fact>]
let ``a hop that is not positive is refused with the number`` () =
    for step in [ 0; -1; -16; Int32.MinValue ] do
        same (Error(HopNotPositive step)) (Hop.create step)

    for step in [ 1; 16; Int32.MaxValue ] do
        same step (Hop.value (hopOf step))

/// <summary>
/// A hop larger than the signal gives one frame when the signal holds a frame, and the frame is the first one.
/// </summary>
[<Fact>]
let ``a hop beyond the signal still gives the first frame`` () =
    let signal = Array.init 10 (fun at -> float at)
    let expected = magnitudesOf 8 1 signal[0..7]
    let actual = magnitudesOf 8 Int32.MaxValue signal
    same 1 (Array.length actual)
    same expected[0] actual[0]

/// <summary>
/// Each frame of a signal is the one-frame spectrum of its samples alone, bit for bit, for random sizes, hops and
/// signals.
/// </summary>
/// <param name="values">The samples of the signal, in tenths.</param>
/// <param name="shape">The exponent of the frame size, from 0 to 5, and the hop from 1 to 20.</param>
/// <returns>Whether every frame equals the spectrum of its own slice and the number of frames is the definition's.</returns>
[<Property>]
let ``each frame depends only on its own samples`` () =
    let generated = gen {
        let! exponent = Gen.choose (0, 5)
        let! step = Gen.choose (1, 20)
        let! length = Gen.choose (0, 300)
        let! scaled = Gen.arrayOfLength length (Gen.choose (-10000, 10000))
        return (1 <<< exponent, step, scaled |> Array.map (fun each -> float each / 10.0))
    }

    Prop.forAll (Arb.fromGen generated) (fun (size, step, signal) ->
        let frames = magnitudesOf size step signal

        Array.length frames = framesIn size step (Array.length signal)
        && frames |> Array.indexed |> Array.forall (fun (frame, bins) -> bins = (magnitudesOf size step signal[frame * step .. frame * step + size - 1])[0]))

/// <summary>
/// The hop of half a frame is half the size, and one sample for frames of one and two points.
/// </summary>
[<Fact>]
let ``the hop of half a frame is at least one sample`` () =
    same [ 1; 1; 2; 512 ] ([ 1; 2; 4; 1024 ] |> List.map (fun size -> Hop.value (Hop.halfOf (pointCountOf size))))
