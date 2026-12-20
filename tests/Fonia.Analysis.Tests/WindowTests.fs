module Fonia.Analysis.Tests.WindowTests

open System
open Xunit
open Fonia.Analysis
open Fonia.Analysis.Tests.Support

let private weightBound = 8.0 * roundoff

/// <summary>
/// The window of each stored length agrees with NumPy's periodic Hann window.
/// </summary>
/// <remarks>
/// The absolute error allowed, 8u with u = 2^-53, is for a weight that is half of one minus a cosine of an angle
/// between 0 and 2 pi: each evaluation rounds the angle by at most 2 pi u and the cosine by u, and half of the two
/// evaluations' errors together is below 8u.
/// </remarks>
[<Fact>]
let ``the window agrees with NumPy's periodic Hann window`` () =
    for length in [ 1; 2; 8; 64 ] do
        let reference = stored $"spectra/window/hann-periodic-{length}"
        let actual = Window.hann (pointCountOf length)
        same length (Array.length actual)

        Array.iteri
            (fun at weight ->
                if abs (weight - reference[at]) > weightBound then
                    Assert.Fail $"length {length}, index {at}: {weight} against {reference[at]}")
            actual

/// <summary>
/// One point has the weight 0, two points have 0 and 1, and four points have 0, a half, 1 and a half.
/// </summary>
[<Fact>]
let ``the windows of one, two and four points are the values worked by hand`` () =
    same [| 0.0 |] (Window.hann (pointCountOf 1))
    same [| 0.0; 1.0 |] (Window.hann (pointCountOf 2))
    let four = Window.hann (pointCountOf 4)
    same 4 (Array.length four)
    Array.iteri (fun at expected -> if abs (four[at] - expected) > weightBound then Assert.Fail $"index {at}: {four[at]} against {expected}") [| 0.0; 0.5; 1.0; 0.5 |]

/// <summary>
/// The window of 2^k points sums to half its length, for k from one to sixteen.
/// </summary>
[<Fact>]
let ``the weights of a window sum to half the length`` () =
    for exponent in 1..16 do
        let length = 1 <<< exponent
        let total = Window.hann (pointCountOf length) |> Array.sum
        let bound = (float length * 8.0 + float length) * roundoff * float length
        if abs (total - float length / 2.0) > bound then Assert.Fail $"length {length}: {total}"

/// <summary>
/// The window is symmetric about its middle point: w[N - n] equals w[n] for n from 1 to N - 1, which is what makes
/// it the periodic form and not the symmetric one.
/// </summary>
[<Fact>]
let ``a window is symmetric about the point at half its length`` () =
    for exponent in 1..12 do
        let length = 1 <<< exponent
        let weights = Window.hann (pointCountOf length)

        for at in 1 .. length - 1 do
            if abs (weights[at] - weights[length - at]) > weightBound then Assert.Fail $"length {length}, index {at}"

/// <summary>
/// The weight at index 0 is exactly zero and the weight at half the length is one, for every length from 2.
/// </summary>
[<Fact>]
let ``a window starts at zero and reaches one at half its length`` () =
    for exponent in 1..16 do
        let length = 1 <<< exponent
        let weights = Window.hann (pointCountOf length)
        same 0.0 weights[0]
        if abs (weights[length / 2] - 1.0) > weightBound then Assert.Fail $"length {length}: {weights[length / 2]}"
