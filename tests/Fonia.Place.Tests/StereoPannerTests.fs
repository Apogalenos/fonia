module Fonia.Place.Tests.StereoPannerTests

open System
open System.Security.Cryptography
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// The pan of a number, which the test knows is a number.
/// </summary>
/// <param name="value">The number.</param>
/// <returns>The pan.</returns>
let private panOf value =
    match StereoPan.create value with
    | Ok pan -> pan
    | Error fault -> failwith $"{value} was refused: %A{fault}"

/// <summary>
/// The relative bound of a gain of the equal-power law, as in PanLawTests: 1.6 * 2^-23 of the gain's magnitude. The
/// argument of the law is the pan plus one, halved (exact) for a mono input, and the pan plus one for a stereo input
/// at or below zero; the sum is exact for a pan from -1 to -0.5 and is rounded by at most 2^-25 elsewhere, which the
/// law, whose slope is at most pi / 2, carries as at most 2^-24 in a gain: the tables' pans are multiples of 1/32, so
/// every sum is exact there and the table is compared within the relative bound alone.
/// </summary>
let private relative () = 1.6 * roundoff

/// <summary>
/// The extra absolute bound of a general pan, from the rounding of the pan plus one.
/// </summary>
let private roundedSum () = roundoff / 2.0

/// <summary>
/// The columns of a stored row, in the order the gains of the stereo panner are stored.
/// </summary>
/// <param name="pan">The pan.</param>
/// <returns>The gains: mono left and right, then left from left, left from right, right from left, right from right.</returns>
let private gainsOf pan =
    let mono = StereoPanner.mono pan
    let mix = StereoPanner.stereo pan
    [| mono.LeftGain; mono.RightGain; mix.LeftFromLeft; mix.LeftFromRight; mix.RightFromLeft; mix.RightFromRight |]

/// <summary>
/// Every stored row, which has pans from -3 to 3 (the pans beyond one are clamped), has its six gains: the gains that
/// are one or zero by the definition are exact, the others are within the relative bound.
/// </summary>
[<Fact>]
let ``the stereo panner is within its analysed bound of the stored table`` () =
    let rows = table "panning/stereo-panner" 7
    same true (rows.Length >= 69)

    for row in rows do
        let actual = gainsOf (panOf (float32 row[0]))

        for column in 0..5 do
            let reference = row[column + 1]

            if reference = 0.0 || reference = 1.0 then
                same (float32 reference) actual[column]
            else
                within $"pan={row[0]} column {column}" ((relative ()) * abs reference + 1e-30) reference (actual[column])

/// <summary>
/// At pan zero the stereo input passes unchanged: the specification's matrix is the identity, exactly.
/// </summary>
[<Fact>]
let ``at pan zero a stereo input is unchanged`` () =
    for zero in [ 0.0f; -0.0f ] do
        let mix = StereoPanner.stereo (panOf zero)
        same (patternOf 1.0f, patternOf 0.0f) (patternOf mix.LeftFromLeft, patternOf mix.LeftFromRight)
        same (patternOf 0.0f, patternOf 1.0f) (patternOf mix.RightFromLeft, patternOf mix.RightFromRight)

/// <summary>
/// At pan zero a mono input is heard from both sides at the square root of one half, within the bound.
/// </summary>
[<Fact>]
let ``at pan zero a mono input is at minus three decibels on both sides`` () =
    let gains = StereoPanner.mono (panOf 0.0f)
    let root = Math.Sqrt 0.5
    within "left" ((relative ()) * root + 1e-15) root gains.LeftGain
    within "right" ((relative ()) * root + 1e-15) root gains.RightGain

/// <summary>
/// At the ends a mono input is heard from one side alone, and the stereo matrix of the specification is as stated by
/// hand: at -1 the right input joins the left output and nothing reaches the right; at 1 the left input joins the right
/// output and nothing reaches the left.
/// </summary>
[<Fact>]
let ``at the ends the matrix is as the specification states`` () =
    let left = panOf -1.0f
    let right = panOf 1.0f
    same (1.0f, 0.0f) ((StereoPanner.mono left).LeftGain, (StereoPanner.mono left).RightGain)
    same (0.0f, 1.0f) ((StereoPanner.mono right).LeftGain, (StereoPanner.mono right).RightGain)
    let mixLeft = StereoPanner.stereo left
    same [| 1.0f; 1.0f; 0.0f; 0.0f |] [| mixLeft.LeftFromLeft; mixLeft.LeftFromRight; mixLeft.RightFromLeft; mixLeft.RightFromRight |]
    let mixRight = StereoPanner.stereo right
    same [| 0.0f; 0.0f; 1.0f; 1.0f |] [| mixRight.LeftFromLeft; mixRight.LeftFromRight; mixRight.RightFromLeft; mixRight.RightFromRight |]

/// <summary>
/// A pan beyond one is held at one (before the law, never after): the gains at -3 and at minus infinity are those at
/// -1, and at 1.5 and infinity those at 1, bit for bit; a not-a-number is refused at the maker.
/// </summary>
[<Fact>]
let ``a pan is held at the ends before the law and a not-a-number is refused`` () =
    let patternsOfGains value = gainsOf (panOf value) |> Array.map patternOf
    same (patternsOfGains -1.0f) (patternsOfGains -3.0f)
    same (patternsOfGains -1.0f) (patternsOfGains Single.NegativeInfinity)
    same (patternsOfGains 1.0f) (patternsOfGains 1.5f)
    same (patternsOfGains 1.0f) (patternsOfGains Single.PositiveInfinity)
    same (Error PanNotANumber) (StereoPan.create Single.NaN |> Result.map (fun _ -> ()))

/// <summary>
/// For any pan the mono gains are the equal-power gains of (pan + 1) / 2 and the stereo mix has the structure of the
/// specification: exact ones and zeros at the places it states, the equal-power gains of pan + 1 (at or below zero) or
/// of pan (above zero) in the others, within the relative bound plus the rounding of the sum; gains never negative,
/// and each side's power sums to one.
/// </summary>
[<Fact>]
let ``over the sweep the panner follows the specification within its bounds`` () =
    for step in -10000..10000 do
        let pan = float32 step / 10000.0f
        let gains = gainsOf (panOf pan)
        let monoX = (float pan + 1.0) / 2.0
        let stereoX = if pan <= 0.0f then float pan + 1.0 else float pan
        let referenceMono = Math.Cos(monoX * Math.PI / 2.0), Math.Sin(monoX * Math.PI / 2.0)
        let referenceStereo = Math.Cos(stereoX * Math.PI / 2.0), Math.Sin(stereoX * Math.PI / 2.0)
        within $"mono left at {pan}" ((relative ()) * fst referenceMono + (roundedSum ()) + 1e-15) (fst referenceMono) (gains[0])
        within $"mono right at {pan}" ((relative ()) * snd referenceMono + (roundedSum ()) + 1e-15) (snd referenceMono) (gains[1])
        let left, right = referenceStereo

        if pan <= 0.0f then
            same [| 1.0f; 0.0f |] [| gains[2]; gains[4] |]
            within $"left from right at {pan}" ((relative ()) * left + (roundedSum ()) + 1e-15) left (gains[3])
            within $"right from right at {pan}" ((relative ()) * right + (roundedSum ()) + 1e-15) right (gains[5])
        else
            same [| 0.0f; 1.0f |] [| gains[3]; gains[5] |]
            within $"left from left at {pan}" ((relative ()) * left + (roundedSum ()) + 1e-15) left (gains[2])
            within $"right from left at {pan}" ((relative ()) * right + (roundedSum ()) + 1e-15) right (gains[4])

        for gain in gains do
            if Single.IsNegative gain || not (gain <= 1.0f) then
                Assert.Fail $"a gain at pan {pan} is {gain}"

/// <summary>
/// The gains are continuous in the pan, the seam at zero (where the specification changes branch) included: the stereo
/// mix at the pans on either side of zero differs by at most the slope pi / 2 times the step plus the bounds.
/// </summary>
[<Fact>]
let ``neighbouring pans give neighbouring gains across the seam at zero`` () =
    let pans = Array.init 20001 (fun step -> float32 (step - 10000) / 10000.0f)

    for index in 0 .. pans.Length - 2 do
        let lower = gainsOf (panOf pans[index])
        let upper = gainsOf (panOf pans[index + 1])
        let step = float pans[index + 1] - float pans[index]

        for column in 0..5 do
            let bound = 2.0 * step + 2.0 * 1.6 * roundoff + 2.0 * (roundedSum ())
            within $"column {column} at {pans[index]}" bound (float lower[column]) (upper[column])

/// <summary>
/// The hash of the six gains over the stored pans (the table's, seeded ones and the edges) equals the hash of the
/// independent float32 evaluation in tools/hashes/place_hashes.py.
/// </summary>
[<Fact>]
let ``the stereo panner hashes to the stored hash of the independent evaluation`` () =
    let outputs = storedInputs "place-stereo-panner" |> Array.collect (fun pan -> gainsOf (panOf pan))
    same true (outputs.Length > 6 * 1000)
    let bytes = outputs |> Array.collect (fun value -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits value))
    same (storedHash "place-stereo-panner") (Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant())
