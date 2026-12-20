module Fonia.Place.Tests.EarDelayTests

open Xunit
open Fonia.Place
open Fonia.Primitives
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.HeadSupport

/// <summary>
/// The delay between the ears at 0, 30, 60 and 90 degrees worked in 50-digit arithmetic by the oracle's Python (mpmath) from
/// K (theta + sin theta) with K = 0.0875 / 343 * 48000 = 12.2448979591836734693877551..., at the double nearest to sin theta.
/// </summary>
/// <returns>The share and the delay in samples rounded to double, from the table of the oracle.</returns>
let private worked () =
    [ 0.0, 0.0
      0.5, 12.533862558346517
      0.8660254037844386, 23.427219856910646
      1.0, 31.479138695447713 ]

/// <summary>
/// The bound of the delay: the kernel's 3.1e-9 radian times K, and the rounding of the product and the sum.
/// </summary>
/// <returns>The bound in samples.</returns>
let private bound () = 12.25 * 3.1e-9 + 1e-12

/// <summary>
/// The delay at each stored angle, to the right and to the left, is within the analysed bound of the formula.
/// </summary>
[<Fact>]
let ``the delay between the ears at 0, 30, 60 and 90 degrees each side is Woodworth's within the kernel's bound`` () =
    for share, expected in worked () do
        let right = Woodworth.delaySamples (head ()) share
        let left = Woodworth.delaySamples (head ()) (-share)

        if not (abs (right - expected) <= bound ()) then
            Assert.Fail $"share {share}: {right} against {expected}"

        if not (abs (left + expected) <= bound ()) then
            Assert.Fail $"share {-share}: {left} against {-expected}"

/// <summary>
/// The delay grows with the share and never exceeds what the ear's range is made for.
/// </summary>
[<Fact>]
let ``the delay never decreases with the share and the range holds the longest delay`` () =
    let delays = [| for index in -1000..1000 -> Woodworth.delaySamples (head ()) (float index / 1000.0) |]

    delays |> Array.pairwise |> Array.iteri (fun index (before, after) -> if after < before - 1e-7 then Assert.Fail $"decreases at {index}")

    let (DelayRange.DelayRange(least, greatest)) = HeadModel.earRange (head ())
    same 1.0f least
    same 33.0f greatest
    same 34 (DelayRange.ringCapacity (HeadModel.earRange (head ())))
    same true (float greatest >= 1.0 + Array.max delays)

/// <summary>
/// A radius, a speed of sound and a rate outside their ranges, and numbers that are not numbers, are refused with the number.
/// </summary>
[<Fact>]
let ``a head outside its ranges is refused with the number`` () =
    let refused radius speed rate = HeadModel.create radius speed rate |> Result.map ignore
    same (Error(RadiusOutsideRange 0.009)) (refused 0.009 343.0 48000.0)
    same (Error(RadiusOutsideRange 1.1)) (refused 1.1 343.0 48000.0)
    same (Error(SpeedOfSoundOutsideRange 99.0)) (refused 0.0875 99.0 48000.0)
    same (Error(SpeedOfSoundOutsideRange 10001.0)) (refused 0.0875 10001.0 48000.0)
    same (Error(RateOutsideRange 7999.0)) (refused 0.0875 343.0 7999.0)
    same (Error(RateOutsideRange 768001.0)) (refused 0.0875 343.0 768001.0)
    same true (match refused nan 343.0 48000.0 with Error(RadiusOutsideRange value) -> value <> value | _ -> false)
    same (Ok()) (refused 0.0875 343.0 48000.0)
    same (Ok()) (refused 0.01 100.0 8000.0)
    same (Ok()) (refused 1.0 10000.0 768000.0)

/// <summary>
/// A far ear's gain outside zero to one is refused; the gains at the middle, at 90 degrees and on the near side are worked by hand.
/// </summary>
[<Fact>]
let ``the ear filter lowers the far ear by the square of the share`` () =
    same (Error(FarGainOutsideRange 1.5f)) (EarFilter.headShadow 1.5f |> Result.map ignore)
    same (Error(FarGainOutsideRange -0.25f)) (EarFilter.headShadow -0.25f |> Result.map ignore)
    same true (match EarFilter.headShadow nanf |> Result.map ignore with Error(FarGainOutsideRange value) -> value <> value | _ -> false)

    let filter = match EarFilter.headShadow 0.5f with Ok found -> found | Error fault -> failwith $"refused: %A{fault}"

    same 1.0f (EarFilter.leftGain filter 0.0f)
    same 1.0f (EarFilter.rightGain filter 0.0f)
    same 0.5f (EarFilter.leftGain filter 1.0f)
    same 1.0f (EarFilter.rightGain filter 1.0f)
    same 0.875f (EarFilter.leftGain filter 0.5f)
    same 0.875f (EarFilter.rightGain filter -0.5f)
    same 1.0f (EarFilter.leftGain filter -1.0f)
    same 0.5f (EarFilter.rightGain filter -1.0f)

    let silent = match EarFilter.headShadow 0.0f with Ok found -> found | Error fault -> failwith $"refused: %A{fault}"
    same 0.0f (EarFilter.leftGain silent 1.0f)
