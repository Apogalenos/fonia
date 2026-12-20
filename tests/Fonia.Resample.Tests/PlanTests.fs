module Fonia.Resample.Tests.PlanTests

open System
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Resample
open Fonia.Resample.Tests.Support

/// <summary>
/// The table of each stored pair, made by the plan, equals the table the independent 50-digit evaluation stored, bit
/// for bit after the one rounding to float32.
/// </summary>
/// <remarks>
/// A coefficient that is one unit in the last place from the correctly rounded value would be a DIVERGENCES entry; the
/// test accepts none.
/// </remarks>
[<Fact>]
let ``the table of every stored pair equals the stored table bit for bit`` () =
    Assert.Equal(6, List.length storedPairs)

    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let stored = storedVector $"resample/table-{inRate}-{outRate}"
        let made = tableOf (standardPlan inRate outRate)
        same (Array.length stored) (Array.length made)

        Array.zip stored made
        |> Array.iteri (fun index (expected, actual) ->
            if BitConverter.SingleToInt32Bits(float32 expected) <> BitConverter.SingleToInt32Bits actual then
                Assert.Fail $"{inRate} to {outRate}: coefficient {index} is {actual}, stored {expected}"))

/// <summary>
/// The factors are the rates over their greatest common divisor, and the latency is the half length in input samples,
/// worked out by hand: T = ceil(79 M / up).
/// </summary>
[<Fact>]
let ``the factors and the latency of common pairs are those worked out by hand`` () =
    [ (44100, 48000), (160, 147, 79)
      (48000, 44100), (147, 160, 86)
      (44100, 96000), (320, 147, 79)
      (96000, 44100), (147, 320, 172)
      (24000, 48000), (2, 1, 79)
      (48000, 24000), (1, 2, 158)
      (44100, 88200), (2, 1, 79)
      (48000, 192000), (4, 1, 79)
      (192000, 48000), (1, 4, 316)
      (8000, 44100), (441, 80, 79) ]
    |> List.iter (fun ((inRate, outRate), (up, down, latency)) ->
        let plan = standardPlan inRate outRate
        same (up, down, latency) (Plan.upFactor plan, Plan.downFactor plan, Plan.latency plan))

/// <summary>
/// Equal rates make the identity: no filter, no table and no delay.
/// </summary>
[<Fact>]
let ``equal rates make the identity with no delay and no rows`` () =
    let plan = standardPlan 44100 44100
    same (1, 1, 0) (Plan.upFactor plan, Plan.downFactor plan, Plan.latency plan)
    same true (Plan.row plan 0).IsNone

/// <summary>
/// A rate that is zero or negative is refused, whichever side it is on.
/// </summary>
[<Fact>]
let ``a rate that is not above zero is refused by the maker`` () =
    let refused inRate outRate =
        match Plan.make Quality.standard inRate outRate with
        | Error(RateNotPositive rate) -> Some rate
        | Ok _
        | Error(RatioTooLarge _)
        | Error(QualityOutOfRange _) -> None

    same (Some 0) (refused 0 48000)
    same (Some -44100) (refused -44100 48000)
    same (Some 0) (refused 44100 0)
    same (Some -1) (refused 44100 -1)

/// <summary>
/// A ratio whose larger factor is 1024 is made; one above it is refused with the factor it found.
/// </summary>
[<Fact>]
let ``the larger factor may be 1024 and no more`` () =
    let made inRate outRate =
        match Plan.make Quality.standard inRate outRate with
        | Ok plan -> Ok(Plan.upFactor plan, Plan.downFactor plan)
        | Error fault -> Error fault

    same (Ok(1024, 1)) (made 1 1024)
    same (Ok(1, 1024)) (made 1024 1)
    same (Ok(1024, 1)) (made 2 2048)
    same (Error(RatioTooLarge 1025)) (made 1 1025)
    same (Error(RatioTooLarge 1025)) (made 1025 1)
    same (Error(RatioTooLarge 2000)) (made 49 98000)

/// <summary>
/// A stop-band whose window parameter lies beyond what the series of 64 terms covers is refused.
/// </summary>
/// <remarks>
/// The design figure is the aim plus one decibel: beta = 0.1102 (301 - 8.7) = 32.21, above the limit of 30 of the series;
/// the value is worked out by hand here.
/// </remarks>
[<Fact>]
let ``a quality whose window parameter is beyond the series is refused`` () =
    match Plan.make { Quality.standard with StopBandDecibels = 300.0 } 44100 48000 with
    | Error(QualityOutOfRange beta) -> Assert.InRange(beta, 32.2, 32.3)
    | Ok _
    | Error(RateNotPositive _)
    | Error(RatioTooLarge _) -> Assert.Fail "expected QualityOutOfRange"

/// <summary>
/// The coefficient of the prototype at an offset m of the intermediate rate, found in the table by the layout the
/// handoff states: phase m mod up, and index T - 1 - (m - phase) / up.
/// </summary>
/// <param name="plan">The plan.</param>
/// <param name="table">Its table.</param>
/// <param name="offset">The offset m, from -H to H - 1.</param>
/// <returns>The coefficient.</returns>
let private coefficientAt plan table offset =
    let up = Plan.upFactor plan
    let taps = Plan.latency plan
    let phase = ((offset % up) + up) % up
    Array.item (phase * 2 * taps + taps - 1 - (offset - phase) / up) table

/// <summary>
/// The prototype is symmetric, exactly, and its two ends are zero: h[m] is h[-m] for every m below H, and h[-H] is zero.
/// </summary>
[<Fact>]
let ``the prototype is symmetric and zero at its far end`` () =
    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let table = tableOf plan
        let half = Plan.latency plan * Plan.upFactor plan

        same 0.0f (coefficientAt plan table (-half))

        [ 1 .. half - 1 ]
        |> List.iter (fun offset ->
            same (coefficientAt plan table offset) (coefficientAt plan table (-offset))))

/// <summary>
/// The sum of the whole table is the up factor, within what the roundings allow.
/// </summary>
/// <remarks>
/// The bound is derived. The double-precision prototype is divided by its own sum, so its sum is the up factor up to
/// the rounding of 2H additions, a relative 2H 2^-53. Each coefficient is then rounded to float32, a relative 2^-24 of
/// itself, so the sum moves by at most 2^-24 times the sum of the magnitudes S. The test's own sum of 2H terms in
/// float64 adds a relative 2H 2^-53 of S. The bound is 2^-24 S + 2 (2H) 2^-53 (S + up).
/// </remarks>
[<Fact>]
let ``the sum of the table is the up factor within the derived bound`` () =
    storedPairs
    |> List.iter (fun (inRate, outRate) ->
        let plan = standardPlan inRate outRate
        let table = tableOf plan |> Array.map float
        let up = float (Plan.upFactor plan)
        let terms = float (Array.length table)
        let magnitudes = table |> Array.fold (fun total value -> total + abs value) 0.0
        let bound = Math.Pow(2.0, -24.0) * magnitudes + 2.0 * terms * Math.Pow(2.0, -53.0) * (magnitudes + up)
        let sum = Array.fold (+) 0.0 table
        Assert.InRange(abs (sum - up), 0.0, bound))

/// <summary>
/// The table depends on the ratio and not on the rates: the same ratio at any scale gives the same table, bit for bit,
/// the same factors and the same latency.
/// </summary>
[<Property>]
let ``a ratio at any scale makes the same plan`` () =
    let parts = Gen.choose (1, 40) |> Gen.zip (Gen.choose (1, 40))
    let scales =
        Gen.choose (1, 5000)
        |> Gen.zip (Gen.where (fun (a, b) -> a <> b) parts)
        |> Gen.map (fun ((a, b), scale) -> a, b, scale)

    Prop.forAll (Arb.fromGen scales) (fun (inRate, outRate, scale) ->
        let alone = standardPlan inRate outRate
        let scaled = standardPlan (inRate * scale) (outRate * scale)

        (Plan.upFactor alone, Plan.downFactor alone, Plan.latency alone) = (Plan.upFactor scaled, Plan.downFactor scaled, Plan.latency scaled)
        && Plan.upFactor alone * Plan.downFactor scaled = Plan.upFactor scaled * Plan.downFactor alone
        && (tableOf alone |> Array.map BitConverter.SingleToInt32Bits) = (tableOf scaled |> Array.map BitConverter.SingleToInt32Bits))

/// <summary>
/// The up and down factors are coprime, and their ratio is the ratio of the rates, for any pair the limit admits.
/// </summary>
[<Property>]
let ``the factors are coprime and in the ratio of the rates`` () =
    let rates = Gen.choose (1, 100000) |> Gen.zip (Gen.choose (1, 100000))

    let rec divisor a b =
        match b with
        | 0 -> a
        | _ -> divisor b (a % b)

    Prop.forAll (Arb.fromGen rates) (fun (inRate, outRate) ->
        match Plan.make Quality.standard inRate outRate with
        | Ok plan ->
            let up, down = Plan.upFactor plan, Plan.downFactor plan
            divisor up down = 1 && int64 up * int64 inRate = int64 down * int64 outRate
        | Error(RatioTooLarge ratio) -> ratio > 1024
        | Error(RateNotPositive _)
        | Error(QualityOutOfRange _) -> false)
