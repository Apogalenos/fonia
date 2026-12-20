module Fonia.Place.Tests.PanLawTests

open System
open System.Security.Cryptography
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// The position of a number, which the test knows is a number.
/// </summary>
/// <param name="fraction">The number.</param>
/// <returns>The position.</returns>
let private positionOf fraction =
    match PanPosition.create fraction with
    | Ok position -> position
    | Error fault -> failwith $"{fraction} was refused: %A{fault}"

/// <summary>
/// The gains of a law at a number.
/// </summary>
/// <param name="law">The law.</param>
/// <param name="fraction">The position, a number.</param>
/// <returns>The gains.</returns>
let private gainsAt law fraction = PanLaw.gains law (positionOf fraction)

/// <summary>
/// The reference of the equal-power law by the platform's double sine and cosine, which the test may use and the
/// engine may not.
/// </summary>
/// <param name="x">The position.</param>
/// <returns>The cosine and the sine of x pi over two.</returns>
let private equalPowerReference x = Math.Cos(x * Math.PI / 2.0), Math.Sin(x * Math.PI / 2.0)

/// <summary>
/// The reference of the in-between law, the geometric mean of the linear and the equal-power gains.
/// </summary>
/// <param name="x">The position.</param>
/// <returns>The left and right gains.</returns>
let private inBetweenReference x =
    let cosine, sine = equalPowerReference x
    Math.Sqrt((1.0 - x) * cosine), Math.Sqrt(x * sine)

/// <summary>
/// The positions of a sweep: a hundred thousand and one steps from zero to one, in float32.
/// </summary>
/// <returns>The positions.</returns>
let private sweep () = Array.init 100001 (fun step -> float32 step / 100000.0f)

/// <summary>
/// The positions of the stored table, and the stored gains of each column.
/// </summary>
/// <returns>The rows: x, then linear, equal-power and in-between gains, left and right.</returns>
let private storedRows () = table "panning/pan-laws" 7

/// <summary>
/// The relative bound of the equal-power law, written before any run: the cosine kernel is within 1.12 units in the
/// last place and the sine kernel within 1.58 (the stated errors of Cosine.turns and Sine.turns), a unit in the last
/// place is at most 2^-23 of the value, the argument x over four is exact, and for x above one half the argument
/// 1 - x is exact; so each gain is within 1.6 * 2^-23 of its own magnitude.
/// </summary>
let private equalPowerRelative () = 1.6 * roundoff

/// <summary>
/// The relative bound of the in-between law, written before any run: the radicand (1 - x) * g carries the kernel's
/// relative error (at most 1.58 * 2^-23), the rounding of 1 - x (at most 0.5 * 2^-23) and the rounding of the
/// product (0.5 * 2^-23); the root halves the relative error of the radicand and rounds once more (0.5 * 2^-23): in
/// units of 2^-23, (1.58 + 1) / 2 + 0.5 = 1.79, so 1.8 * 2^-23 of the magnitude.
/// </summary>
let private inBetweenRelative () = 1.8 * roundoff

/// <summary>
/// The platform's own error in double, added to every comparison with the double reference of the test.
/// </summary>
/// <returns>The slack.</returns>
let private referenceSlack () = 1e-15

/// <summary>
/// Every stored row of the table has the linear law exactly: the positions are multiples of 1/128, so 1 - x is exact.
/// </summary>
[<Fact>]
let ``the linear law equals the stored table exactly`` () =
    let rows = storedRows ()
    same 129 rows.Length

    for row in rows do
        let gains = gainsAt Linear (float32 row[0])
        same (float32 row[1]) gains.LeftGain
        same (float32 row[2]) gains.RightGain

/// <summary>
/// Every stored row of the table has the equal-power law within the relative bound, except the two ends, which the
/// definition makes exact and which a test below pins.
/// </summary>
[<Fact>]
let ``the equal-power law is within its analysed bound of the stored table`` () =
    let rows = storedRows ()

    for row in rows[1..127] do
        let gains = gainsAt EqualPower (float32 row[0])
        within $"x={row[0]} left" ((equalPowerRelative ()) * row[3]) (row[3]) gains.LeftGain
        within $"x={row[0]} right" ((equalPowerRelative ()) * row[4]) (row[4]) gains.RightGain

/// <summary>
/// Every stored row of the table has the in-between law within the relative bound; the ends are exact and are within
/// the bound of the stored zero and one as well.
/// </summary>
[<Fact>]
let ``the in-between law is within its analysed bound of the stored table`` () =
    for row in storedRows () do
        let gains = gainsAt InBetween (float32 row[0])
        within $"x={row[0]} left" ((inBetweenRelative ()) * row[5]) (row[5]) gains.LeftGain
        within $"x={row[0]} right" ((inBetweenRelative ()) * row[6]) (row[6]) gains.RightGain

/// <summary>
/// At the two ends every law gives exactly the left loudspeaker alone, or the right alone.
/// </summary>
[<Fact>]
let ``every law is exact at the ends`` () =
    for law in [ Linear; EqualPower; InBetween ] do
        let left = gainsAt law 0.0f
        let right = gainsAt law 1.0f
        same (patternOf 1.0f, patternOf 0.0f) (patternOf left.LeftGain, patternOf left.RightGain)
        same (patternOf 0.0f, patternOf 1.0f) (patternOf right.LeftGain, patternOf right.RightGain)

/// <summary>
/// The centre of each law: one half for the linear law, and the closed forms for the others, within the bounds.
/// </summary>
[<Fact>]
let ``the centre gains are the closed forms`` () =
    let linear = gainsAt Linear 0.5f
    same (0.5f, 0.5f) (linear.LeftGain, linear.RightGain)
    let root = Math.Sqrt 0.5
    let equal = gainsAt EqualPower 0.5f
    within "equal power left" ((equalPowerRelative ()) * root + (referenceSlack ())) root equal.LeftGain
    within "equal power right" ((equalPowerRelative ()) * root + (referenceSlack ())) root equal.RightGain
    let between = Math.Sqrt(0.5 * root)
    let compromise = gainsAt InBetween 0.5f
    within "in-between left" ((inBetweenRelative ()) * between + (referenceSlack ())) between compromise.LeftGain
    within "in-between right" ((inBetweenRelative ()) * between + (referenceSlack ())) between compromise.RightGain

/// <summary>
/// A position beyond the ends is held at the end, infinities included; a not-a-number is refused at the maker.
/// </summary>
[<Fact>]
let ``a position is held at the ends and a not-a-number is refused`` () =
    let held fraction = (gainsAt EqualPower fraction).LeftGain, (gainsAt EqualPower fraction).RightGain
    same (held 0.0f) (held -3.0f)
    same (held 0.0f) (held Single.NegativeInfinity)
    same (held 1.0f) (held 1.5f)
    same (held 1.0f) (held Single.PositiveInfinity)
    same (Error PanNotANumber) (PanPosition.create Single.NaN |> Result.map (fun _ -> ()))
    same (Error PanNotANumber) (PanPosition.create (BitConverter.UInt32BitsToSingle 0xFFC00001u) |> Result.map (fun _ -> ()))

/// <summary>
/// The centre position is one half.
/// </summary>
[<Fact>]
let ``the centre position is one half`` () =
    let (PanPosition.Fraction fraction) = PanPosition.centre
    same 0.5f fraction

/// <summary>
/// Over the sweep every gain of every law is a number from zero to one with no negative sign, the negative zero
/// included.
/// </summary>
[<Fact>]
let ``no gain is ever negative or above one`` () =
    for fraction in sweep () do
        for law in [ Linear; EqualPower; InBetween ] do
            let gains = gainsAt law fraction

            for gain in [ gains.LeftGain; gains.RightGain ] do
                if Single.IsNegative gain || not (gain <= 1.0f) then
                    Assert.Fail $"{law} at {fraction} gave {gain}"

/// <summary>
/// The squares of the equal-power gains sum to one. Bound written before any run: each gain is within
/// 1.6 * 2^-23 of its own magnitude, so its square is within 3.2 * 2^-23 of its own magnitude, and the squares of two
/// gains whose true squares sum to one sum to one within 3.2 * 2^-23, plus the double sum's own rounding.
/// </summary>
[<Fact>]
let ``the equal-power gains keep the power constant within the analysed bound`` () =
    for fraction in sweep () do
        let gains = gainsAt EqualPower fraction
        let total = float gains.LeftGain * float gains.LeftGain + float gains.RightGain * float gains.RightGain
        if abs (total - 1.0) > 3.2 * roundoff + 1e-15 then
            Assert.Fail $"the power at {fraction} is {total}"

/// <summary>
/// Over the sweep the gains of each law are within the analysed bound of the double reference (linear: the rounding
/// of 1 - x, at most 2^-24 of its value).
/// </summary>
[<Fact>]
let ``every law is within its analysed bound of the double reference over the sweep`` () =
    for fraction in sweep () do
        let x = float fraction
        let linear = gainsAt Linear fraction
        within $"linear left at {fraction}" (roundoff / 2.0 * (1.0 - x) + (referenceSlack ())) (1.0 - x) linear.LeftGain
        same fraction linear.RightGain
        let cosine, sine = equalPowerReference x
        let equal = gainsAt EqualPower fraction
        within $"equal left at {fraction}" ((equalPowerRelative ()) * cosine + (referenceSlack ())) cosine equal.LeftGain
        within $"equal right at {fraction}" ((equalPowerRelative ()) * sine + (referenceSlack ())) sine equal.RightGain
        let left, right = inBetweenReference x
        let between = gainsAt InBetween fraction
        within $"between left at {fraction}" ((inBetweenRelative ()) * left + (referenceSlack ())) left between.LeftGain
        within $"between right at {fraction}" ((inBetweenRelative ()) * right + (referenceSlack ())) right between.RightGain

/// <summary>
/// The laws mirror: on the positions k/128, where 1 - x is exact, the left gain at x is bit for bit the right gain at
/// 1 - x; for any x it is so within twice the bound plus the rounding of 1 - x carried by the slope of the law
/// (at most 2, the largest slope of any of the three laws on [0, 1]).
/// </summary>
[<Fact>]
let ``the laws are symmetric from left to right`` () =
    for law in [ Linear; EqualPower; InBetween ] do
        for step in 0..128 do
            let x = float32 step / 128.0f
            same (patternOf (gainsAt law x).LeftGain) (patternOf (gainsAt law (1.0f - x)).RightGain)

        for fraction in sweep () do
            let mirrored = gainsAt law (1.0f - fraction)
            let direct = gainsAt law fraction
            let bound = 2.0 * 1.8 * roundoff + roundoff / 2.0
            within $"{law} mirror at {fraction}" bound (float direct.LeftGain) mirrored.RightGain

/// <summary>
/// The gains are continuous: neighbouring positions give neighbouring gains. The slope of each law is at most 2 on
/// [0, 1], so a step of h moves a gain by at most 2h plus the two kernel errors of 1.8 * 2^-23 each.
/// </summary>
[<Fact>]
let ``neighbouring positions give neighbouring gains`` () =
    let positions = sweep ()

    for law in [ Linear; EqualPower; InBetween ] do
        for index in 0 .. positions.Length - 2 do
            let lower = gainsAt law positions[index]
            let upper = gainsAt law positions[index + 1]
            let step = float positions[index + 1] - float positions[index]
            let bound = 2.0 * step + 2.0 * 1.8 * roundoff
            within $"{law} left at {positions[index]}" bound (float lower.LeftGain) upper.LeftGain
            within $"{law} right at {positions[index]}" bound (float lower.RightGain) upper.RightGain

    let tiny = BitConverter.UInt32BitsToSingle(BitConverter.SingleToUInt32Bits 0.5f + 1u)
    same true (abs (float (gainsAt EqualPower tiny).LeftGain - float (gainsAt EqualPower 0.5f).LeftGain) <= 1e-6)

/// <summary>
/// The hash of the gains of the three laws over the stored inputs (the 129 table positions, seeded positions and the
/// edges of the range) equals the hash of the independent float32 evaluation in tools/hashes/place_hashes.py.
/// </summary>
[<Fact>]
let ``the gains of the laws hash to the stored hash of the independent evaluation`` () =
    let outputs =
        storedInputs "place-pan-law"
        |> Array.collect (fun fraction ->
            [| for law in [ Linear; EqualPower; InBetween ] do
                   let gains = gainsAt law fraction
                   yield gains.LeftGain
                   yield gains.RightGain |])

    same true (outputs.Length > 6 * 2000)

    let bytes = outputs |> Array.collect (fun value -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits value))
    same (storedHash "place-pan-law") (Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant())
