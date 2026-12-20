module Fonia.Place.Tests.PannerTests

open System
open System.Security.Cryptography
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.DirectionTests

/// <summary>
/// The azimuth of a number of degrees, which the test knows is a number.
/// </summary>
/// <param name="degrees">The number.</param>
/// <returns>The azimuth.</returns>
let private azimuthOf degrees =
    match Azimuth.create (degrees * 1.0f<degree>) with
    | Ok azimuth -> azimuth
    | Error fault -> failwith $"{degrees} was refused: %A{fault}"

/// <summary>
/// The six gains of the panner from an azimuth: mono left and right, then left from left, left from right, right from
/// left, right from right.
/// </summary>
/// <param name="degrees">The azimuth in degrees.</param>
/// <returns>The gains.</returns>
let private gainsFromAzimuth degrees =
    let azimuth = azimuthOf degrees
    let mono = Panner.monoFromAzimuth azimuth
    let mix = Panner.stereoFromAzimuth azimuth
    [| mono.LeftGain; mono.RightGain; mix.LeftFromLeft; mix.LeftFromRight; mix.RightFromLeft; mix.RightFromRight |]

/// <summary>
/// The six gains of the panner from an aspect, in the same order.
/// </summary>
/// <param name="aspect">The aspect.</param>
/// <returns>The gains.</returns>
let private gainsFromAspect aspect =
    let mono = Panner.monoFromAspect aspect
    let mix = Panner.stereoFromAspect aspect
    [| mono.LeftGain; mono.RightGain; mix.LeftFromLeft; mix.LeftFromRight; mix.RightFromLeft; mix.RightFromRight |]

/// <summary>
/// The reference of the six gains at an azimuth in degrees, by the specification's text (6.3.1) in double with the
/// platform's sine and cosine, which the test may use and the engine may not.
/// </summary>
/// <param name="degrees">The azimuth in degrees.</param>
/// <returns>The six gains.</returns>
let private referenceFromAzimuth degrees =
    let clamped = max -180.0 (min 180.0 degrees)

    let folded =
        if clamped < -90.0 then -180.0 - clamped
        elif clamped > 90.0 then 180.0 - clamped
        else clamped

    let law x = Math.Cos(x * Math.PI / 2.0), Math.Sin(x * Math.PI / 2.0)
    let monoLeft, monoRight = law ((folded + 90.0) / 180.0)

    if folded <= 0.0 then
        let left, right = law ((folded + 90.0) / 90.0)
        [| monoLeft; monoRight; 1.0; left; 0.0; right |]
    else
        let left, right = law (folded / 90.0)
        [| monoLeft; monoRight; left; 0.0; right; 1.0 |]

/// <summary>
/// The relative bound of the equal-power law as in PanLawTests, written before any run: 1.6 * 2^-23 of a gain.
/// </summary>
let private relative () = 1.6 * roundoff

/// <summary>
/// The absolute bound of the argument's rounding, written before any run. The argument x of the law is (a + 90) / 180
/// or (a + 90) / 90 or a / 90 in float32: the sum rounds by at most 2^-18 when a is not a multiple of one hundredth of
/// a degree grid (it is exact for the tables' azimuths), which is 2^-18 / 90 of x at most, the division by at most
/// 2^-25: together at most 2^-24 of x; the law's slope is at most pi / 2: 1.5708 * 2^-24 in a gain.
/// </summary>
let private roundedArgument () = 1.5708 * Math.Pow(2.0, -24.0)

/// <summary>
/// Fails the test when the six gains from an azimuth are not within the analysed bound of the reference, the exact
/// ones and zeros of the definition being exact.
/// </summary>
/// <param name="degrees">The azimuth in degrees.</param>
/// <param name="reference">The six reference gains.</param>
let private expectWithinBound degrees reference =
    let actual = gainsFromAzimuth degrees

    for column in 0..5 do
        let wanted = Array.item column reference

        if wanted = 0.0 || wanted = 1.0 then
            same (float32 wanted) (Array.item column actual)
        else
            within $"azimuth {degrees} column {column}" ((relative ()) * wanted + (roundedArgument ()) + 1e-30) wanted (Array.item column actual)

/// <summary>
/// Every row of the stored panner table (azimuths from -400 to 400 degrees, the out-of-range ones clamped) within the
/// analysed bound; the six gains of the table, then the same by the specification's own text on the same azimuths.
/// </summary>
[<Fact>]
let ``the equal-power panner is within its analysed bound of the stored table`` () =
    let rows = table "panning/panner-equal-power" 7
    same true (rows.Length > 140)

    for row in rows do
        let degrees = float32 row[0]
        expectWithinBound degrees (Array.sub row 1 6)
        expectWithinBound degrees (referenceFromAzimuth row[0])

/// <summary>
/// The ends by hand: at -90 the left alone, at 90 the right alone, at 0 the centre; beyond 180 the azimuth is held
/// and folded: 180 and -180 sound from the centre as 0 does.
/// </summary>
[<Fact>]
let ``the panner is exact at the sides and the fold is as the specification states`` () =
    same [| 1.0f; 0.0f; 1.0f; 1.0f; 0.0f; 0.0f |] (gainsFromAzimuth -90.0f)
    same [| 0.0f; 1.0f; 0.0f; 0.0f; 1.0f; 1.0f |] (gainsFromAzimuth 90.0f)
    same (gainsFromAzimuth 0.0f |> Array.map patternOf) (gainsFromAzimuth 180.0f |> Array.map patternOf)
    same (gainsFromAzimuth 0.0f |> Array.map patternOf) (gainsFromAzimuth -180.0f |> Array.map patternOf)
    same (gainsFromAzimuth 0.0f |> Array.map patternOf) (gainsFromAzimuth 400.0f |> Array.map patternOf)
    same (gainsFromAzimuth 180.0f |> Array.map patternOf) (gainsFromAzimuth Single.PositiveInfinity |> Array.map patternOf)
    same (gainsFromAzimuth -180.0f |> Array.map patternOf) (gainsFromAzimuth Single.NegativeInfinity |> Array.map patternOf)
    same (Error PanNotANumber) (Azimuth.create (Single.NaN * 1.0f<degree>) |> Result.map (fun _ -> ()))

/// <summary>
/// The fold is exact: for an azimuth from 90 to 180 the gains equal those of 180 minus it, and from -180 to -90 those
/// of -180 minus it, bit for bit (a source behind is heard where its mirror in front would be).
/// </summary>
[<Fact>]
let ``a source behind sounds as its mirror in front bit for bit`` () =
    for step in 0..720 do
        let degrees = 90.0f + float32 step * 0.125f
        same (gainsFromAzimuth degrees |> Array.map patternOf) (gainsFromAzimuth (180.0f - degrees) |> Array.map patternOf)
        same (gainsFromAzimuth -degrees |> Array.map patternOf) (gainsFromAzimuth (-180.0f + degrees) |> Array.map patternOf)

/// <summary>
/// The gains are continuous in the azimuth, the seams at the sides, behind and at the clamp included. The slope of a
/// gain is at most pi / 180 per degree (the stereo gains: the law's argument runs over 90 degrees), so a step of h degrees
/// moves a gain by at most 0.01746 h plus the bounds of the two gains.
/// </summary>
[<Fact>]
let ``neighbouring azimuths give neighbouring gains across every seam`` () =
    let degrees = Array.init 40001 (fun step -> float32 (step - 20000) / 50.0f)

    for index in 0 .. degrees.Length - 2 do
        let lower = gainsFromAzimuth degrees[index]
        let upper = gainsFromAzimuth degrees[index + 1]
        let step = float degrees[index + 1] - float degrees[index]

        for column in 0..5 do
            let bound = 0.01746 * step + 2.0 * ((relative ()) + (roundedArgument ()))
            within $"column {column} at {degrees[index]} degrees" bound (float lower[column]) (Array.item column upper)

/// <summary>
/// The sight of a direction on the horizontal circle, from its azimuth in degrees (the platform's sine and cosine, which
/// the test may use).
/// </summary>
/// <param name="degrees">The azimuth, positive to the right.</param>
/// <returns>The aspect with no lift.</returns>
let private onTheCircle degrees =
    let radians = degrees * Math.PI / 180.0
    Sighted { SightRight = Math.Sin radians; SightFront = Math.Cos radians; SightLift = 0.0 }

/// <summary>
/// The direct form, which uses no angle, agrees with the form from an azimuth at every azimuth of a fine sweep that
/// covers the circle from -180 to 180 degrees (the form from an azimuth clamps beyond, the circle does not) and the seam behind: within the azimuth form's bound plus the rounding of the direct form
/// (the share is within 2e-16 of exact, which the square root turns into 2e-8 at worst at a gain of zero, and each
/// gain rounds once to float32, 2^-24 of its value).
/// </summary>
[<Fact>]
let ``the direct form and the form from an azimuth agree over the circle`` () =
    for step in -720..720 do
        let degrees = float32 step / 4.0f
        let fromAzimuth = gainsFromAzimuth degrees
        let direct = gainsFromAspect (onTheCircle (float degrees))

        for column in 0..5 do
            let wanted = float (Array.item column fromAzimuth)
            let bound = (relative ()) * wanted + (roundedArgument ()) + 2.0 ** -24.0 + 4e-8
            within $"direct form at {degrees} column {column}" (bound + ((relative ()) * wanted + (roundedArgument ()))) wanted (Array.item column direct)

/// <summary>
/// Every stored geometry through the direct form: the six gains against the reference of the stored azimuth by the
/// specification's text. The bound of a row, written before any run: the shares of the sight are within 1e-14 (the
/// DirectionTests bound), the lateral share r = R / hypot(R, F) is then within 4 * 1e-14 / rho of its true value, rho
/// being the horizontal length of the direction, the cosine of the stored elevation, plus 1e-15 of rounding;
/// the left or right gain of the mono pair is sqrt((1 -+ r) / 2), whose error is at most the smaller of
/// sqrt(dr / 2) and dr / (2 g); the stereo gains |r| and c are within dr; each rounds once to float32, 2^-24 of its
/// value; 1e-15 for the reference's own double.
/// </summary>
[<Fact>]
let ``the direct form is within its analysed bound of the stored geometries`` () =
    for index, row in storedGeometry () |> Array.indexed do
        let reference = referenceFromAzimuth row[12]
        let actual = gainsFromAspect (aspectOfRow row)
        let rho = Math.Cos(row[13] * Math.PI / 180.0)

        match aspectOfRow row with
        | Sighted _ ->
            let error = 4.0 * 1e-14 / rho + 1e-15

            for column in 0..5 do
                let wanted = Array.item column reference

                let bound =
                    if column < 2 then
                        min (Math.Sqrt(error / 2.0)) (if wanted > 0.0 then error / (2.0 * wanted) else Double.PositiveInfinity)
                    else
                        error

                within $"row {index} column {column}" (bound + wanted * 2.0 ** -24.0 + 1e-15) wanted (Array.item column actual)
        | Unplaced | Overhead | Underfoot ->
            let root = Math.Sqrt 0.5
            within $"row {index} left" (2.0 ** -24.0 * root + 1e-15) root actual[0]
            within $"row {index} right" (2.0 ** -24.0 * root + 1e-15) root actual[1]
            same [| 1.0f; 0.0f; 0.0f; 1.0f |] (Array.sub actual 2 4)

/// <summary>
/// For seeded aspects, the mono squares sum to one within 2^-23 (each gain rounds once, by at most 2^-24 of itself, and
/// the unrounded squares sum to one whatever the lateral share is); a source in the mirror image (the right share
/// negated) swaps the two sides bit for bit, left for right in the mono pair and the stereo matrix; a source in front
/// and its mirror behind (the front share negated) give the same bits, the specification's fold; no gain is
/// negative, and none exceeds one.
/// </summary>
[<Fact>]
let ``the direct form keeps the power, mirrors left to right and folds front and back`` () =
    let random = Random 20261218

    for _ in 1..20000 do
        let right, front, lift = random.NextDouble() * 2.0 - 1.0, random.NextDouble() * 2.0 - 1.0, random.NextDouble() * 2.0 - 1.0
        let size = Math.Sqrt(right * right + front * front + lift * lift)
        let sight = { SightRight = right / size; SightFront = front / size; SightLift = lift / size }
        let gains = gainsFromAspect (Sighted sight)
        let power = float gains[0] * float gains[0] + float gains[1] * float gains[1]
        same true (abs (power - 1.0) <= roundoff + 1e-15)

        for gain in gains do
            if Single.IsNegative gain || not (gain <= 1.0f) then
                Assert.Fail $"a gain of {sight} is {gain}"

        let mirrored = gainsFromAspect (Sighted { sight with SightRight = -sight.SightRight })
        same (Array.map patternOf [| gains[1]; gains[0]; gains[5]; gains[4]; gains[3]; gains[2] |]) (Array.map patternOf mirrored)
        let behind = gainsFromAspect (Sighted { sight with SightFront = -sight.SightFront })
        same (Array.map patternOf gains) (Array.map patternOf behind)

/// <summary>
/// A source with no direction of its own, one that has no place, straight above or straight below, is heard from the
/// front: the centre of the mono pair and the identity of the stereo mix, bit for bit the same for the three.
/// </summary>
[<Fact>]
let ``a source straight above or with no place is heard from the centre`` () =
    let centre = gainsFromAspect Unplaced
    same (Array.map patternOf centre) (gainsFromAspect Overhead |> Array.map patternOf)
    same (Array.map patternOf centre) (gainsFromAspect Underfoot |> Array.map patternOf)
    same [| 1.0f; 0.0f; 0.0f; 1.0f |] (Array.sub centre 2 4)
    same (centre[0]) (centre[1])

/// <summary>
/// A shade of a hair beside the vertical decides the side: the gains of a source a hair to the right are those of a
/// source at 90 degrees, to the left those at -90, however small the hair (PITFALLS T-006).
/// </summary>
[<Fact>]
let ``a hair beside the vertical decides the side exactly`` () =
    let listener =
        { ListenerAt = pointOf 0.0 0.0 0.0
          FacingTowards = pointOf 0.0 0.0 -1.0
          HeadUpwards = pointOf 0.0 1.0 0.0 }

    for hair in [ 1e-7; 1e-17; 1e-300 ] do
        same [| 0.0f; 1.0f; 0.0f; 0.0f; 1.0f; 1.0f |] (gainsFromAspect (Direction.aspect listener (pointOf hair 1.0 0.0)))
        same [| 1.0f; 0.0f; 1.0f; 1.0f; 0.0f; 0.0f |] (gainsFromAspect (Direction.aspect listener (pointOf -hair 1.0 0.0)))

/// <summary>
/// The hash of the six gains of the direct form over the stored geometries (as for the aspects) equals the hash of the
/// independent evaluation in tools/hashes/place_hashes.py.
/// </summary>
[<Fact>]
let ``the direct form hashes to the stored hash of the independent evaluation`` () =
    let rows = storedInputs "place-aspect" |> Array.chunkBySize 12
    same true (rows.Length > 2000)

    let outputs =
        rows
        |> Array.collect (fun row ->
            let at index = pointOf (float row[index]) (float row[index + 1]) (float row[index + 2])
            let listener = { ListenerAt = at 3; FacingTowards = at 6; HeadUpwards = at 9 }
            gainsFromAspect (Direction.aspect listener (at 0)))

    let bytes = outputs |> Array.collect (fun value -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits value))
    same (storedHash "place-panner") (Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant())

/// <summary>
/// The hash of the six gains from an azimuth over the stored azimuths equals the hash of the independent float32
/// evaluation in tools/hashes/place_hashes.py.
/// </summary>
[<Fact>]
let ``the form from an azimuth hashes to the stored hash of the independent evaluation`` () =
    let outputs = storedInputs "place-azimuth-panner" |> Array.collect gainsFromAzimuth
    same true (outputs.Length > 6 * 1000)
    let bytes = outputs |> Array.collect (fun value -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits value))
    same (storedHash "place-azimuth-panner") (Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant())
