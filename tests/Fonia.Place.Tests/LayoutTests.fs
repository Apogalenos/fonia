module Fonia.Place.Tests.LayoutTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.LayoutSupport

/// <summary>
/// The bearing the test expects to be made.
/// </summary>
/// <param name="made">The result of making a bearing.</param>
/// <returns>The three shares.</returns>
let private sharesOf made =
    match made with
    | Ok(Bearing.Shares(right, front, lift)) -> right, front, lift
    | Error fault -> failwith $"bearing refused: %A{fault}"

/// <summary>
/// A bearing made from three numbers is the unit vector of their direction.
/// </summary>
[<Fact>]
let ``a bearing from three shares is the unit vector of their direction`` () =
    for right, front, lift in [ 3.0, 4.0, 12.0; -1.0, 0.0, 0.0; 0.0, 1e-200, 0.0; 1e300, -1e300, 1e300; 0.0, -5.0, 0.0 ] do
        let r, f, l = sharesOf (Bearing.ofShares right front lift)
        same true (abs (sqrt (r * r + f * f + l * l) - 1.0) <= 4e-16)
        let length = sqrt (right * right + front * front + lift * lift)

        if length > 1e-100 && Double.IsFinite length then
            same true (abs (r - right / length) <= 4e-16 && abs (f - front / length) <= 4e-16 && abs (l - lift / length) <= 4e-16)

    same (0.0, 1.0, 0.0) (sharesOf (Bearing.ofShares -0.0 1e-200 0.0))
    same (0.0, -1.0, 0.0) (sharesOf (Bearing.ofShares 0.0 -5.0 -0.0))

/// <summary>
/// A direction that is not one is refused with the fault.
/// </summary>
[<Fact>]
let ``three numbers that are no direction are refused`` () =
    same (Error NoLength) (Bearing.ofShares 0.0 -0.0 0.0)
    same (Error(ShareNotFinite Double.PositiveInfinity)) (Bearing.ofShares 0.0 Double.PositiveInfinity 1.0)
    same true (match Bearing.ofShares 1.0 Double.NaN 1.0 with | Error(ShareNotFinite value) -> Double.IsNaN value | Ok _ | Error _ -> false)
    same true (match Bearing.ofShares Double.NegativeInfinity Double.NaN 1.0 with | Error(ShareNotFinite value) -> Double.IsNegativeInfinity value | Ok _ | Error _ -> false)

/// <summary>
/// A point's bearing is the direction from the origin in the listener's axes: x to the right, y up, z towards the viewer.
/// </summary>
[<Fact>]
let ``a bearing from a point has the web audio axes`` () =
    let pointOf x y z =
        match Point.create x y z with
        | Ok point -> point
        | Error fault -> failwith $"refused: %A{fault}"

    same (1.0, 0.0, 0.0) (sharesOf (Bearing.ofPoint (pointOf 2.0 0.0 0.0)))
    same (0.0, 1.0, 0.0) (sharesOf (Bearing.ofPoint (pointOf 0.0 0.0 -7.0)))
    same (0.0, 0.0, 1.0) (sharesOf (Bearing.ofPoint (pointOf 0.0 0.5 0.0)))
    same (Error NoLength) (Bearing.ofPoint (pointOf 0.0 0.0 0.0))

/// <summary>
/// The bearing of an azimuth and an elevation equals the platform's value within the kernels' error.
/// </summary>
/// <remarks>
/// The sine and cosine kernels in turns are within 4.11e-9 and 4.07e-10 of the true value over the reduced interval, the
/// argument is rounded once to float32 (relative 6e-8) and the polynomial adds 1.41 units in the last place: a share is
/// within 3 * 2^-23 = 3.6e-7 of the true value.
/// </remarks>
[<Fact>]
let ``a bearing from degrees equals the platform's sine and cosine within the analysed bound`` () =
    for azimuth in [ -360.0 .. 5.0 .. 360.0 ] @ [ 1e5 + 0.5; -1e6; 123.456 ] do
        for elevation in [ -90.0 .. 10.0 .. 90.0 ] do
            let r, f, l = sharesOf (Bearing.ofDegrees (azimuth * 1.0<degree>) (elevation * 1.0<degree>))
            let er, ef, el = sharesOfDegrees azimuth elevation
            same true (abs (r - er) <= 3.6e-7 && abs (f - ef) <= 3.6e-7 && abs (l - el) <= 3.6e-7)
            same true (abs (sqrt (r * r + f * f + l * l) - 1.0) <= 4e-16)

/// <summary>
/// The left of the listener is the positive azimuth, and the poles are exact.
/// </summary>
[<Fact>]
let ``a bearing at ninety degrees is to the left and the poles have no horizontal share`` () =
    let r, f, l = sharesOf (Bearing.ofDegrees 90.0<degree> 0.0<degree>)
    same true (abs (r + 1.0) <= 4e-7 && abs f <= 4e-7 && l = 0.0)
    same (0.0, 0.0, 1.0) (sharesOf (Bearing.ofDegrees 33.0<degree> 90.0<degree>))
    same (0.0, 0.0, -1.0) (sharesOf (Bearing.ofDegrees -170.0<degree> -90.0<degree>))
    same (0.0, 1.0, 0.0) (sharesOf (Bearing.ofDegrees 0.0<degree> 0.0<degree>))

/// <summary>
/// The kernels are odd and the fold is exact, so a mirrored azimuth is the mirrored bearing bit for bit.
/// </summary>
[<Fact>]
let ``a mirrored azimuth gives the mirrored bearing bit for bit and a swapped angle the swapped one`` () =
    for azimuth in [ 0.0 .. 7.5 .. 180.0 ] do
        for elevation in [ 0.0; 15.0; 60.0 ] do
            let r, f, l = sharesOf (Bearing.ofDegrees (azimuth * 1.0<degree>) (elevation * 1.0<degree>))
            let mr, mf, ml = sharesOf (Bearing.ofDegrees (-azimuth * 1.0<degree>) (elevation * 1.0<degree>))
            same (BitConverter.DoubleToInt64Bits (-r + 0.0), BitConverter.DoubleToInt64Bits f, BitConverter.DoubleToInt64Bits l) (BitConverter.DoubleToInt64Bits mr, BitConverter.DoubleToInt64Bits mf, BitConverter.DoubleToInt64Bits ml)

    let r30, f30, _ = sharesOf (Bearing.ofDegrees 30.0<degree> 0.0<degree>)
    let r60, f60, _ = sharesOf (Bearing.ofDegrees 60.0<degree> 0.0<degree>)
    same (BitConverter.DoubleToInt64Bits (-r30), BitConverter.DoubleToInt64Bits f30) (BitConverter.DoubleToInt64Bits f60, BitConverter.DoubleToInt64Bits (-r60))

/// <summary>
/// An azimuth or an elevation out of range, or not a number, is a typed refusal.
/// </summary>
[<Fact>]
let ``an angle out of range is refused`` () =
    same (Error(ElevationOutsideRange 91.0)) (Bearing.ofDegrees 0.0<degree> 91.0<degree>)
    same (Error(ElevationOutsideRange -90.0001)) (Bearing.ofDegrees 0.0<degree> -90.0001<degree>)
    same (Error(AzimuthOutsideRange 2e6)) (Bearing.ofDegrees 2e6<degree> 0.0<degree>)
    same (Error(AzimuthOutsideRange Double.PositiveInfinity)) (Bearing.ofDegrees (Double.PositiveInfinity * 1.0<degree>) 0.0<degree>)
    same true (match Bearing.ofDegrees (Double.NaN * 1.0<degree>) 0.0<degree> with | Error(AzimuthOutsideRange value) -> Double.IsNaN value | Ok _ | Error _ -> false)
    same true (match Bearing.ofDegrees 0.0<degree> (Double.NaN * 1.0<degree>) with | Error(ElevationOutsideRange value) -> Double.IsNaN value | Ok _ | Error _ -> false)

/// <summary>
/// The refusals of a layout, each by itself and in the order of the checks.
/// </summary>
[<Fact>]
let ``a list of channels that is no layout of loudspeakers is a typed refusal`` () =
    same (Error NoChannels) (Layout.ofDegrees [] |> Result.map ignore)
    same (Error NoLoudspeaker) (Layout.ofDegrees [ LowFrequencyChannel; PlaceNotStated; LowFrequencyChannel ] |> Result.map ignore)
    same (Error(LoudspeakersCoincide(0, 2))) (Layout.ofDegrees [ speaker 30.0; speaker 0.0; speaker 30.0 ] |> Result.map ignore)
    same (Error(LoudspeakersCoincide(1, 3))) (Layout.ofDegrees [ speaker 80.0; speaker 120.0; LowFrequencyChannel; speaker 120.0; speaker 0.0 ] |> Result.map ignore)
    same (Error(LoudspeakersCoincide(0, 1))) (Layout.ofDegrees [ speaker 10.0; speaker 370.0 ] |> Result.map ignore)
    same (Error(BearingRefused(2, ElevationOutsideRange 100.0))) (Layout.ofDegrees [ speaker 0.0; LowFrequencyChannel; LoudspeakerAt(10.0<degree>, 100.0<degree>) ] |> Result.map ignore)

/// <summary>
/// Raised loudspeakers that do not surround the listener are refused with the nearest facing, but a single raised loudspeaker, which needs no plane, is made.
/// </summary>
[<Fact>]
let ``raised loudspeakers that do not surround the listener are refused and a single one is made`` () =
    match Layout.ofDegrees [ speaker 0.0; PlaceNotStated; LoudspeakerAt(90.0<degree>, 10.0<degree>); LoudspeakerAt(180.0<degree>, -20.0<degree>) ] with
    | Error(ListenerNotEnclosed nearest) -> same true (nearest <= 1e-6)
    | Ok _
    | Error _ -> Assert.Fail "the raised loudspeakers were not refused as not surrounding the listener"

    same true (Layout.ofDegrees [ LoudspeakerAt(20.0<degree>, 45.0<degree>); LowFrequencyChannel ] |> Result.isOk)
    same true (Layout.ofDegrees [ speaker 0.0; speaker 180.0 ] |> Result.isOk)
    same true (Layout.ofDegrees [ speaker 0.0; speaker 0.001 ] |> Result.isOk)

/// <summary>
/// Headphones are a layout that carries no loudspeakers.
/// </summary>
[<Fact>]
let ``headphones are a layout of their own`` () =
    same true (match Headphones with | Headphones -> true | Loudspeakers _ -> false)

/// <summary>
/// The channels the standard layouts hold, in the order stated, with the directions the standards give.
/// </summary>
[<Fact>]
let ``the standard layouts have the channels and directions of their standards in the order of the systems`` () =
    let kinds (Arrangement.Channels channels) =
        channels
        |> List.map (fun channel ->
            match channel with
            | Loudspeaker(Bearing.Shares(right, front, lift)) ->
                Some(Math.Round(Math.Atan2(-right, front) * 180.0 / Math.PI, 3), lift)
            | LowFrequency
            | NoStatedPlace -> None)

    let degrees azimuths = azimuths |> List.map (fun azimuth -> Some(azimuth, 0.0))

    same (degrees [ 0.0 ]) (kinds (arrangementOf StandardLayout.mono))
    same (degrees [ 30.0; -30.0 ]) (kinds (arrangementOf StandardLayout.stereo))
    same (degrees [ 45.0; -45.0; 135.0; -135.0 ]) (kinds (arrangementOf StandardLayout.quadraphonic))
    same ((degrees [ 30.0; -30.0; 0.0 ]) @ [ None ] @ (degrees [ 110.0; -110.0 ])) (kinds (arrangementOf StandardLayout.fivePointOne))
    same ((degrees [ 30.0; -30.0; 0.0 ]) @ [ None ] @ (degrees [ 90.0; -90.0; 135.0; -135.0 ])) (kinds (arrangementOf StandardLayout.sevenPointOneCoreAudio))
    same ((degrees [ 30.0; -30.0; 0.0 ]) @ [ None ] @ (degrees [ 135.0; -135.0; 90.0; -90.0 ])) (kinds (arrangementOf StandardLayout.sevenPointOneWindows))

/// <summary>
/// The stereo pair at thirty degrees either side has the shares the standard gives.
/// </summary>
[<Fact>]
let ``the stereo layout stands at thirty degrees either side of the front`` () =
    let (Arrangement.Channels channels) = arrangementOf StandardLayout.stereo

    match channels with
    | [ Loudspeaker(Bearing.Shares(leftRight, leftFront, leftLift)); Loudspeaker(Bearing.Shares(rightRight, rightFront, rightLift)) ] ->
        same true (abs (leftRight + 0.5) <= 3.6e-7 && abs (leftFront - sqrt 3.0 / 2.0) <= 3.6e-7)
        same true (abs (rightRight - 0.5) <= 3.6e-7 && abs (rightFront - sqrt 3.0 / 2.0) <= 3.6e-7)
        same (0.0, 0.0) (leftLift, rightLift)
        same (BitConverter.DoubleToInt64Bits leftFront) (BitConverter.DoubleToInt64Bits rightFront)
        same (BitConverter.DoubleToInt64Bits leftRight) (BitConverter.DoubleToInt64Bits (-rightRight))
    | _ -> Assert.Fail "the stereo layout does not have two loudspeakers"

/// <summary>
/// The number of channels of a layout is the length of its channel list, with the low-frequency and unplaced channels counted, and two for headphones.
/// </summary>
[<Fact>]
let ``a layout counts every channel it has and headphones have two`` () =
    let layoutOf made =
        match made with
        | Ok layout -> layout
        | Error fault -> failwith $"layout refused: %A{fault}"

    same 1 (Layout.channelCount (layoutOf StandardLayout.mono))
    same 2 (Layout.channelCount (layoutOf StandardLayout.stereo))
    same 4 (Layout.channelCount (layoutOf StandardLayout.quadraphonic))
    same 6 (Layout.channelCount (layoutOf StandardLayout.fivePointOne))
    same 8 (Layout.channelCount (layoutOf StandardLayout.sevenPointOneCoreAudio))
    same 8 (Layout.channelCount (layoutOf StandardLayout.sevenPointOneWindows))
    same 3 (Layout.channelCount (layoutOf (Layout.ofDegrees [ speaker 30.0; speaker -30.0; PlaceNotStated ])))
    same 2 (Layout.channelCount Headphones)
