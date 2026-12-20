module Fonia.Place.Tests.ProjectionTests

open System
open System.IO
open System.Security.Cryptography
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.LayoutSupport

/// <summary>
/// The largest error of a gain against its value by hand, for a pair of loudspeakers at least sixty degrees apart.
/// </summary>
/// <returns>The bound.</returns>
/// <remarks>
/// A share of a loudspeaker's bearing is within 3 * 2^-23 = 3.6e-7 of the true value (the kernels' 4.11e-9, the argument
/// rounded to float32 and 1.41 units in the last place), so its angle is within 5.1e-7 radians; the gain vector turns
/// by at most cot (theta / 2) times the angles of the two loudspeakers, at most 1.74 for sixty degrees and below, so
/// 1.74 * 2 * 5.1e-7 = 1.8e-6; the equal-power kernel adds 1.6 * 2^-23 = 1.9e-7; the narrowing to float32 adds 6e-8: the
/// sum is 2.1e-6 and the bound 4e-6 is its next round multiple.
/// </remarks>
let private byHand () = 4e-6

/// <summary>
/// The largest departure of the sum of the squares of the gains from one.
/// </summary>
/// <returns>The bound.</returns>
/// <remarks>
/// The gains are made in double with a sum of squares of one within 1.4e-15 (twelve additions and divisions of 1.1e-16);
/// each is then narrowed to float32 once, within the relative 2^-24, so its square is within 2 * 2^-24 and the sum of
/// the squares within 2^-23 + 2^-48 of the sum before narrowing: 2^-23 + 1e-14 covers both.
/// </remarks>
let private powerBound () = Math.Pow(2.0, -23.0) + 1e-14

/// <summary>
/// The gains of a layout of channels given in degrees for a source at an azimuth and an elevation by hand.
/// </summary>
/// <param name="arrangement">The arrangement.</param>
/// <param name="azimuth">The azimuth of the source in degrees, positive to the left.</param>
/// <param name="elevation">The elevation of the source in degrees.</param>
/// <returns>The gains, one per channel.</returns>
let private gainsAt arrangement azimuth elevation = Projection.gains arrangement (aspectOfDegrees azimuth elevation)

/// <summary>
/// The stereo gains of the tangent law of the paper's appendix for a source at an angle from the centre.
/// </summary>
/// <param name="phi0">The angle of the loudspeakers either side, in degrees.</param>
/// <param name="phi">The angle of the source to the left of the centre, in degrees.</param>
/// <returns>The gain of the left loudspeaker and of the right, scaled to unit power.</returns>
/// <remarks>
/// Pulkki 1997, appendix: g1 = sin(phi0 + phi) / sin(2 phi0) and g2 = sin(phi0 - phi) / sin(2 phi0), then equation (10).
/// </remarks>
let private tangentLaw phi0 phi =
    let radians degrees = degrees * Math.PI / 180.0
    let left, right = Math.Sin(radians (phi0 + phi)), Math.Sin(radians (phi0 - phi))
    let size = sqrt (left * left + right * right)
    left / size, right / size

/// <summary>
/// The stored 50-digit values of the tangent law and of the sine and cosine law at fifteen degrees.
/// </summary>
/// <param name="name">The name of the value.</param>
/// <returns>The value as a double.</returns>
let private storedTangent name =
    File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", "place-tangent-law.txt"))
    |> Array.map (fun line -> line.Split(' '))
    |> Array.find (fun fields -> fields[0] = name)
    |> fun fields -> storedNumber fields[1]

/// <summary>
/// For a base of two loudspeakers at right angles the unscaled gains are the coordinates, and for another pair they are
/// by the law of sines.
/// </summary>
[<Fact>]
let ``the unscaled gains of a base are the paper's equation by hand`` () =
    let planar front left = { PlanarFront = front; PlanarLeft = left }

    match Base.pair 3 (planar 1.0 0.0) 5 (planar 0.0 1.0) with
    | Ok spanned ->
        same [| 3; 5 |] (Base.channels spanned)
        same [| 0.6; 0.8 |] (Base.unscaled spanned (planar 0.6 0.8))
        same [| 0.0; 1.0 |] (Base.unscaled spanned (planar 0.0 1.0))
        same [| 1.0; 0.0 |] (Base.unscaled spanned (planar 1.0 0.0))
        same true (Base.unscaled spanned (planar -0.6 0.8) |> Array.item 0 |> fun gain -> gain < 0.0)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

    let radians degrees = degrees * Math.PI / 180.0
    let second = planar (Math.Cos(radians 60.0)) (Math.Sin(radians 60.0))

    match Base.pair 0 (planar 1.0 0.0) 1 second with
    | Ok spanned ->
        for phi in [ 0.0; 15.0; 30.0; 45.0; 60.0 ] do
            let gains = Base.unscaled spanned (planar (Math.Cos(radians phi)) (Math.Sin(radians phi)))
            same true (abs (gains[0] - Math.Sin(radians (60.0 - phi)) / Math.Sin(radians 60.0)) <= 4e-16)
            same true (abs (gains[1] - Math.Sin(radians phi) / Math.Sin(radians 60.0)) <= 4e-16)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// A pair of opposite loudspeakers, or of the same direction, makes no base.
/// </summary>
[<Fact>]
let ``a pair that cannot be inverted is refused with its determinant`` () =
    let planar front left = { PlanarFront = front; PlanarLeft = left }
    same (Error(BaseIsSingular 0.0)) (Base.pair 0 (planar 1.0 0.0) 1 (planar -1.0 0.0) |> Result.map ignore)
    same (Error(BaseIsSingular 0.0)) (Base.pair 0 (planar 1.0 0.0) 1 (planar 1.0 0.0) |> Result.map ignore)
    same (Error(BaseIsSingular -1.0)) (Base.pair 0 (planar 0.0 1.0) 1 (planar 1.0 0.0) |> Result.map ignore)
    same true (Base.pair 0 (planar 1.0 0.0) 1 (planar 0.0 1.0) |> Result.isOk)

/// <summary>
/// A source at each loudspeaker, midway, and a quarter of the way, on the pair of a standard stereo layout, by the
/// paper's appendix.
/// </summary>
[<Fact>]
let ``a stereo pair gives the tangent law at the loudspeakers, midway and a quarter of the way`` () =
    let arrangement = arrangementOf StandardLayout.stereo

    for phi in [ 30.0; 22.5; 15.0; 7.5; 0.0; -7.5; -15.0; -22.5; -30.0 ] do
        let gains = gainsAt arrangement phi 0.0
        let left, right = tangentLaw 30.0 phi
        close $"left at {phi}" (byHand ()) left (Array.item 0 gains)
        close $"right at {phi}" (byHand ()) right (Array.item 1 gains)

    same [| 1.0f; 0.0f |] (gainsAt arrangement 30.0 0.0 |> Array.map (fun gain -> float32 (Math.Round(float gain, 5))))
    close "the centre" (byHand ()) (sqrt 0.5) (Array.item 0 (gainsAt arrangement 0.0 0.0))

/// <summary>
/// The paper's orthogonal pair: the unscaled gains are already of unit power and are the cosine and sine of the angle.
/// </summary>
[<Fact>]
let ``loudspeakers a quarter turn apart give the cosine and sine of the angle`` () =
    let arrangement = arrangementOf StandardLayout.quadraphonic

    for phi in [ 45.0; 22.5; 0.0; -22.5; -45.0 ] do
        let gains = gainsAt arrangement phi 0.0
        let angle = (45.0 - phi) * Math.PI / 180.0
        close $"front left at {phi}" (byHand ()) (Math.Cos angle) (Array.item 0 gains)
        close $"front right at {phi}" (byHand ()) (Math.Sin angle) (Array.item 1 gains)
        same [| 0.0f; 0.0f |] gains[2..3]

/// <summary>
/// ADR-0017 rule 5: the gains at thirty degrees either side obey the tangent law, agree with the sine and cosine law of
/// P7.S01 at the centre and at the two loudspeakers, and differ from it in between by the stored fifty-digit value.
/// </summary>
[<Fact>]
let ``the tangent law equals the sine and cosine law at the centre and the loudspeakers and differs between`` () =
    let arrangement = arrangementOf StandardLayout.stereo

    let equalPower azimuth =
        let position = PanPosition.create (float32 ((30.0 - azimuth) / 60.0))

        match position with
        | Ok fraction -> PanLaw.gains EqualPower fraction
        | Error fault -> failwith $"position refused: %A{fault}"

    for azimuth in [ 30.0; 0.0; -30.0 ] do
        let gains = gainsAt arrangement azimuth 0.0
        let law = equalPower azimuth
        close $"left at {azimuth}" (byHand ()) (float law.LeftGain) (Array.item 0 gains)
        close $"right at {azimuth}" (byHand ()) (float law.RightGain) (Array.item 1 gains)

    let gains = gainsAt arrangement 15.0 0.0
    let law = equalPower 15.0
    close "the tangent left at fifteen degrees" (byHand ()) (storedTangent "tangent-left") (Array.item 0 gains)
    close "the tangent right at fifteen degrees" (byHand ()) (storedTangent "tangent-right") (Array.item 1 gains)
    close "the sine and cosine left" 1e-6 (storedTangent "equal-power-left") law.LeftGain
    close "the sine and cosine right" 1e-6 (storedTangent "equal-power-right") law.RightGain
    let difference = float law.RightGain - float gains[1]
    same true (abs (difference - storedTangent "difference-right") <= 2.0 * byHand ())
    same true (difference > 0.038 && difference < 0.040)
    same true (abs (float law.LeftGain - float gains[0]) > 0.015)

/// <summary>
/// ADR-0017 rule 7a: behind two front loudspeakers the sound pans between the edges by the equal-power law on the fraction
/// of the gap's angle, and the gap's edges are the loudspeakers.
/// </summary>
[<Fact>]
let ``behind a stereo pair the gap is panned by the equal power law on the fraction of its angle`` () =
    let arrangement = arrangementOf StandardLayout.stereo

    for azimuth, fraction in [ 30.0, 0.0; 52.5, 0.075; 105.0, 0.25; 180.0, 0.5; 255.0, 0.75; 307.5, 0.925; 330.0, 1.0 ] do
        let gains = gainsAt arrangement azimuth 0.0
        close $"left at {azimuth}" (byHand ()) (Math.Cos(fraction * Math.PI / 2.0)) (Array.item 0 gains)
        close $"right at {azimuth}" (byHand ()) (Math.Sin(fraction * Math.PI / 2.0)) (Array.item 1 gains)

/// <summary>
/// Two opposite loudspeakers leave two gaps of half a turn, each panned by its fraction.
/// </summary>
[<Fact>]
let ``two opposite loudspeakers are panned across each half turn by the fraction of the angle`` () =
    let arrangement = arrangementOfDegrees [ speaker 90.0; speaker -90.0 ]

    for azimuth, left, right in [ 90.0, 1.0, 0.0; 45.0, 0.923880, 0.382683; 0.0, sqrt 0.5, sqrt 0.5; -45.0, 0.382683, 0.923880; -90.0, 0.0, 1.0; 135.0, 0.923880, 0.382683; 180.0, sqrt 0.5, sqrt 0.5 ] do
        let gains = gainsAt arrangement azimuth 0.0
        close $"left at {azimuth}" (byHand ()) left (Array.item 0 gains)
        close $"right at {azimuth}" (byHand ()) right (Array.item 1 gains)

/// <summary>
/// ADR-0017 rule 6: one loudspeaker receives every sound at a gain of one, and the channels that are not loudspeakers
/// receive nothing.
/// </summary>
[<Fact>]
let ``a single loudspeaker has a gain of one for every direction and other channels none`` () =
    let arrangement = arrangementOf StandardLayout.mono

    for azimuth, elevation in [ 0.0, 0.0; 90.0, 0.0; 180.0, 0.0; -77.0, 33.0; 12.0, 90.0; 12.0, -90.0 ] do
        same [| 1.0f |] (gainsAt arrangement azimuth elevation)

    same [| 1.0f |] (Projection.gains arrangement Unplaced)
    same [| 1.0f |] (Projection.gains arrangement Overhead)
    same [| 1.0f |] (Projection.gains arrangement Underfoot)
    let withOthers = arrangementOfDegrees [ LowFrequencyChannel; PlaceNotStated; LoudspeakerAt(30.0<degree>, 40.0<degree>); LowFrequencyChannel ]

    for azimuth in [ 0.0; 100.0; -170.0 ] do
        same [| 0.0f; 0.0f; 1.0f; 0.0f |] (gainsAt withOthers azimuth 12.0)

/// <summary>
/// A low-frequency channel and a channel with no stated place receive nothing from the panner, at any direction.
/// </summary>
[<Fact>]
let ``a low frequency channel and an unplaced channel get zero for every direction`` () =
    let arrangement = arrangementOf StandardLayout.fivePointOne

    for azimuth in [ -180.0 .. 7.0 .. 180.0 ] do
        for elevation in [ -90.0; -40.0; 0.0; 25.0; 90.0 ] do
            let gains = gainsAt arrangement azimuth elevation
            same 0x00000000u (patternOf gains[3])
            same 6 gains.Length

    let mixed = arrangementOfDegrees [ PlaceNotStated; speaker 20.0; LowFrequencyChannel; speaker -40.0; speaker 200.0 ]

    for azimuth in [ -180.0 .. 7.0 .. 180.0 ] do
        let gains = gainsAt mixed azimuth 0.0
        same [| 0x00000000u; 0x00000000u |] [| patternOf gains[0]; patternOf gains[2] |]

/// <summary>
/// ADR-0017 rule 7b: a source straight above or below comes equally from every loudspeaker, and a source with no place
/// from the front.
/// </summary>
[<Fact>]
let ``a source straight overhead comes equally from every loudspeaker and a source with no place from the front`` () =
    let equal count = sqrt (1.0 / float count)

    let sameShares expected actual =
        same (Array.length expected) (Array.length actual)
        Array.iteri (fun index share -> close $"channel {index}" 1.2e-7 share actual[index]) expected

    sameShares [| equal 2; equal 2 |] (Projection.gains (arrangementOf StandardLayout.stereo) Overhead)
    sameShares [| equal 2; equal 2 |] (Projection.gains (arrangementOf StandardLayout.stereo) Underfoot)
    let five = arrangementOf StandardLayout.fivePointOne
    sameShares [| equal 5; equal 5; equal 5; 0.0; equal 5; equal 5 |] (Projection.gains five Overhead)
    sameShares [| equal 7; equal 7; equal 7; 0.0; equal 7; equal 7; equal 7; equal 7 |] (Projection.gains (arrangementOf StandardLayout.sevenPointOneCoreAudio) Underfoot)
    same (Projection.gains five (aspectOfDegrees 0.0 0.0)) (Projection.gains five Unplaced)

/// <summary>
/// The blend above the plane in power: at an elevation of sixty degrees the horizontal share is one half.
/// </summary>
[<Fact>]
let ``a source above the plane is blended in power towards an equal share by the horizontal length`` () =
    let arrangement = arrangementOf StandardLayout.stereo
    let gains = gainsAt arrangement 30.0 60.0
    close "left" (byHand ()) (sqrt 0.75) (Array.item 0 gains)
    close "right" (byHand ()) 0.5 (Array.item 1 gains)
    let level = gainsAt arrangement 30.0 0.0
    close "level left" (byHand ()) 1.0 (Array.item 0 level)
    close "level right" (byHand ()) 0.0 (Array.item 1 level)
    let power = gains |> Array.sumBy (fun gain -> float gain * float gain)
    same true (abs (power - 1.0) <= powerBound ())

/// <summary>
/// A source a hair beyond a loudspeaker, within the tolerance of a tiny negative gain, is heard from that loudspeaker alone:
/// the negative unscaled gain of at most 1e-8 is set to zero before the gains are scaled.
/// </summary>
[<Fact>]
let ``a source a hair beyond a loudspeaker has its tiny negative gain set to zero`` () =
    let arrangement = arrangementOf StandardLayout.stereo
    let (Arrangement.Channels channels) = arrangement

    match channels with
    | [ Loudspeaker(Bearing.Shares(leftRight, leftFront, _)); Loudspeaker(Bearing.Shares(rightRight, rightFront, _)) ] ->
        for angle in [ 1e-10; 1e-9; 4e-9 ] do
            let beyond right front turn =
                let left = -right
                let turnedFront = front * Math.Cos turn - left * Math.Sin turn
                let turnedLeft = left * Math.Cos turn + front * Math.Sin turn
                Projection.gains arrangement (aspectOfShares (-turnedLeft) turnedFront 0.0)

            let pastLeft = beyond leftRight leftFront angle
            same 0x00000000u (patternOf pastLeft[1])
            same true (pastLeft[0] >= 1.0f - 1e-7f)
            let pastRight = beyond rightRight rightFront (-angle)
            same 0x00000000u (patternOf pastRight[0])
            same true (pastRight[1] >= 1.0f - 1e-7f)
    | _ -> Assert.Fail "the stereo layout does not have two loudspeakers"

/// <summary>
/// The layouts of the stored hash, in the order of the specification's section 8.
/// </summary>
/// <returns>The arrangements.</returns>
let private hashedLayouts () =
    [ StandardLayout.mono
      StandardLayout.stereo
      StandardLayout.quadraphonic
      StandardLayout.fivePointOne
      StandardLayout.sevenPointOneCoreAudio
      StandardLayout.sevenPointOneWindows
      Layout.ofDegrees [ speaker 0.0; speaker 30.0; speaker -30.0 ]
      Layout.ofDegrees [ LowFrequencyChannel; speaker 60.0; PlaceNotStated; speaker -20.0; speaker 170.0; speaker -100.0; LowFrequencyChannel ]
      Layout.ofDegrees [ speaker 90.0; speaker -90.0 ]
      Layout.ofDegrees ([ 0.0; 7.0; 40.0; 95.0; 100.0; 200.0; 250.0; 251.0; 300.0 ] |> List.map speaker) ]
    |> List.map arrangementOf

/// <summary>
/// The gains of every layout over the stored sources hash to the stored hash of the independent evaluation in
/// tools/hashes/place_hashes.py.
/// </summary>
[<Fact>]
let ``the gains of ten layouts over the stored directions hash to the stored hash of the independent evaluation`` () =
    let inputs = storedInputs "place-projection"
    same 600 (inputs.Length / 2)

    let aspects =
        inputs
        |> Array.chunkBySize 2
        |> Array.map (fun pair ->
            match Bearing.ofDegrees (float pair[0] * 1.0<degree>) (float pair[1] * 1.0<degree>) with
            | Ok(Bearing.Shares(right, front, lift)) -> aspectOfShares right front lift
            | Error fault -> failwith $"refused: %A{fault}")

    let outputs = hashedLayouts () |> List.toArray |> Array.collect (fun arrangement -> aspects |> Array.collect (Projection.gains arrangement))
    same true (outputs.Length > 600 * 20)
    let bytes = outputs |> Array.collect (fun value -> BitConverter.GetBytes(BitConverter.SingleToUInt32Bits value))
    same (storedHash "place-projection") (Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant())

/// <summary>
/// The sources every property draws on a layout: a full turn in the plane, the loudspeakers' own directions and the
/// poles, each as an aspect.
/// </summary>
/// <param name="arrangement">The arrangement of the layout.</param>
/// <returns>The aspects and, for a loudspeaker's own, the channel it stands at.</returns>
let private probes arrangement =
    let (Arrangement.Channels channels) = arrangement

    let own =
        channels |> List.mapi (fun index channel -> aspectOfChannel channel |> Option.map (fun aspect -> aspect, index)) |> List.choose id

    let turn = [ for step in 0..719 -> aspectOfDegrees (float step * 0.5 - 180.0) 0.0, -1 ]
    let raised = [ for step in 0..71 do for elevation in [ -80.0; -20.0; 35.0; 89.0 ] -> aspectOfDegrees (float step * 5.0) elevation, -1 ]
    own @ turn @ raised @ [ Overhead, -1; Underfoot, -1; Unplaced, -1 ]

/// <summary>
/// The properties of ADR-0005 addition H over layouts drawn at random: gains never negative, squares summing to one, a
/// source at a loudspeaker sounding from it alone, nothing in channels that are not loudspeakers.
/// </summary>
[<Fact>]
let ``on layouts drawn at random the gains are never negative their squares sum to one and a loudspeaker sounds alone`` () =
    let random = Random(20261217)

    for _ in 1..120 do
        let channels = randomChannels (fun lowest highest -> random.Next(lowest, highest))
        let arrangement = arrangementOfDegrees channels
        let (Arrangement.Channels made) = arrangement

        for aspect, own in probes arrangement do
            let gains = Projection.gains arrangement aspect
            same made.Length gains.Length
            same true (gains |> Array.forall (fun gain -> gain >= 0.0f))
            let power = gains |> Array.sumBy (fun gain -> float gain * float gain)

            if not (abs (power - 1.0) <= powerBound ()) then
                Assert.Fail $"the squares of {gains} sum to {power} on {channels}"

            made |> List.iteri (fun index channel ->
                match channel with
                | LowFrequency
                | NoStatedPlace -> same 0x00000000u (patternOf gains[index])
                | Loudspeaker _ ->
                    if own >= 0 && index <> own && not (gains[index] <= 1e-9f) then
                        Assert.Fail $"a source at channel {own} sounds {gains[index]} from channel {index} on {channels}")

            if own >= 0 && not (gains[own] >= 1.0f - 1e-7f) then
                Assert.Fail $"a source at channel {own} sounds only {gains[own]} from it on {channels}"


/// <summary>
/// The gains do not depend on the order of the channels: permuting the layout permutes the gains, bit for bit.
/// </summary>
[<Fact>]
let ``permuting the channels of a layout permutes the gains bit for bit`` () =
    let random = Random(77)

    for _ in 1..60 do
        let channels = randomChannels (fun lowest highest -> random.Next(lowest, highest))
        let order = [ 0 .. channels.Length - 1 ] |> List.sortBy (fun _ -> random.Next()) |> List.toArray
        let permuted = order |> Array.map (fun index -> List.item index channels) |> Array.toList
        let original = arrangementOfDegrees channels
        let shuffled = arrangementOfDegrees permuted

        for aspect, _ in probes original do
            let gains = Projection.gains original aspect
            let permutedGains = Projection.gains shuffled aspect
            same (order |> Array.map (fun index -> patternOf gains[index])) (permutedGains |> Array.map patternOf)

/// <summary>
/// The largest change of one gain between two directions an angle apart, from the analysis of the gains.
/// </summary>
/// <param name="steepest">The greatest rate of the gains along the plane, per radian.</param>
/// <param name="loudspeakers">The number of loudspeakers.</param>
/// <param name="arc">The angle between the two directions, in radians.</param>
/// <returns>The bound.</returns>
/// <remarks>
/// In the plane a gain changes at most steepest times the angle (the pair's gain vector turns by at most steepest times the
/// angle, and each gain is a cosine or sine of its angle). Above the plane the gain is the square root of
/// rho G^2 + (1 - rho) / n with rho the horizontal length: its change is at most the sum of two terms, one from the
/// horizontal direction, rho G dG / g, which is at most steepest times sqrt (2 n) times the angle (the azimuth moves by at
/// most the angle over rho, and g is at least sqrt (rho) G and at least sqrt ((1 - rho) / n), split at rho = 1 / 2), and one
/// from rho itself, at most sqrt (n / 2) times the angle (the change of rho is at most sin (elevation) times the angle,
/// and g is at least sqrt ((1 - rho) / n)). Added are the narrowing of two gains to float32 (2 * 2^-24 = 1.2e-7), the step
/// from a base to a gap where a tiny negative gain of at most 1e-8 is set to zero (5e-9 of angle) and 1e-13 of arithmetic:
/// 2e-7.
/// </remarks>
let private continuityBound steepest loudspeakers arc =
    (steepest * sqrt (2.0 * float loudspeakers) + sqrt (float loudspeakers / 2.0)) * arc + 2e-7

/// <summary>
/// The gains vary continuously with the direction: neighbouring directions give neighbouring gains, along the plane, across
/// each seam between bases, across a wide gap, and over the poles.
/// </summary>
[<Fact>]
let ``the gains are continuous in the direction across seams gaps and the poles by the analysed bound`` () =
    let random = Random(4321)

    for _ in 1..40 do
        let channels = randomChannels (fun lowest highest -> random.Next(lowest, highest))
        let arrangement = arrangementOfDegrees channels
        let azimuths = azimuthsOf channels
        let rate = steepest azimuths
        let count = azimuths.Length
        let step = 0.05
        let arc = step * Math.PI / 180.0

        let along direction =
            let gains = Array.zeroCreate<float32 array> 7201

            for index in 0..7200 do
                gains[index] <- Projection.gains arrangement (direction (float index * step))

            gains

        let check what sweep =
            for index in 1 .. Array.length sweep - 1 do
                for channel in 0 .. Array.length sweep[index] - 1 do
                    let change = abs (float (Array.item channel sweep[index]) - float (Array.item channel sweep[index - 1]))

                    if not (change <= continuityBound rate count arc) then
                        Assert.Fail $"{what}: channel {channel} changes by {change} at step {index} on {channels}"

        check "the plane" (along (fun degrees -> aspectOfDegrees degrees 0.0))

        let overhead meridian degrees =
            let a, t = meridian * Math.PI / 180.0, degrees * Math.PI / 180.0
            aspectOfShares (-(Math.Cos t * Math.Sin a)) (Math.Cos t * Math.Cos a) (Math.Sin t)

        check "over the poles" (along (overhead (float (random.Next(0, 360)))))
        check "over the poles across the front" (along (overhead 0.0))
        check "over the poles across the back" (along (overhead 180.0))

        let seams = azimuths @ (azimuths |> List.map (fun azimuth -> azimuth + 180.0))

        for seam in seams do
            for offset in [ 1e-3; 1e-6; 1e-9 ] do
                let before = Projection.gains arrangement (aspectOfDegrees (seam - offset) 0.0)
                let after = Projection.gains arrangement (aspectOfDegrees (seam + offset) 0.0)
                let tiny = continuityBound rate count (2.0 * offset * Math.PI / 180.0)

                for channel in 0 .. before.Length - 1 do
                    if not (abs (float (Array.item channel before) - float (Array.item channel after)) <= tiny) then
                        Assert.Fail $"a seam at {seam} breaks channel {channel} by {abs (float (Array.item channel before) - float (Array.item channel after))} at {offset} on {channels}"

/// <summary>
/// Straight over the head a sound is heard equally from every loudspeaker of any layout drawn at random.
/// </summary>
[<Fact>]
let ``straight overhead is an equal share to every loudspeaker on layouts drawn at random`` () =
    let random = Random(9)

    for _ in 1..60 do
        let channels = randomChannels (fun lowest highest -> random.Next(lowest, highest))
        let arrangement = arrangementOfDegrees channels
        let loudspeakers = azimuthsOf channels |> List.length
        let expected = sqrt (1.0 / float loudspeakers)
        let gains = Projection.gains arrangement Overhead
        let (Arrangement.Channels made) = arrangement

        made |> List.iteri (fun index channel ->
            match channel with
            | Loudspeaker _ -> close $"channel {index}" 1.2e-7 expected (Array.item index gains)
            | LowFrequency
            | NoStatedPlace -> same 0.0f gains[index])
