module Fonia.Place.Tests.RaisedLayoutTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.LayoutSupport
open Fonia.Place.Tests.RaisedSupport

/// <summary>
/// Fails the test when what a stored layout is made as is not what the independent hull says.
/// </summary>
/// <param name="name">The name of the stored layout, for the message.</param>
/// <param name="channels">The channels in degrees.</param>
/// <param name="expected">What the oracle says.</param>
let private checkStored name channels expected =
    match Layout.ofDegrees channels, expected with
    | Ok(Loudspeakers arrangement), MadeWith(faces, imagined) ->
        if faces <> Arrangement.faces arrangement then
            Assert.Fail $"{name}: the faces are %A{Arrangement.faces arrangement} and the oracle's %A{faces}"

        if imagined <> Arrangement.imagined arrangement then
            Assert.Fail $"{name}: the imagined loudspeaker's neighbours are %A{Arrangement.imagined arrangement} and the oracle's %A{imagined}"
    | Error(LoudspeakersShareAGreatCircle _), RefusedAs "circle"
    | Error(ListenerNotEnclosed _), RefusedAs "enclosure"
    | Error(LoudspeakersCoincide _), RefusedAs "coincide"
    | Error(FaceCannotBeInverted _), RefusedAs "inversion" -> ()
    | made, said -> Assert.Fail $"{name}: made as %A{made} where the oracle says %A{said}"

/// <summary>
/// Every stored layout, the hand-built ones and forty drawn at random, is made with the faces and the imagined loudspeaker's neighbours of the independent hull, or refused for the reason the oracle names.
/// </summary>
[<Fact>]
let ``every stored layout is made or refused as the independent hull says`` () =
    let stored = storedLayouts ()
    same true (stored.Length >= 60)

    for name, channels, expected in stored do
        checkStored name channels expected

    for kind in [ "circle"; "enclosure"; "coincide"; "inversion" ] do
        same true (stored |> Array.exists (fun (_, _, expected) -> expected = RefusedAs kind))

    same true (stored |> Array.exists (fun (_, _, expected) -> match expected with MadeWith(_, []) -> true | MadeWith _ | RefusedAs _ -> false))
    same true (stored |> Array.exists (fun (_, _, expected) -> match expected with MadeWith(_, _ :: _) -> true | MadeWith _ | RefusedAs _ -> false))

/// <summary>
/// The standard layouts with height are made by the maker and are the stored ones, with their channel counts.
/// </summary>
[<Fact>]
let ``the standard layouts with height are the stored five one two five one four and seven one four`` () =
    for name, standard, count in
        [ "five-one-two", StandardLayout.fivePointOneTwo, 8
          "five-one-four", StandardLayout.fivePointOneFour, 10
          "seven-one-four", StandardLayout.sevenPointOneFour, 12 ] do
        let arrangement = arrangementOf standard
        same count (Layout.channelCount (Loudspeakers arrangement))
        same (storedArrangement name |> Arrangement.faces) (Arrangement.faces arrangement)
        same (storedArrangement name |> Arrangement.imagined) (Arrangement.imagined arrangement)

/// <summary>
/// The loudspeakers at the standard angles of ITU-R BS.2051: tops at thirty degrees up, at the azimuths of the system.
/// </summary>
[<Fact>]
let ``the tops of the standard layouts stand at thirty degrees up at the azimuths of the recommendation`` () =
    let tops arrangement =
        let (Arrangement.Channels channels) = arrangement
        channels |> List.choose sharesOfChannel |> List.filter (fun (_, _, lift) -> lift > 0.1)

    let expected azimuths =
        azimuths
        |> List.map (fun azimuth ->
            let right, front, lift = sharesOfDegrees azimuth 30.0
            right, front, lift)

    let near wanted found =
        List.forall2 (fun (er, ef, el) (r, f, l) -> abs (er - r) <= 1e-6 && abs (ef - f) <= 1e-6 && abs (el - l) <= 1e-6) wanted found

    same true (near (expected [ 30.0; -30.0 ]) (tops (arrangementOf StandardLayout.fivePointOneTwo)))
    same true (near (expected [ 30.0; -30.0; 110.0; -110.0 ]) (tops (arrangementOf StandardLayout.fivePointOneFour)))
    same true (near (expected [ 45.0; -45.0; 135.0; -135.0 ]) (tops (arrangementOf StandardLayout.sevenPointOneFour)))

/// <summary>
/// The imagined loudspeaker below an arrangement with nothing under it gives its signal to the loudspeakers of the horizon, whatever channel they are on.
/// </summary>
[<Fact>]
let ``the imagined loudspeaker shares with the loudspeakers on the horizon and not with the tops or the low frequency channel`` () =
    same [ 0; 1; 2; 4; 5 ] (Arrangement.imagined (arrangementOf StandardLayout.fivePointOneFour))
    same [ 0; 1; 2; 4; 5; 6; 7 ] (Arrangement.imagined (arrangementOf StandardLayout.sevenPointOneFour))
    same [] (Arrangement.imagined (storedArrangement "octahedron"))
    same [] (Arrangement.imagined (storedArrangement "cube"))

/// <summary>
/// Loudspeakers in the horizontal plane have no faces: they keep the pairs and the gaps of the earlier slices.
/// </summary>
[<Fact>]
let ``loudspeakers in the horizontal plane have no faces and nothing imagined`` () =
    for standard in [ StandardLayout.mono; StandardLayout.stereo; StandardLayout.quadraphonic; StandardLayout.fivePointOne; StandardLayout.sevenPointOneWindows ] do
        let arrangement = arrangementOf standard
        same [] (Arrangement.faces arrangement)
        same [] (Arrangement.imagined arrangement)

/// <summary>
/// A refusal names the loudspeakers on the circle, by channel, and a single loudspeaker, raised as it may be, needs no plane.
/// </summary>
[<Fact>]
let ``loudspeakers on one tilted great circle are refused naming their channels and a single raised one is made`` () =
    let upright = [ LowFrequencyChannel; LoudspeakerAt(0.0<degree>, 30.0<degree>); PlaceNotStated; LoudspeakerAt(180.0<degree>, -30.0<degree>) ]
    same (Error(LoudspeakersShareAGreatCircle [ 1; 3 ])) (Layout.ofDegrees upright |> Result.map ignore)

    let circle = [ speaker 0.0; LoudspeakerAt(0.0<degree>, 90.0<degree>); speaker 180.0; LoudspeakerAt(0.0<degree>, -90.0<degree>) ]
    same (Error(LoudspeakersShareAGreatCircle [ 0; 1; 2; 3 ])) (Layout.ofDegrees circle |> Result.map ignore)

    same true (Layout.ofDegrees [ LoudspeakerAt(20.0<degree>, 45.0<degree>); LowFrequencyChannel ] |> Result.isOk)
    same true (Layout.ofDegrees [ speaker 0.0; speaker 180.0 ] |> Result.isOk)
    same true (Layout.ofDegrees [ speaker 0.0; speaker 0.001 ] |> Result.isOk)

/// <summary>
/// Two loudspeakers at one place are refused whether or not they are raised, and so is a layout whose loudspeakers do not surround the listener even with one imagined below.
/// </summary>
[<Fact>]
let ``coincident raised loudspeakers and loudspeakers that do not surround the listener are refused with their facts`` () =
    let coincident = [ LoudspeakerAt(0.0<degree>, 30.0<degree>); speaker 90.0; LoudspeakerAt(0.0<degree>, 30.0<degree>); speaker 180.0; speaker -90.0 ]
    same (Error(LoudspeakersCoincide(0, 2))) (Layout.ofDegrees coincident |> Result.map ignore)

    match Layout.ofDegrees [ speaker 30.0; speaker -30.0; LoudspeakerAt(0.0<degree>, 90.0<degree>) ] with
    | Error(ListenerNotEnclosed nearest) -> same true (nearest <= 1e-6)
    | Ok _
    | Error _ -> Assert.Fail "loudspeakers in front and above only were not refused as not enclosing the listener"

/// <summary>
/// A floor loudspeaker at the very place the imagined one would be makes no imagined one, so a ring with only a floor loudspeaker is open above and refused.
/// </summary>
[<Fact>]
let ``a ring with a loudspeaker on the floor and none above is refused and with a top as well is made`` () =
    let ring = [ speaker 0.0; speaker 90.0; speaker 180.0; speaker -90.0 ]

    match Layout.ofDegrees (ring @ [ LoudspeakerAt(0.0<degree>, -90.0<degree>) ]) with
    | Error(ListenerNotEnclosed _) -> ()
    | Ok _
    | Error _ -> Assert.Fail "a ring and a floor loudspeaker were not refused"

    same true (Layout.ofDegrees (ring @ [ LoudspeakerAt(0.0<degree>, -90.0<degree>); LoudspeakerAt(0.0<degree>, 90.0<degree>) ]) |> Result.isOk)

/// <summary>
/// Three loudspeakers whose directions are almost one are refused when the determinant of a face is a millionth or less, with the channels and the determinant.
/// </summary>
[<Fact>]
let ``a face whose determinant is a millionth or less is refused with its channels`` () =
    match Layout.ofDegrees (storedChannels "cluster-of-three") with
    | Error(FaceCannotBeInverted(channels, determinant)) ->
        same [ 0; 1; 2 ] channels
        same true (abs determinant <= 1e-6)
    | Ok _
    | Error _ -> Assert.Fail "a face of a cluster of loudspeakers was made"

/// <summary>
/// The triplet base of the octahedron's corner inverts to the matrix of a permutation, so that the gains are the coordinates, and a base of three directions in one plane has no inverse.
/// </summary>
[<Fact>]
let ``a triplet base gives the coordinates for the axes and refuses three directions in one plane`` () =
    let corner right front lift =
        { CornerRight = right
          CornerFront = front
          CornerLift = lift }

    match Base.triplet 3 (corner 1.0 0.0 0.0) 5 (corner 0.0 1.0 0.0) 7 (corner 0.0 0.0 1.0) with
    | Ok spanned ->
        same [| 3; 5; 7 |] (Base.channels spanned)
        let probe = corner 0.2 0.3 0.5
        same [ 0.2; 0.3; 0.5 ] [ for index in 0..2 -> Base.tripletGain spanned index probe ]
    | Error fault -> Assert.Fail $"refused: %A{fault}"

    match Base.triplet 0 (corner 1.0 0.0 0.0) 1 (corner 0.0 1.0 0.0) 2 (corner 0.6 0.8 0.0) with
    | Error(BaseIsSingular determinant) -> same 0.0 determinant
    | Ok _ -> Assert.Fail "three directions in one plane made a base"

    match Base.triplet 0 (corner 1.0 0.0 0.0) 1 (corner 0.0 1.0 0.0) 2 (corner 0.0 0.0 -1.0) with
    | Ok spanned -> same [ 0.2; 0.3; -0.5 ] [ for index in 0..2 -> Base.tripletGain spanned index (corner 0.2 0.3 0.5) ]
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// The gains of a triplet base are the paper's p times the inverse of the matrix of the directions, by hand for a skew base.
/// </summary>
[<Fact>]
let ``the gains of a skew triplet base are the solution of the linear system by hand`` () =
    let corner right front lift =
        { CornerRight = right
          CornerFront = front
          CornerLift = lift }

    let first, second, third = corner 1.0 0.0 0.0, corner 0.0 0.6 0.8, corner 0.6 0.0 0.8
    let weights = 0.5, 0.25, 0.75

    let (wa, wb, wc) = weights
    let p = corner (wa * 1.0 + wc * 0.6) (wb * 0.6) (wb * 0.8 + wc * 0.8)

    match Base.triplet 0 first 1 second 2 third with
    | Ok spanned ->
        let found = [ for index in 0..2 -> Base.tripletGain spanned index p ]
        same true (List.forall2 (fun expected actual -> abs (expected - actual) <= 1e-14) [ wa; wb; wc ] found)
    | Error fault -> Assert.Fail $"refused: %A{fault}"
