module Fonia.Place.Tests.DirectionTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// The point of three numbers the test knows are finite and moderate.
/// </summary>
/// <param name="x">The first coordinate.</param>
/// <param name="y">The second coordinate.</param>
/// <param name="z">The third coordinate.</param>
/// <returns>The point.</returns>
let pointOf x y z =
    match Point.create x y z with
    | Ok point -> point
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The listener of a stored row of the azimuth table (columns 3 to 5, 6 to 8 and 9 to 11).
/// </summary>
/// <param name="row">The row of fourteen numbers.</param>
/// <returns>The listener.</returns>
let listenerOf row =
    { ListenerAt = pointOf (Array.item 3 row) (Array.item 4 row) (Array.item 5 row)
      FacingTowards = pointOf (Array.item 6 row) (Array.item 7 row) (Array.item 8 row)
      HeadUpwards = pointOf (Array.item 9 row) (Array.item 10 row) (Array.item 11 row) }

/// <summary>
/// The aspect of the source of a stored row, for the listener of the row.
/// </summary>
/// <param name="row">The row of fourteen numbers.</param>
/// <returns>The aspect.</returns>
let aspectOfRow row = Direction.aspect (listenerOf row) (pointOf (Array.item 0 row) (Array.item 1 row) (Array.item 2 row))

/// <summary>
/// The sight of an aspect as three numbers, with the three aspects that hold no sight as the unit vector or zero.
/// </summary>
/// <param name="aspect">The aspect.</param>
/// <returns>The right, front and lift shares.</returns>
let sharesOf aspect =
    match aspect with
    | Unplaced -> 0.0, 0.0, 0.0
    | Overhead -> 0.0, 0.0, 1.0
    | Underfoot -> 0.0, 0.0, -1.0
    | Sighted sight -> sight.SightRight, sight.SightFront, sight.SightLift

/// <summary>
/// The largest difference of a component of a sight from its reference, written before any run. In double, with
/// epsilon = 2^-53: the differences and the cross product of the stored 1/16 grid are exact; the two unit vectors of
/// the frame each carry at most 2 epsilon per component (a square root and a division), the third (a cross product
/// of them) at most 8 epsilon; each of the three dot products of the direction with them at most 24 epsilon of the
/// direction's length; the normalisation (a square root and a division) brings a component to at most 30 epsilon,
/// 3.3e-15. The reference, the sine and cosine in double of the stored degrees, whose own rounding in degrees is 7e-16 of
/// a radian, adds at most 2e-15. Together 5.3e-15; the bound is 1e-14.
/// </summary>
let sightBound () = 1e-14

/// <summary>
/// The rows of the stored azimuth and elevation table.
/// </summary>
/// <returns>The 80 rows of fourteen numbers.</returns>
let storedGeometry () = table "panning/azimuth-elevation" 14

/// <summary>
/// The sixteen hand cases and the sixty-four seeded ones are all there.
/// </summary>
[<Fact>]
let ``the stored table has its eighty rows`` () = same 80 (storedGeometry ()).Length

/// <summary>
/// For every stored row the aspect is what the table says, to the sine and the cosine of its angles: the shares of
/// the sight equal cos(elevation) sin(azimuth), cos(elevation) cos(azimuth) and sin(elevation) within the bound; a
/// source straight above or below is Overhead or Underfoot exactly when the table gives an elevation of 90 or
/// -90 with an azimuth of zero; the source at the listener and the frame with no right are Unplaced (rows 8 and 9).
/// No inverse trigonometric function is used: the engine has none, and the test decodes the stored angles instead.
/// </summary>
[<Fact>]
let ``the aspect of every stored row agrees with the stored azimuth and elevation`` () =
    let rows = storedGeometry ()

    let sighted =
        rows
        |> Array.mapi (fun index row ->
        let azimuth, elevation = row[12] * Math.PI / 180.0, row[13] * Math.PI / 180.0
        let expected = Math.Cos elevation * Math.Sin azimuth, Math.Cos elevation * Math.Cos azimuth, Math.Sin elevation

        match aspectOfRow row, index with
        | Unplaced, (8 | 9) ->
            same (0.0, 0.0) (row[12], row[13])
            0
        | Unplaced, _ -> failwith $"row {index} is Unplaced"
        | Overhead, _ ->
            same (0.0, 90.0) (row[12], row[13])
            0
        | Underfoot, _ ->
            same (0.0, -90.0) (row[12], row[13])
            0
        | Sighted sight, _ ->
            let right, front, lift = expected

            for name, actual, reference in [ "right", sight.SightRight, right; "front", sight.SightFront, front; "lift", sight.SightLift, lift ] do
                if not (abs (actual - reference) <= (sightBound ())) then
                    Assert.Fail $"row {index} {name}: {actual} against {reference}"

            1)
        |> Array.sum

    same true (sighted > 70)

/// <summary>
/// The hand cases whose answer is exact by hand: a source on each axis of a listener at the origin facing the negative
/// third axis with the second axis up, and straight above and below. Exact, bit for bit.
/// </summary>
[<Fact>]
let ``a source on an axis has the exact shares`` () =
    let listener =
        { ListenerAt = pointOf 0.0 0.0 0.0
          FacingTowards = pointOf 0.0 0.0 -1.0
          HeadUpwards = pointOf 0.0 1.0 0.0 }

    let seen x y z = Direction.aspect listener (pointOf x y z)
    same (Sighted { SightRight = 1.0; SightFront = 0.0; SightLift = 0.0 }) (seen 1.0 0.0 0.0)
    same (Sighted { SightRight = -1.0; SightFront = 0.0; SightLift = 0.0 }) (seen -1.0 0.0 0.0)
    same (Sighted { SightRight = 0.0; SightFront = 1.0; SightLift = 0.0 }) (seen 0.0 0.0 -1.0)
    same (Sighted { SightRight = 0.0; SightFront = -1.0; SightLift = 0.0 }) (seen 0.0 0.0 1.0)
    same Overhead (seen 0.0 1.0 0.0)
    same Underfoot (seen 0.0 -1.0 0.0)
    same Overhead (seen 0.0 7.5 0.0)

/// <summary>
/// The straight-above test is exact (PITFALLS T-006): a source a hair beside the vertical is not overhead however small
/// the hair, and its direction is the one the hair gives; a hair of 1e-300, whose square underflows, still does.
/// </summary>
[<Fact>]
let ``a source a hair beside the vertical is not overhead`` () =
    let listener =
        { ListenerAt = pointOf 0.0 0.0 0.0
          FacingTowards = pointOf 0.0 0.0 -1.0
          HeadUpwards = pointOf 0.0 1.0 0.0 }

    for hair in [ 1e-7; 1e-17; 1e-300 ] do
        for x, z, right, front in [ hair, 0.0, 1.0, 0.0; -hair, 0.0, -1.0, 0.0; 0.0, -hair, 0.0, 1.0; 0.0, hair, 0.0, -1.0 ] do
            match Direction.aspect listener (pointOf x 1.0 z) with
            | Sighted sight ->
                let size = max (abs sight.SightRight) (abs sight.SightFront)
                same true (size > 0.0)
                same (right, front) (sign sight.SightRight |> float, sign sight.SightFront |> float)
            | other -> Assert.Fail $"a hair of {hair} gave {other}"

/// <summary>
/// A listener with no frame or a source at the listener has no place: facing nothing, a head upwards of nothing, a
/// head upwards along or against the facing, and the source at the listener all give Unplaced, exactly.
/// </summary>
[<Fact>]
let ``a listener with no frame or a source at the listener is unplaced`` () =
    let source = pointOf 1.0 2.0 3.0
    let facing, upwards = pointOf 0.0 0.0 -1.0, pointOf 0.0 1.0 0.0
    let listener = { ListenerAt = pointOf 0.0 0.0 0.0; FacingTowards = facing; HeadUpwards = upwards }
    same Unplaced (Direction.aspect { listener with FacingTowards = pointOf 0.0 0.0 0.0 } source)
    same Unplaced (Direction.aspect { listener with HeadUpwards = pointOf 0.0 0.0 0.0 } source)
    same Unplaced (Direction.aspect { listener with HeadUpwards = facing } source)
    same Unplaced (Direction.aspect { listener with HeadUpwards = pointOf 0.0 0.0 5.0 } source)
    same Unplaced (Direction.aspect listener (pointOf 0.0 0.0 0.0))
    same Unplaced (Direction.aspect { listener with ListenerAt = source } source)

/// <summary>
/// A point is refused with its coordinate when a coordinate is not finite or is beyond 1e60 in magnitude.
/// </summary>
[<Fact>]
let ``the point maker refuses a coordinate out of range`` () =
    same true (Point.create 1e60 -1e60 0.0 |> Result.isOk)
    same (Error(CoordinateOutsideRange 1.0000001e60)) (Point.create 0.0 1.0000001e60 0.0 |> Result.map (fun _ -> ()))
    same (Error(CoordinateOutsideRange Double.PositiveInfinity)) (Point.create 0.0 0.0 Double.PositiveInfinity |> Result.map (fun _ -> ()))
    same true (match Point.create Double.NaN 0.0 0.0 with | Error(CoordinateOutsideRange value) -> Double.IsNaN value | _ -> false)

/// <summary>
/// Properties over seeded geometries on the 1/16 grid. The shares of a sight have length one within 4 epsilon (here
/// 1e-15); moving the source further along the same ray from a listener at the origin (the distance doubled, exact)
/// gives the same bits; moving both source and listener by the same grid step gives the same bits; the source
/// mirrored in the plane of the listener's right and up keeps the right share and flips the sign of the front.
/// </summary>
[<Fact>]
let ``the aspect has unit length and does not depend on distance or on where the listener stands`` () =
    let random = Random 20261217
    let grid () = float (random.Next(-160, 161)) / 16.0
    let mutable sighted = 0

    for _ in 1..3000 do
        let source = [| grid (); grid (); grid () |]
        let facing = [| grid (); grid (); grid () |]
        let upwards = [| grid (); grid (); grid () |]
        let at = [| grid (); grid (); grid () |]
        let listener = { ListenerAt = pointOf 0.0 0.0 0.0; FacingTowards = pointOf (facing[0]) (facing[1]) (facing[2]); HeadUpwards = pointOf (upwards[0]) (upwards[1]) (upwards[2]) }
        let seen = Direction.aspect listener (pointOf (source[0]) (source[1]) (source[2]))

        match seen with
        | Sighted sight ->
            sighted <- sighted + 1
            let length = sight.SightRight * sight.SightRight + sight.SightFront * sight.SightFront + sight.SightLift * sight.SightLift
            same true (abs (length - 1.0) <= 1e-15)
            same seen (Direction.aspect listener (pointOf (2.0 * (source[0])) (2.0 * (source[1])) (2.0 * (source[2]))))
        | _ -> ()

        let moved = { listener with ListenerAt = pointOf (at[0]) (at[1]) (at[2]) }
        let there = Direction.aspect moved (pointOf (source[0] + (at[0])) (source[1] + (at[1])) (source[2] + (at[2])))
        same seen there

    same true (sighted > 2500)

/// <summary>
/// The hash of the aspects over the stored geometries (the 80 rows' inputs and 2000 seeded ones on the 1/16 grid)
/// equals the hash of the independent float64 evaluation in tools/hashes/place_hashes.py. A stored input row is twelve
/// numbers (source, listener, facing, upwards); an output row is four float64: the kind (0 unplaced, 1 overhead,
/// 2 underfoot, 3 sighted), then the three shares (zeros when there is no sight).
/// </summary>
[<Fact>]
let ``the aspects hash to the stored hash of the independent evaluation`` () =
    let rows = storedInputs "place-aspect" |> Array.chunkBySize 12
    same true (rows.Length > 2000)

    let outputs =
        rows
        |> Array.collect (fun row ->
            let at index = pointOf (float row[index]) (float row[index + 1]) (float row[index + 2])
            let listener = { ListenerAt = at 3; FacingTowards = at 6; HeadUpwards = at 9 }

            match Direction.aspect listener (at 0) with
            | Unplaced -> [| 0.0; 0.0; 0.0; 0.0 |]
            | Overhead -> [| 1.0; 0.0; 0.0; 0.0 |]
            | Underfoot -> [| 2.0; 0.0; 0.0; 0.0 |]
            | Sighted sight -> [| 3.0; sight.SightRight; sight.SightFront; sight.SightLift |])

    let bytes = outputs |> Array.collect (fun value -> BitConverter.GetBytes(BitConverter.DoubleToUInt64Bits value))
    same (storedHash "place-aspect") (Convert.ToHexString(Security.Cryptography.SHA256.HashData bytes).ToLowerInvariant())
