module Fonia.Place.Tests.PoseTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

let root = sqrt 0.5

/// <summary>
/// The unit quaternion of four numbers the test knows are near unit length.
/// </summary>
/// <param name="w">The scalar part.</param>
/// <param name="x">The first vector part.</param>
/// <param name="y">The second vector part.</param>
/// <param name="z">The third vector part.</param>
/// <returns>The orientation.</returns>
let orientation w x y z =
    match Quaternion.create w x y z with
    | Ok quaternion -> quaternion
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The point of three numbers the test knows are in range.
/// </summary>
/// <param name="x">The first coordinate.</param>
/// <param name="y">The second coordinate.</param>
/// <param name="z">The third coordinate.</param>
/// <returns>The point.</returns>
let placeAt x y z =
    match Point.create x y z with
    | Ok point -> point
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The four parts of an orientation as an array.
/// </summary>
/// <param name="quaternion">The orientation.</param>
/// <returns>The scalar part, then the three others.</returns>
let partsOf quaternion =
    let (Quaternion.Components(w, x, y, z)) = quaternion
    [| w; x; y; z |]

/// <summary>
/// The three coordinates of a point as an array.
/// </summary>
/// <param name="point">The point.</param>
/// <returns>The coordinates.</returns>
let coordinatesOf point =
    let (Point.Coordinates(x, y, z)) = point
    [| x; y; z |]

/// <summary>
/// Fails the test when two arrays of numbers differ anywhere by more than a bound.
/// </summary>
/// <param name="bound">The largest difference allowed.</param>
/// <param name="expected">The numbers stated by hand.</param>
/// <param name="actual">The numbers the code produced.</param>
let closeTo bound expected actual =
    same (Array.length expected) (Array.length actual)

    Array.iteri
        (fun index wanted ->
            if not (abs (Array.item index actual - wanted) <= bound) then
                Assert.Fail $"part {index}: expected {wanted} but got {Array.item index actual} (bound {bound})")
        expected

/// <summary>
/// The angle in radians of the turn from one orientation to another, by the arctangent of the relative turn's parts, which keeps its accuracy for small angles.
/// </summary>
/// <param name="first">The first orientation.</param>
/// <param name="second">The second orientation.</param>
/// <returns>The angle of the shortest turn, from zero to pi.</returns>
let turnBetween first second =
    let (Quaternion.Components(fw, fx, fy, fz)) = first
    let (Quaternion.Components(sw, sx, sy, sz)) = second
    let w = fw * sw + fx * sx + fy * sy + fz * sz
    let x = fw * sx - fx * sw - fy * sz + fz * sy
    let y = fw * sy + fx * sz - fy * sw - fz * sx
    let z = fw * sz - fx * sy + fy * sx - fz * sw
    2.0 * Math.Atan2(sqrt (x * x + y * y + z * z), abs w)

/// <summary>
/// A unit quaternion drawn from a seeded generator.
/// </summary>
/// <param name="next">The generator's next number from zero to one.</param>
/// <returns>The orientation.</returns>
let drawnOrientation next =
    let draw () = next () * 2.0 - 1.0
    let parts = [| draw (); draw (); draw (); draw () |]
    let length = sqrt (Array.sumBy (fun part -> part * part) parts)
    orientation (parts[0] / length) (parts[1] / length) (parts[2] / length) (parts[3] / length)

/// <summary>
/// The orientation of a turn of an angle about a unit axis, made with the platform's sine and cosine as the test's own oracle.
/// </summary>
/// <param name="angle">The angle in radians.</param>
/// <param name="x">The first part of the unit axis.</param>
/// <param name="y">The second part of the unit axis.</param>
/// <param name="z">The third part of the unit axis.</param>
/// <returns>The orientation.</returns>
let turnAbout angle x y z =
    let half = angle / 2.0
    orientation (Math.Cos half) (x * Math.Sin half) (y * Math.Sin half) (z * Math.Sin half)

/// <summary>
/// A quaternion of length one is kept and one near one is divided by its length.
/// </summary>
[<Fact>]
let ``a quaternion of length one is kept and one near one is divided by its length`` () =
    same [| 1.0; 0.0; 0.0; 0.0 |] (partsOf (orientation 1.0 0.0 0.0 0.0))
    same [| 1.0; 0.0; 0.0; 0.0 |] (partsOf (orientation 1.005 0.0 0.0 0.0))
    same [| 0.5; 0.5; 0.5; 0.5 |] (partsOf (orientation 0.5 0.5 0.5 0.5))
    closeTo 2e-16 [| 0.6; 0.0; 0.8; 0.0 |] (partsOf (orientation 0.6 0.0 0.8 0.0))
    same [| 0.0; 0.0; -1.0; 0.0 |] (partsOf (orientation 0.0 0.0 -1.005 0.0))

/// <summary>
/// A quaternion is refused by its length with the fault naming it.
/// </summary>
[<Fact>]
let ``a quaternion is refused by its length with the fault naming it`` () =
    same (Error LengthIsZero) (Quaternion.create 0.0 0.0 0.0 0.0)
    same (Error LengthIsZero) (Quaternion.create 1e-200 0.0 -1e-200 0.0)
    same (Error(LengthFarFromOne 2.0)) (Quaternion.create 1.0 1.0 1.0 1.0)
    same (Error(LengthFarFromOne 0.5)) (Quaternion.create 0.0 0.5 0.0 0.0)
    same (Error(LengthFarFromOne infinity)) (Quaternion.create 1e200 1e200 0.0 0.0)
    same (Error(ComponentNotFinite infinity)) (Quaternion.create 1.0 infinity 0.0 0.0)
    same true (match Quaternion.create 1.0 0.0 nan 0.0 with Error(ComponentNotFinite value) -> Double.IsNaN value | _ -> false)
    same true (match Quaternion.create nan nan 0.0 0.0 with Error(ComponentNotFinite _) -> true | _ -> false)

/// <summary>
/// Far from one means a length that differs from one by more than a hundredth.
/// </summary>
[<Fact>]
let ``far from one means a length that differs from one by more than a hundredth`` () =
    same true (Result.isOk (Quaternion.create 0.991 0.0 0.0 0.0))
    same true (Result.isOk (Quaternion.create 1.009 0.0 0.0 0.0))
    same true (Result.isError (Quaternion.create 0.989 0.0 0.0 0.0))
    same true (Result.isError (Quaternion.create 1.011 0.0 0.0 0.0))

/// <summary>
/// The identity turns nothing and the default listener is the pose of the identity.
/// </summary>
[<Fact>]
let ``the identity turns nothing and the default listener is the pose of the identity`` () =
    same [| 3.0; -4.0; 5.0 |] (Quaternion.rotate Quaternion.identity (3.0, -4.0, 5.0) |> fun (x, y, z) -> [| x; y; z |])
    let listener = Pose.listener (Pose.upright (placeAt 1.0 2.0 3.0))
    same [| 1.0; 2.0; 3.0 |] (coordinatesOf listener.ListenerAt)
    same [| 0.0; 0.0; -1.0 |] (coordinatesOf listener.FacingTowards)
    same [| 0.0; 1.0; 0.0 |] (coordinatesOf listener.HeadUpwards)

/// <summary>
/// A vector turned by an orientation, as an array.
/// </summary>
/// <param name="quaternion">The orientation.</param>
/// <param name="x">The first component.</param>
/// <param name="y">The second component.</param>
/// <param name="z">The third component.</param>
/// <returns>The turned components.</returns>
let rotated quaternion x y z =
    let a, b, c = Quaternion.rotate quaternion (x, y, z)
    [| a; b; c |]

/// <summary>
/// A quarter turn about each axis moves the head's axes as worked by hand.
/// </summary>
[<Fact>]
let ``a quarter turn about each axis moves the head's axes as worked by hand`` () =
    let aboutUp = orientation root 0.0 root 0.0
    closeTo 4e-16 [| -1.0; 0.0; 0.0 |] (rotated aboutUp 0.0 0.0 -1.0)
    closeTo 4e-16 [| 0.0; 0.0; -1.0 |] (rotated aboutUp 1.0 0.0 0.0)
    closeTo 4e-16 [| 0.0; 1.0; 0.0 |] (rotated aboutUp 0.0 1.0 0.0)
    let aboutRight = orientation root root 0.0 0.0
    closeTo 4e-16 [| 0.0; 1.0; 0.0 |] (rotated aboutRight 0.0 0.0 -1.0)
    closeTo 4e-16 [| 0.0; 0.0; 1.0 |] (rotated aboutRight 0.0 1.0 0.0)
    closeTo 4e-16 [| 1.0; 0.0; 0.0 |] (rotated aboutRight 1.0 0.0 0.0)
    let aboutViewer = orientation root 0.0 0.0 root
    closeTo 4e-16 [| 0.0; 1.0; 0.0 |] (rotated aboutViewer 1.0 0.0 0.0)
    closeTo 4e-16 [| -1.0; 0.0; 0.0 |] (rotated aboutViewer 0.0 1.0 0.0)
    closeTo 4e-16 [| 0.0; 0.0; -1.0 |] (rotated aboutViewer 0.0 0.0 -1.0)

/// <summary>
/// A half turn about each axis is exact.
/// </summary>
[<Fact>]
let ``a half turn about each axis is exact`` () =
    same [| -1.0; 2.0; -3.0 |] (rotated (orientation 0.0 0.0 1.0 0.0) 1.0 2.0 3.0)
    same [| 1.0; -2.0; -3.0 |] (rotated (orientation 0.0 1.0 0.0 0.0) 1.0 2.0 3.0)
    same [| -1.0; -2.0; 3.0 |] (rotated (orientation 0.0 0.0 0.0 1.0) 1.0 2.0 3.0)

/// <summary>
/// A quaternion and its negative are the same orientation.
/// </summary>
[<Fact>]
let ``a quaternion and its negative are the same orientation`` () =
    let random = Random 6
    for _ in 1..200 do
        let q = drawnOrientation random.NextDouble
        let (Quaternion.Components(w, x, y, z)) = q
        let there = rotated q 0.3 -0.7 1.1
        let negated = rotated (orientation -w -x -y -z) 0.3 -0.7 1.1
        closeTo 1e-15 there negated

/// <summary>
/// The listener of a quarter turn about the up axis faces left with its top unmoved.
/// </summary>
[<Fact>]
let ``the listener of a quarter turn about the up axis faces left with its top unmoved`` () =
    let listener = Pose.listener { Position = placeAt 1.0 2.0 3.0; Orientation = orientation root 0.0 root 0.0 }
    closeTo 4e-16 [| -1.0; 0.0; 0.0 |] (coordinatesOf listener.FacingTowards)
    closeTo 4e-16 [| 0.0; 1.0; 0.0 |] (coordinatesOf listener.HeadUpwards)
    same [| 1.0; 2.0; 3.0 |] (coordinatesOf listener.ListenerAt)

/// <summary>
/// A quarter turn up has the face looking up and the top towards the viewer.
/// </summary>
[<Fact>]
let ``a quarter turn up has the face looking up and the top towards the viewer`` () =
    let listener = Pose.listener { Position = placeAt 0.0 0.0 0.0; Orientation = orientation root root 0.0 0.0 }
    closeTo 4e-16 [| 0.0; 1.0; 0.0 |] (coordinatesOf listener.FacingTowards)
    closeTo 4e-16 [| 0.0; 0.0; 1.0 |] (coordinatesOf listener.HeadUpwards)

/// <summary>
/// The pose of the default listener is the identity and of a listener facing left a quarter turn about up.
/// </summary>
[<Fact>]
let ``the pose of the default listener is the identity and of a listener facing left a quarter turn about up`` () =
    let upright = { ListenerAt = placeAt 1.0 2.0 3.0; FacingTowards = placeAt 0.0 0.0 -1.0; HeadUpwards = placeAt 0.0 1.0 0.0 }
    match Pose.ofListener upright with
    | Ok pose ->
        same [| 1.0; 2.0; 3.0 |] (coordinatesOf pose.Position)
        closeTo 1e-16 [| 1.0; 0.0; 0.0; 0.0 |] (partsOf pose.Orientation)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

    match Pose.ofListener { upright with FacingTowards = placeAt -2.0 0.0 0.0 } with
    | Ok pose -> closeTo 1e-15 [| root; 0.0; root; 0.0 |] (partsOf pose.Orientation)
    | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// A listener without axes has no pose.
/// </summary>
[<Fact>]
let ``a listener without axes has no pose`` () =
    let upright = { ListenerAt = placeAt 0.0 0.0 0.0; FacingTowards = placeAt 0.0 0.0 -1.0; HeadUpwards = placeAt 0.0 1.0 0.0 }
    same (Error ListenerHasNoAxes) (Pose.ofListener { upright with FacingTowards = placeAt 0.0 0.0 0.0 })
    same (Error ListenerHasNoAxes) (Pose.ofListener { upright with HeadUpwards = placeAt 0.0 0.0 0.0 })
    same (Error ListenerHasNoAxes) (Pose.ofListener { upright with HeadUpwards = placeAt 0.0 0.0 -3.0 })
    same (Error ListenerHasNoAxes) (Pose.ofListener { upright with HeadUpwards = placeAt 0.0 0.0 3.0 })

/// <summary>
/// A listener made from a drawn pose gives the same axes when made into a pose and back.
/// </summary>
[<Fact>]
let ``a listener made from a drawn pose gives the same axes when made into a pose and back`` () =
    let random = Random 9
    for _ in 1..2000 do
        let pose = { Position = placeAt 1.0 -2.0 0.5; Orientation = drawnOrientation random.NextDouble }
        let listener = Pose.listener pose

        match Pose.ofListener listener with
        | Ok back ->
            let again = Pose.listener back
            closeTo 1e-14 (coordinatesOf listener.FacingTowards) (coordinatesOf again.FacingTowards)
            closeTo 1e-14 (coordinatesOf listener.HeadUpwards) (coordinatesOf again.HeadUpwards)
            same true (turnBetween pose.Orientation back.Orientation < 1e-13)
        | Error fault -> Assert.Fail $"refused: %A{fault}"

/// <summary>
/// The product of two quarter turns about the up axis is the half turn and the identity is its unit.
/// </summary>
[<Fact>]
let ``the product of two quarter turns about the up axis is the half turn and the identity is its unit`` () =
    let quarter = orientation root 0.0 root 0.0
    closeTo 4e-16 [| 0.0; 0.0; 1.0; 0.0 |] (partsOf (Quaternion.multiply quarter quarter))
    same (partsOf quarter) (partsOf (Quaternion.multiply Quaternion.identity quarter))
    same (partsOf quarter) (partsOf (Quaternion.multiply quarter Quaternion.identity))

/// <summary>
/// The product applies the right turn first.
/// </summary>
[<Fact>]
let ``the product applies the right turn first`` () =
    let aboutUp = orientation root 0.0 root 0.0
    let aboutRight = orientation root root 0.0 0.0
    let inner = rotated aboutRight 0.0 0.0 -1.0
    closeTo 1e-15 (rotated aboutUp inner[0] inner[1] inner[2]) (rotated (Quaternion.multiply aboutUp aboutRight) 0.0 0.0 -1.0)

/// <summary>
/// The blend gives its ends exactly and the shortest arc is taken.
/// </summary>
[<Fact>]
let ``the blend gives its ends exactly and the shortest arc is taken`` () =
    let quarter = orientation root 0.0 root 0.0
    same (partsOf Quaternion.identity) (partsOf (Quaternion.between Quaternion.identity quarter 0.0))
    same (partsOf quarter) (partsOf (Quaternion.between Quaternion.identity quarter 1.0))
    let opposite = orientation -root 0.0 -root 0.0
    same (partsOf opposite |> Array.map (fun part -> -part)) (partsOf (Quaternion.between Quaternion.identity opposite 1.0))

/// <summary>
/// The blend of drawn orientations gives its ends bit for bit, the second negated when the two turn away from each other.
/// </summary>
[<Fact>]
let ``the blend of drawn orientations gives its ends bit for bit`` () =
    let random = Random 30
    for _ in 1..500 do
        let first, second = drawnOrientation random.NextDouble, drawnOrientation random.NextDouble
        let (Quaternion.Components(aw, ax, ay, az)) = first
        let (Quaternion.Components(bw, bx, by, bz)) = second
        let sign = if aw * bw + ax * bx + ay * by + az * bz < 0.0 then -1.0 else 1.0
        same (Array.map BitConverter.DoubleToInt64Bits (partsOf first)) (Array.map BitConverter.DoubleToInt64Bits (partsOf (Quaternion.between first second 0.0)))
        same (Array.map BitConverter.DoubleToInt64Bits [| sign * bw; sign * bx; sign * by; sign * bz |]) (Array.map BitConverter.DoubleToInt64Bits (partsOf (Quaternion.between first second 1.0)))

/// <summary>
/// The blend halfway between the identity and a quarter turn is the eighth of a turn, by either sign of the second.
/// </summary>
[<Fact>]
let ``the blend halfway between the identity and a quarter turn is the eighth of a turn, by either sign of the second`` () =
    let eighth = [| 0.9238795325112867; 0.0; 0.3826834323650898; 0.0 |]
    closeTo 3e-16 eighth (partsOf (Quaternion.between Quaternion.identity (orientation root 0.0 root 0.0) 0.5))
    closeTo 3e-16 eighth (partsOf (Quaternion.between Quaternion.identity (orientation -root 0.0 -root 0.0) 0.5))

/// <summary>
/// The blend never goes the long way round.
/// </summary>
[<Fact>]
let ``the blend never goes the long way round`` () =
    let random = Random 12
    for _ in 1..1000 do
        let first, second = drawnOrientation random.NextDouble, drawnOrientation random.NextDouble
        let whole = turnBetween first second
        let middle = Quaternion.between first second 0.5
        same true (abs (turnBetween first middle - whole / 2.0) < 1e-9)
        same true (abs (turnBetween middle second - whole / 2.0) < 1e-9)
        same true (whole <= Math.PI)

/// <summary>
/// The blend departs from constant angular speed by less than a four-hundredth of the cube of the angle.
/// </summary>
[<Fact>]
let ``the blend departs from constant angular speed by less than a four-hundredth of the cube of the angle`` () =
    let random = Random 15
    let worstByAngle =
        [ 1.0; 5.0; 20.0 ]
        |> List.map (fun degrees ->
            let angle = degrees * Math.PI / 180.0
            let worst =
                [ 1..400 ]
                |> List.map (fun _ ->
                    let first = drawnOrientation random.NextDouble
                    let axis = [| random.NextDouble() - 0.5; random.NextDouble() - 0.5; random.NextDouble() - 0.5 |]
                    let length = sqrt (Array.sumBy (fun part -> part * part) axis)
                    let second = Quaternion.multiply (turnAbout angle (axis[0] / length) (axis[1] / length) (axis[2] / length)) first

                    [ 1..99 ]
                    |> List.map (fun step ->
                        let fraction = float step / 100.0
                        abs (turnBetween first (Quaternion.between first second fraction) - fraction * angle))
                    |> List.max)
                |> List.max

            same true (worst <= 0.0041 * angle * angle * angle + 1e-13)
            same true (worst >= 0.0035 * angle * angle * angle)
            worst)

    same 3 (List.length worstByAngle)

/// <summary>
/// The blend has unit length at every fraction.
/// </summary>
[<Fact>]
let ``the blend has unit length at every fraction`` () =
    let random = Random 18
    for _ in 1..2000 do
        let result = Quaternion.between (drawnOrientation random.NextDouble) (drawnOrientation random.NextDouble) (random.NextDouble())
        same true (abs (Array.sumBy (fun part -> part * part) (partsOf result) - 1.0) < 1e-15)

/// <summary>
/// A turn by an angular velocity is the half-angle form worked by hand.
/// </summary>
[<Fact>]
let ``a turn by an angular velocity is the half-angle form worked by hand`` () =
    let result = Quaternion.turned (0.0, 2.0, 0.0) 0.5 Quaternion.identity
    closeTo 2e-16 [| 0.8944271909999159; 0.0; 0.4472135954999579; 0.0 |] (partsOf result)
    same (partsOf (orientation root root 0.0 0.0)) (partsOf (Quaternion.turned (0.0, 0.0, 0.0) 0.7 (orientation root root 0.0 0.0)))
    same (partsOf (orientation root root 0.0 0.0)) (partsOf (Quaternion.turned (3.0, -2.0, 1.0) 0.0 (orientation root root 0.0 0.0)))

/// <summary>
/// A positive angular velocity about the up axis turns the face to the left.
/// </summary>
[<Fact>]
let ``a positive angular velocity about the up axis turns the face to the left`` () =
    let turned = Quaternion.turned (0.0, 1.0, 0.0) 0.1 Quaternion.identity
    let facing = rotated turned 0.0 0.0 -1.0
    same true (facing[0] < 0.0 && facing[2] < 0.0)

/// <summary>
/// The turn is by the half-angle form, whose angle is two arctangents of half the product, so that it falls short by less than the twelfth of the angle squared.
/// </summary>
[<Fact>]
let ``the turn is by the half-angle form, whose angle is two arctangents of half the product, so that it falls short by less than the twelfth of the angle squared`` () =
    for tenths in [ 1; 2; 5; 10 ] do
        let angle = float tenths / 10.0
        let result = Quaternion.turned (0.0, 1.0, 0.0) angle Quaternion.identity
        let made = turnBetween Quaternion.identity result
        same true (abs (made - 2.0 * Math.Atan(angle / 2.0)) < 1e-15)
        same true (made <= angle && angle - made <= angle * angle * angle / 12.0 + 1e-15)
