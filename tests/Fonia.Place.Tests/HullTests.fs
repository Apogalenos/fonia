module Fonia.Place.Tests.HullTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport

/// <summary>
/// A corner from its three shares.
/// </summary>
/// <param name="right">The share to the right.</param>
/// <param name="front">The share in front.</param>
/// <param name="lift">The share above.</param>
/// <returns>The corner.</returns>
let private corner right front lift =
    { CornerRight = right
      CornerFront = front
      CornerLift = lift }

/// <summary>
/// The three corners of a facet, in the order of the layout.
/// </summary>
/// <param name="facet">The facet.</param>
/// <returns>The indices of its corners.</returns>
let private cornersOf facet = facet.FacetFirst, facet.FacetSecond, facet.FacetThird

/// <summary>
/// The facets of a solid outline, or a failure of the test when the outline is flat.
/// </summary>
/// <param name="outline">The outline.</param>
/// <returns>The facets in order.</returns>
let private facetsOf outline =
    match outline with
    | Solid facets -> facets
    | Flat distance -> failwith $"the outline is flat, at {distance} from the listener"

/// <summary>
/// The corners of the regular octahedron on the axes.
/// </summary>
/// <returns>Six corners: right, left, front, back, up, down.</returns>
let private octahedron () =
    [| corner 1.0 0.0 0.0
       corner -1.0 0.0 0.0
       corner 0.0 1.0 0.0
       corner 0.0 -1.0 0.0
       corner 0.0 0.0 1.0
       corner 0.0 0.0 -1.0 |]

/// <summary>
/// The corners of the cube, the index of a corner having bit two set for a positive right, bit one for a positive front and bit zero for a positive lift.
/// </summary>
/// <returns>Eight corners on the unit sphere.</returns>
let private cube () =
    let side = 1.0 / sqrt 3.0
    let sign bit index = if index &&& bit <> 0 then side else -side
    Array.init 8 (fun index -> corner (sign 4 index) (sign 2 index) (sign 1 index))

/// <summary>
/// The octahedron has the eight triangles of its faces, each at the distance of one over the root of three from the listener.
/// </summary>
[<Fact>]
let ``the hull of the octahedron is its eight faces at one over the root of three`` () =
    let facets = octahedron () |> Hull.outline |> facetsOf

    same
        [ (0, 2, 4); (0, 2, 5); (0, 3, 4); (0, 3, 5); (1, 2, 4); (1, 2, 5); (1, 3, 4); (1, 3, 5) ]
        (facets |> List.map cornersOf)

    for facet in facets do
        same true (abs (facet.FacetFacing - 1.0 / sqrt 3.0) <= 1e-15)

/// <summary>
/// A square face of the cube is cut on the diagonal through its lowest corner, the two diagonals being as long as each other.
/// </summary>
[<Fact>]
let ``the faces of the cube are cut on the diagonal through the lowest corner`` () =
    let facets = cube () |> Hull.outline |> facetsOf

    same
        [ (0, 1, 3); (0, 1, 5); (0, 2, 3); (0, 2, 6); (0, 4, 5); (0, 4, 6); (1, 3, 7); (1, 5, 7); (2, 3, 7); (2, 6, 7); (4, 5, 7); (4, 6, 7) ]
        (facets |> List.map cornersOf)

    for facet in facets do
        same true (abs (facet.FacetFacing - 1.0 / sqrt 3.0) <= 1e-15)

/// <summary>
/// Noise of a millionth in the corners, as the kernels' own error makes in a layout given in degrees, does not break a square face into two.
/// </summary>
[<Fact>]
let ``noise of a tenth of a millionth in the corners of the cube changes no facet`` () =
    let random = Random(5)
    let noise () = (random.NextDouble() - 0.5) * 2e-7

    for _ in 1..40 do
        let noisy = cube () |> Array.map (fun c -> corner (c.CornerRight + noise ()) (c.CornerFront + noise ()) (c.CornerLift + noise ()))
        let facets = noisy |> Hull.outline |> facetsOf
        same 12 facets.Length
        same (cube () |> Hull.outline |> facetsOf |> List.map cornersOf) (facets |> List.map cornersOf)

/// <summary>
/// The order of the corners in the list does not change which faces there are, only the names of the corners.
/// </summary>
[<Fact>]
let ``a face of the hull of generic corners does not depend on the order they are listed in`` () =
    let random = Random(11)

    for _ in 1..30 do
        let count = random.Next(5, 12)

        let corners =
            Array.init count (fun _ ->
                let r, f, l = random.NextDouble() - 0.5, random.NextDouble() - 0.5, random.NextDouble() - 0.5
                let size = sqrt (r * r + f * f + l * l)
                corner (r / size) (f / size) (l / size))

        let order = [| 0 .. count - 1 |] |> Array.sortBy (fun _ -> random.Next())
        let shuffled = order |> Array.map (fun index -> corners[index])
        let named facets = facets |> List.map (fun facet -> List.sort [ order[facet.FacetFirst]; order[facet.FacetSecond]; order[facet.FacetThird] ]) |> List.sort
        let plain = corners |> Hull.outline |> facetsOf |> List.map (fun facet -> [ facet.FacetFirst; facet.FacetSecond; facet.FacetThird ]) |> List.sort
        same plain (shuffled |> Hull.outline |> facetsOf |> named)

/// <summary>
/// A hexagon on a plane above the listener, with a corner below, has its hexagon cut by the shortest diagonal of the polygon, the lowest pair on a tie, again and again.
/// </summary>
[<Fact>]
let ``a flat face of six corners is cut on the shortest diagonal then the lowest pair of indices`` () =
    let around = [| 0 .. 5 |] |> Array.map (fun step -> let angle = float step * Math.PI / 3.0 in corner (sqrt 0.75 * sin angle) (sqrt 0.75 * cos angle) 0.5)
    let corners = Array.append around [| corner 0.0 0.0 -1.0 |]
    let facets = corners |> Hull.outline |> facetsOf |> List.map cornersOf

    same
        [ (0, 1, 2)
          (0, 1, 6)
          (0, 2, 4)
          (0, 4, 5)
          (0, 5, 6)
          (1, 2, 6)
          (2, 3, 4)
          (2, 3, 6)
          (3, 4, 6)
          (4, 5, 6) ]
        facets

/// <summary>
/// A face whose plane passes through the listener faces at nothing, and a face the listener is behind faces at less than nothing.
/// </summary>
[<Fact>]
let ``the facing of a face is the distance of its plane from the listener and is zero or negative when the listener is not inside`` () =
    let ring = [| 0 .. 4 |] |> Array.map (fun step -> let angle = float step * 2.0 * Math.PI / 5.0 in corner (sin angle) (cos angle) 0.0)
    let withTop = Array.append ring [| corner 0.0 0.0 1.0 |]
    let facets = withTop |> Hull.outline |> facetsOf
    same 3 (facets |> List.filter (fun facet -> facet.FacetFacing = 0.0) |> List.length)
    same 5 (facets |> List.filter (fun facet -> facet.FacetFacing > 0.0) |> List.length)

    let raised = ring |> Array.map (fun c -> { c with CornerLift = 0.1 }) |> Array.append [| corner 0.0 0.0 -1.0 |]
    let behind = Array.append raised [| corner 0.0 0.0 1.0 |]
    same true (behind |> Hull.outline |> facetsOf |> List.forall (fun facet -> facet.FacetFacing > 0.0))

    let capOnly = ring |> Array.map (fun c -> { c with CornerLift = 0.5 }) |> Array.append [| corner 0.0 0.0 1.0 |]
    same true (capOnly |> Hull.outline |> facetsOf |> List.exists (fun facet -> facet.FacetFacing < 0.0))

/// <summary>
/// Corners on one plane have no volume: the outline is flat, at the distance of the plane, and zero for a plane through the listener.
/// </summary>
[<Fact>]
let ``corners on one plane make a flat outline at the distance of the plane`` () =
    match Hull.outline [| corner 0.0 1.0 0.0; corner 1.0 0.0 0.0; corner 0.0 -1.0 0.0; corner -1.0 0.0 0.0 |] with
    | Flat distance -> same 0.0 distance
    | Solid _ -> Assert.Fail "four corners on the horizon have a volume"

    let height = 0.5
    let side = sqrt 0.75

    match Hull.outline [| corner side 0.0 height; corner -side 0.0 height; corner 0.0 side height |] with
    | Flat distance -> same true (abs (distance - height) <= 1e-15)
    | Solid _ -> Assert.Fail "three corners have a volume"

    match Hull.outline [| corner 1.0 0.0 0.0; corner 0.0 1.0 0.0 |] with
    | Flat distance -> same 0.0 distance
    | Solid _ -> Assert.Fail "two corners have a volume"

    match Hull.outline [| corner 0.0 1.0 0.0 |] with
    | Flat _ -> ()
    | Solid _ -> Assert.Fail "one corner has a volume"

/// <summary>
/// A corner a tenth of a millionth off the plane of three others is on it, so the four make one face cut by the rule; a hundredth off is not, and the hull's own diagonal stands.
/// </summary>
[<Fact>]
let ``a corner within a millionth of a plane is on it and one a hundredth above it is not`` () =
    let nadir = corner 0.0 0.0 -1.0
    let side = sqrt 0.75
    let around height = [| corner side 0.0 0.5; corner -side 0.0 0.5; corner 0.0 side 0.5; corner 0.0 -side height; nadir |]
    let topOf height = around height |> Hull.outline |> facetsOf |> List.map cornersOf |> List.filter (fun (_, _, third) -> third <> 4)
    same [ (0, 1, 2); (0, 1, 3) ] (topOf 0.5000001)
    same [ (0, 2, 3); (1, 2, 3) ] (topOf 0.51)
