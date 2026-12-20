namespace Fonia.Place

/// <summary>
/// A direction as three shares, the corner of a solid whose faces are found.
/// </summary>
/// <remarks>
/// A struct, so that the renderer's allocation-free path can make one for each direction it asks about.
/// </remarks>
[<Struct>]
type Corner =
    {
        /// The share of the direction to the right of the listener.
        CornerRight: float
        /// The share of the direction in front of the listener.
        CornerFront: float
        /// The share of the direction above the listener.
        CornerLift: float
    }

/// <summary>
/// A triangle of three corners of a hull, with how far the listener is inside it.
/// </summary>
type Facet =
    {
        /// The index of the first corner, the lowest of the three.
        FacetFirst: int
        /// The index of the second corner.
        FacetSecond: int
        /// The index of the third corner, the highest of the three.
        FacetThird: int
        /// The distance of the facet's plane from the listener, positive when the listener is on the inner side, zero when the plane passes through the listener.
        FacetFacing: float
    }

/// <summary>
/// The outline of a set of corners: all in one plane, or a solid made of facets.
/// </summary>
/// <remarks>
/// A flat outline carries the distance of its plane from the listener, never negative.
/// </remarks>
type Outline =
    | Flat of distance: float
    | Solid of Facet list

/// <summary>
/// What one triple of corners says of the others.
/// </summary>
type private Reading =
    | Skewed
    | Coplanar of distance: float
    | Bounding of members: int list * outward: Corner * facing: float

module Hull =

    [<Literal>]
    let private PlaneTolerance = 1e-6

    [<Literal>]
    let private ChordTolerance = 1e-5

    /// <summary>
    /// The difference of two corners as a vector.
    /// </summary>
    /// <param name="first">The corner to take from.</param>
    /// <param name="second">The corner taken.</param>
    /// <returns>The vector from the second to the first.</returns>
    let private minus first second =
        { CornerRight = first.CornerRight - second.CornerRight
          CornerFront = first.CornerFront - second.CornerFront
          CornerLift = first.CornerLift - second.CornerLift }

    /// <summary>
    /// The cross product of two vectors.
    /// </summary>
    /// <param name="first">The first vector.</param>
    /// <param name="second">The second vector.</param>
    /// <returns>The vector at right angles to both, by the right-handed rule over right, front and lift.</returns>
    let private crossOf first second =
        { CornerRight = first.CornerFront * second.CornerLift - first.CornerLift * second.CornerFront
          CornerFront = first.CornerLift * second.CornerRight - first.CornerRight * second.CornerLift
          CornerLift = first.CornerRight * second.CornerFront - first.CornerFront * second.CornerRight }

    /// <summary>
    /// The dot product of two vectors, added from right to lift.
    /// </summary>
    /// <param name="first">The first vector.</param>
    /// <param name="second">The second vector.</param>
    /// <returns>The product.</returns>
    let private dotOf first second =
        (first.CornerRight * second.CornerRight + first.CornerFront * second.CornerFront) + first.CornerLift * second.CornerLift

    /// <summary>
    /// A vector divided by a length.
    /// </summary>
    /// <param name="length">The length.</param>
    /// <param name="vector">The vector.</param>
    /// <returns>Each share divided by the length.</returns>
    let private dividedBy length vector =
        { CornerRight = vector.CornerRight / length
          CornerFront = vector.CornerFront / length
          CornerLift = vector.CornerLift / length }

    /// <summary>
    /// The opposite of a vector.
    /// </summary>
    /// <param name="vector">The vector.</param>
    /// <returns>The vector with each share negated.</returns>
    let private negated vector =
        { CornerRight = -vector.CornerRight
          CornerFront = -vector.CornerFront
          CornerLift = -vector.CornerLift }

    /// <summary>
    /// What the triple of corners at three indices says of all the corners.
    /// </summary>
    /// <param name="corners">The corners.</param>
    /// <param name="first">The index of the first corner of the triple.</param>
    /// <param name="second">The index of the second.</param>
    /// <param name="third">The index of the third.</param>
    /// <returns>Skewed when corners lie on both sides of the triple's plane, or when the triple has no plane; Coplanar with the distance of the plane when none lies off it; otherwise Bounding with the corners on the plane, its outward normal and its facing.</returns>
    /// <remarks>
    /// The signed distance of a corner from the plane is found with the cross product of two sides, the dot product and a division by the length of the cross product, from the triple's first corner. A corner within PlaneTolerance (a millionth, the order of the error of a bearing made in degrees) of the plane is on it. The outward normal points away from the corners that are off the plane.
    /// </remarks>
    let private reading corners first second third =
        let origin = (Array.item first corners)
        let normal = crossOf (minus (Array.item second corners) origin) (minus (Array.item third corners) origin)
        let length = sqrt (dotOf normal normal)

        if length = 0.0 then
            Skewed
        else
            let unit = dividedBy length normal
            let sides = corners |> Array.map (fun corner -> dotOf unit (minus corner origin))
            let above = sides |> Array.exists (fun side -> side > PlaneTolerance)
            let below = sides |> Array.exists (fun side -> side < -PlaneTolerance)

            let bounding outward =
                let members =
                    sides |> Array.indexed |> Array.filter (fun (_, side) -> abs side <= PlaneTolerance) |> Array.map fst |> Array.toList

                Bounding(members, outward, dotOf outward origin)

            match above, below with
            | true, true -> Skewed
            | false, false -> Coplanar(abs (dotOf unit origin))
            | _, true -> bounding unit
            | _, false -> bounding (negated unit)

    /// <summary>
    /// The squared distance between two corners.
    /// </summary>
    /// <param name="first">The first corner.</param>
    /// <param name="second">The second corner.</param>
    /// <returns>The sum of the squares of the differences.</returns>
    let private chordOf first second =
        let difference = minus first second
        dotOf difference difference

    /// <summary>
    /// Which side of the line between two corners of a flat face another corner is on.
    /// </summary>
    /// <param name="corners">The corners.</param>
    /// <param name="outward">The outward normal of the face.</param>
    /// <param name="from">The index of the first corner of the line.</param>
    /// <param name="towards">The index of the second corner of the line.</param>
    /// <param name="other">The index of the other corner.</param>
    /// <returns>Positive on one side, negative on the other, with the sign of the face's normal and a cross product.</returns>
    let private sideOf corners outward from towards other =
        let across = crossOf (minus (Array.item towards corners) (Array.item from corners)) (minus (Array.item other corners) (Array.item from corners))
        dotOf outward across

    /// <summary>
    /// The pairs of corners of a convex polygon that are not neighbours, in the order of their indices.
    /// </summary>
    /// <param name="corners">The corners.</param>
    /// <param name="outward">The outward normal of the face.</param>
    /// <param name="polygon">The indices of the polygon's corners, ascending, all on one circle.</param>
    /// <returns>The pairs of indices, lowest first, whose line has corners of the polygon on both sides.</returns>
    /// <remarks>
    /// A pair is a side of the polygon exactly when every other corner is on one side of its line: no angle, no ordering of the corners round the face, only signs.
    /// </remarks>
    let private diagonalsOf corners outward polygon =
        [ for first in polygon do
              for second in polygon |> List.filter (fun candidate -> candidate > first) do
                  let signs = polygon |> List.filter (fun other -> other <> first && other <> second) |> List.map (fun other -> sideOf corners outward first second other > 0.0)

                  if List.contains true signs && List.contains false signs then
                      first, second ]

    /// <summary>
    /// The triangles of a convex polygon of corners on one plane, cut on the shortest diagonal, the lowest pair of indices on a tie, again in each part.
    /// </summary>
    /// <param name="corners">The corners.</param>
    /// <param name="outward">The outward normal of the plane.</param>
    /// <param name="polygon">The indices of the polygon's corners, ascending.</param>
    /// <returns>The triangles as ascending triples of indices.</returns>
    /// <remarks>
    /// Ours, the slice's rule for a face of four or more: a diagonal is shorter than another when its squared length is smaller by more than ChordTolerance (a hundred-thousandth), otherwise they tie and the diagonal of the lower first index, then the lower second index, stands. The two parts of a cut are convex polygons again.
    /// </remarks>
    let rec private triangulated corners outward polygon =
        match polygon with
        | [ first; second; third ] -> [ first, second, third ]
        | _ ->
            let from, towards =
                diagonalsOf corners outward polygon
                |> List.reduce (fun best candidate ->
                    if chordOf (Array.item (fst candidate) corners) (Array.item (snd candidate) corners) < chordOf (Array.item (fst best) corners) (Array.item (snd best) corners) - ChordTolerance then
                        candidate
                    else
                        best)

            let sided positive =
                polygon
                |> List.filter (fun other -> other = from || other = towards || (sideOf corners outward from towards other > 0.0) = positive)

            triangulated corners outward (sided true) @ triangulated corners outward (sided false)

    /// <summary>
    /// The outline of corners.
    /// </summary>
    /// <param name="corners">The corners, in the order of the layout.</param>
    /// <returns>Flat with the distance of the plane when every corner is within a millionth of one plane (and for fewer than three corners, at zero); otherwise Solid with the facets in the order of their indices, each with its facing.</returns>
    /// <remarks>
    /// The facets are the faces of the convex hull, found by trying every triple of corners: a triple makes a face when every other corner is on one side of its plane (within a millionth counts as on it). The corners on one plane make one face, cut by the rule of triangulated when there are four or more. Zero is never a case that is decided by luck: a corner is on a plane, above it or below it by a stated tolerance; a plane whose distance from the listener is a millionth or less counts as passing through the listener (facing at most a millionth).
    /// </remarks>
    let outline corners =
        let count = Array.length corners

        let readings =
            [ for first in 0 .. count - 3 do
                  for second in first + 1 .. count - 2 do
                      for third in second + 1 .. count - 1 -> reading corners first second third ]

        match List.tryPick (fun found -> match found with Coplanar distance -> Some distance | Skewed | Bounding _ -> None) readings with
        | _ when count < 3 -> Flat 0.0
        | Some distance -> Flat distance
        | None ->
            readings
            |> List.choose (fun found -> match found with Bounding(members, outward, facing) -> Some(members, outward, facing) | Skewed | Coplanar _ -> None)
            |> List.distinctBy (fun (members, _, _) -> members)
            |> List.collect (fun (members, outward, facing) ->
                triangulated corners outward members
                |> List.map (fun (first, second, third) ->
                    { FacetFirst = first
                      FacetSecond = second
                      FacetThird = third
                      FacetFacing = facing }))
            |> List.sortBy (fun facet -> facet.FacetFirst, facet.FacetSecond, facet.FacetThird)
            |> Solid
