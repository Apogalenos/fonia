namespace Fonia.Place

[<Measure>]
type degree

/// <summary>
/// Why three numbers are not a point of the space.
/// </summary>
type PointFault = CoordinateOutsideRange of coordinate: float

/// <summary>
/// A point, or a vector, of the space: three finite coordinates of magnitude at most 1e60.
/// </summary>
/// <remarks>
/// The bound keeps every square and every cross product of the geometry below the largest double; a vector shorter than
/// about 1e-150 reads as the zero vector, its square being lost.
/// </remarks>
[<Struct>]
type Point =
    private
        {
            /// The coordinate to the right of the origin when facing the negative third axis.
            CoordinateX: float
            /// The coordinate upwards.
            CoordinateY: float
            /// The coordinate towards the viewer.
            CoordinateZ: float
        }

/// <summary>
/// Where the listener stands and which way the head is turned.
/// </summary>
type Listener =
    {
        /// Where the listener stands.
        ListenerAt: Point
        /// The direction the listener faces.
        FacingTowards: Point
        /// The direction of the top of the listener's head.
        HeadUpwards: Point
    }

/// <summary>
/// The unit direction of a source in the listener's own axes: to the right, to the front and upwards.
/// </summary>
type Sight =
    {
        /// The share of the direction to the right of the listener.
        SightRight: float
        /// The share of the direction in front of the listener.
        SightFront: float
        /// The share of the direction above the listener.
        SightLift: float
    }

/// <summary>
/// What the listener makes of the place of a source.
/// </summary>
type Aspect =
    | Unplaced
    | Overhead
    | Underfoot
    | Sighted of Sight

module Point =

    /// <summary>
    /// Makes a point.
    /// </summary>
    /// <param name="x">The first coordinate.</param>
    /// <param name="y">The second coordinate.</param>
    /// <param name="z">The third coordinate.</param>
    /// <returns>The point, or the first coordinate out of range.</returns>
    let create x y z =
        let inRange coordinate = abs coordinate <= 1e60

        match List.tryFind (inRange >> not) [ x; y; z ] with
        | Some refused -> Error(CoordinateOutsideRange refused)
        | None ->
            Ok
                { CoordinateX = x + 0.0
                  CoordinateY = y + 0.0
                  CoordinateZ = z + 0.0 }

    /// <summary>
    /// Makes a point from three finite coordinates, holding each within the range of a point.
    /// </summary>
    /// <param name="x">The first coordinate, finite.</param>
    /// <param name="y">The second coordinate, finite.</param>
    /// <param name="z">The third coordinate, finite.</param>
    /// <returns>The point, each coordinate held between minus and plus 1e60.</returns>
    /// <remarks>
    /// For results of arithmetic on points already made (a rotated unit axis, a position moved by a bounded velocity),
    /// which cannot leave the range except by rounding at its very edge; a caller that holds numbers from outside uses create.
    /// </remarks>
    let saturated x y z =
        let held coordinate = max -1e60 (min 1e60 coordinate) + 0.0

        { CoordinateX = held x
          CoordinateY = held y
          CoordinateZ = held z }

    /// <summary>
    /// The coordinates of a point, for matching in place of an accessor.
    /// </summary>
    /// <param name="point">The point.</param>
    /// <returns>The three coordinates.</returns>
    let (|Coordinates|) point = point.CoordinateX, point.CoordinateY, point.CoordinateZ

    /// <summary>
    /// The coordinates of a point as a struct tuple, for a path that must not allocate.
    /// </summary>
    /// <param name="point">The point.</param>
    /// <returns>The three coordinates.</returns>
    let (|Axes|) point =
        struct (point.CoordinateX, point.CoordinateY, point.CoordinateZ)

module Direction =

    /// <summary>
    /// The coordinates of a point as a vector.
    /// </summary>
    /// <param name="point">The point.</param>
    /// <returns>The three coordinates.</returns>
    let private vectorOf point =
        let (Point.Coordinates(x, y, z)) = point
        x, y, z

    /// <summary>
    /// The vector from one point to another.
    /// </summary>
    /// <param name="ending">The point the vector ends at.</param>
    /// <param name="starting">The point the vector starts from.</param>
    /// <returns>The three differences.</returns>
    let private difference ending starting =
        let (ax, ay, az), (bx, by, bz) = vectorOf ending, vectorOf starting
        ax - bx, ay - by, az - bz

    /// <summary>
    /// The cross product of two vectors.
    /// </summary>
    /// <param name="first">The first vector.</param>
    /// <param name="second">The second vector.</param>
    /// <returns>The cross product, each component a difference of two products.</returns>
    let private cross first second =
        let (ax, ay, az), (bx, by, bz) = first, second
        ay * bz - az * by, az * bx - ax * bz, ax * by - ay * bx

    /// <summary>
    /// The dot product of two vectors.
    /// </summary>
    /// <param name="first">The first vector.</param>
    /// <param name="second">The second vector.</param>
    /// <returns>The sum of the three products, added from the first.</returns>
    let private dot first second =
        let (ax, ay, az), (bx, by, bz) = first, second
        ax * bx + ay * by + az * bz

    /// <summary>
    /// A vector divided by a length, component by component.
    /// </summary>
    /// <param name="length">The length.</param>
    /// <param name="vector">The vector.</param>
    /// <returns>The three quotients.</returns>
    let private divided length vector =
        let x, y, z = vector
        x / length, y / length, z / length

    /// <summary>
    /// What a listener makes of the place of a source.
    /// </summary>
    /// <param name="listener">The listener.</param>
    /// <param name="source">The source's place.</param>
    /// <returns>The aspect of the source.</returns>
    /// <remarks>
    /// Web Audio API, section 6.2 (https://webaudio.github.io/web-audio-api/): the source's direction is projected on the
    /// plane orthogonal to the listener's up (right x forward), its angle from forward is re-referenced and folded. Here
    /// the direction is taken in the listener's own axes (right, front, and up as right x front), the three dot products
    /// are the shares of a unit direction, and no angle is made: the azimuth is atan2 of the right and front shares and the
    /// elevation is the arcsine of the lift share; the panner needs neither (Panner). A source at the listener, or a
    /// listener whose facing is zero or parallel to its up, has no place (the specification gives azimuth and elevation 0);
    /// the projected direction is the zero vector, a source straight above or below, exactly when both horizontal shares
    /// are zero (PITFALLS T-006): no band of tolerance.
    /// </remarks>
    let aspect listener source =
        let direction = difference source listener.ListenerAt
        let right = cross (vectorOf listener.FacingTowards) (vectorOf listener.HeadUpwards)

        if dot direction direction = 0.0 || dot right right = 0.0 then
            Unplaced
        else
            let rightAxis = divided (sqrt (dot right right)) right
            let facing = vectorOf listener.FacingTowards
            let frontAxis = divided (sqrt (dot facing facing)) facing
            let liftAxis = cross rightAxis frontAxis
            let toRight, toFront, toLift = dot direction rightAxis, dot direction frontAxis, dot direction liftAxis
            let size = sqrt (toRight * toRight + toFront * toFront + toLift * toLift)
            let sight = { SightRight = toRight / size; SightFront = toFront / size; SightLift = toLift / size }

            match sight with
            | sight when sight.SightRight <> 0.0 || sight.SightFront <> 0.0 -> Sighted sight
            | sight when sight.SightLift > 0.0 -> Overhead
            | sight when sight.SightLift < 0.0 -> Underfoot
            | _ -> Unplaced
