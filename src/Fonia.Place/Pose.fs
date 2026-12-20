namespace Fonia.Place

/// <summary>
/// Why four numbers are not an orientation.
/// </summary>
type QuaternionFault =
    | ComponentNotFinite of offender: float
    | LengthIsZero
    | LengthFarFromOne of length: float

/// <summary>
/// A unit quaternion, the orientation of a head: it turns the head's own axes (right x, up y, forward minus z) into the world's.
/// </summary>
/// <remarks>
/// Hamilton's product, w first; the rotation is right-handed (a positive turn about the up axis turns the face to the
/// left). The two quaternions q and minus q are the same orientation. The length is one within a few units in the last
/// place; the only maker divides by the length it measured.
/// </remarks>
[<Struct>]
type Quaternion =
    private
        {
            /// The scalar part.
            QuaternionW: float
            /// The part about the right axis.
            QuaternionX: float
            /// The part about the up axis.
            QuaternionY: float
            /// The part about the axis towards the viewer.
            QuaternionZ: float
        }

/// <summary>
/// Where the head is and which way it is turned.
/// </summary>
[<Struct>]
type Pose =
    {
        /// The place of the head in the world.
        Position: Point
        /// The orientation of the head in the world.
        Orientation: Quaternion
    }

/// <summary>
/// Why a listener cannot be written as a pose.
/// </summary>
type PoseFault =
    | ListenerHasNoAxes
    | OrientationRefused of QuaternionFault

module private PoseGeometry =

    /// <summary>
    /// The cross product of two vectors.
    /// </summary>
    /// <param name="first">The first vector.</param>
    /// <param name="second">The second vector.</param>
    /// <returns>The cross product, each component a difference of two products.</returns>
    let cross first second =
        let (ax, ay, az), (bx, by, bz) = first, second
        ay * bz - az * by, az * bx - ax * bz, ax * by - ay * bx

    /// <summary>
    /// The dot product of two vectors.
    /// </summary>
    /// <param name="first">The first vector.</param>
    /// <param name="second">The second vector.</param>
    /// <returns>The sum of the three products, added from the first.</returns>
    let dot first second =
        let (ax, ay, az), (bx, by, bz) = first, second
        ax * bx + ay * by + az * bz

module Quaternion =

    let identity =
        { QuaternionW = 1.0
          QuaternionX = 0.0
          QuaternionY = 0.0
          QuaternionZ = 0.0 }

    /// <summary>
    /// Makes an orientation from four numbers that a host gave, normalising their length when it is near one.
    /// </summary>
    /// <param name="w">The scalar part.</param>
    /// <param name="x">The part about the right axis.</param>
    /// <param name="y">The part about the up axis.</param>
    /// <param name="z">The part about the axis towards the viewer.</param>
    /// <returns>The unit quaternion, or the fault: a component not finite, a length of zero, or a length that differs from one by more than 0.01.</returns>
    let create w x y z =
        match List.tryFind (System.Double.IsFinite >> not) [ w; x; y; z ] with
        | Some offender -> Error(ComponentNotFinite offender)
        | None ->
            let squared = w * w + x * x + y * y + z * z
            let length = sqrt squared

            if length = 0.0 then
                Error LengthIsZero
            elif abs (length - 1.0) > 0.01 then
                Error(LengthFarFromOne length)
            else
                Ok
                    { QuaternionW = w / length
                      QuaternionX = x / length
                      QuaternionY = y / length
                      QuaternionZ = z / length }

    /// <summary>
    /// The four components of an orientation, for matching in place of an accessor.
    /// </summary>
    /// <param name="quaternion">The orientation.</param>
    /// <returns>The scalar part, then the three others.</returns>
    let (|Components|) quaternion =
        struct (quaternion.QuaternionW, quaternion.QuaternionX, quaternion.QuaternionY, quaternion.QuaternionZ)

    /// <summary>
    /// Turns a vector by an orientation.
    /// </summary>
    /// <param name="quaternion">The orientation.</param>
    /// <param name="vx">The first component of the vector.</param>
    /// <param name="vy">The second component of the vector.</param>
    /// <param name="vz">The third component of the vector.</param>
    /// <returns>The turned vector.</returns>
    let rotate quaternion (vx, vy, vz) =
        let (Components(w, x, y, z)) = quaternion
        let u = x, y, z
        let cx, cy, cz = PoseGeometry.cross u (vx, vy, vz)
        let tx, ty, tz = 2.0 * cx, 2.0 * cy, 2.0 * cz
        let rx, ry, rz = PoseGeometry.cross u (tx, ty, tz)
        (vx + w * tx) + rx, (vy + w * ty) + ry, (vz + w * tz) + rz

    /// <summary>
    /// The orientation reached by turning by one and then by the other, the first applied last as in Hamilton's product.
    /// </summary>
    /// <param name="left">The orientation applied second.</param>
    /// <param name="right">The orientation applied first.</param>
    /// <returns>The product, not renormalised.</returns>
    let multiply left right =
        let aw = left.QuaternionW
        let ax = left.QuaternionX
        let ay = left.QuaternionY
        let az = left.QuaternionZ
        let bw = right.QuaternionW
        let bx = right.QuaternionX
        let by = right.QuaternionY
        let bz = right.QuaternionZ
        let w = aw * bw - ax * bx - ay * by - az * bz
        let x = aw * bx + ax * bw + ay * bz - az * by
        let y = aw * by - ax * bz + ay * bw + az * bx
        let z = aw * bz + ax * by - ay * bx + az * bw
        { QuaternionW = w
          QuaternionX = x
          QuaternionY = y
          QuaternionZ = z }

    /// <summary>
    /// The orientation a fraction of the way from one to another along the shortest arc, by the normalised blend.
    /// </summary>
    /// <param name="first">The orientation at a fraction of zero.</param>
    /// <param name="second">The orientation at a fraction of one.</param>
    /// <param name="fraction">The fraction, from zero to one.</param>
    /// <returns>The blend.</returns>
    let between first second fraction =
        let aw = first.QuaternionW
        let ax = first.QuaternionX
        let ay = first.QuaternionY
        let az = first.QuaternionZ
        let bw = second.QuaternionW
        let bx = second.QuaternionX
        let by = second.QuaternionY
        let bz = second.QuaternionZ
        let d = aw * bw + ax * bx + ay * by + az * bz
        let sign = if d < 0.0 then -1.0 else 1.0

        if fraction = 0.0 then
            first
        elif fraction = 1.0 then
            { QuaternionW = sign * bw
              QuaternionX = sign * bx
              QuaternionY = sign * by
              QuaternionZ = sign * bz }
        else
            let k0 = 1.0 - fraction
            let k1 = fraction * sign
            let pw = k0 * aw + k1 * bw
            let px = k0 * ax + k1 * bx
            let py = k0 * ay + k1 * by
            let pz = k0 * az + k1 * bz
            let n = sqrt (pw * pw + px * px + py * py + pz * pz)

            { QuaternionW = pw / n
              QuaternionX = px / n
              QuaternionY = py / n
              QuaternionZ = pz / n }

    /// <summary>
    /// The orientation after a turn about an axis of the world at an angular velocity for a time, from the first-order half-angle form.
    /// </summary>
    /// <param name="ox">The angular velocity about the first world axis, in radians per second.</param>
    /// <param name="oy">The angular velocity about the second world axis, in radians per second.</param>
    /// <param name="oz">The angular velocity about the third world axis, in radians per second.</param>
    /// <param name="seconds">The time of the turn.</param>
    /// <param name="quaternion">The orientation before the turn.</param>
    /// <returns>The turned orientation.</returns>
    let turned (ox, oy, oz) seconds quaternion =
        let k = seconds * 0.5
        let vx = ox * k
        let vy = oy * k
        let vz = oz * k
        let n = sqrt (((1.0 + vx * vx) + vy * vy) + vz * vz)

        let delta =
            { QuaternionW = 1.0 / n
              QuaternionX = vx / n
              QuaternionY = vy / n
              QuaternionZ = vz / n }

        multiply delta quaternion

module Pose =

    /// <summary>
    /// The pose of a head at a place looking along minus z with the top along y, as the default listener of the panner does.
    /// </summary>
    /// <param name="position">The place of the head.</param>
    /// <returns>The pose.</returns>
    let upright position = { Position = position; Orientation = Quaternion.identity }

    /// <summary>
    /// The listener of the panner that a pose describes.
    /// </summary>
    /// <param name="pose">The pose.</param>
    /// <returns>The listener at the pose's position, facing along the turned minus z axis, with the turned y axis as its top.</returns>
    let listener pose =
        let fx, fy, fz = Quaternion.rotate pose.Orientation (0.0, 0.0, -1.0)
        let ux, uy, uz = Quaternion.rotate pose.Orientation (0.0, 1.0, 0.0)

        { ListenerAt = pose.Position
          FacingTowards = Point.saturated fx fy fz
          HeadUpwards = Point.saturated ux uy uz }

    /// <summary>
    /// The pose that a listener of the panner describes.
    /// </summary>
    /// <param name="listener">The listener.</param>
    /// <returns>The pose, or the fault when the listener's facing is zero or parallel to its top.</returns>
    let ofListener listener =
        let (Point.Coordinates(fx, fy, fz)) = listener.FacingTowards
        let (Point.Coordinates(ux, uy, uz)) = listener.HeadUpwards
        let facing = fx, fy, fz
        let upward = ux, uy, uz
        let right = PoseGeometry.cross facing upward
        let facingSquared = PoseGeometry.dot facing facing
        let rightSquared = PoseGeometry.dot right right

        if facingSquared = 0.0 || rightSquared = 0.0 then
            Error ListenerHasNoAxes
        else
            let rightX, rightY, rightZ = right
            let rightLength = sqrt rightSquared
            let rightAxis = rightX / rightLength, rightY / rightLength, rightZ / rightLength
            let frontLength = sqrt facingSquared
            let frontAxis = fx / frontLength, fy / frontLength, fz / frontLength
            let liftAxis = PoseGeometry.cross rightAxis frontAxis
            let rightAxisX, rightAxisY, rightAxisZ = rightAxis
            let liftAxisX, liftAxisY, liftAxisZ = liftAxis
            let frontAxisX, frontAxisY, frontAxisZ = frontAxis
            let m00 = rightAxisX
            let m10 = rightAxisY
            let m20 = rightAxisZ
            let m01 = liftAxisX
            let m11 = liftAxisY
            let m21 = liftAxisZ
            let m02 = -frontAxisX
            let m12 = -frontAxisY
            let m22 = -frontAxisZ
            let trace = (m00 + m11) + m22

            let w, x, y, z =
                match trace > 0.0, m00 > m11 && m00 > m22, m11 > m22 with
                | true, _, _ ->
                    let s = sqrt (trace + 1.0) * 2.0
                    0.25 * s, (m21 - m12) / s, (m02 - m20) / s, (m10 - m01) / s
                | false, true, _ ->
                    let s = sqrt (((1.0 + m00) - m11) - m22) * 2.0
                    (m21 - m12) / s, 0.25 * s, (m01 + m10) / s, (m02 + m20) / s
                | false, false, true ->
                    let s = sqrt (((1.0 + m11) - m00) - m22) * 2.0
                    (m02 - m20) / s, (m01 + m10) / s, 0.25 * s, (m12 + m21) / s
                | false, false, false ->
                    let s = sqrt (((1.0 + m22) - m00) - m11) * 2.0
                    (m10 - m01) / s, (m02 + m20) / s, (m12 + m21) / s, 0.25 * s

            match Quaternion.create w x y z with
            | Ok orientation -> Ok { Position = listener.ListenerAt; Orientation = orientation }
            | Error fault -> Error(OrientationRefused fault)
