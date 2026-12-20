namespace Fonia.Place

open Fonia.Kernels

/// <summary>
/// Why three numbers, or two angles, are not a direction.
/// </summary>
type BearingFault =
    | ShareNotFinite of share: float
    | NoLength
    | AzimuthOutsideRange of azimuth: float
    | ElevationOutsideRange of elevation: float

/// <summary>
/// The direction of a loudspeaker: a unit vector in the listener's own axes, to the right, to the front and upwards.
/// </summary>
type Bearing =
    private
        {
            /// The share of the direction to the right of the listener.
            BearingRight: float
            /// The share of the direction in front of the listener.
            BearingFront: float
            /// The share of the direction above the listener.
            BearingLift: float
        }

/// <summary>
/// One output channel of a device.
/// </summary>
type Channel =
    | Loudspeaker of Bearing
    | LowFrequency
    | NoStatedPlace

/// <summary>
/// One output channel of a device, as a host states it in degrees.
/// </summary>
type DegreeChannel =
    | LoudspeakerAt of azimuth: float<degree> * elevation: float<degree>
    | LowFrequencyChannel
    | PlaceNotStated

/// <summary>
/// Why a list of channels is no layout of loudspeakers.
/// </summary>
type LayoutFault =
    | NoChannels
    | NoLoudspeaker
    | LoudspeakersCoincide of first: int * second: int
    | LoudspeakersShareAGreatCircle of channels: int list
    | ListenerNotEnclosed of nearest: float
    | FaceCannotBeInverted of channels: int list * determinant: float
    | BearingRefused of channel: int * fault: BearingFault

/// <summary>
/// One loudspeaker of a ring, with the channel that feeds it.
/// </summary>
type Seat =
    private
        {
            /// The channel of the loudspeaker.
            SeatChannel: int
            /// The direction of the loudspeaker in the horizontal plane.
            SeatAt: Planar
        }

/// <summary>
/// The loudspeakers of a plane in the order round the listener, and the bases and gaps between neighbours.
/// </summary>
type Ring =
    private
        {
            /// The loudspeakers counter-clockwise from the front.
            RingSeats: Seat array
            /// The bases of the neighbouring pairs that are less than half a turn apart, in ring order.
            RingBases: Base list
            /// The gaps between neighbours that are half a turn or more apart, in ring order.
            RingGaps: Gap list
            /// For each channel from zero to the greatest of a seat, whether a seat has it; made with the ring, which never changes.
            RingSeated: bool array
            /// One over the number of seats, the share of the power a source with no horizontal direction gives each seat; made with the ring.
            RingShare: float
        }

/// <summary>
/// The loudspeakers of a layout with height, with the faces of their hull and what is shared with an imagined loudspeaker below.
/// </summary>
/// <remarks>
/// ADR-0017 rules 4 and 7: the bases of the faces are triplets made once with the layout. When the loudspeakers do not surround the listener (nothing below), an imagined loudspeaker at the nadir closes the hull and its signal goes to the loudspeakers of the faces it closes, whose channels are the neighbours kept here.
/// </remarks>
type Solid =
    private
        {
            /// The channel of each loudspeaker, in the order of the layout.
            SolidChannels: int array
            /// The bases of the faces in the order of their corners; the imagined loudspeaker's channel is minus one.
            SolidFaces: Base array
            /// The channels of the loudspeakers of the faces the imagined loudspeaker closes, ascending; none when nothing is imagined.
            SolidImagined: int array
        }

/// <summary>
/// What the loudspeakers of a layout cover.
/// </summary>
/// <remarks>
/// A struct union, so that the renderer, which asks which case it has for every channel of every voice at every frame, reads a tag and does not make a type test for each case it is not.
/// </remarks>
[<Struct>]
type Coverage =
    private
    | SoleLoudspeaker of channel: int
    | Around of ring: Ring
    | Enclosing of solid: Solid

/// <summary>
/// The channels of loudspeakers a device reports, with what is needed to place a sound on them, made once.
/// </summary>
type Arrangement =
    private
        {
            /// The channels in the device's order.
            ArrangementChannels: Channel list
            /// What the loudspeakers cover.
            ArrangementCoverage: Coverage
        }

/// <summary>
/// The layout of a device's output: loudspeakers, or headphones.
/// </summary>
/// <remarks>
/// ADR-0017 rule 3 and ADR-0005 addition A: a layout is a value the device reports; the engine has no list of layouts.
/// Headphones are a case that this component only names: the head renderer is another component's.
/// </remarks>
type Layout =
    | Loudspeakers of Arrangement
    | Headphones

module Bearing =

    /// <summary>
    /// The cosine of an angle in degrees, negative when its folded angle is negative.
    /// </summary>
    /// <param name="folded">The folded angle in degrees.</param>
    /// <param name="value">The magnitude of the cosine.</param>
    /// <returns>The cosine of the angle.</returns>
    let private signedCosine folded value = if folded < 0.0 then -value else value

    /// <summary>
    /// The sine of an angle in degrees by the engine's own kernel in turns.
    /// </summary>
    /// <param name="degrees">The angle in degrees.</param>
    /// <returns>The sine of the angle.</returns>
    let private sineOf degrees =
        let reduced = degrees - 360.0 * float (int64 (degrees / 360.0))

        let folded =
            if reduced > 270.0 then reduced - 360.0
            elif reduced > 90.0 then 180.0 - reduced
            elif reduced < -270.0 then reduced + 360.0
            elif reduced < -90.0 then -180.0 - reduced
            else reduced

        if abs folded <= 45.0 then
            float (Horner.odd Sine.turns.OddNumbers (float32 (folded / 360.0)))
        else
            signedCosine folded (float (Horner.even Cosine.turns.EvenNumbers (float32 ((90.0 - abs folded) / 360.0))))

    /// <summary>
    /// The cosine of an angle in degrees by the engine's own kernel in turns.
    /// </summary>
    /// <param name="degrees">The angle in degrees.</param>
    /// <returns>The cosine of the angle.</returns>
    let private cosineOf degrees = sineOf (degrees + 90.0)

    /// <summary>
    /// Makes a bearing from three shares of a direction.
    /// </summary>
    /// <param name="right">The share to the right of the listener.</param>
    /// <param name="front">The share in front of the listener.</param>
    /// <param name="lift">The share above the listener.</param>
    /// <returns>The unit bearing, or why the numbers are no direction.</returns>
    let ofShares right front lift =
        match List.tryFind (System.Double.IsFinite >> not) [ right; front; lift ] with
        | Some value -> Error(ShareNotFinite value)
        | None ->
            let m = max (max (abs right) (abs front)) (abs lift)

            if m = 0.0 then
                Error NoLength
            else
                let a = right / m
                let b = front / m
                let c = lift / m
                let size = sqrt (a * a + b * b + c * c)

                Ok
                    { BearingRight = a / size + 0.0
                      BearingFront = b / size + 0.0
                      BearingLift = c / size + 0.0 }

    /// <summary>
    /// Makes a bearing from a point seen from a listener at the origin facing the negative third axis.
    /// </summary>
    /// <param name="point">The point.</param>
    /// <returns>The unit bearing, or why the point is no direction.</returns>
    let ofPoint point =
        let (Point.Coordinates(x, y, z)) = point
        ofShares x (-z) y

    /// <summary>
    /// Makes a bearing from an azimuth and an elevation.
    /// </summary>
    /// <param name="azimuth">The azimuth, positive to the left of the listener (ITU-R BS.2051), zero in front.</param>
    /// <param name="elevation">The elevation, positive upwards, from minus ninety to ninety.</param>
    /// <returns>The unit bearing, or what is out of range.</returns>
    /// <remarks>
    /// The sine and cosine come from the engine's own kernels in turns (Sine.turns and Cosine.turns), not from the platform, so
    /// that a layout made on any target has the same bits; the result is made a unit vector once, in double.
    /// </remarks>
    let ofDegrees azimuth elevation =
        let azimuthDegrees = azimuth / 1.0<degree>
        let elevationDegrees = elevation / 1.0<degree>

        if not (System.Double.IsFinite azimuthDegrees) || abs azimuthDegrees > 1e6 then
            Error(AzimuthOutsideRange azimuthDegrees)
        elif not (System.Double.IsFinite elevationDegrees) || abs elevationDegrees > 90.0 then
            Error(ElevationOutsideRange elevationDegrees)
        else
            let elevationCosine = cosineOf elevationDegrees
            let right = -(elevationCosine * sineOf azimuthDegrees)
            let front = elevationCosine * cosineOf azimuthDegrees
            let lift = sineOf elevationDegrees
            ofShares right front lift

    /// <summary>
    /// The three shares of a bearing, for matching in place of an accessor.
    /// </summary>
    /// <param name="bearing">The bearing.</param>
    /// <returns>The share to the right, in front and above.</returns>
    let (|Shares|) bearing = bearing.BearingRight, bearing.BearingFront, bearing.BearingLift

module Layout =

    /// <summary>
    /// The loudspeakers among the channels, with their channel indices and bearings.
    /// </summary>
    /// <param name="channels">The channels in the device's order.</param>
    /// <returns>The channel index and bearing of every loudspeaker, in channel order.</returns>
    let private loudspeakerEntries channels =
        channels
        |> List.mapi (fun index channel -> index, channel)
        |> List.choose (fun (index, channel) ->
            match channel with
            | Loudspeaker bearing -> Some(index, bearing)
            | LowFrequency
            | NoStatedPlace -> None)

    /// <summary>
    /// Whether two bearings are closer than the tolerance of the coincidence check.
    /// </summary>
    /// <param name="first">The first bearing.</param>
    /// <param name="second">The second bearing.</param>
    /// <returns>True when their squared distance is at most 1e-12.</returns>
    let private tooClose first second =
        let dr = first.BearingRight - second.BearingRight
        let df = first.BearingFront - second.BearingFront
        let dl = first.BearingLift - second.BearingLift
        dr * dr + df * df + dl * dl <= 1e-12

    /// <summary>
    /// The first pair of loudspeakers that coincide, scanning the first and then the second channel.
    /// </summary>
    /// <param name="entries">The loudspeakers with their channel indices, in channel order.</param>
    /// <returns>The channel indices of the first coincident pair, or nothing.</returns>
    [<TailCall>]
    let rec private firstCoincidence entries =
        match entries with
        | [] -> None
        | (firstChannel, firstBearing) :: rest ->
            match rest |> List.tryPick (fun (secondChannel, secondBearing) -> if tooClose firstBearing secondBearing then Some secondChannel else None) with
            | Some secondChannel -> Some(firstChannel, secondChannel)
            | None -> firstCoincidence rest

    /// <summary>
    /// The first loudspeaker that is raised out of the horizontal plane.
    /// </summary>
    /// <param name="entries">The loudspeakers with their channel indices, in channel order.</param>
    /// <returns>The channel index and lift of the first raised loudspeaker, or nothing.</returns>
    let private outOfPlane entries =
        entries
        |> List.tryPick (fun (channel, bearing) -> if bearing.BearingLift <> 0.0 then Some(channel, bearing.BearingLift) else None)

    /// <summary>
    /// The planar coordinates of a bearing in the horizontal plane.
    /// </summary>
    /// <param name="bearing">The bearing.</param>
    /// <returns>The direction in the plane of the front and left axes.</returns>
    let private planarOf bearing =
        { PlanarFront = bearing.BearingFront
          PlanarLeft = (-bearing.BearingRight) + 0.0 }

    /// <summary>
    /// The half turn of the ring order a planar direction stands in.
    /// </summary>
    /// <param name="seat">The seat.</param>
    /// <returns>Zero for the half from the front through the left, one for the other half.</returns>
    let private halfOf seat =
        let planar = seat.SeatAt
        if planar.PlanarLeft > 0.0 || (planar.PlanarLeft = 0.0 && planar.PlanarFront > 0.0) then 0 else 1

    /// <summary>
    /// Compares two planar directions within one half of the ring order.
    /// </summary>
    /// <param name="first">The first planar direction.</param>
    /// <param name="second">The second planar direction.</param>
    /// <returns>-1 when the first comes first, 1 when the second comes first, and zero when they are parallel.</returns>
    let private compareByCross first second =
        let cross = first.PlanarFront * second.PlanarLeft - first.PlanarLeft * second.PlanarFront
        if cross > 0.0 then -1
        elif cross < 0.0 then 1
        else 0

    /// <summary>
    /// Compares two seats in counter-clockwise order from the front.
    /// </summary>
    /// <param name="first">The first seat.</param>
    /// <param name="second">The second seat.</param>
    /// <returns>-1 when the first comes first, 1 when the second comes first, and zero when they are equal.</returns>
    let private compareSeats first second =
        let firstHalf = halfOf first
        let secondHalf = halfOf second
        if firstHalf <> secondHalf then compare firstHalf secondHalf else compareByCross first.SeatAt second.SeatAt

    /// <summary>
    /// The ring of the loudspeakers of two or more in the horizontal plane, with the bases and gaps between neighbours.
    /// </summary>
    /// <param name="entries">The loudspeakers with their channel indices and bearings, in channel order.</param>
    /// <returns>The loudspeakers counter-clockwise from the front, the bases of the neighbours less than half a turn apart and the gaps of the others, in ring order.</returns>
    let private ringOf entries =
        let seats =
            entries
            |> List.map (fun (channel, bearing) -> { SeatChannel = channel; SeatAt = planarOf bearing })
            |> List.sortWith compareSeats
            |> List.toArray

        let count = Array.length seats

        let bases, gaps =
            [ 0 .. count - 1 ]
            |> List.fold
                (fun (bases, gaps) index ->
                    let first, second = seats[index], seats[(index + 1) % count]

                    match Base.pair first.SeatChannel first.SeatAt second.SeatChannel second.SeatAt with
                    | Ok spanned -> spanned :: bases, gaps
                    | Error(BaseIsSingular _) -> bases, Gap.across first.SeatChannel first.SeatAt second.SeatChannel second.SeatAt :: gaps)
                ([], [])

        let seated = Array.init (1 + (seats |> Array.map _.SeatChannel |> Array.max)) (fun channel -> seats |> Array.exists (fun seat -> seat.SeatChannel = channel))

        { RingSeats = seats
          RingBases = List.rev bases
          RingGaps = List.rev gaps
          RingSeated = seated
          RingShare = 1.0 / float count }

    /// <summary>
    /// The corner of a bearing for the hull.
    /// </summary>
    /// <param name="bearing">The bearing.</param>
    /// <returns>Its three shares as a corner.</returns>
    let private cornerOf bearing =
        { CornerRight = bearing.BearingRight
          CornerFront = bearing.BearingFront
          CornerLift = bearing.BearingLift }

    let private nadir =
        { CornerRight = 0.0
          CornerFront = 0.0
          CornerLift = -1.0 }

    /// <summary>
    /// The facets of an outline that has the listener strictly inside.
    /// </summary>
    /// <param name="outline">The outline.</param>
    /// <returns>The facets when the outline is solid and every facet faces the listener by more than a millionth, else nothing.</returns>
    let private surrounding outline =
        match outline with
        | Solid facets when List.forall (fun facet -> facet.FacetFacing > 1e-6) facets -> Some facets
        | Solid _
        | Flat _ -> None

    /// <summary>
    /// How near to passing through the listener the outline's faces are.
    /// </summary>
    /// <param name="outline">The outline.</param>
    /// <returns>The distance of the plane of a flat outline, or the least facing of a solid.</returns>
    let private nearestFacing outline =
        match outline with
        | Flat distance -> distance
        | Solid facets -> facets |> List.map _.FacetFacing |> List.min

    /// <summary>
    /// The facets that close the listener in, with the imagined loudspeaker below when the loudspeakers alone do not.
    /// </summary>
    /// <param name="corners">The corners of the loudspeakers, in the order of the layout.</param>
    /// <returns>The facets and whether the nadir was added as a last corner; or why not: nearly one circle through the listener, or the least facing of the hull that was tried.</returns>
    /// <remarks>
    /// ADR-0017 rule 7 in the form of Zotter and Frank, "Ambisonics", 2019, section 3.3: one imagined loudspeaker straight down. It is added only when the loudspeakers alone leave the listener on a face's plane or outside, and not where a loudspeaker already stands. If the hull with it still does not enclose the listener, the layout is refused: this library has no rule for an arrangement open to the side. A flat outline whose plane is within a millionth of the listener is one great circle.
    /// </remarks>
    let private closure corners =
        match Hull.outline corners with
        | Flat distance when distance <= 1e-6 -> Error None
        | outline ->
            match surrounding outline with
            | Some facets -> Ok(facets, false)
            | None ->
                let standsAtNadir =
                    corners
                    |> Array.exists (fun corner ->
                        let r, f, l = corner.CornerRight - nadir.CornerRight, corner.CornerFront - nadir.CornerFront, corner.CornerLift - nadir.CornerLift
                        r * r + f * f + l * l <= 1e-12)

                let imagined = Hull.outline (Array.append corners [| nadir |])

                match standsAtNadir, surrounding imagined with
                | false, Some facets -> Ok(facets, true)
                | true, _ -> Error(Some(nearestFacing outline))
                | false, None -> Error(Some(nearestFacing imagined))

    /// <summary>
    /// The solid of loudspeakers not all in the horizontal plane.
    /// </summary>
    /// <param name="entries">The loudspeakers with their channel indices and bearings, in channel order, two or more.</param>
    /// <returns>The solid, or why the loudspeakers have none.</returns>
    let private solidOf entries =
        let corners = entries |> List.map (snd >> cornerOf) |> List.toArray
        let channels = entries |> List.map fst |> List.toArray
        let count = Array.length corners
        let channelOf index = if index < count then channels[index] else -1
        let cornerAt index = if index < count then corners[index] else nadir

        match closure corners with
        | Error None -> Error(LoudspeakersShareAGreatCircle(Array.toList channels))
        | Error(Some nearest) -> Error(ListenerNotEnclosed nearest)
        | Ok(facets, imagined) ->
            let made =
                facets
                |> List.fold
                    (fun collected facet ->
                        collected
                        |> Result.bind (fun bases ->
                            let a, b, c = facet.FacetFirst, facet.FacetSecond, facet.FacetThird

                            match Base.triplet (channelOf a) (cornerAt a) (channelOf b) (cornerAt b) (channelOf c) (cornerAt c) with
                            | Ok spanned -> Ok(spanned :: bases)
                            | Error(BaseIsSingular determinant) -> Error(FaceCannotBeInverted([ channelOf a; channelOf b; channelOf c ], determinant))))
                    (Ok [])

            made
            |> Result.map (fun reversed ->
                let neighbours =
                    if imagined then
                        facets
                        |> List.filter (fun facet -> facet.FacetThird = count)
                        |> List.collect (fun facet -> [ facet.FacetFirst; facet.FacetSecond ])
                        |> List.distinct
                        |> List.sort
                        |> List.map channelOf
                    else
                        []

                { SolidChannels = channels
                  SolidFaces = reversed |> List.rev |> List.toArray
                  SolidImagined = List.toArray neighbours })

    /// <summary>
    /// Makes a layout of loudspeakers from the channels of a device.
    /// </summary>
    /// <param name="channels">The channels in the device's order.</param>
    /// <returns>The layout, or why the channels are no layout of loudspeakers.</returns>
    /// <remarks>
    /// Loudspeakers all in the listener's horizontal plane (a lift of exactly zero) make a ring of pairs and gaps; any other layout of two or more loudspeakers makes a solid whose faces are the triplets of the convex hull of their directions, with an imagined loudspeaker straight down when they do not surround the listener, or is refused: all on one great circle that is not the horizon (LoudspeakersShareAGreatCircle, which includes two loudspeakers), the listener not enclosed even with the imagined one (ListenerNotEnclosed), or a face whose determinant is a millionth or less (FaceCannotBeInverted). Two loudspeakers whose bearings are closer than 1e-6 coincide. A pair of neighbouring loudspeakers makes a base when the sine of the angle between them, counter-clockwise, is above 1e-6 (less than half a turn apart), and a gap otherwise (half a turn or more). The standard layouts of the systems are values made by this maker in StandardLayout: one channel; stereo at 30 degrees either side (ITU-R BS.775-3, BS.2051-1); four loudspeakers 90 degrees apart at 45 and 135 (Core Audio states the 90 degrees, the placement is ours); 5.1 with the surround pair at 110 degrees (BS.775-3; Windows and Core Audio give one order, L R C LFE Ls Rs); 7.1 in the order of Core Audio's MPEG 7.1 C (L R C LFE, side pair at 90, rear pair at 135) and in the order of the Windows channel mask (L R C LFE, rear pair at 135, then side pair at 90); the side and rear angles are within the ranges of BS.2051-1 and which names are side and which rear is not verified.
    /// </remarks>
    let loudspeakers channels =
        let entries = loudspeakerEntries channels

        match channels, entries with
        | [], _ -> Error NoChannels
        | _, [] -> Error NoLoudspeaker
        | _, [ (channel, _) ] -> Ok(Loudspeakers { ArrangementChannels = channels; ArrangementCoverage = SoleLoudspeaker channel })
        | _, _ ->
            match firstCoincidence entries, outOfPlane entries with
            | Some(first, second), _ -> Error(LoudspeakersCoincide(first, second))
            | None, Some _ ->
                solidOf entries
                |> Result.map (fun solid -> Loudspeakers { ArrangementChannels = channels; ArrangementCoverage = Enclosing solid })
            | None, None -> Ok(Loudspeakers { ArrangementChannels = channels; ArrangementCoverage = Around(ringOf entries) })

    /// <summary>
    /// Makes a layout of loudspeakers from the channels a host states in degrees.
    /// </summary>
    /// <param name="channels">The channels in the device's order.</param>
    /// <returns>The layout, or why the channels are no layout of loudspeakers.</returns>
    let ofDegrees channels =
        channels
        |> List.indexed
        |> List.fold
            (fun made (index, channel) ->
                match made with
                | Error fault -> Error fault
                | Ok collected ->
                    match channel with
                    | LoudspeakerAt(azimuth, elevation) ->
                        match Bearing.ofDegrees azimuth elevation with
                        | Ok bearing -> Ok(Loudspeaker bearing :: collected)
                        | Error fault -> Error(BearingRefused(index, fault))
                    | LowFrequencyChannel -> Ok(LowFrequency :: collected)
                    | PlaceNotStated -> Ok(NoStatedPlace :: collected))
            (Ok [])
        |> Result.map List.rev
        |> Result.bind loudspeakers

    /// <summary>
    /// The number of channels of a layout.
    /// </summary>
    /// <param name="layout">The layout.</param>
    /// <returns>The length of the channel list of loudspeakers, every channel counted whatever its kind; two for headphones.</returns>
    let channelCount layout =
        match layout with
        | Loudspeakers arrangement -> List.length arrangement.ArrangementChannels
        | Headphones -> 2

module Arrangement =

    /// <summary>
    /// The channels of an arrangement, for matching in place of an accessor.
    /// </summary>
    /// <param name="arrangement">The arrangement.</param>
    /// <returns>The channels in the device's order.</returns>
    let (|Channels|) arrangement = arrangement.ArrangementChannels

    /// <summary>
    /// The faces of an arrangement of loudspeakers with height.
    /// </summary>
    /// <param name="arrangement">The arrangement.</param>
    /// <returns>The channels of each face, in the order of their corners, the imagined loudspeaker's as minus one; none for loudspeakers in the horizontal plane.</returns>
    let faces arrangement =
        match arrangement.ArrangementCoverage with
        | Enclosing solid ->
            solid.SolidFaces
            |> Array.map (fun face ->
                let channels = Base.channels face
                channels[0], channels[1], channels[2])
            |> Array.toList
        | SoleLoudspeaker _
        | Around _ -> []

    /// <summary>
    /// The loudspeakers an imagined loudspeaker below shares its signal with.
    /// </summary>
    /// <param name="arrangement">The arrangement.</param>
    /// <returns>The channels of the loudspeakers of the faces the imagined loudspeaker closes, ascending; none when nothing is imagined.</returns>
    let imagined arrangement =
        match arrangement.ArrangementCoverage with
        | Enclosing solid -> Array.toList solid.SolidImagined
        | SoleLoudspeaker _
        | Around _ -> []

module StandardLayout =

    /// <summary>
    /// A loudspeaker at an azimuth in the horizontal plane.
    /// </summary>
    /// <param name="azimuth">The azimuth in degrees, positive to the left.</param>
    /// <returns>The channel.</returns>
    let private at azimuth = LoudspeakerAt(azimuth * 1.0<degree>, 0.0<degree>)

    /// <summary>
    /// A loudspeaker thirty degrees above the horizontal plane at an azimuth.
    /// </summary>
    /// <param name="azimuth">The azimuth in degrees, positive to the left.</param>
    /// <returns>The channel.</returns>
    let private top azimuth = LoudspeakerAt(azimuth * 1.0<degree>, 30.0<degree>)

    let mono = Layout.ofDegrees [ at 0.0 ]

    let stereo = Layout.ofDegrees [ at 30.0; at -30.0 ]

    let quadraphonic = Layout.ofDegrees [ at 45.0; at -45.0; at 135.0; at -135.0 ]

    let fivePointOne =
        Layout.ofDegrees [ at 30.0; at -30.0; at 0.0; LowFrequencyChannel; at 110.0; at -110.0 ]

    let sevenPointOneCoreAudio =
        Layout.ofDegrees [ at 30.0; at -30.0; at 0.0; LowFrequencyChannel; at 90.0; at -90.0; at 135.0; at -135.0 ]

    let sevenPointOneWindows =
        Layout.ofDegrees [ at 30.0; at -30.0; at 0.0; LowFrequencyChannel; at 135.0; at -135.0; at 90.0; at -90.0 ]

    let fivePointOneTwo =
        Layout.ofDegrees [ at 30.0; at -30.0; at 0.0; LowFrequencyChannel; at 110.0; at -110.0; top 30.0; top -30.0 ]

    let fivePointOneFour =
        Layout.ofDegrees [ at 30.0; at -30.0; at 0.0; LowFrequencyChannel; at 110.0; at -110.0; top 30.0; top -30.0; top 110.0; top -110.0 ]

    let sevenPointOneFour =
        Layout.ofDegrees [ at 30.0; at -30.0; at 0.0; LowFrequencyChannel; at 135.0; at -135.0; at 90.0; at -90.0; top 45.0; top -45.0; top 135.0; top -135.0 ]
