namespace Fonia.Place

/// <summary>
/// What a direction makes of a loudspeaker ring: the two loudspeakers that sound, their unscaled shares, the horizontal share of the direction and the sum of the powers.
/// </summary>
/// <remarks>
/// A value of a few numbers with no array behind it, so that a renderer can ask for a gain of a channel at each sample and allocate nothing. A single loudspeaker has no aim: its gain is one for every direction.
/// </remarks>
[<Struct>]
type Aim =
    {
        /// The channel of the first loudspeaker that sounds.
        AimFirst: int
        /// Its gain before the power blend, from zero to one.
        AimFirstGain: float
        /// The channel of the second loudspeaker that sounds, or minus one when only the first does.
        AimSecond: int
        /// Its gain before the power blend.
        AimSecondGain: float
        /// The horizontal share of the direction, from zero to one.
        AimRho: float
        /// The sum over the loudspeakers of the blended powers, in the order of the ring.
        AimTotal: float
        /// The channel of the third loudspeaker that sounds, or minus one when there is none.
        AimThird: int
        /// Its gain before the power blend.
        AimThirdGain: float
        /// The share of the signal of an imagined loudspeaker, zero when none is imagined.
        AimShare: float
    }

module Projection =

    /// <summary>
    /// The horizontal direction of a source and its share in the plane.
    /// </summary>
    /// <param name="aspect">What the listener makes of the place of the source.</param>
    /// <returns>The planar direction and the share of the source in the plane, from zero to one.</returns>
    let private horizontal aspect =
        let forward = { PlanarFront = 1.0; PlanarLeft = 0.0 }

        match aspect with
        | Unplaced -> forward, 1.0
        | Overhead
        | Underfoot -> forward, 0.0
        | Sighted sight ->
            let largest = max (abs sight.SightRight) (abs sight.SightFront)

            if largest = 0.0 then
                forward, 0.0
            else
                let lift = min 1.0 (abs sight.SightLift)
                let rho = sqrt ((1.0 - lift) * (1.0 + lift))
                let hf = sight.SightFront / largest
                let hl = (-sight.SightRight) / largest + 0.0
                let len = sqrt (hf * hf + hl * hl)
                { PlanarFront = hf / len; PlanarLeft = hl / len }, rho

    /// <summary>
    /// The normalised gains of an active base at its two loudspeakers.
    /// </summary>
    /// <param name="spanned">The active base.</param>
    /// <param name="firstGain">The unscaled gain of its first loudspeaker.</param>
    /// <param name="secondGain">The unscaled gain of its second loudspeaker.</param>
    /// <returns>The channel and gain of each loudspeaker of the base.</returns>
    let private basePlanarGains spanned firstGain secondGain =
        let c1 = if firstGain < 0.0 then 0.0 else firstGain
        let c2 = if secondGain < 0.0 then 0.0 else secondGain
        let s = sqrt (c1 * c1 + c2 * c2)
        let channels = Base.channels spanned
        [ channels[0], c1 / s; channels[1], c2 / s ]

    /// <summary>
    /// The gains of a gap at its two edges by the equal-power law on the fraction of its angle.
    /// </summary>
    /// <param name="gap">The gap.</param>
    /// <param name="place">Where the direction stands in the gap.</param>
    /// <returns>The channel and gain of each edge of the gap.</returns>
    let private gapPlanarGains gap place =
        let x = float32 place.Fraction
        let law = PanLaw.gains EqualPower { PositionFraction = x }
        let fromChannel, toChannel = Gap.channels gap
        [ fromChannel, float law.LeftGain; toChannel, float law.RightGain ]

    /// <summary>
    /// The base with the greatest smaller unscaled gain, the first on a tie.
    /// </summary>
    /// <param name="bases">The bases in ring order.</param>
    /// <param name="direction">The horizontal direction of the source.</param>
    /// <returns>The active base with its unscaled gains and their smaller value, or nothing when there is no base.</returns>
    let private activeBase bases direction =
        bases
        |> List.fold
            (fun best spanned ->
                let gains = Base.unscaled spanned direction
                let g1 = gains[0]
                let g2 = gains[1]
                let m = min g1 g2

                match best with
                | None -> Some(spanned, g1, g2, m)
                | Some(_, _, _, bestM) -> if m > bestM then Some(spanned, g1, g2, m) else best)
            None

    /// <summary>
    /// The gap in which the direction lies deepest, the first on a tie.
    /// </summary>
    /// <param name="gaps">The gaps in ring order.</param>
    /// <param name="direction">The horizontal direction of the source.</param>
    /// <returns>The gap and where the direction stands in it, or nothing when there is no gap.</returns>
    let private deepestGap gaps direction =
        gaps
        |> List.fold
            (fun best gap ->
                let place = Gap.locate gap direction

                match best with
                | None -> Some(gap, place)
                | Some(_, bestPlace) -> if place.Depth > bestPlace.Depth then Some(gap, place) else best)
            None

    /// <summary>
    /// Whether a channel is one of a list of channels, by index.
    /// </summary>
    /// <param name="channels">The channels to look through.</param>
    /// <param name="channel">The channel to find.</param>
    /// <param name="index">The entry to look at next.</param>
    /// <returns>True when an entry equals the channel.</returns>
    [<TailCall>]
    let rec private among channels channel index =
        if index < Array.length channels then
            channels[index] = channel || among channels channel (index + 1)
        else
            false

    /// <summary>
    /// The corner direction taken from what the listener makes of the place of a source.
    /// </summary>
    /// <param name="aspect">What the listener makes of the place of the source.</param>
    /// <returns>The direction as a corner: unplaced is straight ahead, overhead is straight up, underfoot is straight down, and sighted is its three shares as given.</returns>
    let private solidDirection aspect =
        match aspect with
        | Unplaced ->
            { CornerRight = 0.0
              CornerFront = 1.0
              CornerLift = 0.0 }
        | Overhead ->
            { CornerRight = 0.0
              CornerFront = 0.0
              CornerLift = 1.0 }
        | Underfoot ->
            { CornerRight = 0.0
              CornerFront = 0.0
              CornerLift = -1.0 }
        | Sighted sight ->
            { CornerRight = sight.SightRight
              CornerFront = sight.SightFront
              CornerLift = sight.SightLift }

    /// <summary>
    /// The corner direction of three raw shares, made a unit direction unless all three are zero.
    /// </summary>
    /// <param name="right">The share to the right, any size.</param>
    /// <param name="front">The share to the front.</param>
    /// <param name="lift">The share upwards.</param>
    /// <returns>The normalised direction, or straight ahead when all three are zero.</returns>
    let private cornerOfShares right front lift =
        if right = 0.0 && front = 0.0 && lift = 0.0 then
            { CornerRight = 0.0
              CornerFront = 1.0
              CornerLift = 0.0 }
        else
            let size = sqrt ((right * right + front * front) + lift * lift)

            { CornerRight = right / size
              CornerFront = front / size
              CornerLift = lift / size }

    /// <summary>
    /// The face of a solid with the greatest smaller unscaled gain, the first on a tie.
    /// </summary>
    /// <param name="faces">The faces still to look at.</param>
    /// <param name="direction">The direction of the source.</param>
    /// <param name="index">The face to look at next.</param>
    /// <param name="bestIndex">The best face so far.</param>
    /// <param name="bestFirst">Its first unscaled gain.</param>
    /// <param name="bestSecond">Its second unscaled gain.</param>
    /// <param name="bestThird">Its third unscaled gain.</param>
    /// <param name="bestMargin">The smaller of its three gains.</param>
    /// <returns>The best face index and its three unscaled gains.</returns>
    [<TailCall>]
    let rec private strongestFace faces direction index bestIndex bestFirst bestSecond bestThird bestMargin =
        match Array.length faces with
        | length when index >= length -> struct (bestIndex, bestFirst, bestSecond, bestThird)
        | _ ->
            let face = faces[index]
            let first = Base.tripletGain face 0 direction
            let second = Base.tripletGain face 1 direction
            let third = Base.tripletGain face 2 direction
            let margin = min first (min second third)

            if index = 0 || margin > bestMargin then
                strongestFace faces direction (index + 1) index first second third margin
            else
                strongestFace faces direction (index + 1) bestIndex bestFirst bestSecond bestThird bestMargin

    /// <summary>
    /// The raw amplitude of a loudspeaker channel for a solid's aim.
    /// </summary>
    /// <param name="solid">The solid.</param>
    /// <param name="aim">The aim.</param>
    /// <param name="channel">The loudspeaker's channel.</param>
    /// <returns>The channel's own gain, plus its equal share of the imagined signal when it shares it.</returns>
    let private solidRaw solid aim channel =
        let own =
            match channel with
            | first when first = aim.AimFirst -> aim.AimFirstGain
            | second when second = aim.AimSecond -> aim.AimSecondGain
            | third when third = aim.AimThird -> aim.AimThirdGain
            | _ -> 0.0

        if aim.AimShare <> 0.0 && among solid.SolidImagined channel 0 then
            own + aim.AimShare / sqrt (float (Array.length solid.SolidImagined))
        else
            own

    /// <summary>
    /// The gain of one channel for a solid's aim.
    /// </summary>
    /// <param name="solid">The solid.</param>
    /// <param name="aim">The aim.</param>
    /// <param name="channel">The channel, from zero.</param>
    /// <returns>The raw amplitude scaled by the aim's total power, narrowed once to float32, or zero for a channel that is not a loudspeaker's.</returns>
    let private solidGain solid aim channel =
        if among solid.SolidChannels channel 0 then
            let raw = solidRaw solid aim channel
            float32 (sqrt ((raw * raw) / aim.AimTotal))
        else
            0.0f

    /// <summary>
    /// The sum of the squared raw amplitudes over the loudspeakers of a solid, from positive zero, in the layout's order.
    /// </summary>
    /// <param name="solid">The solid.</param>
    /// <param name="aim">The aim.</param>
    /// <param name="channels">The loudspeaker channels.</param>
    /// <param name="index">The channel to add next.</param>
    /// <param name="total">The sum so far.</param>
    /// <returns>The sum.</returns>
    [<TailCall>]
    let rec private solidTotalOf solid aim channels index total =
        if index < Array.length channels then
            let raw = solidRaw solid aim channels[index]
            solidTotalOf solid aim channels (index + 1) (total + raw * raw)
        else
            total

    /// <summary>
    /// The aim of a direction on a solid, made from its active face and the imagined loudspeaker's share, allocating nothing.
    /// </summary>
    /// <param name="solid">The solid.</param>
    /// <param name="direction">The direction of the source.</param>
    /// <returns>The aim with its total power.</returns>
    let private solidAim solid direction =
        let faces = solid.SolidFaces
        let struct (bestIndex, first, second, third) = strongestFace faces direction 0 0 0.0 0.0 0.0 0.0
        let face = faces[bestIndex]
        let c0 = if first < 0.0 then 0.0 else first
        let c1 = if second < 0.0 then 0.0 else second
        let c2 = if third < 0.0 then 0.0 else third
        let size = sqrt ((c0 * c0 + c1 * c1) + c2 * c2)
        let n0 = c0 / size
        let n1 = c1 / size
        let n2 = c2 / size
        let channels = Base.channels face

        let partial =
            { AimFirst = channels[0]
              AimFirstGain = n0
              AimSecond = channels[1]
              AimSecondGain = n1
              AimRho = 1.0
              AimTotal = 0.0
              AimThird = if channels[2] >= 0 then channels[2] else -1
              AimThirdGain = if channels[2] >= 0 then n2 else 0.0
              AimShare = if channels[2] >= 0 then 0.0 else n2 }

        { partial with AimTotal = solidTotalOf solid partial solid.SolidChannels 0 0.0 }

    /// <summary>
    /// The gains of a direction on the loudspeakers of an arrangement.
    /// </summary>
    /// <param name="arrangement">The arrangement of the layout in use.</param>
    /// <param name="aspect">What the listener makes of the place of the source.</param>
    /// <returns>One gain for each channel of the layout, in the layout's order: zero for a low-frequency channel, a channel with no stated place and every loudspeaker outside the active base.</returns>
    /// <remarks>
    /// Vector-base amplitude panning as its paper writes it: Pulkki, JAES 45(6), 1997, equations (8) to (10), pairs for loudspeakers in one plane; ADR-0017 rules 4 to 7. The case of a ring of at least two seats with neither a base nor a gap is unreachable; it returns the first seat alone.
    /// </remarks>
    let gains arrangement aspect =
        let channels = arrangement.ArrangementChannels
        let channelCount = List.length channels

        match arrangement.ArrangementCoverage with
        | Enclosing solid ->
            let direction = solidDirection aspect
            let aim = solidAim solid direction
            Array.init channelCount (fun channel -> solidGain solid aim channel)
        | SoleLoudspeaker channel ->
            Array.init channelCount (fun index -> if index = channel then 1.0f else 0.0f)
        | Around ring ->
            let direction, rho = horizontal aspect
            let active = activeBase ring.RingBases direction

            let planar =
                match active with
                | Some(spanned, g1, g2, m) when m >= -1e-8 -> basePlanarGains spanned g1 g2
                | activeOrNone ->
                    match deepestGap ring.RingGaps direction with
                    | Some(gap, place) -> gapPlanarGains gap place
                    | None ->
                        match activeOrNone with
                        | Some(spanned, g1, g2, _) -> basePlanarGains spanned g1 g2
                        | None ->
                            let first = Array.head ring.RingSeats
                            [ first.SeatChannel, 1.0 ]

            let byChannel = Map.ofList planar
            let seats = ring.RingSeats
            let count = Array.length seats

            let powers =
                seats
                |> Array.map (fun seat ->
                    let g = Map.tryFind seat.SeatChannel byChannel |> Option.defaultValue 0.0
                    rho * (g * g) + (1.0 - rho) * (1.0 / float count))

            let total = Array.fold (fun sum power -> sum + power) 0.0 powers

            let seatGains =
                Array.map2 (fun seat power -> seat.SeatChannel, float32 (sqrt (power / total))) seats powers

            let gainsByChannel = Map.ofArray seatGains

            Array.init channelCount (fun channel -> Map.tryFind channel gainsByChannel |> Option.defaultValue 0.0f)


    /// <summary>
    /// The horizontal direction and the horizontal share of a direction given as its three shares, as a struct pair.
    /// </summary>
    /// <param name="right">The share to the listener's right, any size.</param>
    /// <param name="front">The share to the front.</param>
    /// <param name="lift">The share upwards.</param>
    /// <returns>The planar direction and the share in the plane, from zero to one.</returns>
    /// <remarks>
    /// The aspect of Direction.aspect made from the three numbers and then the rule of the horizontal function: all three exactly zero is no place (front, share one); the three are divided by the length of the vector (the sum of the squares added right, front, lift); a right or a front share that is not zero is Sighted; else a lift above or below the plane is overhead or underfoot (front, share zero).
    /// </remarks>
    let private seen right front lift =
        let forward = { PlanarFront = 1.0; PlanarLeft = 0.0 }

        if right = 0.0 && front = 0.0 && lift = 0.0 then
            struct (forward, 1.0)
        else
            let size = sqrt ((right * right + front * front) + lift * lift)
            let r = right / size
            let f = front / size
            let l = lift / size

            match r <> 0.0 || f <> 0.0, l > 0.0 || l < 0.0 with
            | true, _ ->
                let largest = max (abs r) (abs f)
                let held = min 1.0 (abs l)
                let rho = sqrt ((1.0 - held) * (1.0 + held))
                let hf = f / largest
                let hl = (-r) / largest + 0.0
                let len = sqrt (hf * hf + hl * hl)
                struct ({ PlanarFront = hf / len; PlanarLeft = hl / len }, rho)
            | false, true -> struct (forward, 0.0)
            | false, false -> struct (forward, 1.0)

    /// <summary>
    /// The active base of a ring for a direction: the one whose smaller unscaled gain is the greatest, the first on a tie.
    /// </summary>
    /// <param name="bases">The bases still to look at.</param>
    /// <param name="direction">The horizontal direction.</param>
    /// <param name="held">The best base so far.</param>
    /// <param name="firstGain">Its first unscaled gain.</param>
    /// <param name="secondGain">Its second unscaled gain.</param>
    /// <param name="margin">The smaller of the two.</param>
    /// <returns>The best base, its two gains and their smaller value.</returns>
    [<TailCall>]
    let rec private strongestBase bases direction held firstGain secondGain margin =
        match bases with
        | [] -> struct (held, firstGain, secondGain, margin)
        | spanned :: rest ->
            let g1 = Base.firstGain spanned direction
            let g2 = Base.secondGain spanned direction
            let m = min g1 g2

            match held with
            | ValueNone -> strongestBase rest direction (ValueSome spanned) g1 g2 m
            | ValueSome _ when m > margin -> strongestBase rest direction (ValueSome spanned) g1 g2 m
            | ValueSome _ -> strongestBase rest direction held firstGain secondGain margin

    /// <summary>
    /// The gap in which a direction lies deepest, the first on a tie.
    /// </summary>
    /// <param name="gaps">The gaps still to look at.</param>
    /// <param name="direction">The horizontal direction.</param>
    /// <param name="held">The best gap so far.</param>
    /// <param name="place">Where the direction stands in it.</param>
    /// <returns>The deepest gap and where the direction stands in it.</returns>
    [<TailCall>]
    let rec private deepestGapOf gaps direction held place =
        match gaps with
        | [] -> struct (held, place)
        | gap :: rest ->
            let found = Gap.locate gap direction

            match held with
            | ValueNone -> deepestGapOf rest direction (ValueSome gap) found
            | ValueSome _ when found.Depth > place.Depth -> deepestGapOf rest direction (ValueSome gap) found
            | ValueSome _ -> deepestGapOf rest direction held place

    /// <summary>
    /// The aim of a base: its two loudspeakers with the gains normalised as in basePlanarGains.
    /// </summary>
    /// <param name="spanned">The base.</param>
    /// <param name="firstGain">The unscaled gain of its first loudspeaker.</param>
    /// <param name="secondGain">The unscaled gain of its second loudspeaker.</param>
    /// <param name="rho">The horizontal share.</param>
    /// <returns>The aim, without its total.</returns>
    let private aimOfBase spanned firstGain secondGain rho =
        let c1 = if firstGain < 0.0 then 0.0 else firstGain
        let c2 = if secondGain < 0.0 then 0.0 else secondGain
        let s = sqrt (c1 * c1 + c2 * c2)
        let channels = Base.channels spanned

        { AimFirst = channels[0]
          AimFirstGain = c1 / s
          AimSecond = channels[1]
          AimSecondGain = c2 / s
          AimRho = rho
          AimTotal = 0.0
          AimThird = -1
          AimThirdGain = 0.0
          AimShare = 0.0 }

    /// <summary>
    /// The aim of a gap: its two edges with the equal-power law on the fraction of its angle.
    /// </summary>
    /// <param name="gap">The gap.</param>
    /// <param name="place">Where the direction stands in it.</param>
    /// <param name="rho">The horizontal share.</param>
    /// <returns>The aim, without its total.</returns>
    let private aimOfGap gap place rho =
        let law = PanLaw.gains EqualPower { PositionFraction = float32 place.Fraction }

        { AimFirst = Gap.fromChannel gap
          AimFirstGain = float law.LeftGain
          AimSecond = Gap.toChannel gap
          AimSecondGain = float law.RightGain
          AimRho = rho
          AimTotal = 0.0
          AimThird = -1
          AimThirdGain = 0.0
          AimShare = 0.0 }

    /// <summary>
    /// The blended power of a channel of the ring for an aim.
    /// </summary>
    /// <param name="aim">The aim.</param>
    /// <param name="share">One over the number of seats of the ring.</param>
    /// <param name="channel">The channel of the seat.</param>
    /// <returns>rho G^2 + (1 - rho)/n, with G the gain of the channel in the aim, zero when it is not one of the two.</returns>
    let private powerOf aim share channel =
        let g =
            match channel with
            | first when first = aim.AimFirst -> aim.AimFirstGain
            | second when second = aim.AimSecond -> aim.AimSecondGain
            | _ -> 0.0

        aim.AimRho * (g * g) + (1.0 - aim.AimRho) * share

    /// <summary>
    /// The sum of the blended powers over the seats of a ring, from positive zero, in the ring's order.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <param name="aim">The aim.</param>
    /// <param name="index">The seat to add next.</param>
    /// <param name="total">The sum so far.</param>
    /// <returns>The sum.</returns>
    [<TailCall>]
    let rec private totalOf ring aim index total =
        if index < Array.length ring.RingSeats then
            totalOf ring aim (index + 1) (total + powerOf aim ring.RingShare ring.RingSeats[index].SeatChannel)
        else
            total

    /// <summary>
    /// Whether a channel is a seat of the ring.
    /// </summary>
    /// <param name="ring">The ring.</param>
    /// <param name="channel">The channel.</param>
    /// <returns>True when a seat has the channel, read from the table made with the ring.</returns>
    let private seated ring channel =
        channel >= 0 && channel < Array.length ring.RingSeated && ring.RingSeated[channel]

    /// <summary>
    /// The aim of a direction on an arrangement, made from the direction's three shares and allocating nothing.
    /// </summary>
    /// <param name="arrangement">The arrangement of the layout in use.</param>
    /// <param name="right">The share of the direction to the right, of any size (the vector from the listening point to the source).</param>
    /// <param name="front">The share to the front.</param>
    /// <param name="lift">The share upwards.</param>
    /// <returns>The aim; for a single loudspeaker an aim that nothing reads.</returns>
    /// <remarks>
    /// The same decisions and the same arithmetic in the same order as gains: the active base by the highest smaller gain, a gap when the smaller gain is below -1e-8, the first seat alone when there is neither. aimGain of it equals the gain gains gives for the aspect made of the same three shares, bit for bit.
    /// </remarks>
    let aimOf arrangement right front lift =
        match arrangement.ArrangementCoverage with
        | Enclosing solid ->
            let direction = cornerOfShares right front lift
            solidAim solid direction
        | SoleLoudspeaker channel ->
            { AimFirst = channel
              AimFirstGain = 1.0
              AimSecond = -1
              AimSecondGain = 0.0
              AimRho = 1.0
              AimTotal = 1.0
              AimThird = -1
              AimThirdGain = 0.0
              AimShare = 0.0 }
        | Around ring ->
            let struct (direction, rho) = seen right front lift
            let struct (held, g1, g2, margin) = strongestBase ring.RingBases direction ValueNone 0.0 0.0 0.0

            let partial =
                match held with
                | ValueSome spanned when margin >= -1e-8 -> aimOfBase spanned g1 g2 rho
                | ValueSome _
                | ValueNone ->
                    let struct (gap, place) = deepestGapOf ring.RingGaps direction ValueNone { Depth = 0.0; Fraction = 0.0 }

                    match gap, held with
                    | ValueSome edge, _ -> aimOfGap edge place rho
                    | ValueNone, ValueSome spanned -> aimOfBase spanned g1 g2 rho
                    | ValueNone, ValueNone ->
                        { AimFirst = ring.RingSeats[0].SeatChannel
                          AimFirstGain = 1.0
                          AimSecond = -1
                          AimSecondGain = 0.0
                          AimRho = rho
                          AimTotal = 0.0
                          AimThird = -1
                          AimThirdGain = 0.0
                          AimShare = 0.0 }

            { partial with AimTotal = totalOf ring partial 0 0.0 }

    /// <summary>
    /// The gain of one channel for an aim.
    /// </summary>
    /// <param name="arrangement">The arrangement the aim was made on.</param>
    /// <param name="aim">The aim.</param>
    /// <param name="channel">The channel, from zero.</param>
    /// <returns>The gain, narrowed once to float32: one for a single loudspeaker's channel, zero for a channel that is not a loudspeaker's.</returns>
    let aimGain arrangement aim channel =
        match arrangement.ArrangementCoverage with
        | Enclosing solid -> solidGain solid aim channel
        | SoleLoudspeaker sole -> if channel = sole then 1.0f else 0.0f
        | Around ring ->
            if seated ring channel then
                float32 (sqrt (powerOf aim ring.RingShare channel / aim.AimTotal))
            else
                0.0f
