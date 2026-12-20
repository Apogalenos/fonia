namespace Fonia.Kernels

open System.Runtime.Intrinsics

/// <summary>
/// What a call of the bowed string kernel is told besides its blocks.
/// </summary>
type BowedSetting =
    {
        /// <summary>The sample rate in hertz.</summary>
        Rate: float32
        /// <summary>The read of the two delay lines.</summary>
        Read: StringRead
        /// <summary>The loss filter's side tap on the bridge side, from nought to a quarter.</summary>
        Loss: float32
        /// <summary>What the wave coming back from the bridge is multiplied by, at most one.</summary>
        Decay: float32
        /// <summary>The distance of the bow from the bridge as a fraction of the string, from one thirty-second to one half.</summary>
        Place: float32
        /// <summary>The dynamic friction as a fraction of the static, from nought to one.</summary>
        Contrast: float32
        /// <summary>The velocity, in the units of the waves, over which the friction falls from static to dynamic, from one 1024th to 1024.</summary>
        Slip: float32
    }

/// <summary>
/// Why the bowed string kernel refuses.
/// </summary>
type BowedFault =
    | BowCapacityTooSmall of capacity: int
    | BowBlocksDiffer of velocities: int * other: int
    | BowCapacitiesDiffer of first: int * other: int

/// <summary>
/// The state of one bowed string: the two delay lines of its two sides of the bow, and the two last reads of the bridge side.
/// </summary>
[<NoEquality; NoComparison>]
type BowedState =
    private
        {
            /// <summary>The bridge ring then the nut ring, each the last capacity waves leaving the bow, in a ring.</summary>
            Line: float32[]
            /// <summary>The count of samples written, which says where the next goes in both rings.</summary>
            Written: int64
            /// <summary>The last value of the bridge read.</summary>
            Last: float32
            /// <summary>The value of the bridge read before the last.</summary>
            BeforeLast: float32
        }

module BowedString =
    /// <summary>
    /// A silent string whose rings each hold a number of samples.
    /// </summary>
    /// <param name="capacity">The samples each ring holds, at least eight.</param>
    /// <returns>The string, or why it was refused.</returns>
    let create capacity =
        match capacity < 8 with
        | true -> Error(BowCapacityTooSmall capacity)
        | false ->
            Ok
                { Line = Array.zeroCreate (2 * capacity)
                  Written = 0L
                  Last = 0.0f
                  BeforeLast = 0.0f }

    /// <summary>
    /// The setting of a bowed string and the samples each of its rings needs, from what a patch states.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="read">The read of the delay lines.</param>
    /// <param name="loss">The side tap of the loss filter, from nought to a quarter.</param>
    /// <param name="decay">The decay, from nought to one.</param>
    /// <param name="lowest">The lowest pitch in hertz the string will be asked for.</param>
    /// <param name="place">The bow's distance from the bridge as a fraction of the string, from one thirty-second to one half.</param>
    /// <param name="contrast">The dynamic friction over the static, from nought to one.</param>
    /// <param name="slip">The velocity over which the friction falls, from one 1024th to 1024.</param>
    /// <returns>The setting and the capacity of each ring, or every reason it is refused.</returns>
    /// <remarks>
    /// A number that is not a number is outside every range. A pitch is made exactly while both sides of the bow are at least two samples long: the bridge side is the place's share of the period less the filter's sample, so the highest pitch made exactly is the rate times the place over three.
    /// </remarks>
    let setting rate read loss decay lowest place contrast slip =
        let placeLeast = 1.0f / 32.0f
        let placeGreatest = 0.5f
        let slipLeast = 1.0f / 1024.0f
        let slipGreatest = 1024.0f

        let faults =
            [ match place >= placeLeast && place <= placeGreatest with
              | true -> ()
              | false -> PlaceOutsideRange(place, placeLeast, placeGreatest)
              match contrast >= 0.0f && contrast <= 1.0f with
              | true -> ()
              | false -> ContrastOutsideRange(contrast, 0.0f, 1.0f)
              match slip >= slipLeast && slip <= slipGreatest with
              | true -> ()
              | false -> SlipOutsideRange(slip, slipLeast, slipGreatest) ]

        match StringLoop.setting rate read loss decay lowest, faults with
        | Ok(plain, capacity), [] ->
            Ok(
                { Rate = plain.Rate
                  Read = plain.Read
                  Loss = plain.Loss
                  Decay = plain.Decay
                  Place = place
                  Contrast = contrast
                  Slip = slip },
                capacity
            )
        | Ok _, found -> Error found
        | Error found, more -> Error(found @ more)

    /// <summary>
    /// What a bowed string carries, so that a host that keeps its state in numbers can store it.
    /// </summary>
    /// <param name="state">The string.</param>
    /// <returns>The two rings one after the other, the count of samples written, the last bridge read and the one before it.</returns>
    /// <remarks>
    /// The line is the string's own array, not a copy: it must be read and never written.
    /// </remarks>
    let parts state = state.Line, state.Written, state.Last, state.BeforeLast

    /// <summary>
    /// The string that carries what `parts` gave.
    /// </summary>
    /// <param name="line">The two rings one after the other, an even number of samples, at least sixteen, which the string now owns.</param>
    /// <param name="written">The count of samples written.</param>
    /// <param name="last">The last bridge read.</param>
    /// <param name="beforeLast">The bridge read before the last.</param>
    /// <returns>The string, or why it was refused.</returns>
    let restore line written last beforeLast =
        let length = Array.length line

        match length < 16 || length % 2 <> 0 with
        | true -> Error(BowCapacityTooSmall(length / 2))
        | false ->
            Ok
                { Line = line
                  Written = written
                  Last = last
                  BeforeLast = beforeLast }

    /// <summary>
    /// The number of samples each ring of a string holds.
    /// </summary>
    /// <param name="state">The string.</param>
    /// <returns>The capacity of one ring.</returns>
    let capacity state = Array.length state.Line / 2

    /// <summary>
    /// Whether two strings are the same in every sample of their rings and every number they carry.
    /// </summary>
    /// <param name="first">The first string.</param>
    /// <param name="second">The second string.</param>
    /// <returns>True when they are equal bit for bit.</returns>
    let equal first second =
        first.Written = second.Written
        && System.BitConverter.SingleToUInt32Bits first.Last = System.BitConverter.SingleToUInt32Bits second.Last
        && System.BitConverter.SingleToUInt32Bits first.BeforeLast = System.BitConverter.SingleToUInt32Bits second.BeforeLast
        && Array.length first.Line = Array.length second.Line
        && Array.forall2 (fun left right -> System.BitConverter.SingleToUInt32Bits left = System.BitConverter.SingleToUInt32Bits right) first.Line second.Line

    /// <summary>
    /// The friction wave the bow gives for what the load line asks of it.
    /// </summary>
    /// <param name="contrast">The dynamic friction over the static, from nought to one.</param>
    /// <param name="slip">The velocity over which the friction falls, above nought.</param>
    /// <param name="grip">The static friction in the units of the waves; below nought it is nought.</param>
    /// <param name="velocity">The bow's velocity less the two waves that arrive at it.</param>
    /// <returns>The friction wave, of magnitude at most the grip.</returns>
    /// <remarks>
    /// While the velocity is within the grip the bow sticks and the wave is the velocity. Beyond it the sliding velocity is the positive root of v squared plus b v less slip times w, where w is the velocity less the grip and b is slip less w less the part of the grip that falls; the root is taken as 2 slip w over b plus the square root when b is above nought and as the square root less b over two otherwise, so that no digit is lost to a difference of near numbers. The wave is then the curve at that velocity, held to the grip. The curve of the positive side is carried to the negative by its oddness.
    /// </remarks>
    let friction contrast slip grip velocity =
        let magnitude = abs velocity
        let held = if grip > 0.0f then grip else 0.0f
        let always = held * contrast
        let falling = held - always
        let beyond = if magnitude > held then magnitude - held else 0.0f
        let shift = (slip - beyond) - falling
        let root = sqrt ((shift * shift) + ((4.0f * slip) * beyond))

        let sliding =
            match shift > 0.0f with
            | true -> ((2.0f * slip) * beyond) / (shift + root)
            | false -> (root - shift) / 2.0f

        let raw = always + falling * (slip / (slip + sliding))
        let strength = if raw < held then raw else held

        match magnitude <= held, velocity < 0.0f with
        | true, _ -> velocity
        | false, true -> -strength
        | false, false -> strength

    /// <summary>
    /// The friction wave of four bows at once, as the scalar form gives it in each lane.
    /// </summary>
    /// <param name="contrast">The dynamic friction over the static.</param>
    /// <param name="slip">The velocity over which the friction falls.</param>
    /// <param name="grip">The four grips.</param>
    /// <param name="velocity">The four velocities the load line asks for.</param>
    /// <returns>The four friction waves.</returns>
    let frictionLanes contrast slip grip velocity =
        let zero = Vector128<float32>.Zero
        let magnitude = Vector128.Abs velocity
        let held = Vector128.ConditionalSelect(Vector128.GreaterThan(grip, zero), grip, zero)
        let always = held * contrast
        let falling = held - always
        let beyond = Vector128.ConditionalSelect(Vector128.GreaterThan(magnitude, held), magnitude - held, zero)
        let shift = (slip - beyond) - falling
        let root = Vector128.Sqrt((shift * shift) + ((Vector128.Create 4.0f * slip) * beyond))

        let sliding =
            Vector128.ConditionalSelect(
                Vector128.GreaterThan(shift, zero),
                ((Vector128.Create 2.0f * slip) * beyond) / (shift + root),
                (root - shift) / Vector128.Create 2.0f
            )

        let raw = always + falling * (slip / (slip + sliding))
        let strength = Vector128.ConditionalSelect(Vector128.LessThan(raw, held), raw, held)
        let signed = Vector128.ConditionalSelect(Vector128.LessThan(velocity, zero), Vector128.Negate strength, strength)
        Vector128.ConditionalSelect(Vector128.LessThanOrEqual(magnitude, held), velocity, signed)

    /// <summary>
    /// How far back a ring is read for a wanted delay.
    /// </summary>
    /// <param name="capacity">The samples each ring holds.</param>
    /// <param name="wanted">The delay the pitch asks for, in samples.</param>
    /// <returns>The delay, at least two and at most the capacity less four.</returns>
    let private reachOf capacity wanted =
        match wanted >= 2.0f with
        | true -> min (float32 (capacity - 4)) wanted
        | false -> 2.0f

    /// <summary>
    /// Reads one ring of the line a delay before the next write.
    /// </summary>
    /// <param name="read">The read.</param>
    /// <param name="line">Both rings.</param>
    /// <param name="start">Where the ring starts in the line.</param>
    /// <param name="capacity">The samples the ring holds.</param>
    /// <param name="written">The count of samples written before the read.</param>
    /// <param name="reach">The delay in samples, from two to the capacity less four.</param>
    /// <returns>The value between two samples of the ring.</returns>
    let private ringRead read line start capacity written reach =
        let position = int (written % int64 capacity)
        let at back = Array.item (start + (position - back + capacity) % capacity) line
        let whole = int (floor reach)

        match read with
        | ReadCubic ->
            let first = whole - 1
            let delay = reach - float32 first
            let h0 = ((delay - 1.0f) * (delay - 2.0f) * (delay - 3.0f)) / -6.0f
            let h1 = (delay * (delay - 2.0f) * (delay - 3.0f)) / 2.0f
            let h2 = (delay * (delay - 1.0f) * (delay - 3.0f)) / -2.0f
            let h3 = (delay * (delay - 1.0f) * (delay - 2.0f)) / 6.0f
            ((h0 * at first + h1 * at (first + 1)) + h2 * at (first + 2)) + h3 * at (first + 3)
        | ReadLinear ->
            let delay = reach - float32 whole
            (1.0f - delay) * at whole + delay * at (whole + 1)

    /// <summary>
    /// The two reads of a sample: the bridge ring and the nut ring.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="capacity">The samples each ring holds.</param>
    /// <param name="line">Both rings.</param>
    /// <param name="written">The count of samples written before the sample.</param>
    /// <param name="pitch">The pitch of the sample in hertz.</param>
    /// <returns>The bridge read and the nut read.</returns>
    let private readsOf setting capacity line written pitch =
        let period = setting.Rate / pitch
        let bridge = reachOf capacity (setting.Place * period - 1.0f)
        let nut = reachOf capacity ((1.0f - setting.Place) * period)
        ringRead setting.Read line 0 capacity written bridge, ringRead setting.Read line capacity capacity written nut

    /// <summary>
    /// Runs the samples of a block from an index.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="capacity">The samples each ring holds.</param>
    /// <param name="velocities">The bow's velocity at each sample.</param>
    /// <param name="grips">The bow's grip at each sample.</param>
    /// <param name="pitches">The pitch of each sample in hertz.</param>
    /// <param name="line">Both rings, written in place.</param>
    /// <param name="block">The block written in place.</param>
    /// <param name="count">The number of samples in the block.</param>
    /// <param name="index">The next sample.</param>
    /// <param name="written">The count of samples written before the sample.</param>
    /// <param name="last">The last bridge read.</param>
    /// <param name="beforeLast">The bridge read before the last.</param>
    /// <returns>The block and the string after the block.</returns>
    [<TailCall>]
    let rec private fillLoop setting capacity velocities grips pitches line block count index written last beforeLast =
        match index = count with
        | true ->
            block,
            { Line = line
              Written = written
              Last = last
              BeforeLast = beforeLast }
        | false ->
            let bridge, nut = readsOf setting capacity line written (Array.item index pitches)
            let middle = 1.0f - 2.0f * setting.Loss
            let filtered = (setting.Loss * bridge + middle * last) + setting.Loss * beforeLast
            let fromBridge = -(setting.Decay * filtered)
            let fromNut = -nut
            let asked = Array.item index velocities - (fromNut + fromBridge)
            let wave = friction setting.Contrast setting.Slip (Array.item index grips) asked
            let toBridge = CutOff.scalar (fromNut + wave)
            let toNut = CutOff.scalar (fromBridge + wave)
            let slot = int (written % int64 capacity)
            Array.set line slot toBridge
            Array.set line (capacity + slot) toNut
            Array.set block index toBridge
            fillLoop setting capacity velocities grips pitches line block count (index + 1) (written + 1L) bridge last

    /// <summary>
    /// Runs the bow and the string over a block, one sample at a time.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="velocities">The bow's velocity at each sample.</param>
    /// <param name="grips">The bow's grip at each sample.</param>
    /// <param name="pitches">The pitch of each sample in hertz.</param>
    /// <param name="state">The string before the block.</param>
    /// <returns>The wave that leaves towards the bridge at each sample, and the string after the block, or why it was refused.</returns>
    /// <remarks>
    /// The bowed string of McIntyre, Schumacher and Woodhouse (1983, "On the oscillations of musical instruments", recalled) as the digital waveguide of Smith (Physical Audio Signal Processing, "The Bow-String Scattering Junction", read). Two rings of waves leave the bow, one towards the bridge and one towards the nut. What comes back from the nut is the wave inverted; what comes back from the bridge is the wave inverted, filtered by the loss filter and multiplied by the decay. The string's velocity at the bow is the sum of the two waves that arrive plus the friction wave f, the friction force over twice the string's impedance, and each wave that leaves is the wave that arrives from the other side plus f (Smith's scattering equations with his reflection coefficient times his differential velocity as f). With u the bow's velocity less the two waves that arrive, the sliding velocity v and f satisfy v + f = u and f is the friction curve at v. The curve is f = c + s * slip / (slip + v) for a positive v, odd in v, from a static force g = c + s (the grip) down towards a dynamic force c = g * contrast (the hyperbolic form of McIntyre and others, recalled). While u is at most g the bow sticks and f = u; above it the load line meets the curve once, at the positive root of a quadratic, taken with one square root in the form that loses no digits, with no iteration and no table. A round trip is the period; the bridge side is the place's share of it, less the loss filter's sample. With the linear read, a decay below one and no larger grip than g, no wave on either side exceeds twice g over one less the decay; with no grip at all the string only rings down.
    /// </remarks>
    let fill setting velocities grips pitches state =
        let count = Array.length velocities

        match Array.length grips <> count, Array.length pitches <> count with
        | true, _ -> Error(BowBlocksDiffer(count, Array.length grips))
        | _, true -> Error(BowBlocksDiffer(count, Array.length pitches))
        | false, false ->
            let capacity = Array.length state.Line / 2
            let line = Array.copy state.Line
            let block = Array.zeroCreate count

            Ok(
                fillLoop setting capacity velocities grips pitches line block count 0 state.Written state.Last state.BeforeLast
            )

    /// <summary>
    /// One number as the same number in every lane of a vector.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>Four lanes of it.</returns>
    let inline private inLanes value = Vector128.Create(float32 value)

    /// <summary>
    /// One number as a lane of type float32, with its bits unchanged.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The same number.</returns>
    let inline private asLane value =
        Vector128<float32>.Zero.WithElement(0, value).GetElement 0

    /// <summary>
    /// Four numbers as the four lanes of a vector.
    /// </summary>
    /// <param name="first">The first lane.</param>
    /// <param name="second">The second lane.</param>
    /// <param name="third">The third lane.</param>
    /// <param name="fourth">The fourth lane.</param>
    /// <returns>The vector.</returns>
    let inline private lanesOf first second third fourth =
        Vector128.Create(asLane first, asLane second, asLane third, asLane fourth)

    /// <summary>
    /// Runs the samples of four blocks from an index, a string in each lane.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="capacity">The samples each ring holds.</param>
    /// <param name="velocities">The four blocks of the bow's velocity.</param>
    /// <param name="grips">The four blocks of the bow's grip.</param>
    /// <param name="pitches">The four blocks of pitches in hertz.</param>
    /// <param name="lines">The four lines written in place.</param>
    /// <param name="blocks">The four blocks written in place.</param>
    /// <param name="count">The number of samples in each block.</param>
    /// <param name="index">The next sample.</param>
    /// <param name="written0">The count of samples written in the first string.</param>
    /// <param name="written1">The count of samples written in the second string.</param>
    /// <param name="written2">The count of samples written in the third string.</param>
    /// <param name="written3">The count of samples written in the fourth string.</param>
    /// <param name="last">The four last bridge reads.</param>
    /// <param name="beforeLast">The four bridge reads before the last.</param>
    /// <returns>The four blocks and the four strings after the blocks.</returns>
    [<TailCall>]
    let rec private fillFourLoop setting capacity velocities grips pitches lines blocks count index written0 written1 written2 written3 last beforeLast =
        match index = count with
        | true ->
            blocks,
            Array.init 4 (fun lane ->
                { Line = Array.item lane lines
                  Written = Array.item lane [| written0; written1; written2; written3 |]
                  Last = Vector128.GetElement(last, lane)
                  BeforeLast = Vector128.GetElement(beforeLast, lane) })
        | false ->
            let reads =
                [| readsOf setting capacity (Array.item 0 lines) written0 (Array.item index (Array.item 0 pitches))
                   readsOf setting capacity (Array.item 1 lines) written1 (Array.item index (Array.item 1 pitches))
                   readsOf setting capacity (Array.item 2 lines) written2 (Array.item index (Array.item 2 pitches))
                   readsOf setting capacity (Array.item 3 lines) written3 (Array.item index (Array.item 3 pitches)) |]

            let bridge = lanesOf (fst reads[0]) (fst reads[1]) (fst reads[2]) (fst reads[3])
            let nut = lanesOf (snd reads[0]) (snd reads[1]) (snd reads[2]) (snd reads[3])
            let loss = inLanes setting.Loss
            let middle = inLanes (1.0f - 2.0f * setting.Loss)
            let filtered = (loss * bridge + middle * last) + loss * beforeLast
            let fromBridge = Vector128.Negate(inLanes setting.Decay * filtered)
            let fromNut = Vector128.Negate nut

            let velocity =
                lanesOf
                    (Array.item index (Array.item 0 velocities))
                    (Array.item index (Array.item 1 velocities))
                    (Array.item index (Array.item 2 velocities))
                    (Array.item index (Array.item 3 velocities))

            let grip =
                lanesOf
                    (Array.item index (Array.item 0 grips))
                    (Array.item index (Array.item 1 grips))
                    (Array.item index (Array.item 2 grips))
                    (Array.item index (Array.item 3 grips))

            let asked = velocity - (fromNut + fromBridge)
            let wave = frictionLanes (inLanes setting.Contrast) (inLanes setting.Slip) grip asked
            let toBridge = CutOff.vector (fromNut + wave)
            let toNut = CutOff.vector (fromBridge + wave)
            let slots = [| written0; written1; written2; written3 |] |> Array.map (fun each -> int (each % int64 capacity))

            for lane in 0..3 do
                Array.set (Array.item lane lines) (Array.item lane slots) (Vector128.GetElement(toBridge, lane))
                Array.set (Array.item lane lines) (capacity + Array.item lane slots) (Vector128.GetElement(toNut, lane))
                Array.set (Array.item lane blocks) index (Vector128.GetElement(toBridge, lane))

            fillFourLoop
                setting
                capacity
                velocities
                grips
                pitches
                lines
                blocks
                count
                (index + 1)
                (written0 + 1L)
                (written1 + 1L)
                (written2 + 1L)
                (written3 + 1L)
                bridge
                last

    /// <summary>
    /// Runs four bowed strings together, a lane each, over blocks of one length.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="velocities">The four blocks of the bow's velocity.</param>
    /// <param name="grips">The four blocks of the bow's grip.</param>
    /// <param name="pitches">The four blocks of pitches in hertz.</param>
    /// <param name="states">The four strings before the blocks.</param>
    /// <returns>The four blocks and the four strings after them, or why it was refused.</returns>
    let fillFour setting velocities grips pitches states =
        let reference = Array.length (Array.item 0 velocities)

        let firstDifference =
            Array.concat [ velocities; grips; pitches ]
            |> Array.map Array.length
            |> Array.tryFind (fun length -> length <> reference)

        let firstCapacity = Array.length (Array.item 0 states).Line

        let otherCapacity =
            states
            |> Array.map (fun each -> Array.length each.Line)
            |> Array.tryFind (fun length -> length <> firstCapacity)

        match firstDifference, otherCapacity with
        | Some other, _ -> Error(BowBlocksDiffer(reference, other))
        | None, Some other -> Error(BowCapacitiesDiffer(firstCapacity / 2, other / 2))
        | None, None ->
            let lines = states |> Array.map (fun each -> Array.copy each.Line)
            let blocks = Array.init 4 (fun _ -> Array.zeroCreate reference)

            let last =
                lanesOf (Array.item 0 states).Last (Array.item 1 states).Last (Array.item 2 states).Last (Array.item 3 states).Last

            let beforeLast =
                lanesOf
                    (Array.item 0 states).BeforeLast
                    (Array.item 1 states).BeforeLast
                    (Array.item 2 states).BeforeLast
                    (Array.item 3 states).BeforeLast

            Ok(
                fillFourLoop
                    setting
                    (firstCapacity / 2)
                    velocities
                    grips
                    pitches
                    lines
                    blocks
                    reference
                    0
                    (Array.item 0 states).Written
                    (Array.item 1 states).Written
                    (Array.item 2 states).Written
                    (Array.item 3 states).Written
                    last
                    beforeLast
            )
