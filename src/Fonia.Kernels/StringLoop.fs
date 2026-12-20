namespace Fonia.Kernels

open System.Runtime.Intrinsics

/// <summary>
/// How the loop reads its delay line between two whole samples.
/// </summary>
type StringRead =
    | ReadLinear
    | ReadCubic

/// <summary>
/// What the loop does to the filtered read before it is fed back.
/// </summary>
type StringShape =
    | Unshaped
    | Saturating of drive: float32

/// <summary>
/// What a call of the string kernel is told besides its blocks.
/// </summary>
type StringSetting =
    {
        /// <summary>The sample rate in hertz.</summary>
        Rate: float32
        /// <summary>The read of the delay line.</summary>
        Read: StringRead
        /// <summary>The loss filter's side tap, from nought to a quarter: the filter is the side tap, one minus twice it, the side tap.</summary>
        Loss: float32
        /// <summary>What the loop's output is multiplied by before it is fed back, at most one.</summary>
        Decay: float32
        /// <summary>What is done to the filtered read before the decay.</summary>
        Shape: StringShape
    }

/// <summary>
/// Why the string kernel refuses.
/// </summary>
type StringFault =
    | CapacityTooSmall of capacity: int
    | BlocksDiffer of excitation: int * pitches: int
    | CapacitiesDiffer of first: int * other: int

/// <summary>
/// Why the setting of a string is refused.
/// </summary>
type StringSettingFault =
    | LossOutsideRange of loss: float32
    | DecayOutsideRange of decay: float32
    | LowestPitchOutsideRange of lowest: float32 * least: float32 * greatest: float32
    | DriveOutsideRange of drive: float32 * least: float32 * greatest: float32
    | PlaceOutsideRange of place: float32 * least: float32 * greatest: float32
    | ContrastOutsideRange of contrast: float32 * least: float32 * greatest: float32
    | SlipOutsideRange of slip: float32 * least: float32 * greatest: float32

/// <summary>
/// The state of one string: its delay line and the two last values read from it.
/// </summary>
[<NoEquality; NoComparison>]
type StringState =
    private
        {
            /// <summary>The line: the last capacity outputs, in a ring.</summary>
            Line: float32[]
            /// <summary>The count of samples written, which says where the next goes.</summary>
            Written: int64
            /// <summary>The last value of the read.</summary>
            Last: float32
            /// <summary>The value of the read before the last.</summary>
            BeforeLast: float32
        }

module StringLoop =
    /// <summary>
    /// A silent string whose line holds a number of samples.
    /// </summary>
    /// <param name="capacity">The samples the line holds, at least eight.</param>
    /// <returns>The string, or why it was refused.</returns>
    let create capacity =
        match capacity < 8 with
        | true -> Error(CapacityTooSmall capacity)
        | false ->
            Ok
                { Line = Array.zeroCreate capacity
                  Written = 0L
                  Last = 0.0f
                  BeforeLast = 0.0f }

    /// <summary>
    /// The setting of a string and the samples its line needs, from what a patch states.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="read">The read of the delay line.</param>
    /// <param name="loss">The side tap of the loss filter, from nought to a quarter.</param>
    /// <param name="decay">The decay, from nought to one.</param>
    /// <param name="lowest">The lowest pitch in hertz the string will be asked for, from 8 hertz to a quarter of the rate.</param>
    /// <returns>The setting and the capacity of its line, or every reason it is refused.</returns>
    /// <remarks>
    /// A number that is not a number is outside every range. The line holds the period of the lowest pitch and four samples more; a pitch below the lowest, or above a third of the rate, is held at the nearest the loop can make.
    /// </remarks>
    let setting rate read loss decay lowest =
        let least = 8.0f
        let greatest = rate / 4.0f

        let faults =
            [ match loss >= 0.0f && loss <= 0.25f with
              | true -> ()
              | false -> LossOutsideRange loss
              match decay >= 0.0f && decay <= 1.0f with
              | true -> ()
              | false -> DecayOutsideRange decay
              match lowest >= least && lowest <= greatest with
              | true -> ()
              | false -> LowestPitchOutsideRange(lowest, least, greatest) ]

        match faults with
        | [] ->
            Ok(
                { Rate = rate
                  Read = read
                  Loss = loss
                  Decay = decay
                  Shape = Unshaped },
                int (ceil (rate / lowest)) + 4
            )
        | found -> Error found

    /// <summary>
    /// The setting of a string whose loop saturates, and the samples its line needs.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="read">The read of the delay line.</param>
    /// <param name="loss">The side tap of the loss filter, from nought to a quarter.</param>
    /// <param name="decay">The decay, from nought to one.</param>
    /// <param name="lowest">The lowest pitch in hertz the string will be asked for.</param>
    /// <param name="drive">The drive of the saturation, from one sixteenth to 1024.</param>
    /// <returns>The setting and the capacity, or every reason it is refused.</returns>
    /// <remarks>
    /// A drive that is not a number is outside the range. Where the filtered read is small the saturation is the identity to the third order, so the string sounds as the unshaped one does; where it is large the loop's feed is held below the reciprocal of the drive.
    /// </remarks>
    let shapedSetting rate read loss decay lowest drive =
        let least = 0.0625f
        let greatest = 1024.0f

        let driveFaults =
            match drive >= least && drive <= greatest with
            | true -> []
            | false -> [ DriveOutsideRange(drive, least, greatest) ]

        match setting rate read loss decay lowest, driveFaults with
        | Ok(plain, capacity), [] -> Ok({ plain with Shape = Saturating drive }, capacity)
        | Ok _, found -> Error found
        | Error found, more -> Error(found @ more)

    /// <summary>
    /// What a string carries, so that a host that keeps its state in numbers can store it.
    /// </summary>
    /// <param name="state">The string.</param>
    /// <returns>The line, the count of samples written, the last read and the read before it.</returns>
    /// <remarks>
    /// The line is the string's own array, not a copy: it must be read and never written.
    /// </remarks>
    let parts state = state.Line, state.Written, state.Last, state.BeforeLast

    /// <summary>
    /// The string that carries what `parts` gave.
    /// </summary>
    /// <param name="line">The line, at least eight samples, which the string now owns.</param>
    /// <param name="written">The count of samples written.</param>
    /// <param name="last">The last read.</param>
    /// <param name="beforeLast">The read before the last.</param>
    /// <returns>The string, or why it was refused.</returns>
    let restore line written last beforeLast =
        match Array.length line < 8 with
        | true -> Error(CapacityTooSmall(Array.length line))
        | false ->
            Ok
                { Line = line
                  Written = written
                  Last = last
                  BeforeLast = beforeLast }

    /// <summary>
    /// The number of samples a string's line holds.
    /// </summary>
    /// <param name="state">The string.</param>
    /// <returns>The capacity.</returns>
    let capacity state = Array.length state.Line

    /// <summary>
    /// Whether two strings are the same in every sample of their lines and every number they carry.
    /// </summary>
    /// <param name="first">The first string.</param>
    /// <param name="second">The second string.</param>
    /// <returns>True when they are equal bit for bit.</returns>
    let equal first second =
        first.Written = second.Written
        && System.BitConverter.SingleToUInt32Bits first.Last = System.BitConverter.SingleToUInt32Bits second.Last
        && System.BitConverter.SingleToUInt32Bits first.BeforeLast = System.BitConverter.SingleToUInt32Bits second.BeforeLast
        && Array.forall2 (fun left right -> System.BitConverter.SingleToUInt32Bits left = System.BitConverter.SingleToUInt32Bits right) first.Line second.Line

    /// <summary>
    /// Reads a value of a string's line a number of samples before the next write.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <param name="capacity">The number of samples the line holds.</param>
    /// <param name="written">The count of samples written before the read.</param>
    /// <param name="back">The samples before the next write to read.</param>
    /// <returns>The value in the ring.</returns>
    let inline private readAt line capacity written back =
        let position = int (written % int64 capacity)
        Array.item ((position - back + capacity) % capacity) line

    /// <summary>
    /// One number as the same number in every lane of a vector.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>Four lanes of it.</returns>
    /// <remarks>
    /// The conversion to float32 is the identity on a float32; it is what lets the overload of Create be settled with no
    /// annotation.
    /// </remarks>
    let inline private inLanes value = Vector128.Create(float32 value)

    /// <summary>
    /// One number as a lane of type float32, with its bits unchanged.
    /// </summary>
    /// <param name="value">The number.</param>
    /// <returns>The same number.</returns>
    /// <remarks>
    /// The lane of a float32 vector is the type that lets the overload of Create be settled with no annotation.
    /// </remarks>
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
    /// Runs the samples of a block from an index, carrying the line position and the two lasts.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="capacity">The number of samples the line holds.</param>
    /// <param name="excitation">The block put into the loop.</param>
    /// <param name="pitches">The pitch of each sample in hertz.</param>
    /// <param name="line">The line written in place.</param>
    /// <param name="block">The block written in place.</param>
    /// <param name="excitationLength">The number of samples in the block.</param>
    /// <param name="index">The next sample.</param>
    /// <param name="written">The count of samples written before the sample.</param>
    /// <param name="last">The last value of the read.</param>
    /// <param name="beforeLast">The value of the read before the last.</param>
    /// <returns>The block and the string after the block.</returns>
    [<TailCall>]
    let rec private fillLoop setting capacity excitation pitches line block excitationLength index written last beforeLast =
        match index = excitationLength with
        | true ->
            block,
            { Line = line
              Written = written
              Last = last
              BeforeLast = beforeLast }
        | false ->
            let pitch = Array.item index pitches
            let period = setting.Rate / pitch
            let wanted = period - 1.0f

            let reach =
                match wanted >= 2.0f with
                | true -> min (float32 (capacity - 4)) wanted
                | false -> 2.0f

            let whole = int (floor reach)
            let at back = readAt line capacity written back

            let read =
                match setting.Read with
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

            let middle = 1.0f - 2.0f * setting.Loss
            let filtered = (setting.Loss * read + middle * last) + setting.Loss * beforeLast
            let fed =
                match setting.Shape with
                | Unshaped -> filtered
                | Saturating drive -> HyperbolicTangent.number (drive * filtered) / drive

            let output = CutOff.scalar (Array.item index excitation + setting.Decay * fed)
            Array.set line (int (written % int64 capacity)) output
            Array.set block index output
            fillLoop setting capacity excitation pitches line block excitationLength (index + 1) (written + 1L) read last

    /// <summary>
    /// Runs the loop over a block, one sample at a time.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="excitation">The block put into the loop.</param>
    /// <param name="pitches">The pitch of each sample in hertz.</param>
    /// <param name="state">The string before the block.</param>
    /// <returns>The block and the string after it, or why it was refused.</returns>
    let fill setting excitation pitches state =
        let excitationLength = Array.length excitation
        let pitchesLength = Array.length pitches

        match excitationLength = pitchesLength with
        | false -> Error(BlocksDiffer(excitationLength, pitchesLength))
        | true ->
            let capacity = Array.length state.Line
            let line = Array.copy state.Line
            let block = Array.zeroCreate excitationLength
            let block, state =
                fillLoop setting capacity excitation pitches line block excitationLength 0 state.Written state.Last state.BeforeLast
            Ok(block, state)

    /// <summary>
    /// Runs the samples of four blocks from an index, carrying the ring positions and the two lasts.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="capacity">The number of samples each line holds.</param>
    /// <param name="excitations">The four blocks put into the loops.</param>
    /// <param name="pitches">The four blocks of pitches in hertz.</param>
    /// <param name="lines">The four lines written in place.</param>
    /// <param name="blocks">The four blocks written in place.</param>
    /// <param name="count">The number of samples in each block.</param>
    /// <param name="index">The next sample.</param>
    /// <param name="written0">The count of samples written in the first string.</param>
    /// <param name="written1">The count of samples written in the second string.</param>
    /// <param name="written2">The count of samples written in the third string.</param>
    /// <param name="written3">The count of samples written in the fourth string.</param>
    /// <param name="last">The four last values of the read.</param>
    /// <param name="beforeLast">The four values of the read before the last.</param>
    /// <returns>The four blocks and the four strings after the blocks.</returns>
    [<TailCall>]
    let rec private fillFourLoop setting capacity excitations pitches lines blocks count index written0 written1 written2 written3 last beforeLast =
        match index = count with
        | true ->
            blocks,
            [|
                { Line = Array.item 0 lines
                  Written = written0
                  Last = Vector128.GetElement(last, 0)
                  BeforeLast = Vector128.GetElement(beforeLast, 0) }
                { Line = Array.item 1 lines
                  Written = written1
                  Last = Vector128.GetElement(last, 1)
                  BeforeLast = Vector128.GetElement(beforeLast, 1) }
                { Line = Array.item 2 lines
                  Written = written2
                  Last = Vector128.GetElement(last, 2)
                  BeforeLast = Vector128.GetElement(beforeLast, 2) }
                { Line = Array.item 3 lines
                  Written = written3
                  Last = Vector128.GetElement(last, 3)
                  BeforeLast = Vector128.GetElement(beforeLast, 3) }
            |]
        | false ->
            let loss = inLanes setting.Loss
            let middle = inLanes (1.0f - 2.0f * setting.Loss)
            let decay = inLanes setting.Decay
            let pitch =
                lanesOf
                    (Array.item index (Array.item 0 pitches))
                    (Array.item index (Array.item 1 pitches))
                    (Array.item index (Array.item 2 pitches))
                    (Array.item index (Array.item 3 pitches))

            let period = inLanes setting.Rate / pitch
            let wanted = period - inLanes 1.0f

            let reach =
                Vector128.ConditionalSelect(
                    Vector128.GreaterThanOrEqual(wanted, inLanes 2.0f),
                    Vector128.Min(inLanes (float32 (capacity - 4)), wanted),
                    inLanes 2.0f
                )
            let reach0 = Vector128.GetElement(reach, 0)
            let reach1 = Vector128.GetElement(reach, 1)
            let reach2 = Vector128.GetElement(reach, 2)
            let reach3 = Vector128.GetElement(reach, 3)
            let whole0 = int (floor reach0)
            let whole1 = int (floor reach1)
            let whole2 = int (floor reach2)
            let whole3 = int (floor reach3)

            let read =
                match setting.Read with
                | ReadCubic ->
                    let first0 = whole0 - 1
                    let first1 = whole1 - 1
                    let first2 = whole2 - 1
                    let first3 = whole3 - 1

                    let delay =
                        lanesOf
                            (reach0 - float32 first0)
                            (reach1 - float32 first1)
                            (reach2 - float32 first2)
                            (reach3 - float32 first3)

                    let h0 = ((delay - inLanes 1.0f) * (delay - inLanes 2.0f) * (delay - inLanes 3.0f)) / inLanes -6.0f
                    let h1 = (delay * (delay - inLanes 2.0f) * (delay - inLanes 3.0f)) / inLanes 2.0f
                    let h2 = (delay * (delay - inLanes 1.0f) * (delay - inLanes 3.0f)) / inLanes -2.0f
                    let h3 = (delay * (delay - inLanes 1.0f) * (delay - inLanes 2.0f)) / inLanes 6.0f

                    let tap offset =
                        lanesOf
                            (readAt (Array.item 0 lines) capacity written0 (first0 + offset))
                            (readAt (Array.item 1 lines) capacity written1 (first1 + offset))
                            (readAt (Array.item 2 lines) capacity written2 (first2 + offset))
                            (readAt (Array.item 3 lines) capacity written3 (first3 + offset))

                    ((h0 * tap 0 + h1 * tap 1) + h2 * tap 2) + h3 * tap 3
                | ReadLinear ->
                    let delay =
                        lanesOf
                            (reach0 - float32 whole0)
                            (reach1 - float32 whole1)
                            (reach2 - float32 whole2)
                            (reach3 - float32 whole3)

                    let tap offset =
                        lanesOf
                            (readAt (Array.item 0 lines) capacity written0 (whole0 + offset))
                            (readAt (Array.item 1 lines) capacity written1 (whole1 + offset))
                            (readAt (Array.item 2 lines) capacity written2 (whole2 + offset))
                            (readAt (Array.item 3 lines) capacity written3 (whole3 + offset))

                    (inLanes 1.0f - delay) * tap 0 + delay * tap 1

            let filtered = (loss * read + middle * last) + loss * beforeLast
            let carried =
                lanesOf
                    (Array.item index (Array.item 0 excitations))
                    (Array.item index (Array.item 1 excitations))
                    (Array.item index (Array.item 2 excitations))
                    (Array.item index (Array.item 3 excitations))

            let fed =
                match setting.Shape with
                | Unshaped -> filtered
                | Saturating drive -> HyperbolicTangent.lanes (inLanes drive * filtered) / inLanes drive

            let output = CutOff.vector (carried + decay * fed)
            let output0 = Vector128.GetElement(output, 0)
            let output1 = Vector128.GetElement(output, 1)
            let output2 = Vector128.GetElement(output, 2)
            let output3 = Vector128.GetElement(output, 3)

            Array.set (Array.item 0 lines) (int (written0 % int64 capacity)) output0
            Array.set (Array.item 1 lines) (int (written1 % int64 capacity)) output1
            Array.set (Array.item 2 lines) (int (written2 % int64 capacity)) output2
            Array.set (Array.item 3 lines) (int (written3 % int64 capacity)) output3
            Array.set (Array.item 0 blocks) index output0
            Array.set (Array.item 1 blocks) index output1
            Array.set (Array.item 2 blocks) index output2
            Array.set (Array.item 3 blocks) index output3

            fillFourLoop
                setting
                capacity
                excitations
                pitches
                lines
                blocks
                count
                (index + 1)
                (written0 + 1L)
                (written1 + 1L)
                (written2 + 1L)
                (written3 + 1L)
                read
                last

    /// <summary>
    /// Runs four strings together, a lane each, over blocks of one length.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="excitations">The four blocks put into the loops.</param>
    /// <param name="pitches">The four blocks of pitches in hertz.</param>
    /// <param name="states">The four strings before the blocks.</param>
    /// <returns>The four blocks and the four strings after them, or why it was refused.</returns>
    let fillFour setting excitations pitches states =
        let reference = Array.length (Array.item 0 excitations)

        let firstDifference =
            [ Array.length (Array.item 1 excitations)
              Array.length (Array.item 2 excitations)
              Array.length (Array.item 3 excitations)
              Array.length (Array.item 0 pitches)
              Array.length (Array.item 1 pitches)
              Array.length (Array.item 2 pitches)
              Array.length (Array.item 3 pitches) ]
            |> List.tryFind (fun length -> length <> reference)

        let firstCapacity = Array.length (Array.item 0 states).Line

        let otherCapacity =
            states |> Array.map (fun each -> Array.length each.Line) |> Array.tryFind (fun length -> length <> firstCapacity)

        match firstDifference, otherCapacity with
        | Some other, _ -> Error(BlocksDiffer(reference, other))
        | None, Some other -> Error(CapacitiesDiffer(firstCapacity, other))
        | None, None ->
            let count = reference
            let lines = Array.init 4 (fun lane -> Array.copy (Array.item lane states).Line)
            let blocks = Array.init 4 (fun _ -> Array.zeroCreate count)
            let capacity = Array.length (Array.item 0 lines)
            let last =
                lanesOf
                    (Array.item 0 states).Last
                    (Array.item 1 states).Last
                    (Array.item 2 states).Last
                    (Array.item 3 states).Last
            let beforeLast =
                lanesOf
                    (Array.item 0 states).BeforeLast
                    (Array.item 1 states).BeforeLast
                    (Array.item 2 states).BeforeLast
                    (Array.item 3 states).BeforeLast
            let blocks, states =
                fillFourLoop
                    setting
                    capacity
                    excitations
                    pitches
                    lines
                    blocks
                    count
                    0
                    (Array.item 0 states).Written
                    (Array.item 1 states).Written
                    (Array.item 2 states).Written
                    (Array.item 3 states).Written
                    last
                    beforeLast
            Ok(blocks, states)
