namespace Fonia.Kernels

/// <summary>
/// What a pick-up reads of the string it listens to.
/// </summary>
type PickupResponse =
    | Displacement
    | Velocity

/// <summary>
/// What a call of the pick-up kernel is told besides its blocks.
/// </summary>
type PickupSetting =
    {
        /// <summary>The sample rate in hertz.</summary>
        PickupRate: float32
        /// <summary>The read of the line between two whole samples.</summary>
        PickupRead: StringRead
        /// <summary>The place along the string as a fraction of its length, above nought and below one.</summary>
        PickupPlace: float32
        /// <summary>Whether the pick-up gives the displacement or its velocity.</summary>
        PickupGives: PickupResponse
    }

/// <summary>
/// Why a pick-up is refused.
/// </summary>
type PickupFault =
    | PositionOutsideRange of position: float32
    | PickupLowestPitchOutsideRange of lowest: float32 * least: float32 * greatest: float32
    | PickupCapacityTooSmall of capacity: int
    | PickupBlocksDiffer of signal: int * pitches: int

/// <summary>
/// The state of a pick-up: the last samples it listened to, the count of them, and its last displacement.
/// </summary>
[<NoEquality; NoComparison>]
type PickupState =
    private
        {
            /// <summary>The line: the last capacity samples heard, in a ring.</summary>
            Line: float32[]
            /// <summary>The count of samples heard, which says where the next goes.</summary>
            Written: int64
            /// <summary>The displacement of the last sample, which the velocity differences.</summary>
            LastDisplacement: float32
        }

module Pickup =

    /// <summary>
    /// The setting of a pick-up and the samples its line needs, from what a patch states.
    /// </summary>
    /// <param name="rate">The sample rate in hertz.</param>
    /// <param name="read">The read of the line.</param>
    /// <param name="position">The place along the string as a fraction of its length, above nought and below one.</param>
    /// <param name="response">Displacement or velocity.</param>
    /// <param name="lowest">The lowest pitch in hertz the string will be asked for, from 8 hertz to a quarter of the rate.</param>
    /// <returns>The setting and the capacity of its line, or every reason it is refused.</returns>
    /// <remarks>
    /// A number that is not a number is outside every range. The line holds the delay of the lowest pitch at the position and four samples more.
    /// </remarks>
    let setting rate read position response lowest =
        let least = 8.0f
        let greatest = rate / 4.0f

        let faults =
            [ match position > 0.0f && position < 1.0f with
              | true -> ()
              | false -> PositionOutsideRange position
              match lowest >= least && lowest <= greatest with
              | true -> ()
              | false -> PickupLowestPitchOutsideRange(lowest, least, greatest) ]

        match faults with
        | [] ->
            Ok(
                { PickupRate = rate
                  PickupRead = read
                  PickupPlace = position
                  PickupGives = response },
                int (ceil (position * rate / lowest)) + 8
            )
        | found -> Error found

    /// <summary>
    /// A pick-up that has heard nothing.
    /// </summary>
    /// <param name="capacity">The samples the line holds, at least eight.</param>
    /// <returns>The pick-up, or why it was refused.</returns>
    let create capacity =
        match capacity < 8 with
        | true -> Error(PickupCapacityTooSmall capacity)
        | false ->
            Ok
                { Line = Array.zeroCreate capacity
                  Written = 0L
                  LastDisplacement = 0.0f }

    /// <summary>
    /// What a pick-up carries, so that a host that keeps its state in numbers can store it.
    /// </summary>
    /// <param name="state">The pick-up.</param>
    /// <returns>The line, the count of samples heard and the last displacement.</returns>
    /// <remarks>
    /// The line is the pick-up's own array, not a copy: it must be read and never written.
    /// </remarks>
    let parts state = state.Line, state.Written, state.LastDisplacement

    /// <summary>
    /// The pick-up that carries what `parts` gave.
    /// </summary>
    /// <param name="line">The line, at least eight samples, which the pick-up now owns.</param>
    /// <param name="written">The count of samples heard.</param>
    /// <param name="lastDisplacement">The last displacement.</param>
    /// <returns>The pick-up, or why it was refused.</returns>
    let restore line written lastDisplacement =
        match Array.length line < 8 with
        | true -> Error(PickupCapacityTooSmall(Array.length line))
        | false ->
            Ok
                { Line = line
                  Written = written
                  LastDisplacement = lastDisplacement }

    /// <summary>
    /// Whether two pick-ups are the same in every sample of their lines and every number they carry, bit for bit.
    /// </summary>
    /// <param name="first">The first pick-up.</param>
    /// <param name="second">The second pick-up.</param>
    /// <returns>True when they are equal.</returns>
    let equal first second =
        let same left right = System.BitConverter.SingleToUInt32Bits left = System.BitConverter.SingleToUInt32Bits right

        first.Written = second.Written
        && same first.LastDisplacement second.LastDisplacement
        && Array.length first.Line = Array.length second.Line
        && Array.forall2 same first.Line second.Line

    /// <summary>
    /// Reads a value of a pick-up's line a number of samples before the next write.
    /// </summary>
    /// <param name="line">The line.</param>
    /// <param name="capacity">The number of samples the line holds.</param>
    /// <param name="written">The count of samples written before the read.</param>
    /// <param name="back">The samples before the next write to read, at least one.</param>
    /// <returns>The value in the ring.</returns>
    let inline private readAt line capacity written back =
        let position = int (written % int64 capacity)
        Array.item ((position - back + capacity) % capacity) line

    /// <summary>
    /// Writes the samples of a block into copies of the line, one after the other, and gives back the block and the pick-up after it.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="capacity">The samples the line holds.</param>
    /// <param name="signal">The signal.</param>
    /// <param name="pitches">The pitches.</param>
    /// <param name="line">The line, made by the call.</param>
    /// <param name="block">The block, made by the call.</param>
    /// <param name="length">The number of samples.</param>
    /// <param name="index">The sample to make next.</param>
    /// <param name="written">The count of samples written before it.</param>
    /// <param name="last">The displacement of the sample before it.</param>
    /// <returns>The block and the pick-up.</returns>
    [<TailCall>]
    let rec private fillLoop setting capacity signal pitches line block length index written last =
        match index = length with
        | true ->
            block,
            { Line = line
              Written = written
              LastDisplacement = last }
        | false ->
            let wanted = setting.PickupPlace * (setting.PickupRate / Array.item index pitches)

            let reach =
                match wanted >= 2.0f with
                | true -> min (float32 (capacity - 4)) wanted
                | false -> 2.0f

            let whole = int (floor reach)
            let at back = readAt line capacity written back

            let read =
                match setting.PickupRead with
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

            let heard = Array.item index signal
            let displacement = CutOff.scalar (heard - read)

            let output =
                match setting.PickupGives with
                | Displacement -> displacement
                | Velocity -> CutOff.scalar (displacement - last)

            Array.set line (int (written % int64 capacity)) (CutOff.scalar heard)
            Array.set block index output
            fillLoop setting capacity signal pitches line block length (index + 1) (written + 1L) displacement

    /// <summary>
    /// What a pick-up gives for a signal and a pitch for each sample, and the pick-up after it.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="signal">The signal of the string, as many samples as the pitches.</param>
    /// <param name="pitches">The pitch of the string in hertz at each sample.</param>
    /// <param name="state">The pick-up before the block, which is not changed.</param>
    /// <returns>The block and the pick-up after it, or the fault of blocks of different lengths.</returns>
    /// <remarks>
    /// For each sample, in single precision and in this order: the period is the rate over the pitch; the delay wanted is the position times the period; it is held to the nearest the line can make, from two samples to the line's capacity less four, and a delay that is not a number is two; the delay is split as the string kernel splits its read (whole samples and a fraction in [1, 2) for the four-tap Lagrange read, or whole samples and a fraction for the linear read), and the signal that many samples ago is read between the stored samples exactly as the string kernel reads its line (the previous sample is one sample ago); the displacement is the signal minus that read, set to zero when its magnitude is below the cut-off; the velocity is the displacement minus the last displacement; the signal, set to zero when below the cut-off, is stored. The displacement of a harmonic of a string is zero when the position times the number of the harmonic is a whole number: a comb whose notches are the harmonics that have a node at the place (Jaffe and Smith 1983, recalled to be confirmed; not read).
    /// </remarks>
    let fill setting signal pitches state =
        let length = Array.length signal

        match length = Array.length pitches with
        | false -> Error(PickupBlocksDiffer(length, Array.length pitches))
        | true ->
            Ok(
                fillLoop
                    setting
                    (Array.length state.Line)
                    signal
                    pitches
                    (Array.copy state.Line)
                    (Array.zeroCreate length)
                    length
                    0
                    state.Written
                    state.LastDisplacement
            )
