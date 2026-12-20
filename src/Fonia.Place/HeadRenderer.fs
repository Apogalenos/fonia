namespace Fonia.Place

open System
open System.Runtime.Intrinsics
open Fonia.Kernels
open Fonia.Primitives

/// <summary>
/// What a head renderer is made of: the head, the filter of each ear, the model of the distance gain, and how fast an ear's delay may move.
/// </summary>
type HeadSetting =
    {
        /// The head: its radius, the speed of sound and the rate.
        SettingHead: HeadModel
        /// What each ear does to a sound beyond its delay.
        SettingEars: EarFilter
        /// The gain a distance gives, applied to the distance from the listener at each sample.
        SettingAttenuation: DistanceModel
        /// The most the delay between the ears may change from one sample to the next, in samples: a jump of the pose moves the read position at this speed.
        SettingSlew: float32
    }

/// <summary>
/// Why a renderer is not made.
/// </summary>
type StartFault =
    | NoSlots
    | SlewOutsideRange of slew: float32

/// <summary>
/// Why a block is not rendered.
/// </summary>
type RenderFault =
    | SlotCountDiffers of expected: int * found: int
    | OutOfSequence of expected: int64 * found: int64
    | TrajectoryDoesNotCover of frames: int * covered: int
    | OutputShorter of frames: int * left: int * right: int
    | WorkspaceSlotsDiffer of expected: int * found: int
    | WorkspaceCapacityDiffers of expected: int * found: int
    | BlockLongerThanWorkspace of frames: int * largest: int
    | VoiceBeginsOutsideBlock of slot: int * began: int64 * first: int64 * frames: int
    | BedShorterThanBlock of frames: int * bed: int
    | StoreHoldsNoFrames
    | WindowOutsideStore of offset: int * count: int * frames: int
    | StatesAreOneStore
    | StateStoreDiffers of slots: int * capacity: int * foundSlots: int * foundCapacity: int

/// <summary>
/// Why a workspace is not made.
/// </summary>
type WorkspaceFault = LargestBlockBelowOne of frames: int

/// <summary>
/// What the renderer remembers of a slot between two blocks.
/// </summary>
/// <remarks>
/// A slot that sounded keeps the generation of its instance, the last samples of its dry sound as many as the delay line
/// reaches back (positive zero before the voice began), the smoothed delay between the ears at the last sample, and where its
/// source was: the last ramp of its motion and the last sample, whose position the source keeps while the tail plays out. A slot
/// that is Silent plays its tail out from this memory, with no dry sound, and is forgotten once the tail is zero; a slot whose
/// instance is another one, or that was never heard, starts from silence.
/// </remarks>
type SlotMemory =
    | Vacant
    | Remembered of generation: int * tail: float32[] * delay: float32 * ramp: SourceRamp * last: int64

/// <summary>
/// The renderer's state: a setting, the memory of each slot and the frame the next block must start at.
/// </summary>
[<NoEquality; NoComparison>]
type HeadState =
    private
        {
            /// The setting.
            StateSetting: HeadSetting
            /// The memory of each slot.
            StateSlots: SlotMemory[]
            /// The first frame of the next block, once there was a first block.
            StateNext: int64 voption
        }

module private HeadBodies =

    /// <summary>
    /// What a slot remembers between two blocks apart from its tail: nothing, or the generation of its instance, the smoothed delay between the ears at the last sample, and where its source was.
    /// </summary>
    [<Struct>]
    type SlotCell =
        | Unheard
        | Heard of generation: int * delay: float32 * ramp: SourceRamp * last: int64

    /// <summary>
    /// The number of samples of dry sound a head keeps behind a block, which is also the longest read.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <returns>The capacity.</returns>
    let capacityOf setting = DelayRange.ringCapacity (HeadModel.earRange setting.SettingHead)

    /// <summary>
    /// What a block of geometry fills for a voice.
    /// </summary>
    [<Struct>]
    type Quantity =
        | SignedDelay
        | LateralShare
        | Range

    /// <summary>
    /// The geometry of a source and a head at one sample: the share of the unit direction along the head's right axis, and the distance.
    /// </summary>
    /// <param name="position">Where the head is.</param>
    /// <param name="orientation">How the head is turned.</param>
    /// <param name="source">The source's position.</param>
    /// <returns>The share, held between minus one and one, and the distance in double; both zero where the source is at the head.</returns>
    /// <remarks>
    /// With the orientation w + xi + yj + zk the head's right axis in the world is (1 - 2(y y + z z), 2(x y + w z), 2(x z - w y))
    /// (the first column of the rotation matrix). The offset is divided by its largest component before any square, so that
    /// nothing overflows or underflows and the length is at least one, whence the share's magnitude is at most one up to a
    /// rounding, which the final hold removes. Only + - * / and a square root, in double, in the written order.
    /// </remarks>
    let shareAndRange position orientation source =
        let (Point.Axes(px, py, pz)) = position
        let (Quaternion.Components(w, x, y, z)) = orientation
        let struct (sx, sy, sz) = source
        let dx = sx - px
        let dy = sy - py
        let dz = sz - pz
        let largest = max (abs dx) (max (abs dy) (abs dz))

        if largest = 0.0 then
            struct (0.0, 0.0)
        else
            let a = dx / largest
            let b = dy / largest
            let c = dz / largest
            let across = a * (1.0 - 2.0 * (y * y + z * z)) + b * (2.0 * (x * y + w * z)) + c * (2.0 * (x * z - w * y))
            let norm = sqrt (a * a + b * b + c * c)
            struct (max (-1.0) (min 1.0 (across / norm)), largest * norm)

    /// <summary>
    /// One value of a geometry body.
    /// </summary>
    /// <param name="quantity">What is given.</param>
    /// <param name="head">The head.</param>
    /// <param name="start">The sample of the stretch's first value.</param>
    /// <param name="piece">The piece of the trajectory.</param>
    /// <param name="ramp">The ramp of the source.</param>
    /// <param name="freeze">The sample whose position the source keeps, if it keeps one.</param>
    /// <param name="index">The index from the start of the stretch.</param>
    /// <returns>The value.</returns>
    /// <remarks>
    /// The delay is Woodworth's, in samples, rounded once to float32; the share is rounded once to float32; the distance is held at 3.0e38 metres, below the largest float32, and rounded once.
    /// </remarks>
    let geometryNumber quantity head start piece ramp freeze index =
        let sample = start + int64 index
        let pose = Piece.poseAt piece sample

        let held =
            match freeze with
            | ValueSome kept -> kept
            | ValueNone -> sample

        let struct (share, range) = shareAndRange pose.Position pose.Orientation (SourceRamp.positionAt ramp held)

        match quantity with
        | SignedDelay -> float32 (Woodworth.delaySamples head share)
        | LateralShare -> float32 share
        | Range -> float32 (min range 3.0e38)

    /// <summary>
    /// A body that gives, at each sample of a stretch, the delay between the ears, the lateral share or the distance of the source.
    /// </summary>
    [<Struct>]
    type GeometryBody =
        {
            /// What is given.
            GeometryQuantity: Quantity
            /// The head.
            GeometryHead: HeadModel
            /// The sample of the first value.
            GeometryStart: int64
            /// The piece of the trajectory.
            GeometryPiece: Piece
            /// The ramp of the source.
            GeometryRamp: SourceRamp
            /// The sample whose position of the ramp the source keeps, or nothing when it follows the ramp.
            GeometryFreeze: int64 voption
        }
        interface IIndexBody with
            /// <summary>The value at one index.</summary>
            /// <param name="index">The index.</param>
            /// <returns>The value.</returns>
            member body.Number index = geometryNumber body.GeometryQuantity body.GeometryHead body.GeometryStart body.GeometryPiece body.GeometryRamp body.GeometryFreeze index

            /// <summary>The values at four consecutive indices.</summary>
            /// <param name="first">The first index.</param>
            /// <returns>The values, each as the scalar form gives it.</returns>
            member body.Lanes first =
                Vector128.Create(
                    geometryNumber body.GeometryQuantity body.GeometryHead body.GeometryStart body.GeometryPiece body.GeometryRamp body.GeometryFreeze first,
                    geometryNumber body.GeometryQuantity body.GeometryHead body.GeometryStart body.GeometryPiece body.GeometryRamp body.GeometryFreeze (first + 1),
                    geometryNumber body.GeometryQuantity body.GeometryHead body.GeometryStart body.GeometryPiece body.GeometryRamp body.GeometryFreeze (first + 2),
                    geometryNumber body.GeometryQuantity body.GeometryHead body.GeometryStart body.GeometryPiece body.GeometryRamp body.GeometryFreeze (first + 3)
                )

    /// <summary>
    /// The slew limiter of the delay between the ears: a recurrence whose state is the delay now.
    /// </summary>
    [<Struct>]
    type SlewBody =
        {
            /// The most the delay may move in one sample.
            SlewMost: float32
        }

        interface IRecurrenceBody<float32> with
            /// <summary>The delay after one sample.</summary>
            /// <param name="state">The delay before the sample.</param>
            /// <param name="target">The delay the geometry asks for at the sample.</param>
            /// <returns>The delay written and the new state, the same.</returns>
            /// <remarks>
            /// Moves towards the target by at most the slew and reaches it exactly when it is within the slew; a delay in
            /// samples is not a signal, so the cut-off of ADR-0009 has nothing to cut.
            /// </remarks>
            member body.Step(state, target) =
                let difference = target - state

                let next =
                    match difference > body.SlewMost, difference < -body.SlewMost with
                    | true, _ -> state + body.SlewMost
                    | false, true -> state - body.SlewMost
                    | false, false -> target

                struct (next, next)

    /// <summary>
    /// What a voice gives to the channels: the dry samples behind a tail and, for each frame, the smoothed delay, the share and the gain of the distance.
    /// </summary>
    [<Struct>]
    type VoiceRead =
        {
            /// The tail of the slot's dry sound followed by the block's dry sound.
            ReadCombined: float32[]
            /// The smoothed delay between the ears at each frame, positive when the left ear is the late one.
            ReadDelays: float32[]
            /// The lateral share at each frame.
            ReadShares: float32[]
            /// The gain of the distance at each frame.
            ReadAttenuation: float32[]
        }

    /// <summary>
    /// A channel of the output.
    /// </summary>
    [<Struct>]
    type Ear =
        | LeftEar
        | RightEar

    /// <summary>
    /// What a voice adds to one ear at one frame.
    /// </summary>
    /// <param name="ear">The ear.</param>
    /// <param name="filter">What the ear does beyond its delay.</param>
    /// <param name="range">The range of the delay read.</param>
    /// <param name="capacity">The number of samples of tail in front of the block in each combined array.</param>
    /// <param name="read">The voice.</param>
    /// <param name="index">The frame in the block.</param>
    /// <returns>The dry sound read at the ear's delay by a linear interpolation (the order of operations of FractionalRead.interpolate), times the gain of the ear times the gain of the distance.</returns>
    /// <remarks>
    /// The far ear reads 1 + the delay between the ears behind the frame, the near ear 1: one sample is the least delay a read range allows.
    /// </remarks>
    let contribution ear filter range capacity read index =
        let signed = read.ReadDelays[index]

        let driving =
            match ear with
            | LeftEar -> 1.0f + max signed 0.0f
            | RightEar -> 1.0f + max (-signed) 0.0f

        let position = FractionalRead.position range driving
        let at = capacity + index - position.WholeSamples
        let value = FractionalRead.interpolate read.ReadCombined[at] read.ReadCombined[at - 1] position.FractionOfSample
        let share = read.ReadShares[index]

        let earGain =
            match ear with
            | LeftEar -> EarFilter.leftGain filter share
            | RightEar -> EarFilter.rightGain filter share

        value * (earGain * read.ReadAttenuation[index])

    /// <summary>
    /// The sum over the voices at one frame, from the first slot.
    /// </summary>
    /// <param name="ear">The ear.</param>
    /// <param name="filter">What the ear does beyond its delay.</param>
    /// <param name="range">The range of the delay read.</param>
    /// <param name="capacity">The number of samples of tail.</param>
    /// <param name="reads">The workspace's reads in slot order.</param>
    /// <param name="audible">Whether each slot adds to the sum: a slot that sounds or that remembered a tail to play out.</param>
    /// <param name="index">The frame.</param>
    /// <param name="slot">The slot to add next.</param>
    /// <param name="total">The sum so far, positive zero before the first.</param>
    /// <returns>The sum.</returns>
    [<TailCall>]
    let rec summed ear filter range capacity reads audible index slot total =
        match slot with
        | _ when slot >= Array.length audible -> total
        | _ when Array.item slot audible -> summed ear filter range capacity reads audible index (slot + 1) (total + contribution ear filter range capacity (Array.item slot reads) index)
        | _ -> summed ear filter range capacity reads audible index (slot + 1) total

    /// <summary>
    /// A body that gives one ear's output at each frame of a block.
    /// </summary>
    [<Struct>]
    type ChannelBody =
        {
            /// The ear.
            ChannelEar: Ear
            /// What the ear does beyond its delay.
            ChannelFilter: EarFilter
            /// The range of the delay read.
            ChannelRange: DelayRange
            /// The number of samples of tail.
            ChannelCapacity: int
            /// The workspace's reads in slot order.
            ChannelReads: VoiceRead[]
            /// Whether each slot adds to the sum.
            ChannelAudible: bool[]
        }

        interface IIndexBody with
            /// <summary>The output at one frame.</summary>
            /// <param name="index">The frame.</param>
            /// <returns>The sum of the voices, from positive zero, in slot order.</returns>
            member body.Number index =
                summed body.ChannelEar body.ChannelFilter body.ChannelRange body.ChannelCapacity body.ChannelReads body.ChannelAudible index 0 0.0f

            /// <summary>The output at four consecutive frames.</summary>
            /// <param name="first">The first frame.</param>
            /// <returns>The four, each as the scalar form gives it.</returns>
            member body.Lanes first =
                Vector128.Create(
                    summed body.ChannelEar body.ChannelFilter body.ChannelRange body.ChannelCapacity body.ChannelReads body.ChannelAudible first 0 0.0f,
                    summed body.ChannelEar body.ChannelFilter body.ChannelRange body.ChannelCapacity body.ChannelReads body.ChannelAudible (first + 1) 0 0.0f,
                    summed body.ChannelEar body.ChannelFilter body.ChannelRange body.ChannelCapacity body.ChannelReads body.ChannelAudible (first + 2) 0 0.0f,
                    summed body.ChannelEar body.ChannelFilter body.ChannelRange body.ChannelCapacity body.ChannelReads body.ChannelAudible (first + 3) 0 0.0f
                )

    /// <summary>
    /// A body that copies a block as it is.
    /// </summary>
    [<Struct>]
    type CopyBody =
        interface IMapBody with
            /// <summary>The element, unchanged.</summary>
            /// <param name="value">The element.</param>
            /// <returns>The same number, bit for bit.</returns>
            member body.Number value = value

            /// <summary>The four elements, unchanged.</summary>
            /// <param name="values">The four elements.</param>
            /// <returns>The same four, bit for bit.</returns>
            member body.Lanes values = values

    /// <summary>
    /// A body that adds the bed's sample to the sum of the voices at the same frame.
    /// </summary>
    [<Struct>]
    type BedBody =
        interface IPairBody with
            /// <summary>The sum of the voices and the bed at one frame.</summary>
            /// <param name="voices">The sum of the voices.</param>
            /// <param name="bed">The bed's sample.</param>
            /// <returns>The two added in float32, the bed last.</returns>
            member body.Number(voices, bed) = voices + bed

            /// <summary>The same on four frames.</summary>
            /// <param name="voices">The sums of the voices.</param>
            /// <param name="bed">The bed's samples.</param>
            /// <returns>The four sums, each as Number gives it.</returns>
            member body.Lanes(voices, bed) = Vector128.Add(voices, bed)

    /// <summary>
    /// How the source of a voice moves over a block.
    /// </summary>
    [<Struct>]
    type Motion =
        | Steady of ramp: SourceRamp
        | Moving of segments: MotionSegment list

    /// <summary>
    /// What a slot holds for a block.
    /// </summary>
    [<Struct>]
    type Content =
        | Idle
        | Playing of generation: int * began: int64 * motion: Motion

    /// <summary>
    /// What a render reads of its input: the block's dry voices and the renderer's state before it, as the value form and the preallocated form give them.
    /// </summary>
    /// <remarks>
    /// A function shape for static dispatch: implemented by an immutable struct and passed as a type argument, so that the one
    /// core of the renderer reads either form with no closure and no allocation.
    /// </remarks>
    type IStreamInput =
        /// <summary>The number of frames of the block.</summary>
        /// <returns>The frames.</returns>
        abstract Frames: int

        /// <summary>The first frame of the block on the sample clock.</summary>
        /// <returns>The frame.</returns>
        abstract First: int64

        /// <summary>The number of slots the block holds.</summary>
        /// <returns>The slots.</returns>
        abstract SourceSlots: int

        /// <summary>The number of slots the state remembers.</summary>
        /// <returns>The slots.</returns>
        abstract StateSlots: int

        /// <summary>The first frame the state expects, once there was a block.</summary>
        /// <returns>The frame, or nothing before the first block.</returns>
        abstract Next: int64 voption

        /// <summary>What a slot holds for the block.</summary>
        /// <param name="slot">The slot.</param>
        /// <returns>Idle, or the voice's generation, begin frame and motion.</returns>
        abstract Content: slot: int -> Content

        /// <summary>The dry samples of a slot's voice.</summary>
        /// <param name="slot">The slot.</param>
        /// <returns>One sample for each frame; empty for a slot that holds nothing.</returns>
        abstract Dry: slot: int -> ReadOnlySpan<float32>

        /// <summary>What the state remembers of a slot apart from its tail.</summary>
        /// <param name="slot">The slot.</param>
        /// <returns>Nothing, or the generation, delay, source and last sample.</returns>
        abstract Cell: slot: int -> SlotCell

        /// <summary>The tail a slot remembers.</summary>
        /// <param name="slot">The slot.</param>
        /// <returns>The capacity's worth of samples if the slot is remembered; what it holds otherwise means nothing.</returns>
        abstract Tail: slot: int -> ReadOnlySpan<float32>

/// <summary>
/// The memory a caller lends to the renderer for the signals between the stages of one block: for each slot the dry sound behind its tail, the delays, the shares and the gains of the distance.
/// </summary>
/// <remarks>
/// Made once from a state and the largest block, passed to each render and never held by the renderer: it is not part of a
/// state or of a result, what it held before a render means nothing, and every part a render reads it has written first
/// (ADR-0013 rules 1 and 2). It belongs to one render at a time: a thread has its own.
/// </remarks>
[<NoEquality; NoComparison>]
type HeadWorkspace =
    private
        {
            /// The number of slots it serves.
            WorkSlots: int
            /// The largest block it serves.
            WorkFrames: int
            /// The number of samples of tail it reserves for each slot.
            WorkCapacity: int
            /// What each slot's voice gives to the channels.
            WorkReads: HeadBodies.VoiceRead[]
            /// What each slot remembers after the block being rendered, until the render has written it to the next state.
            WorkNext: HeadBodies.SlotCell[]
            /// Whether each slot adds to the sum of the voices in the block being rendered.
            WorkAudible: bool[]
        }

/// <summary>
/// The renderer's state made once in memory a caller keeps and lends: the setting, the frame the next block starts at, what each slot remembers and the tails of the slots that sound.
/// </summary>
/// <remarks>
/// The same facts as a HeadState, in arrays made once from the slot count and the capacity (ADR-0004 rule 2: a device's callback
/// allocates nothing). A render READS one store and WRITES the next state into ANOTHER that the caller lends; the one read is
/// never written, so the transition stays a function from a state to a state, and the caller swaps the two after each call.
/// Written only by the renderer's render from a store, through Array.fill and Array.blit, whole, and by nothing else: what
/// a render does not write (the tail of a slot that is not remembered) means nothing. The value form is HeadState, reached
/// by HeadStateStore.toState, which allocates and is for tests and oracles.
/// </remarks>
[<NoEquality; NoComparison>]
type HeadStateStore =
    private
        {
            /// The setting, one element, the renderer's own: a render copies it into the store it writes.
            StoreSetting: HeadSetting[]
            /// The first frame of the next block, once there was a first block, one element.
            StoreNext: int64 voption[]
            /// What each slot remembers apart from its tail.
            StoreCells: HeadBodies.SlotCell[]
            /// The tails of the slots, a slot's after the previous slot's, each as long as the capacity.
            StoreTails: float32[]
            /// The number of samples of tail of a slot.
            StoreCapacity: int
        }

module HeadStateStore =

    /// <summary>
    /// Makes a store that holds a state.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The store, holding exactly the state's setting, next frame, generations, delays, sources and tails.</returns>
    /// <remarks>
    /// Allocates: it is made once, off the callback thread.
    /// </remarks>
    let ofState state =
        let slots = Array.length state.StateSlots
        let reserved = HeadBodies.capacityOf state.StateSetting

        let store =
            { StoreSetting = [| state.StateSetting |]
              StoreNext = [| state.StateNext |]
              StoreCells = Array.create slots HeadBodies.Unheard
              StoreTails = Array.zeroCreate<float32> (slots * reserved)
              StoreCapacity = reserved }

        state.StateSlots
        |> Array.iteri (fun slot memory ->
            match memory with
            | Vacant -> ()
            | Remembered(generation, tail, delay, ramp, last) ->
                Array.fill store.StoreCells slot 1 (HeadBodies.Heard(generation, delay, ramp, last))
                Array.blit tail 0 store.StoreTails (slot * reserved) reserved)

        store

    /// <summary>
    /// Resumes a store after blocks that were given up.
    /// </summary>
    /// <param name="store">The store the next window reads, owned by the caller.</param>
    /// <remarks>The next frame is forgotten, so any block is the next, and every tail is cleared, so that nothing of the sound before the gap is heard after it; what each slot remembers apart from its tail (its generation, delay, ramp and last gain) is kept, so a source that goes on sounding goes on. Writes into arrays made with the store, nothing allocated.</remarks>
    let resume store =
        Array.fill store.StoreNext 0 1 ValueNone
        Array.fill store.StoreTails 0 (Array.length store.StoreTails) 0.0f

    /// <summary>
    /// Makes another store of the shape of one, holding no block yet and no slot remembered: the second of the pair a caller uses in turn.
    /// </summary>
    /// <param name="store">The store whose size and setting are taken.</param>
    /// <returns>The store.</returns>
    let spare store =
        { StoreSetting = Array.copy store.StoreSetting
          StoreNext = [| ValueNone |]
          StoreCells = Array.create (Array.length store.StoreCells) HeadBodies.Unheard
          StoreTails = Array.zeroCreate<float32> (Array.length store.StoreTails)
          StoreCapacity = store.StoreCapacity }

    /// <summary>
    /// The state a store holds, as a value.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The state, in which a slot that is not remembered is Vacant whatever its tail holds.</returns>
    /// <remarks>
    /// Allocates: for tests and oracles.
    /// </remarks>
    let toState store =
        { StateSetting = store.StoreSetting[0]
          StateSlots =
            Array.init (Array.length store.StoreCells) (fun slot ->
                match store.StoreCells[slot] with
                | HeadBodies.Unheard -> Vacant
                | HeadBodies.Heard(generation, delay, ramp, last) -> Remembered(generation, Array.sub store.StoreTails (slot * store.StoreCapacity) store.StoreCapacity, delay, ramp, last))
          StateNext = store.StoreNext[0] }

    /// <summary>
    /// A copy of a store, whole.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>Another store with every array copied, tails of slots that are not remembered included.</returns>
    let clone store =
        { StoreSetting = Array.copy store.StoreSetting
          StoreNext = Array.copy store.StoreNext
          StoreCells = Array.copy store.StoreCells
          StoreTails = Array.copy store.StoreTails
          StoreCapacity = store.StoreCapacity }

    /// <summary>
    /// Whether two stores hold the same bits in every array, tails of slots that are not remembered included.
    /// </summary>
    /// <param name="first">The first store.</param>
    /// <param name="second">The second store.</param>
    /// <returns>True when every cell, every tail sample and the next frame are the same bit for bit and the setting is the same value.</returns>
    let identical first second =
        let sameCell cells =
            match cells with
            | HeadBodies.Unheard, HeadBodies.Unheard -> true
            | HeadBodies.Heard(generation, delay, ramp, last), HeadBodies.Heard(otherGeneration, otherDelay, otherRamp, otherLast) ->
                generation = otherGeneration
                && BitConverter.SingleToUInt32Bits delay = BitConverter.SingleToUInt32Bits otherDelay
                && ramp = otherRamp
                && last = otherLast
            | HeadBodies.Unheard, HeadBodies.Heard _
            | HeadBodies.Heard _, HeadBodies.Unheard -> false

        Array.length first.StoreCells = Array.length second.StoreCells
        && first.StoreCapacity = second.StoreCapacity
        && first.StoreNext[0] = second.StoreNext[0]
        && LanguagePrimitives.PhysicalEquality first.StoreSetting[0] second.StoreSetting[0]
        && Array.forall sameCell (Array.zip first.StoreCells second.StoreCells)
        && Array.forall2 (fun a b -> BitConverter.SingleToUInt32Bits a = BitConverter.SingleToUInt32Bits b) first.StoreTails second.StoreTails

    /// <summary>
    /// The number of slots a store serves.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The slots.</returns>
    let slotCount store = Array.length store.StoreCells

    /// <summary>
    /// The number of samples of tail of each slot of a store.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The capacity.</returns>
    let capacity store = store.StoreCapacity

module HeadRenderer =

    open HeadBodies

    /// <summary>
    /// The default slew: the delay between the ears moves by at most 1/32 sample a sample.
    /// </summary>
    /// <returns>The slew.</returns>
    /// <remarks>
    /// A head turning at 1000 degrees a second moves the delay by about 0.009 samples a sample at 48000 hertz, so a real
    /// movement is never limited; a jump of 90 degrees (31 samples) is crossed in about 1000 samples (20 ms) with the read position moving at
    /// at most 1 + 1/32 times the speed of the sound: a pitch change of at most 3 percent while it lasts. A judgement, not a measurement.
    /// </remarks>
    let defaultSlew () = 0.03125f

    /// <summary>
    /// Starts a renderer with every slot empty.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="slots">The number of voice slots, at least one.</param>
    /// <returns>The state, or what is wrong.</returns>
    let start setting slots =
        match slots < 1, not (setting.SettingSlew > 0.0f && setting.SettingSlew <= 1.0f) with
        | true, _ -> Error NoSlots
        | false, true -> Error(SlewOutsideRange setting.SettingSlew)
        | false, false ->
            Ok
                { StateSetting = setting
                  StateSlots = Array.create slots Vacant
                  StateNext = ValueNone }

    /// <summary>
    /// What each slot remembers.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The memories in slot order.</returns>
    let memories state = List.ofArray state.StateSlots

    /// <summary>
    /// The number of samples of dry sound each slot keeps behind the block, which is also the longest read.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The capacity.</returns>
    let capacity state = capacityOf state.StateSetting

    /// <summary>
    /// Makes the memory for a number of slots and a capacity.
    /// </summary>
    /// <param name="slots">The number of slots.</param>
    /// <param name="reserved">The number of samples of tail of a slot.</param>
    /// <param name="largest">The most frames of any block, at least one.</param>
    /// <returns>The workspace, or the largest block below one.</returns>
    let private workspaceShaped slots reserved largest =
        if largest < 1 then
            Error(LargestBlockBelowOne largest)
        else
            Ok
                { WorkSlots = slots
                  WorkFrames = largest
                  WorkCapacity = reserved
                  WorkReads =
                    Array.init slots (fun _ ->
                        { ReadCombined = Array.zeroCreate<float32> (reserved + largest)
                          ReadDelays = Array.zeroCreate<float32> largest
                          ReadShares = Array.zeroCreate<float32> largest
                          ReadAttenuation = Array.zeroCreate<float32> largest })
                  WorkNext = Array.create slots Unheard
                  WorkAudible = Array.zeroCreate<bool> slots }

    /// <summary>
    /// Makes the memory a caller lends to every render of a state's stream.
    /// </summary>
    /// <param name="state">The state, which fixes the number of slots and the capacity.</param>
    /// <param name="largest">The most frames of any block that will be rendered with it, at least one.</param>
    /// <returns>The workspace, or the largest block below one.</returns>
    /// <remarks>
    /// Four arrays for each slot: the tail and the block's dry sound (the capacity and the largest block), and the delays,
    /// the shares and the gains of the distance (the largest block): 16 bytes a frame and 4 a sample of capacity for each
    /// slot, once, and what each slot adds to the sum and remembers. The renderer never keeps it between calls.
    /// </remarks>
    let workspace state largest = workspaceShaped (Array.length state.StateSlots) (capacity state) largest

    /// <summary>
    /// Makes the memory a caller lends to every render of a stream whose state is kept in stores.
    /// </summary>
    /// <param name="store">The state store, which fixes the number of slots and the capacity.</param>
    /// <param name="largest">The most frames of any block that will be rendered with it, at least one.</param>
    /// <returns>The workspace, or the largest block below one.</returns>
    let workspaceFor store largest = workspaceShaped (HeadStateStore.slotCount store) (HeadStateStore.capacity store) largest

    /// <summary>
    /// The length of the overlap of a piece with a stretch of frames.
    /// </summary>
    /// <param name="first">The first frame of the stretch.</param>
    /// <param name="until">The frame after its last.</param>
    /// <param name="piece">The piece.</param>
    /// <returns>The number of frames in both, or zero.</returns>
    let private overlap first until piece =
        max 0L (min until piece.Until - max first piece.From)

    /// <summary>
    /// Fills one quantity of the geometry over a segment of a voice's motion, a piece of the trajectory at a time.
    /// </summary>
    /// <param name="head">The head.</param>
    /// <param name="quantity">What to fill.</param>
    /// <param name="first">The first frame of the block.</param>
    /// <param name="low">The first frame of the segment.</param>
    /// <param name="high">The frame after the segment's last.</param>
    /// <param name="ramp">The ramp of the source over the segment.</param>
    /// <param name="freeze">The sample whose position the source keeps, if it keeps one.</param>
    /// <param name="pieces">The pieces of the trajectory not yet visited.</param>
    /// <param name="target">The workspace's array of the quantity, written only through the block application.</param>
    [<TailCall>]
    let rec private fillPieces head quantity first low high ramp freeze pieces target =
        match pieces with
        | [] -> ()
        | piece :: rest ->
            match overlap low high piece with
            | 0L -> ()
            | length ->
                let offset = max low piece.From - first

                let body =
                    { GeometryQuantity = quantity
                      GeometryHead = head
                      GeometryStart = first + offset
                      GeometryPiece = piece
                      GeometryRamp = ramp
                      GeometryFreeze = freeze }

                BlockApplication.fillNumbers body (Span<float32>(target, int offset, int length))

            fillPieces head quantity first low high ramp freeze rest target

    /// <summary>
    /// Fills one quantity of the geometry over a voice's motion, a segment at a time.
    /// </summary>
    /// <param name="head">The head.</param>
    /// <param name="quantity">What to fill.</param>
    /// <param name="first">The first frame of the block.</param>
    /// <param name="offset">The frames of the block before the segments not yet visited.</param>
    /// <param name="motion">The segments not yet visited.</param>
    /// <param name="pieces">The pieces of the trajectory.</param>
    /// <param name="target">The workspace's array of the quantity.</param>
    [<TailCall>]
    let rec private fillSegments head quantity first offset motion pieces target =
        match motion with
        | [] -> ()
        | segment :: rest ->
            let low = first + int64 offset
            fillPieces head quantity first low (low + int64 segment.SegmentLength) segment.SegmentRamp ValueNone pieces target
            fillSegments head quantity first (offset + segment.SegmentLength) rest pieces target

    /// <summary>
    /// Records what a slot adds to the sum and remembers after the block, in the lent workspace, until the render has written it to the next state.
    /// </summary>
    /// <param name="workspace">The workspace.</param>
    /// <param name="slot">The slot.</param>
    /// <param name="audible">Whether the slot adds to the sum of the voices.</param>
    /// <param name="cell">What the slot remembers apart from its tail.</param>
    let private settle workspace slot audible cell =
        Array.fill workspace.WorkAudible slot 1 audible
        Array.fill workspace.WorkNext slot 1 cell

    /// <summary>
    /// Finishes a slot once its geometry is in the workspace: the gains of the distance and the smoothing of the delay.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="frames">The block's frames.</param>
    /// <param name="reads">The slot's part of the workspace.</param>
    /// <param name="slewFrom">The first frame whose delay is slewed: the ones before it already hold the geometry's.</param>
    /// <param name="startDelay">The delay before that frame.</param>
    /// <returns>The slot's delay at the last frame.</returns>
    let private finishSlot setting frames reads slewFrom startDelay =
        DistanceBlock.gainNumbers setting.SettingAttenuation (ReadOnlySpan<float32>(reads.ReadAttenuation, 0, frames)) (Span<float32>(reads.ReadAttenuation, 0, frames))

        BlockApplication.recurrence
            { SlewMost = setting.SettingSlew }
            startDelay
            (ReadOnlySpan<float32>(reads.ReadDelays, slewFrom, frames - slewFrom))
            (Span<float32>(reads.ReadDelays, slewFrom, frames - slewFrom))

    /// <summary>
    /// The ramp of the last segment of a motion.
    /// </summary>
    /// <param name="ramp">The ramp of the segment before.</param>
    /// <param name="segments">The segments after it.</param>
    /// <returns>The last ramp.</returns>
    [<TailCall>]
    let rec private lastRamp ramp segments =
        match segments with
        | [] -> ramp
        | segment :: rest -> lastRamp segment.SegmentRamp rest

    /// <summary>
    /// The ramp a source follows at the last frame of a motion.
    /// </summary>
    /// <param name="motion">The motion.</param>
    /// <returns>The last ramp, or nothing for a motion of no segments.</returns>
    let private lastRampOf motion =
        match motion with
        | Steady ramp -> ValueSome ramp
        | Moving [] -> ValueNone
        | Moving(segment :: rest) -> ValueSome(lastRamp segment.SegmentRamp rest)

    /// <summary>
    /// Fills one quantity of the geometry over a voice's motion.
    /// </summary>
    /// <param name="head">The head.</param>
    /// <param name="quantity">What to fill.</param>
    /// <param name="first">The first frame of the block.</param>
    /// <param name="frames">The block's frames.</param>
    /// <param name="motion">The motion: one ramp over the whole block, or its segments.</param>
    /// <param name="pieces">The pieces of the trajectory.</param>
    /// <param name="target">The workspace's array of the quantity.</param>
    let private fillMotion head quantity first frames motion pieces target =
        match motion with
        | Steady ramp -> fillPieces head quantity first first (first + int64 frames) ramp ValueNone pieces target
        | Moving segments -> fillSegments head quantity first 0 segments pieces target

    /// <summary>
    /// Whether every sample of a stretch of an array is positive zero.
    /// </summary>
    /// <param name="samples">The array.</param>
    /// <param name="index">The index to look at next.</param>
    /// <param name="stop">The index after the last to look at.</param>
    /// <returns>True when nothing of it can be heard.</returns>
    [<TailCall>]
    let rec private allZero samples index stop =
        match index with
        | _ when index >= stop -> true
        | _ when BitConverter.SingleToUInt32Bits(Array.item index samples) <> 0u -> false
        | _ -> allZero samples (index + 1) stop

    /// <summary>
    /// Whether a voice that is new to its slot begins outside the block.
    /// </summary>
    /// <param name="first">The first frame of the block.</param>
    /// <param name="frames">The block's frames.</param>
    /// <param name="cell">What the slot remembered.</param>
    /// <param name="generation">The voice's generation.</param>
    /// <param name="began">The voice's first frame.</param>
    /// <returns>True when the slot's memory is of another generation and the voice's first frame is not in the block.</returns>
    let private beginsOutside first frames cell generation began =
        match cell with
        | Heard(remembered, _, _, _) when remembered = generation -> false
        | Heard _
        | Unheard -> began < first || began >= first + int64 frames

    /// <summary>
    /// Renders one slot into the workspace: its geometry over the block, the smoothing of the delay and the dry sound behind its tail; what it remembers after the block is left in the workspace.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="reserved">The tail's length.</param>
    /// <param name="pieces">The pieces of the trajectory.</param>
    /// <param name="first">The first frame of the block.</param>
    /// <param name="frames">The block's frames.</param>
    /// <param name="workspace">The workspace, whose part for the slot means nothing before the call.</param>
    /// <param name="slot">The slot.</param>
    /// <param name="content">What the block holds for the slot.</param>
    /// <param name="dry">The block's dry sound of the slot.</param>
    /// <param name="cell">What the slot remembered apart from its tail.</param>
    /// <param name="tail">The slot's tail, read only when the slot's instance goes on.</param>
    /// <returns>Nothing, or why the block is refused: a voice that is new to its slot begins outside the block.</returns>
    /// <remarks>
    /// A slot of the same generation goes on from its tail and its delay. Another generation starts
    /// from a tail of zeros, and its delay follows the geometry exactly up to the voice's first frame (VoiceBegin, inside the
    /// block: the renderer refuses the block otherwise) and is slewed from the geometry at that frame, so the state of a
    /// voice begins at its own first frame on the sample clock and not at the first frame of the block it is met in. A Silent
    /// slot that remembers a tail plays it out: no dry sound, the source keeping the position it had at the last frame
    /// it sounded, the head still moving; it is forgotten once its tail is zero (the capacity's worth of frames after the
    /// last sound). A Silent slot that remembers nothing stays empty. The tail and the dry sound are copied bit for bit into
    /// the workspace; the new tail is left there, after the block's frames, for the render to write to the next state.
    /// </remarks>
    let private processSlot setting reserved pieces first frames workspace slot content dry cell tail =
        let reads = Array.item slot workspace.WorkReads
        let head = setting.SettingHead
        let until = first + int64 frames

        match struct (content, cell) with
        | struct (Playing(generation, began, _), _) when beginsOutside first frames cell generation began -> Some(VoiceBeginsOutsideBlock(slot, began, first, frames))
        | struct (Idle, Unheard) ->
            settle workspace slot false Unheard
            None
        | struct (Idle, Heard(generation, delay, ramp, last)) ->
            fillPieces head SignedDelay first first until ramp (ValueSome last) pieces reads.ReadDelays
            fillPieces head LateralShare first first until ramp (ValueSome last) pieces reads.ReadShares
            fillPieces head Range first first until ramp (ValueSome last) pieces reads.ReadAttenuation
            BlockApplication.mapLanes (CopyBody()) tail (Span<float32>(reads.ReadCombined, 0, reserved))
            Span<float32>(reads.ReadCombined, reserved, frames).Clear()
            let slewed = finishSlot setting frames reads 0 delay

            if allZero reads.ReadCombined frames (frames + reserved) then
                settle workspace slot true Unheard
            else
                settle workspace slot true (Heard(generation, slewed, ramp, last))

            None
        | struct (Playing(generation, began, motion), (Unheard | Heard _)) ->
            fillMotion head SignedDelay first frames motion pieces reads.ReadDelays
            fillMotion head LateralShare first frames motion pieces reads.ReadShares
            fillMotion head Range first frames motion pieces reads.ReadAttenuation

            let struct (slewFrom, startDelay, carried) =
                match cell with
                | Heard(remembered, delay, _, _) when remembered = generation -> struct (0, delay, true)
                | Heard _
                | Unheard ->
                    let at = int (began - first)
                    struct (at + 1, reads.ReadDelays[at], false)

            let tailPart = Span<float32>(reads.ReadCombined, 0, reserved)

            if carried then
                BlockApplication.mapLanes (CopyBody()) tail tailPart
            else
                tailPart.Clear()

            BlockApplication.mapLanes (CopyBody()) dry (Span<float32>(reads.ReadCombined, reserved, frames))
            let slewed = finishSlot setting frames reads slewFrom startDelay

            match lastRampOf motion with
            | ValueSome ramp -> settle workspace slot true (Heard(generation, slewed, ramp, until - 1L))
            | ValueNone -> settle workspace slot true Unheard

            None

    /// <summary>
    /// Renders the slots from one to the last, stopping at the first that the block refuses.
    /// </summary>
    /// <param name="input">The block's voices and the state before it.</param>
    /// <param name="setting">The setting.</param>
    /// <param name="reserved">The tail's length.</param>
    /// <param name="pieces">The pieces of the trajectory.</param>
    /// <param name="first">The first frame of the block.</param>
    /// <param name="frames">The block's frames.</param>
    /// <param name="workspace">The lent workspace.</param>
    /// <param name="slot">The slot to render next.</param>
    /// <returns>Nothing, or the first slot's refusal.</returns>
    [<TailCall>]
    let rec private processSlots<'I when 'I: struct and 'I :> IStreamInput> (input: 'I) setting reserved pieces first frames workspace slot =
        if slot >= workspace.WorkSlots then
            None
        else
            match processSlot setting reserved pieces first frames workspace slot (input.Content slot) (input.Dry slot) (input.Cell slot) (input.Tail slot) with
            | Some fault -> Some fault
            | None -> processSlots input setting reserved pieces first frames workspace (slot + 1)

    /// <summary>
    /// The number of frames of a stretch that the pieces of a trajectory cover.
    /// </summary>
    /// <param name="first">The first frame of the stretch.</param>
    /// <param name="until">The frame after its last.</param>
    /// <param name="pieces">The pieces not yet counted.</param>
    /// <param name="total">The frames counted so far.</param>
    /// <returns>The frames covered.</returns>
    [<TailCall>]
    let rec private coveredBy first until pieces total =
        match pieces with
        | [] -> total
        | piece :: rest -> coveredBy first until rest (total + overlap first until piece)

    /// <summary>
    /// Why a block cannot be rendered, if it cannot, apart from its voices' first frames.
    /// </summary>
    /// <param name="setting">The setting.</param>
    /// <param name="expected">The number of slots the state remembers.</param>
    /// <param name="found">The number of slots the block holds.</param>
    /// <param name="next">The first frame the state expects, once there was a block.</param>
    /// <param name="first">The first frame of the block.</param>
    /// <param name="frames">The block's frames.</param>
    /// <param name="workspace">The lent memory.</param>
    /// <param name="pieces">The pieces of the trajectory.</param>
    /// <param name="left">The length of the left output.</param>
    /// <param name="right">The length of the right output.</param>
    /// <param name="bed">The length of the bed.</param>
    /// <returns>The first fault in the order: slots, sequence, trajectory, outputs, bed, workspace.</returns>
    let private refusal setting expected found next first frames workspace pieces left right bed =
        let covered = coveredBy first (first + int64 frames) pieces 0L

        match next with
        | _ when found <> expected -> Some(SlotCountDiffers(expected, found))
        | ValueSome following when following <> first -> Some(OutOfSequence(following, first))
        | _ when covered <> int64 frames -> Some(TrajectoryDoesNotCover(frames, int covered))
        | _ when left < frames || right < frames -> Some(OutputShorter(frames, left, right))
        | _ when bed <> 0 && bed < frames -> Some(BedShorterThanBlock(frames, bed))
        | _ when workspace.WorkSlots <> expected -> Some(WorkspaceSlotsDiffer(expected, workspace.WorkSlots))
        | _ when workspace.WorkCapacity <> capacityOf setting -> Some(WorkspaceCapacityDiffers(capacityOf setting, workspace.WorkCapacity))
        | _ when workspace.WorkFrames < frames -> Some(BlockLongerThanWorkspace(frames, workspace.WorkFrames))
        | ValueSome _
        | ValueNone -> None

    /// <summary>
    /// The body that gives one ear's output over a block.
    /// </summary>
    /// <param name="ear">The ear.</param>
    /// <param name="setting">The setting.</param>
    /// <param name="reserved">The tail's length.</param>
    /// <param name="workspace">The workspace, in which every slot has been rendered.</param>
    /// <returns>The body.</returns>
    let private earBody ear setting reserved workspace =
        { ChannelEar = ear
          ChannelFilter = setting.SettingEars
          ChannelRange = HeadModel.earRange setting.SettingHead
          ChannelCapacity = reserved
          ChannelReads = workspace.WorkReads
          ChannelAudible = workspace.WorkAudible }

    /// <summary>
    /// The block's dry voices as a value and the state before it as a value.
    /// </summary>
    [<Struct; NoEquality; NoComparison>]
    type private ValueInput =
        {
            /// The block.
            InputBlock: DryBlock
            /// The state.
            InputState: HeadState
        }

        interface IStreamInput with
            /// <summary>The block's frames.</summary>
            member input.Frames = DryBlock.frames input.InputBlock

            /// <summary>The block's first frame.</summary>
            member input.First = DryBlock.first input.InputBlock

            /// <summary>The block's slots.</summary>
            member input.SourceSlots = Array.length (DryBlock.slots input.InputBlock)

            /// <summary>The state's slots.</summary>
            member input.StateSlots = Array.length input.InputState.StateSlots

            /// <summary>The state's next frame.</summary>
            member input.Next = input.InputState.StateNext

            /// <summary>What the block holds for a slot.</summary>
            /// <param name="slot">The slot.</param>
            /// <returns>Idle, or the voice with its segments of motion.</returns>
            member input.Content slot =
                match Array.item slot (DryBlock.slots input.InputBlock) with
                | Silent -> Idle
                | Sounding voice -> Playing(voice.VoiceGeneration, voice.VoiceBegin, Moving voice.VoiceMotion)

            /// <summary>The dry samples of a slot.</summary>
            /// <param name="slot">The slot.</param>
            /// <returns>The voice's samples, or none.</returns>
            member input.Dry slot =
                match Array.item slot (DryBlock.slots input.InputBlock) with
                | Silent -> ReadOnlySpan<float32>()
                | Sounding voice -> ReadOnlySpan<float32>(voice.VoiceDry)

            /// <summary>What the state remembers of a slot apart from its tail.</summary>
            /// <param name="slot">The slot.</param>
            /// <returns>Nothing, or the generation, delay, source and last sample.</returns>
            member input.Cell slot =
                match Array.item slot input.InputState.StateSlots with
                | Vacant -> Unheard
                | Remembered(generation, _, delay, ramp, last) -> Heard(generation, delay, ramp, last)

            /// <summary>The tail of a slot.</summary>
            /// <param name="slot">The slot.</param>
            /// <returns>The tail, or none for a slot that is not remembered.</returns>
            member input.Tail slot =
                match Array.item slot input.InputState.StateSlots with
                | Vacant -> ReadOnlySpan<float32>()
                | Remembered(_, tail, _, _, _) -> ReadOnlySpan<float32>(tail)

    /// <summary>
    /// The dry voices and the bed in a dry store and the state before the block in a state store.
    /// </summary>
    [<Struct; NoEquality; NoComparison>]
    type private StoreInput =
        {
            /// The dry store.
            InputDry: DryStore
            /// The state store read.
            InputBefore: HeadStateStore
            /// The frame of the store the window begins at.
            InputOffset: int
            /// The frames of the window.
            InputCount: int
        }

        interface IStreamInput with
            /// <summary>The block's frames.</summary>
            member input.Frames = input.InputCount

            /// <summary>The block's first frame.</summary>
            member input.First = DryStore.first input.InputDry + int64 input.InputOffset

            /// <summary>The store's slots.</summary>
            member input.SourceSlots = DryStore.slotCount input.InputDry

            /// <summary>The state's slots.</summary>
            member input.StateSlots = Array.length input.InputBefore.StoreCells

            /// <summary>The state's next frame.</summary>
            member input.Next = Array.item 0 input.InputBefore.StoreNext

            /// <summary>What the store holds for a slot.</summary>
            /// <param name="slot">The slot.</param>
            /// <returns>Idle, or the voice with its one ramp.</returns>
            member input.Content slot =
                match struct (DryStore.generation slot input.InputDry, DryStore.begins slot input.InputDry, DryStore.ramp slot input.InputDry) with
                | struct (ValueSome generation, ValueSome began, ValueSome ramp) when began < DryStore.first input.InputDry + int64 (input.InputOffset + input.InputCount) || began >= DryStore.first input.InputDry + int64 (DryStore.frames input.InputDry) -> Playing(generation, began, Steady ramp)
                | _ -> Idle

            /// <summary>The dry samples of a slot.</summary>
            /// <param name="slot">The slot.</param>
            /// <returns>The voice's samples, or none.</returns>
            member input.Dry slot =
                match DryStore.dry slot input.InputDry with
                | dry when dry.Length = 0 -> dry
                | dry -> dry.Slice(input.InputOffset, input.InputCount)

            /// <summary>What the state remembers of a slot apart from its tail.</summary>
            /// <param name="slot">The slot.</param>
            /// <returns>Nothing, or the generation, delay, source and last sample.</returns>
            member input.Cell slot = Array.item slot input.InputBefore.StoreCells

            /// <summary>The tail of a slot.</summary>
            /// <param name="slot">The slot.</param>
            /// <returns>The slot's part of the tails.</returns>
            member input.Tail slot =
                ReadOnlySpan<float32>(input.InputBefore.StoreTails, slot * input.InputBefore.StoreCapacity, input.InputBefore.StoreCapacity)

    /// <summary>
    /// Renders a block of dry voices and a bed against the listener's trajectory into two channels, whatever form the voices and the state are in; the next state is left in the workspace.
    /// </summary>
    /// <param name="input">The block's voices and the state before it.</param>
    /// <param name="setting">The setting.</param>
    /// <param name="trajectory">The listener's trajectory.</param>
    /// <param name="bed">The bed, one sample a frame from the block's first (more are ignored), or empty for none.</param>
    /// <param name="workspace">The lent memory.</param>
    /// <param name="left">The left channel, lent.</param>
    /// <param name="right">The right channel, lent.</param>
    /// <returns>Nothing, or why the block was refused (nothing is written to the channels then).</returns>
    let private renderCore<'I when 'I: struct and 'I :> IStreamInput> (input: 'I) setting trajectory (bed: ReadOnlySpan<float32>) workspace (left: Span<float32>) (right: Span<float32>) =
        let pieces = Trajectory.pieces trajectory
        let frames = input.Frames
        let first = input.First

        match refusal setting input.StateSlots input.SourceSlots input.Next first frames workspace pieces left.Length right.Length bed.Length with
        | Some fault -> Error fault
        | None ->
            let reserved = workspace.WorkCapacity

            match processSlots input setting reserved pieces first frames workspace 0 with
            | Some fault -> Error fault
            | None ->
                BlockApplication.fillNumbers (earBody LeftEar setting reserved workspace) (left.Slice(0, frames))
                BlockApplication.fillNumbers (earBody RightEar setting reserved workspace) (right.Slice(0, frames))

                if bed.Length > 0 then
                    let heardLeft = left.Slice(0, frames)
                    let heardRight = right.Slice(0, frames)
                    BlockApplication.zipLanes (BedBody()) (Span<float32>.op_Implicit heardLeft) (bed.Slice(0, frames)) heardLeft
                    BlockApplication.zipLanes (BedBody()) (Span<float32>.op_Implicit heardRight) (bed.Slice(0, frames)) heardRight

                Ok()

    /// <summary>
    /// Renders a block of dry voices against the listener's trajectory into two channels and gives the next state.
    /// </summary>
    /// <param name="state">The state before the block.</param>
    /// <param name="block">The dry voices and their sources' motion.</param>
    /// <param name="trajectory">The listener's trajectory over at least the block's frames.</param>
    /// <param name="bed">The bed, one channel of sounds with no place carried beside the voices: one sample a frame from the block's first (more are ignored), or an empty span for none.</param>
    /// <param name="workspace">The memory lent for the signals between the stages; its contents before the call mean nothing and after it are not kept.</param>
    /// <param name="left">The left channel, lent: its first frames are written, as many as the block has.</param>
    /// <param name="right">The right channel, lent.</param>
    /// <returns>The next state, or why the block was refused (nothing is written then).</returns>
    /// <remarks>
    /// A pure function of its arguments: the same state, block and trajectory give the same two channels and the same next
    /// state, bit for bit, however a stream is cut into blocks (a slot's instance changing at a block boundary, and a voice
    /// beginning anywhere in a block), because each frame depends on the absolute sample, the slot's tail and the one
    /// smoothed delay, which begins at the voice's own first frame, and on nothing of the block's cut.
    /// Per voice and ear the output is the dry sound read at a fractional delay behind the frame (linear interpolation in the
    /// order of FractionalRead.interpolate): one sample plus the delay between the ears for the far ear and one for the near,
    /// the delay between the ears being Woodworth's for the lateral share of the source in the head's own axes, then slewed;
    /// the gain is the ear's by EarFilter times the distance model's at the listener-relative distance; the voices are
    /// added in slot order from positive zero, and then the bed's sample of the frame is added to each ear: on headphones
    /// the bed goes to both ears equally, at a gain of one, with no delay and no head shadow. The geometry is evaluated at each sample, never from the ends of the block.
    /// What a call allocates, counted from the source: the result, the next state, the array of the slots' memories
    /// and, for each slot that sounds, its memory cell and its tail of the capacity: nothing else, and nothing that the
    /// block's length, its segments or the trajectory's pieces could grow. The signals between the stages are in the lent workspace.
    /// The same core, reading the dry voices and the state from stores and writing the next state into a store, is renderStore.
    /// </remarks>
    let render state block trajectory bed workspace left right =
        match renderCore { InputBlock = block; InputState = state } state.StateSetting trajectory bed workspace left right with
        | Error fault -> Error fault
        | Ok() ->
            let frames = DryBlock.frames block
            let reserved = workspace.WorkCapacity

            let remembered =
                Array.init (Array.length state.StateSlots) (fun slot ->
                    match Array.item slot workspace.WorkNext with
                    | Unheard -> Vacant
                    | Heard(generation, delay, ramp, last) -> Remembered(generation, Array.sub (Array.item slot workspace.WorkReads).ReadCombined frames reserved, delay, ramp, last))

            Ok
                { state with
                    StateSlots = remembered
                    StateNext = ValueSome(DryBlock.first block + int64 frames) }

    /// <summary>
    /// Writes what each slot remembers after the block into the store of the next state: the cells and the tails of the slots that are remembered.
    /// </summary>
    /// <param name="after">The state store written.</param>
    /// <param name="workspace">The workspace in which every slot has been rendered.</param>
    /// <param name="frames">The block's frames.</param>
    /// <param name="slot">The slot to write next.</param>
    [<TailCall>]
    let rec private commitSlots after workspace frames slot =
        if slot < Array.length after.StoreCells then
            let cell = Array.item slot workspace.WorkNext
            Array.fill after.StoreCells slot 1 cell

            match cell with
            | Heard _ -> Array.blit (Array.item slot workspace.WorkReads).ReadCombined frames after.StoreTails (slot * after.StoreCapacity) after.StoreCapacity
            | Unheard -> ()

            commitSlots after workspace frames (slot + 1)

    /// <summary>
    /// Renders a window of a dry store, a run of its frames from one inside it, reading the state from one store and writing the next state into another.
    /// </summary>
    /// <param name="before">The state before the window, read and never written.</param>
    /// <param name="after">The store the next state is written into, lent by the caller: another store of the same size, never the one read.</param>
    /// <param name="store">The dry voices and the bed of the block.</param>
    /// <param name="offset">The frame of the store the window begins at.</param>
    /// <param name="count">The frames of the window, at least one, the offset and the count inside the store's frames.</param>
    /// <param name="trajectory">The listener's trajectory over at least the window's frames.</param>
    /// <param name="workspace">The memory lent for the signals between the stages.</param>
    /// <param name="left">The left channel, lent: its first count frames are written.</param>
    /// <param name="right">The right channel, lent.</param>
    /// <returns>Nothing, or why the window was refused (nothing is written then: not the channels, not the store written).</returns>
    /// <remarks>
    /// The same transition as render on the same arithmetic in the same order: rendering a store in any run of consecutive windows,
    /// the state stores swapped after each, gives the same samples and the same final state as rendering it whole, bit for bit.
    /// A voice that begins after the window's last frame is idle for the window, so it is first heard in the window that holds its first frame, as it is in the whole store.
    /// The store read is never written; the store written is written whole. A call that is not refused allocates no byte. The bed is the store's own, from the window's first frame.
    /// </remarks>
    let renderWindow before after store offset count trajectory workspace left right =
        match
            LanguagePrimitives.PhysicalEquality before after,
            Array.length before.StoreCells <> Array.length after.StoreCells || before.StoreCapacity <> after.StoreCapacity,
            DryStore.frames store = 0,
            offset < 0 || count < 1 || offset + count > DryStore.frames store
        with
        | true, _, _, _ -> Error StatesAreOneStore
        | false, true, _, _ -> Error(StateStoreDiffers(Array.length before.StoreCells, before.StoreCapacity, Array.length after.StoreCells, after.StoreCapacity))
        | false, false, true, _ -> Error StoreHoldsNoFrames
        | false, false, false, true -> Error(WindowOutsideStore(offset, count, DryStore.frames store))
        | false, false, false, false ->
            let input =
                { InputDry = store
                  InputBefore = before
                  InputOffset = offset
                  InputCount = count }

            let bed = DryStore.bed store

            match renderCore input (Array.item 0 before.StoreSetting) trajectory (bed.Slice(offset, count)) workspace left right with
            | Error fault -> Error fault
            | Ok() ->
                Array.fill after.StoreSetting 0 1 (Array.item 0 before.StoreSetting)
                Array.fill after.StoreNext 0 1 (ValueSome(DryStore.first store + int64 offset + int64 count))
                commitSlots after workspace count 0
                Ok()

    /// <summary>
    /// Renders the block a dry store holds, reading the state from one store and writing the next state into another: the window over all of the store.
    /// </summary>
    /// <param name="before">The state before the block, read and never written.</param>
    /// <param name="after">The store the next state is written into, lent by the caller: another store of the same size, never the one read.</param>
    /// <param name="store">The dry voices and the bed of the block.</param>
    /// <param name="trajectory">The listener's trajectory over at least the block's frames.</param>
    /// <param name="workspace">The memory lent for the signals between the stages.</param>
    /// <param name="left">The left channel, lent: its first frames are written, as many as the block has.</param>
    /// <param name="right">The right channel, lent.</param>
    /// <returns>Nothing, or why the block was refused (nothing is written then: not the channels, not the store written).</returns>
    /// <remarks>
    /// The same transition as renderWindow over all of the store's frames; a store of no frames is refused with StoreHoldsNoFrames.
    /// </remarks>
    let renderStore before after store trajectory workspace left right =
        renderWindow before after store 0 (DryStore.frames store) trajectory workspace left right
