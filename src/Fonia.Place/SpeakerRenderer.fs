namespace Fonia.Place

open System

/// <summary>
/// Why a block is not rendered.
/// </summary>
type SpeakerFault =
    | NotTheNextBlock of expected: int64 * found: int64
    | TrajectoryShort of frames: int * covered: int
    | OutputTooShort of needed: int64 * found: int
    | BedTooShort of frames: int * found: int
    | WindowOutsideStore of offset: int * count: int * frames: int

/// <summary>
/// Why a change of layout is refused.
/// </summary>
type ChangeFault =
    | FadeWithoutFrames of frames: int
    | FadeTooLong of frames: int
    | ChangeUnderway

/// <summary>
/// Where a change of layout stands.
/// </summary>
/// <remarks>
/// A change asked for between two blocks waits (Pending) until the next block gives its first frame, which is where it begins. A crossing is between two arrangements with as many channels (the same device whose layout was reinterpreted); entering is the new layout alone fading in from silence (the device changed, and the old channels go nowhere). The fade is linear in amplitude over the frames, on the absolute sample clock.
/// </remarks>
[<Struct; NoEquality; NoComparison>]
type Fade =
    | Settled
    | PendingCrossing of waitingFrom: Arrangement * waitingCrossing: int
    | PendingEntry of waitingEntry: int
    | Crossing of leaving: Arrangement * crossingStart: int64 * crossingFrames: int
    | Entering of enteringStart: int64 * enteringFrames: int

/// <summary>
/// The loudspeaker renderer's state: how far distance attenuates, the arrangement in use, a change of layout in progress and the frame the next block must start at.
/// </summary>
/// <remarks>
/// A value of a few words, copied and not allocated: a render that succeeds allocates no next state.
/// </remarks>
[<Struct; NoEquality; NoComparison>]
type SpeakerState =
    private
        {
            /// The model of the distance gain, applied to the distance from the listening point at each sample.
            StateModel: DistanceModel
            /// The arrangement of the layout in use; its channels are the output's.
            StateArrangement: Arrangement
            /// A change of layout in progress.
            StateFade: Fade
            /// The first frame of the next block, once there was a first block.
            StateNext: int64 voption
        }

/// <summary>
/// What a render gives: the next state, or why the block was refused.
/// </summary>
[<Struct; NoEquality; NoComparison>]
type Rendering =
    | Rendered of next: SpeakerState
    | Refused of fault: SpeakerFault

/// <summary>
/// How a renderer makes the aim of the layout's panning for an offset of a source from the listening point: the one function shape the core is specialised on, so that a test may count the aims a render makes.
/// </summary>
type IAiming =
    /// <summary>The aim of an arrangement for an offset.</summary>
    /// <param name="arrangement">The arrangement the aim is made on.</param>
    /// <param name="right">The component of the offset to the right.</param>
    /// <param name="front">The component to the front.</param>
    /// <param name="lift">The component upwards.</param>
    /// <returns>The aim.</returns>
    abstract Aim: arrangement: Arrangement * right: float * front: float * lift: float -> Aim

/// <summary>
/// The aims of the projection: what every render uses.
/// </summary>
[<Struct>]
type ProjectionAiming =
    | ProjectionAiming

    interface IAiming with
        /// <summary>The aim the projection makes.</summary>
        /// <param name="arrangement">The arrangement the aim is made on.</param>
        /// <param name="right">The component of the offset to the right.</param>
        /// <param name="front">The component to the front.</param>
        /// <param name="lift">The component upwards.</param>
        /// <returns>The aim of Projection.aimOf.</returns>
        member _.Aim(arrangement, right, front, lift) = Projection.aimOf arrangement right front lift

module private SpeakerBodies =

    /// <summary>
    /// The segment of a voice's motion that holds a frame.
    /// </summary>
    /// <param name="segments">The segments still to look at.</param>
    /// <param name="frame">The frame counted from the first of the segments still to look at.</param>
    /// <returns>The ramp of the source, or nothing for a motion that does not hold the frame (a made block has none such).</returns>
    [<TailCall>]
    let rec rampAt segments frame =
        match segments with
        | [] -> ValueNone
        | segment :: rest ->
            if frame < segment.SegmentLength then
                ValueSome segment.SegmentRamp
            else
                rampAt rest (frame - segment.SegmentLength)

    /// <summary>
    /// The listener's pose at a sample.
    /// </summary>
    /// <param name="pieces">The pieces of the trajectory still to look at.</param>
    /// <param name="sample">The sample on the absolute clock.</param>
    /// <returns>The pose by the rule of the piece that holds the sample, or nothing (a render covers the block before it starts).</returns>
    [<TailCall>]
    let rec poseIn pieces sample =
        match pieces with
        | [] -> ValueNone
        | piece :: rest ->
            if sample >= piece.From && sample < piece.Until then
                ValueSome(Piece.poseAt piece sample)
            else
                poseIn rest sample

    /// <summary>
    /// The distance gain at a vector from the listening point to a source.
    /// </summary>
    /// <param name="model">The model.</param>
    /// <param name="dx">The first component, in metres.</param>
    /// <param name="dy">The second component.</param>
    /// <param name="dz">The third component.</param>
    /// <returns>The gain of the model at the length of the vector.</returns>
    /// <remarks>
    /// The components are divided by the largest before any square, so that nothing overflows; the length is that times the root of the sum of the three squares added in the written order; held at 3.0e38 and narrowed once to float32; zero for a source at the listening point.
    /// </remarks>
    let attenuation model dx dy dz =
        let largest = max (abs dx) (max (abs dy) (abs dz))

        let range =
            if largest = 0.0 then
                0.0
            else
                let a = dx / largest
                let b = dy / largest
                let c = dz / largest
                largest * sqrt (a * a + b * b + c * c)

        Distance.gain model (Separation.held range)

    /// <summary>
    /// How a renderer reads the voices of a block, whatever holds them: the one function shape the core is specialised on.
    /// </summary>
    type IDryVoices =
        /// <summary>The number of slots.</summary>
        /// <returns>The count.</returns>
        abstract SlotCount: int
        /// <summary>The ramp of a slot's source at a frame of the block.</summary>
        /// <param name="slot">The slot.</param>
        /// <param name="frame">The frame in the block.</param>
        /// <returns>The ramp, or nothing for a slot that holds no voice.</returns>
        abstract RampAt: slot: int * frame: int -> SourceRamp voption
        /// <summary>The dry sample of a slot's voice at a frame of the block.</summary>
        /// <param name="slot">The slot.</param>
        /// <param name="frame">The frame in the block.</param>
        /// <returns>The sample.</returns>
        abstract DryAt: slot: int * frame: int -> float32
        /// <summary>Whether the block carries a bed.</summary>
        /// <returns>True when the bed has a sample for each frame.</returns>
        abstract HasBed: bool
        /// <summary>The bed's sample at a frame of the block.</summary>
        /// <param name="frame">The frame in the block.</param>
        /// <returns>The sample.</returns>
        abstract BedAt: frame: int -> float32

    /// <summary>
    /// The voices of a DryBlock: its slots, each with its list of motion segments, and the bed beside them.
    /// </summary>
    [<Struct>]
    type BlockVoices =
        {
            /// The slots of the block.
            VoicesSlots: DrySlot[]
            /// The bed: one sample a frame, or no samples at all when there is none.
            VoicesBed: float32[]
        }

        interface IDryVoices with
            /// <summary>The number of slots of the block.</summary>
            /// <returns>The count.</returns>
            member voices.SlotCount = Array.length voices.VoicesSlots

            /// <summary>The ramp of the segment of the slot's motion that holds the frame.</summary>
            /// <param name="slot">The slot.</param>
            /// <param name="frame">The frame in the block.</param>
            /// <returns>The ramp, or nothing for a silent slot.</returns>
            member voices.RampAt(slot, frame) =
                match voices.VoicesSlots[slot] with
                | Silent -> ValueNone
                | Sounding voice -> rampAt voice.VoiceMotion frame

            /// <summary>The slot's dry sample at the frame.</summary>
            /// <param name="slot">The slot.</param>
            /// <param name="frame">The frame in the block.</param>
            /// <returns>The sample; zero for a silent slot, which is never asked.</returns>
            member voices.DryAt(slot, frame) =
                match voices.VoicesSlots[slot] with
                | Silent -> 0.0f
                | Sounding voice -> voice.VoiceDry[frame]

            /// <summary>Whether a bed was given.</summary>
            /// <returns>True for a bed of at least one sample.</returns>
            member voices.HasBed = Array.length voices.VoicesBed <> 0

            /// <summary>The bed's sample at the frame.</summary>
            /// <param name="frame">The frame in the block.</param>
            /// <returns>The sample.</returns>
            member voices.BedAt frame = voices.VoicesBed[frame]

    /// <summary>
    /// The voices of a DryStore: its slots, each with the one ramp it holds for all the frames, and its bed.
    /// </summary>
    [<Struct>]
    type StoreVoices =
        {
            /// The store, read and never written.
            VoicesStore: DryStore
            /// The frame of the store the window begins at.
            VoicesOffset: int
            /// The slots that hold all the store's voices.
            VoicesUntil: int
            /// Whether a sample of the window's bed is not zero.
            VoicesBedSounds: bool
        }

        interface IDryVoices with
            /// <summary>The slots of the store up to and with the last voiced one.</summary>
            /// <returns>The count.</returns>
            member voices.SlotCount = voices.VoicesUntil

            /// <summary>The slot's one ramp: it holds over every frame of the block.</summary>
            /// <param name="slot">The slot.</param>
            /// <returns>The ramp, whatever the frame, or nothing for an unvoiced slot.</returns>
            member voices.RampAt(slot, _) = DryStore.ramp slot voices.VoicesStore

            /// <summary>The slot's dry sample at the frame.</summary>
            /// <param name="slot">The slot.</param>
            /// <param name="frame">The frame in the block.</param>
            /// <returns>The sample.</returns>
            member voices.DryAt(slot, frame) = DryStore.dryAt slot (voices.VoicesOffset + frame) voices.VoicesStore

            /// <summary>Whether the window has a bed to add: one of zeros changes no sample.</summary>
            /// <returns>True when a sample of it is not zero.</returns>
            member voices.HasBed = voices.VoicesBedSounds

            /// <summary>The bed's sample at the frame.</summary>
            /// <param name="frame">The frame in the block.</param>
            /// <returns>The sample.</returns>
            member voices.BedAt frame = DryStore.bedAt (voices.VoicesOffset + frame) voices.VoicesStore

    /// <summary>
    /// What everything a block's output depends on is made of.
    /// </summary>
    [<Struct>]
    type SpeakerBody<'V, 'A when 'V: struct and 'V :> IDryVoices and 'A: struct and 'A :> IAiming> =
        {
            /// The model of the distance gain.
            BodyModel: DistanceModel
            /// The arrangement in use, whose channels are the output's.
            BodyArrangement: Arrangement
            /// The change in progress, begun if it was waiting.
            BodyFade: Fade
            /// The number of channels of the output.
            BodyChannels: int
            /// The number of frames of the block.
            BodyFrames: int
            /// The first frame of the block on the sample clock.
            BodyFirst: int64
            /// The voices and the bed of the block.
            BodyVoices: 'V
            /// The pieces of the listener's trajectory.
            BodyPieces: Piece list
            /// How the aims are made.
            BodyAiming: 'A
        }

    /// <summary>
    /// The change of layout at one sample of a block.
    /// </summary>
    [<Struct; NoEquality; NoComparison>]
    type Blend =
        | Plain
        | Crossed of leaving: Arrangement * crossedRise: float32
        | Entered of enteredRise: float32

    /// <summary>
    /// The change of layout as it stands at a sample, with its rise when it is under way.
    /// </summary>
    /// <param name="fade">The change begun for the block.</param>
    /// <param name="sample">The sample on the absolute clock.</param>
    /// <returns>Plain when no change is under way or its last frame has gone by; a crossing with its rise when its frames remain; an entry with its rise when its frames remain.</returns>
    let blendAt fade sample =
        match fade with
        | Crossing(leaving, start, frames) when sample < start + int64 frames -> Crossed(leaving, float32 (sample - start) / float32 frames)
        | Entering(start, frames) when sample < start + int64 frames -> Entered(float32 (sample - start) / float32 frames)
        | Crossing _
        | Entering _
        | PendingCrossing _
        | PendingEntry _
        | Settled -> Plain

    /// <summary>
    /// The aims of a source at a frame: the arrangement in use's, and the leaving arrangement's during a crossing.
    /// </summary>
    [<Struct>]
    type Aimed =
        {
            /// The aim of the arrangement in use.
            AimedFresh: Aim
            /// The aim of the leaving arrangement during a crossing, otherwise the same as AimedFresh.
            AimedBefore: Aim
        }

    /// <summary>
    /// The aims of a source at a frame for a direction and a change of layout.
    /// </summary>
    /// <param name="body">The block.</param>
    /// <param name="blend">The change of layout at the frame.</param>
    /// <param name="right">The component of the offset to the right.</param>
    /// <param name="front">The component to the front.</param>
    /// <param name="lift">The component upwards.</param>
    /// <returns>The aim of the arrangement in use, and during a crossing the leaving arrangement's too.</returns>
    let aimedAt body blend right front lift =
        let fresh = body.BodyAiming.Aim(body.BodyArrangement, right, front, lift)

        match blend with
        | Crossed(leaving, _) ->
            { AimedFresh = fresh
              AimedBefore = body.BodyAiming.Aim(leaving, right, front, lift) }
        | Plain
        | Entered _ ->
            { AimedFresh = fresh
              AimedBefore = fresh }

    /// <summary>
    /// The gain of one channel for a source at a frame, with the change of layout applied.
    /// </summary>
    /// <param name="arrangement">The arrangement in use.</param>
    /// <param name="blend">The change of layout at the frame.</param>
    /// <param name="aimed">The aims of the source at the frame.</param>
    /// <param name="channel">The channel of the output.</param>
    /// <returns>The gain in float32: the new layout's alone when settled or when the change is over; in a crossing the old layout's times one minus the rise plus the new one's times the rise; in an entry the new one's times the rise.</returns>
    let inline gainOf arrangement blend aimed channel =
        let fresh = Projection.aimGain arrangement aimed.AimedFresh channel

        match blend with
        | Crossed(leaving, rise) -> Projection.aimGain leaving aimed.AimedBefore channel * (1.0f - rise) + fresh * rise
        | Entered rise -> fresh * rise
        | Plain -> fresh

    /// <summary>
    /// What is the same for every channel and voice of one frame of a block.
    /// </summary>
    [<Struct; NoEquality; NoComparison>]
    type Frame =
        {
            /// The frame in the block.
            FrameIndex: int
            /// The frame on the sample clock.
            FrameSample: int64
            /// The index of the frame's first channel in the output.
            FrameOrigin: int
            /// The change of layout at the frame.
            FrameBlend: Blend
            /// The listener's pose at the frame, or nothing outside every piece.
            FramePose: Pose voption
        }

    /// <summary>
    /// The length of the lent output.
    /// </summary>
    /// <param name="target">The lent output.</param>
    /// <returns>The number of samples.</returns>
    let lengthOf (target: Span<float32>) = target.Length

    /// <summary>
    /// Writes a sample into the lent output at an index.
    /// </summary>
    /// <param name="index">The index.</param>
    /// <param name="value">The sample.</param>
    /// <param name="target">The lent output.</param>
    let private store index value (target: Span<float32>) = target[index] <- value

    /// <summary>
    /// Adds a value to the sample at an index of the lent output.
    /// </summary>
    /// <param name="index">The index.</param>
    /// <param name="value">The value to add.</param>
    /// <param name="target">The lent output.</param>
    let private accumulate index value (target: Span<float32>) = target[index] <- target[index] + value

    /// <summary>
    /// Sets the channels of a frame to positive zero.
    /// </summary>
    /// <param name="channel">The channel to set next.</param>
    /// <param name="channels">The number of channels of the output.</param>
    /// <param name="origin">The index of the frame's first channel.</param>
    /// <param name="target">The lent output.</param>
    [<TailCall>]
    let rec private clearChannels channel channels origin target =
        if channel < channels then
            store (origin + channel) 0.0f target
            clearChannels (channel + 1) channels origin target

    /// <summary>
    /// Adds the dry sample of a voice times its channel gains to the channels of a frame.
    /// </summary>
    /// <param name="arrangement">The arrangement in use.</param>
    /// <param name="channels">The number of channels of the output.</param>
    /// <param name="origin">The index of the frame's first channel.</param>
    /// <param name="blend">The change of layout at the frame.</param>
    /// <param name="dry">The voice's dry sample at the frame.</param>
    /// <param name="distanceGain">The distance gain of the voice at the frame.</param>
    /// <param name="aimed">The aims of the voice at the frame.</param>
    /// <param name="channel">The channel to add next.</param>
    /// <param name="target">The lent output.</param>
    [<TailCall>]
    let rec private addVoice arrangement channels origin blend dry distanceGain aimed channel target =
        if channel < channels then
            accumulate (origin + channel) (dry * (gainOf arrangement blend aimed channel * distanceGain)) target
            addVoice arrangement channels origin blend dry distanceGain aimed (channel + 1) target

    /// <summary>
    /// Adds positive zero to every channel of a frame for a voice when the listener has no pose.
    /// </summary>
    /// <param name="channel">The channel to add to next.</param>
    /// <param name="channels">The number of channels of the output.</param>
    /// <param name="origin">The index of the frame's first channel.</param>
    /// <param name="target">The lent output.</param>
    [<TailCall>]
    let rec private addZeroVoice channel channels origin target =
        if channel < channels then
            accumulate (origin + channel) 0.0f target
            addZeroVoice (channel + 1) channels origin target

    /// <summary>
    /// Adds the bed's sample times each channel's gain to the channels of a frame.
    /// </summary>
    /// <param name="arrangement">The arrangement in use.</param>
    /// <param name="channels">The number of channels of the output.</param>
    /// <param name="origin">The index of the frame's first channel.</param>
    /// <param name="blend">The change of layout at the frame.</param>
    /// <param name="bed">The bed's sample at the frame.</param>
    /// <param name="aimed">The aims of the bed at the frame.</param>
    /// <param name="channel">The channel to add next.</param>
    /// <param name="target">The lent output.</param>
    [<TailCall>]
    let rec private addBed arrangement channels origin blend bed aimed channel target =
        if channel < channels then
            accumulate (origin + channel) (bed * gainOf arrangement blend aimed channel) target
            addBed arrangement channels origin blend bed aimed (channel + 1) target

    /// <summary>
    /// Adds the contributions of the slots of a frame to its channels, in slot order from the first slot.
    /// </summary>
    /// <param name="body">The block.</param>
    /// <param name="frame">The frame.</param>
    /// <param name="slot">The slot to add next.</param>
    /// <param name="target">The lent output.</param>
    [<TailCall>]
    let rec private addSlots body frame slot target =
        if slot < body.BodyVoices.SlotCount then
            match body.BodyVoices.RampAt(slot, frame.FrameIndex) with
            | ValueNone -> addSlots body frame (slot + 1) target
            | ValueSome ramp ->
                match frame.FramePose with
                | ValueNone ->
                    addZeroVoice 0 body.BodyChannels frame.FrameOrigin target
                    addSlots body frame (slot + 1) target
                | ValueSome pose ->
                    let struct (sx, sy, sz) = SourceRamp.positionAt ramp frame.FrameSample
                    let (Point.Axes(lx, ly, lz)) = pose.Position
                    let dx = sx - lx
                    let dy = sy - ly
                    let dz = sz - lz
                    let aimed = aimedAt body frame.FrameBlend dx (0.0 - dz) dy
                    let distanceGain = attenuation body.BodyModel dx dy dz
                    let dry = body.BodyVoices.DryAt(slot, frame.FrameIndex)
                    addVoice body.BodyArrangement body.BodyChannels frame.FrameOrigin frame.FrameBlend dry distanceGain aimed 0 target
                    addSlots body frame (slot + 1) target

    /// <summary>
    /// Writes one frame of a block into the lent output.
    /// </summary>
    /// <param name="body">The block.</param>
    /// <param name="frame">The frame.</param>
    /// <param name="target">The lent output.</param>
    let private writeFrame body frame target =
        clearChannels 0 body.BodyChannels frame.FrameOrigin target
        addSlots body frame 0 target

        if body.BodyVoices.HasBed then
            let bed = body.BodyVoices.BedAt frame.FrameIndex
            let aimed = aimedAt body frame.FrameBlend 0.0 1.0 0.0
            addBed body.BodyArrangement body.BodyChannels frame.FrameOrigin frame.FrameBlend bed aimed 0 target

    /// <summary>
    /// Writes silence for the frames of a block without a voice and without a bed.
    /// </summary>
    /// <param name="body">The block.</param>
    /// <param name="target">The lent output.</param>
    let clearFrames body target =
        clearChannels 0 (body.BodyFrames * body.BodyChannels) 0 target

    /// <summary>
    /// Writes the frames of a block into the lent output, from the first frame.
    /// </summary>
    /// <param name="body">The block.</param>
    /// <param name="frame">The frame to write next.</param>
    /// <param name="target">The lent output.</param>
    [<TailCall>]
    let rec writeFrames body frame target =
        if frame < body.BodyFrames then
            let sample = body.BodyFirst + int64 frame
            let origin = frame * body.BodyChannels

            let oneFrame =
                { FrameIndex = frame
                  FrameSample = sample
                  FrameOrigin = origin
                  FrameBlend = blendAt body.BodyFade sample
                  FramePose = poseIn body.BodyPieces sample }

            writeFrame body oneFrame target
            writeFrames body (frame + 1) target

module SpeakerRenderer =

    open SpeakerBodies

    /// <summary>
    /// Starts a renderer for an arrangement with no change in progress.
    /// </summary>
    /// <param name="model">The model of the distance gain.</param>
    /// <param name="arrangement">The arrangement of the layout in use.</param>
    /// <returns>The state before any block.</returns>
    let start model arrangement =
        { StateModel = model
          StateArrangement = arrangement
          StateFade = Settled
          StateNext = ValueNone }

    /// <summary>
    /// The arrangement in use: the one the next block is rendered to.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The arrangement.</returns>
    let arrangement state = state.StateArrangement

    /// <summary>
    /// The number of channels of the output, for each frame.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The channels of the arrangement in use.</returns>
    let channels state =
        let (Arrangement.Channels channelList) = state.StateArrangement
        List.length channelList

    /// <summary>
    /// The change of layout in progress.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The fade.</returns>
    let fade state = state.StateFade

    /// <summary>
    /// The frame the next block must start at.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <returns>The frame, or nothing before the first block.</returns>
    let next state = state.StateNext

    /// <summary>
    /// The frames of the longest fade: float32 counts them exactly up to here.
    /// </summary>
    /// <returns>The frames.</returns>
    let longestFade () = 16777216

    /// <summary>
    /// Changes the layout in use, from the first frame of the next block.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <param name="layout">The arrangement of the new layout.</param>
    /// <param name="frames">The length of the fade in frames, from one to the longest fade.</param>
    /// <returns>The state, in which the next block is rendered to the new layout's channels; or why the change is refused.</returns>
    /// <remarks>
    /// Where the new layout has as many channels as the old (the same device, its layout read another way) the old and the new gains cross over the frames, each source keeping its place in the world; where the count differs the device is another one and nothing of the old can be crossfaded: the new layout fades in from silence. A change while another is waiting or in progress is refused: the caller asks again once it is over, which a stream can know by the fade being settled. The frame at which a change begins is the next block's first, and is what a journal records.
    /// </remarks>
    let change state layout frames =
        let (Arrangement.Channels leaving) = state.StateArrangement
        let (Arrangement.Channels entering) = layout

        match state.StateFade with
        | Settled when frames < 1 -> Error(FadeWithoutFrames frames)
        | Settled when frames > longestFade () -> Error(FadeTooLong frames)
        | Settled when List.length leaving = List.length entering ->
            Ok
                { state with
                    StateArrangement = layout
                    StateFade = PendingCrossing(state.StateArrangement, frames) }
        | Settled ->
            Ok
                { state with
                    StateArrangement = layout
                    StateFade = PendingEntry frames }
        | PendingCrossing _
        | PendingEntry _
        | Crossing _
        | Entering _ -> Error ChangeUnderway

    /// <summary>
    /// Resumes a state after blocks that were given up: the next block, whichever it is, is rendered, entering from silence over a number of frames.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <param name="frames">The length of the entry in frames, from one to the longest fade.</param>
    /// <returns>The state with no frame expected and an entry from silence waiting for the next block's first frame.</returns>
    /// <remarks>Whatever change of layout was in progress ends: the arrangement in use is the one the state names, which enters from silence, and the old one is not heard again. A value of a few words: nothing is allocated.</remarks>
    let resume state frames =
        { state with
            StateFade = PendingEntry frames
            StateNext = ValueNone }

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
    /// The frames of a stretch that the pieces of a trajectory cover.
    /// </summary>
    /// <param name="first">The first frame of the stretch.</param>
    /// <param name="until">The frame after its last.</param>
    /// <param name="pieces">The pieces still to add.</param>
    /// <param name="covered">The frames so far.</param>
    /// <returns>The sum of the overlaps.</returns>
    [<TailCall>]
    let rec private coveredBy first until pieces covered =
        match pieces with
        | [] -> covered
        | piece :: rest -> coveredBy first until rest (covered + overlap first until piece)

    /// <summary>
    /// Why a block cannot be rendered, if it cannot.
    /// </summary>
    /// <param name="state">The state.</param>
    /// <param name="frames">The frames of the block.</param>
    /// <param name="first">The first frame of the block.</param>
    /// <param name="pieces">The pieces of the trajectory.</param>
    /// <param name="length">The length of the output.</param>
    /// <param name="bedFound">The samples of the bed when one is carried apart from the voices, or nothing.</param>
    /// <returns>The first fault in the order sequence, trajectory, output, bed; nothing allocated when there is none.</returns>
    let private refusal state frames first pieces length bedFound =
        let covered = coveredBy first (first + int64 frames) pieces 0L
        let needed = int64 frames * int64 (channels state)

        match state.StateNext with
        | ValueSome expected when expected <> first -> ValueSome(NotTheNextBlock(expected, first))
        | ValueSome _
        | ValueNone ->
            match covered <> int64 frames, needed > int64 length, bedFound with
            | true, _, _ -> ValueSome(TrajectoryShort(frames, int covered))
            | false, true, _ -> ValueSome(OutputTooShort(needed, length))
            | false, false, ValueSome found when found < frames -> ValueSome(BedTooShort(frames, found))
            | false, false, (ValueSome _ | ValueNone) -> ValueNone

    /// <summary>
    /// The change of layout as it stands at a block's first frame.
    /// </summary>
    /// <param name="fade">The change before the block.</param>
    /// <param name="first">The block's first frame.</param>
    /// <returns>The same change, a waiting one begun at the first frame.</returns>
    let private begun fade first =
        match fade with
        | PendingCrossing(leaving, frames) -> Crossing(leaving, first, frames)
        | PendingEntry frames -> Entering(first, frames)
        | Settled
        | Crossing _
        | Entering _ -> fade

    /// <summary>
    /// The change of layout after a block, over when its last frame has been reached.
    /// </summary>
    /// <param name="fade">The change during the block.</param>
    /// <param name="reached">The frame after the block's last.</param>
    /// <returns>Settled when the change's frames are all gone, else the change.</returns>
    let private after fade reached =
        match fade with
        | Crossing(_, start, frames) when reached >= start + int64 frames -> Settled
        | Entering(start, frames) when reached >= start + int64 frames -> Settled
        | Crossing _
        | Entering _
        | PendingCrossing _
        | PendingEntry _
        | Settled -> fade

    /// <summary>
    /// Fills the lent output from the voices of a block that was not refused, and gives the next state: the one body of arithmetic every entry shares.
    /// </summary>
    /// <param name="state">The state before the block.</param>
    /// <param name="aiming">How the aims are made.</param>
    /// <param name="voices">The voices and the bed, read through their own functions.</param>
    /// <param name="frames">The frames of the block.</param>
    /// <param name="first">The first frame of the block.</param>
    /// <param name="pieces">The pieces of the listener's trajectory, covering the block.</param>
    /// <param name="target">The output's first frames times channels samples.</param>
    /// <returns>The next state.</returns>
    let private rendered state aiming voices frames first pieces target =
        let reached = first + int64 frames
        let fading = begun state.StateFade first

        let body =
            { BodyModel = state.StateModel
              BodyArrangement = state.StateArrangement
              BodyFade = fading
              BodyChannels = channels state
              BodyFrames = frames
              BodyFirst = first
              BodyVoices = voices
              BodyPieces = pieces
              BodyAiming = aiming }

        match body.BodyVoices.SlotCount, body.BodyVoices.HasBed with
        | 0, false -> clearFrames body target
        | _ -> writeFrames body 0 target

        Rendered
            { state with
                StateFade = after fading reached
                StateNext = ValueSome reached }

    /// <summary>
    /// Renders a block of dry voices against the listener's trajectory into the channels of the layout in use and gives the next state.
    /// </summary>
    /// <param name="state">The state before the block.</param>
    /// <param name="block">The dry voices and their sources' motion.</param>
    /// <param name="trajectory">The listener's trajectory over at least the block's frames.</param>
    /// <param name="bed">The bed, one channel of sounds with no place carried beside the voices: one sample a frame from the block's first (more are ignored), or an empty array for none.</param>
    /// <param name="output">The lent output, interleaved by channel in the layout's order: its first frames times channels samples are written; a refused block writes nothing.</param>
    /// <returns>The next state, or why the block was refused.</returns>
    /// <remarks>
    /// A pure function of its arguments: the same state, block and trajectory give the same samples and the same next state, bit for bit, however a stream is cut into blocks, because every sample depends on the absolute frame, the voices' own samples and the state's few values, and on nothing of the block's cut. Loudspeakers are fixed in the room: of the listener's pose only the position is read (the layout travels with the listening point and keeps the world's axes), so a listener who turns hears no change and one who moves hears the sources move against the layout. Per frame, voice and channel: the offset of the source from the listening point, in double, gives the aim of the layout's vector-base panning (bit for bit the gains of Projection.gains for the same direction) and the distance gain of the model at its length; the contribution is the dry sample times (gain times distance gain) in float32, summed over the slots in slot order from positive zero, and the bed's sample times the gain of the layout's own front (a source straight ahead with no loss by distance: two loudspeakers 0.7071 each, a centre channel alone, one channel a gain of one) is added last. A set event that jumps a source is a step the caller asked for: gains are not smoothed (ADR-0001 rule 14a). The listener's pose is read once for a frame, and the place, the distance gain and the aim once for each sounding voice (and once for the bed), the channels of the frame sharing them; the renderer needs no working memory, allocates nothing per sample and nothing per block (a successful call allocates zero bytes).
    /// </remarks>
    let render state block trajectory bed output =
        let pieces = Trajectory.pieces trajectory
        let frames = DryBlock.frames block
        let first = DryBlock.first block
        let bedFound = if Array.length bed = 0 then ValueNone else ValueSome(Array.length bed)

        match refusal state frames first pieces (lengthOf output) bedFound with
        | ValueSome fault -> Refused fault
        | ValueNone ->
            let voices =
                { VoicesSlots = DryBlock.slots block
                  VoicesBed = bed }

            rendered state ProjectionAiming voices frames first pieces output

    /// <summary>
    /// Renders a window of a DryStore as renderWindow does, with the aims made by the aiming it is given: the entry a test uses to count the aims a render makes.
    /// </summary>
    /// <param name="aiming">How the aims are made.</param>
    /// <param name="state">The state before the window.</param>
    /// <param name="store">The store holding the block: its voices, one ramp for each, and its bed; read and never written.</param>
    /// <param name="offset">The frame of the store the window begins at, from zero up to the store's frames.</param>
    /// <param name="count">The frames of the window, from zero to the store's frames less the offset.</param>
    /// <param name="trajectory">The listener's trajectory over at least the window's frames.</param>
    /// <param name="output">The lent output, interleaved by channel in the layout's order: its first count times channels samples are written; a refused window writes nothing.</param>
    /// <returns>The next state, or why the window was refused; the state itself, unchanged, for a window of no frames.</returns>
    /// <remarks>
    /// The window's first frame on the sample clock is the store's first plus the offset, so the state's next frame must be that: rendering a store in any run of consecutive windows gives the same samples and the same final state as rendering it whole, bit for bit, because every sample depends on the absolute frame and on nothing of the cut. A window that is not inside the store is the caller's error and is refused with WindowOutsideStore, never an exception. A successful call allocates zero bytes. A window of no frames renders nothing and changes no state.
    /// </remarks>
    let renderWindowAiming aiming state store offset count trajectory output =
        match count with
        | 0 -> Rendered state
        | _ ->
            match offset >= 0 && count > 0 && offset + count <= DryStore.frames store with
            | false -> Refused(WindowOutsideStore(offset, count, DryStore.frames store))
            | true ->
                let pieces = Trajectory.pieces trajectory
                let first = DryStore.first store + int64 offset

                match refusal state count first pieces (lengthOf output) ValueNone with
                | ValueSome fault -> Refused fault
                | ValueNone ->
                    let voices =
                        { VoicesStore = store
                          VoicesOffset = offset
                          VoicesUntil = DryStore.voicedSlots store
                          VoicesBedSounds = MemoryExtensions.IndexOfAnyExcept((DryStore.bed store).Slice(offset, count), 0.0f) >= 0 }

                    rendered state aiming voices count first pieces output

    /// <summary>
    /// Renders a window of a DryStore, a run of its frames from one inside it, against the listener's trajectory into the channels of the layout in use and gives the next state: the entry a device's callback calls when its block ends inside a store.
    /// </summary>
    /// <param name="state">The state before the window.</param>
    /// <param name="store">The store holding the block: its voices, one ramp for each, and its bed; read and never written.</param>
    /// <param name="offset">The frame of the store the window begins at, from zero up to the store's frames.</param>
    /// <param name="count">The frames of the window, from zero to the store's frames less the offset.</param>
    /// <param name="trajectory">The listener's trajectory over at least the window's frames.</param>
    /// <param name="output">The lent output, interleaved by channel in the layout's order: its first count times channels samples are written; a refused window writes nothing.</param>
    /// <returns>The next state, or why the window was refused; the state itself, unchanged, for a window of no frames.</returns>
    /// <remarks>
    /// The window's first frame on the sample clock is the store's first plus the offset, so the state's next frame must be that: rendering a store in any run of consecutive windows gives the same samples and the same final state as rendering it whole, bit for bit, because every sample depends on the absolute frame and on nothing of the cut. A window that is not inside the store is the caller's error and is refused with WindowOutsideStore, never an exception. A successful call allocates zero bytes. A window of no frames renders nothing and changes no state.
    /// </remarks>
    let renderWindow state store offset count trajectory output =
        renderWindowAiming ProjectionAiming state store offset count trajectory output

    /// <summary>
    /// Renders a block read from a DryStore against the listener's trajectory into the channels of the layout in use and gives the next state: the window over all of the store.
    /// </summary>
    /// <param name="state">The state before the block.</param>
    /// <param name="store">The store holding the block.</param>
    /// <param name="trajectory">The listener's trajectory over at least the block's frames.</param>
    /// <param name="output">The lent output, interleaved by channel in the layout's order.</param>
    /// <returns>The next state, or why the block was refused; the state itself, unchanged, for a store of no frames.</returns>
    /// <remarks>
    /// The same arithmetic in the same order as render, by the same core over another reader of the voices: for the same content the bits and the next state are the same (a store's bed is always read, and a bed of silence adds exactly nothing). A successful call allocates zero bytes, however much shorter the block is than the store's capacity.
    /// </remarks>
    let renderStore state store trajectory output = renderWindow state store 0 (DryStore.frames store) trajectory output
