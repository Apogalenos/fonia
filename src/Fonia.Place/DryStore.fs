namespace Fonia.Place

open System

/// <summary>
/// Why a store is not made or a call on it is refused.
/// </summary>
type StoreFault =
    | NoSlotsOrNoRoom of slots: int * capacity: int
    | FramesBeyondCapacity of frames: int * capacity: int
    | SlotOutsideStore of slot: int * slots: int
    | StoresDiffer of slots: int * capacity: int * otherSlots: int * otherCapacity: int

/// <summary>
/// Whether a slot of a store holds a voice for its block.
/// </summary>
type SlotPhase =
    | Unvoiced
    | Voiced

/// <summary>
/// One preallocated block of dry voices: the same facts as a DryBlock, in arrays made once, so that a producer fills it and a device's callback reads it without allocating.
/// </summary>
/// <remarks>
/// Made once by DryStore.make; afterwards only the writer functions of the module change it, by the one thread that owns it until it is published to the other (ADR-0016 rule 11). A block of the store has one frame count, one first frame on the sample clock, one bed (the one channel of sounds that have no place) and for each slot either nothing or a voice: its generation, its begin frame (the first frame of its instance on the sample clock), its dry samples one for each frame and one ramp of its source that holds over all the frames. The value form is DryBlock, reached by DryStore.toBlock, which allocates and is for tests and oracles.
/// </remarks>
[<NoEquality; NoComparison>]
type DryStore =
    private
        {
            /// The most frames a block may have.
            StoreCapacity: int
            /// The first frame on the sample clock at index zero, then the number of frames at index one.
            StoreHeader: int64[]
            /// The bed, as long as the capacity.
            StoreBed: float32[]
            /// Whether each slot holds a voice.
            StoreVoiced: bool[]
            /// The generation of each slot's voice.
            StoreGeneration: int[]
            /// The begin frame of each slot's voice.
            StoreBegin: int64[]
            /// The ramp of each slot's source.
            StoreRamp: SourceRamp[]
            /// The dry samples of every slot, a slot's after the previous slot's, each as long as the capacity.
            StoreDry: float32[]
        }

module DryStore =

    /// <summary>
    /// Makes a store with every slot unvoiced and no frames.
    /// </summary>
    /// <param name="slots">The number of slots, at least one.</param>
    /// <param name="capacity">The most frames a block may have, at least one.</param>
    /// <returns>The store, or the refusal of a size below one or beyond what an array holds.</returns>
    let make slots capacity =
        match slots < 1 || capacity < 1 || int64 slots * int64 capacity > int64 Int32.MaxValue with
        | true -> Error(NoSlotsOrNoRoom(slots, capacity))
        | false ->
            let origin = Point.saturated 0.0 0.0 0.0

            Ok
                { StoreCapacity = capacity
                  StoreHeader = Array.zeroCreate<int64> 2
                  StoreBed = Array.zeroCreate<float32> capacity
                  StoreVoiced = Array.zeroCreate<bool> slots
                  StoreGeneration = Array.zeroCreate<int> slots
                  StoreBegin = Array.zeroCreate<int64> slots
                  StoreRamp = Array.create slots (SourceRamp.held origin)
                  StoreDry = Array.zeroCreate<float32> (slots * capacity) }

    /// <summary>
    /// The number of slots.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The slots.</returns>
    let slotCount store = Array.length store.StoreVoiced

    /// <summary>
    /// The most frames a block may have.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The capacity.</returns>
    let capacity store = store.StoreCapacity

    /// <summary>
    /// The number of frames of the block the store holds; zero when it holds none.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The frames.</returns>
    let frames store = int store.StoreHeader[1]

    /// <summary>
    /// The first frame of the block on the sample clock.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The frame.</returns>
    let first store = store.StoreHeader[0]

    /// <summary>
    /// Empties the store: no frames and every slot unvoiced.
    /// </summary>
    /// <param name="store">The store, owned by the caller.</param>
    let clear store =
        store.StoreHeader[1] <- 0L
        Array.fill store.StoreVoiced 0 (Array.length store.StoreVoiced) false

    /// <summary>
    /// Starts a block: its first frame and its frames, every slot unvoiced.
    /// </summary>
    /// <param name="first">The first frame on the sample clock.</param>
    /// <param name="frames">The number of frames, at least one and at most the capacity.</param>
    /// <param name="store">The store, owned by the caller.</param>
    /// <returns>Nothing, or the refusal, and then the store is empty.</returns>
    let start first frames store =
        clear store

        match frames < 1 || frames > store.StoreCapacity with
        | true -> Error(FramesBeyondCapacity(frames, store.StoreCapacity))
        | false ->
            store.StoreHeader[0] <- first
            store.StoreHeader[1] <- int64 frames
            Ok()

    /// <summary>
    /// The span the bed of the block is written to: one sample for each frame.
    /// </summary>
    /// <param name="store">The store, owned by the caller.</param>
    /// <returns>The span, as long as the block's frames.</returns>
    let bedToWrite store =
        Span<float32>(store.StoreBed, 0, frames store)

    /// <summary>
    /// The number of the last voiced slot below a slot, plus one.
    /// </summary>
    /// <param name="slot">The slot below which to look.</param>
    /// <param name="store">The store.</param>
    /// <returns>The slots up to and with the last voiced one, or zero when none is voiced.</returns>
    [<TailCall>]
    let rec private voicedBelow slot store =
        match slot with
        | 0 -> 0
        | _ when store.StoreVoiced[slot - 1] -> slot
        | _ -> voicedBelow (slot - 1) store

    /// <summary>
    /// The slots that hold all the voices of the block: up to and with the last voiced one.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The count, zero for a block without a voice.</returns>
    let voicedSlots store = voicedBelow (slotCount store) store

    /// <summary>
    /// The bed of the block.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The span, as long as the block's frames.</returns>
    let bed store =
        ReadOnlySpan<float32>(store.StoreBed, 0, frames store)

    /// <summary>
    /// Gives a slot a voice for the block and the span its dry samples are written to.
    /// </summary>
    /// <param name="slot">The slot.</param>
    /// <param name="generation">Which instance has the slot.</param>
    /// <param name="startFrame">The first frame of the instance on the sample clock.</param>
    /// <param name="ramp">The ramp of the instance's source, which holds over the whole block.</param>
    /// <param name="store">The store, owned by the caller.</param>
    /// <returns>Nothing, or the refusal of a slot outside the store.</returns>
    let voice slot generation startFrame ramp store =
        match slot < 0 || slot >= slotCount store with
        | true -> Error(SlotOutsideStore(slot, slotCount store))
        | false ->
            store.StoreVoiced[slot] <- true
            store.StoreGeneration[slot] <- generation
            store.StoreBegin[slot] <- startFrame
            store.StoreRamp[slot] <- ramp
            Ok()

    /// <summary>
    /// The span the dry samples of a slot are written to: one for each frame of the block.
    /// </summary>
    /// <param name="slot">The slot.</param>
    /// <param name="store">The store, owned by the caller.</param>
    /// <returns>The span, empty for a slot outside the store.</returns>
    let dryToWrite slot store =
        match slot < 0 || slot >= slotCount store with
        | true -> Span<float32>()
        | false -> Span<float32>(store.StoreDry, slot * store.StoreCapacity, frames store)

    /// <summary>
    /// Whether a slot holds a voice for the block.
    /// </summary>
    /// <param name="slot">The slot.</param>
    /// <param name="store">The store.</param>
    /// <returns>Voiced, or unvoiced for a slot with no voice or outside the store.</returns>
    let phase slot store =
        match slot >= 0 && slot < slotCount store && store.StoreVoiced[slot] with
        | true -> Voiced
        | false -> Unvoiced

    /// <summary>
    /// The generation of a slot's voice.
    /// </summary>
    /// <param name="slot">The slot.</param>
    /// <param name="store">The store.</param>
    /// <returns>The generation, or nothing when the slot holds no voice.</returns>
    let generation slot store =
        match phase slot store with
        | Voiced -> ValueSome store.StoreGeneration[slot]
        | Unvoiced -> ValueNone

    /// <summary>
    /// The begin frame of a slot's voice.
    /// </summary>
    /// <param name="slot">The slot.</param>
    /// <param name="store">The store.</param>
    /// <returns>The frame, or nothing when the slot holds no voice.</returns>
    let begins slot store =
        match phase slot store with
        | Voiced -> ValueSome store.StoreBegin[slot]
        | Unvoiced -> ValueNone

    /// <summary>
    /// The ramp of a slot's source.
    /// </summary>
    /// <param name="slot">The slot.</param>
    /// <param name="store">The store.</param>
    /// <returns>The ramp, or nothing when the slot holds no voice.</returns>
    let ramp slot store =
        match phase slot store with
        | Voiced -> ValueSome store.StoreRamp[slot]
        | Unvoiced -> ValueNone

    /// <summary>
    /// The dry samples of a slot's voice.
    /// </summary>
    /// <param name="slot">The slot.</param>
    /// <param name="store">The store.</param>
    /// <returns>The span, one sample for each frame; empty when the slot holds no voice.</returns>
    let dry slot store =
        match phase slot store with
        | Voiced -> ReadOnlySpan<float32>(store.StoreDry, slot * store.StoreCapacity, frames store)
        | Unvoiced -> ReadOnlySpan<float32>()

    /// <summary>
    /// The bed's sample at a frame of the block.
    /// </summary>
    /// <param name="frame">The frame in the block, from zero.</param>
    /// <param name="store">The store.</param>
    /// <returns>The sample; zero outside the block's frames.</returns>
    let bedAt frame store =
        match frame >= 0 && frame < frames store with
        | true -> store.StoreBed[frame]
        | false -> 0.0f

    /// <summary>
    /// A voiced slot's dry sample at a frame of the block.
    /// </summary>
    /// <param name="slot">The slot.</param>
    /// <param name="frame">The frame in the block, from zero.</param>
    /// <param name="store">The store.</param>
    /// <returns>The sample; zero for an unvoiced slot or outside the block's frames.</returns>
    let dryAt slot frame store =
        match phase slot store with
        | Voiced when frame >= 0 && frame < frames store -> store.StoreDry[slot * store.StoreCapacity + frame]
        | Voiced
        | Unvoiced -> 0.0f

    /// <summary>
    /// Copies a block from one store into another of the same size.
    /// </summary>
    /// <param name="source">The store read.</param>
    /// <param name="target">The store written, owned by the caller; it holds the block afterwards.</param>
    /// <returns>Nothing, or the refusal of stores of different sizes.</returns>
    let copy source target =
        match slotCount source = slotCount target && source.StoreCapacity = target.StoreCapacity with
        | false -> Error(StoresDiffer(slotCount source, source.StoreCapacity, slotCount target, target.StoreCapacity))
        | true ->
            let count = frames source
            Array.blit source.StoreBed 0 target.StoreBed 0 count
            Array.blit source.StoreVoiced 0 target.StoreVoiced 0 (slotCount source)
            Array.blit source.StoreGeneration 0 target.StoreGeneration 0 (slotCount source)
            Array.blit source.StoreBegin 0 target.StoreBegin 0 (slotCount source)
            Array.blit source.StoreRamp 0 target.StoreRamp 0 (slotCount source)

            for slot in 0 .. slotCount source - 1 do
                match source.StoreVoiced[slot] with
                | true -> Array.blit source.StoreDry (slot * source.StoreCapacity) target.StoreDry (slot * source.StoreCapacity) count
                | false -> ()

            Array.blit source.StoreHeader 0 target.StoreHeader 0 2
            Ok()

    /// <summary>
    /// The block as a value, for tests and oracles: it allocates.
    /// </summary>
    /// <param name="store">The store.</param>
    /// <returns>The block, one motion segment of the whole block for each voice, or why it is not whole (a store with no frames).</returns>
    let toBlock store =
        let count = frames store

        let slotOf slot =
            match phase slot store with
            | Unvoiced -> Silent
            | Voiced ->
                Sounding
                    { VoiceGeneration = store.StoreGeneration[slot]
                      VoiceBegin = store.StoreBegin[slot]
                      VoiceDry = Array.sub store.StoreDry (slot * store.StoreCapacity) count
                      VoiceMotion =
                        [ { SegmentLength = count
                            SegmentRamp = store.StoreRamp[slot] } ] }

        DryBlock.create count (first store) (List.init (slotCount store) slotOf)
