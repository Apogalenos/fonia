module Fonia.Device.Tests.BlockQueueSupport

open System
open System.Threading
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.RingSupport

/// <summary>
/// A block queue made, or a failed test when it cannot be.
/// </summary>
/// <param name="count">The blocks.</param>
/// <param name="slots">The slots of a block.</param>
/// <param name="capacity">The most frames of a block.</param>
/// <returns>The producer's end and the consumer's end.</returns>
let queueOf count slots capacity =
    match BlockQueue.make count slots capacity with
    | Ok ends -> ends
    | Error fault -> failwith $"refused with %A{fault}"

/// <summary>
/// A store made, or a failed test when it cannot be.
/// </summary>
/// <param name="slots">The slots.</param>
/// <param name="capacity">The capacity.</param>
/// <returns>The store.</returns>
let storeOf slots capacity =
    match DryStore.make slots capacity with
    | Ok store -> store
    | Error fault -> failwith $"refused with %A{fault}"

/// <summary>
/// The sample a numbered block holds at a frame of a slot (the bed is slot 99): the bits tell the number, the slot and the frame, so a sample from another block or another place cannot be mistaken for it.
/// </summary>
/// <param name="number">The block's number.</param>
/// <param name="slot">The slot.</param>
/// <param name="frame">The frame.</param>
/// <returns>The sample.</returns>
let sampleOf number slot frame =
    numbered (uint32 (number * 7 + slot * 131 + frame))

/// <summary>
/// The frames of the block with a number, from one to the capacity.
/// </summary>
/// <param name="capacity">The capacity.</param>
/// <param name="number">The block's number.</param>
/// <returns>The frames.</returns>
let framesOfNumber capacity number = 1 + number % capacity

/// <summary>
/// Whether the slot of a numbered block holds a voice: two slots in three do.
/// </summary>
/// <param name="number">The block's number.</param>
/// <param name="slot">The slot.</param>
/// <returns>Whether it is voiced.</returns>
let voicedInNumber number slot = (number + slot) % 3 <> 0

/// <summary>
/// The ramp of a slot of a numbered block: held for an even slot, moving for an odd one.
/// </summary>
/// <param name="number">The block's number.</param>
/// <param name="slot">The slot.</param>
/// <returns>The ramp.</returns>
let rampOfNumber number slot =
    let start = Point.saturated (float number) (float slot) 0.5
    let ending = Point.saturated (float number + 2.0) (float slot * 3.0) -1.5

    match slot % 2 with
    | 0 -> SourceRamp.held start
    | _ ->
        match SourceRamp.between (int64 number) (int64 number + 10L) start ending with
        | Ok ramp -> ramp
        | Error fault -> failwith $"%A{fault}"

/// <summary>
/// Fills a store with the block of a number: first frame the number, frames from the number, a bed, and voices in some slots, every sample derived from the number.
/// </summary>
/// <param name="number">The block's number.</param>
/// <param name="store">The store, written.</param>
let fillNumbered number store =
    let frames = framesOfNumber (DryStore.capacity store) number

    match DryStore.start (int64 number) frames store with
    | Ok() -> ()
    | Error fault -> failwith $"%A{fault}"

    let bed = DryStore.bedToWrite store

    for frame in 0 .. frames - 1 do
        bed[frame] <- sampleOf number 99 frame

    for slot in 0 .. DryStore.slotCount store - 1 do
        if voicedInNumber number slot then
            match DryStore.voice slot (number * 10 + slot) (int64 number * 2L + int64 slot) (rampOfNumber number slot) store with
            | Ok() -> ()
            | Error fault -> failwith $"%A{fault}"

            let dry = DryStore.dryToWrite slot store

            for frame in 0 .. frames - 1 do
                dry[frame] <- sampleOf number slot frame

/// <summary>
/// Everything a store holds, as a value that compares by content bit for bit: the block as a value, the bed's bits.
/// </summary>
/// <param name="store">The store.</param>
/// <returns>The frames, the first frame, the bed's bits, and for each slot its voice's generation, begin frame, dry bits and ramp.</returns>
let contentOf store =
    let block =
        match DryStore.toBlock store with
        | Ok block -> block
        | Error fault -> failwith $"%A{fault}"

    let voice slot =
        match slot with
        | Silent -> None
        | Sounding voice ->
            Some(voice.VoiceGeneration, voice.VoiceBegin, Array.map numberOf voice.VoiceDry, voice.VoiceMotion |> List.map (fun segment -> segment.SegmentLength, segment.SegmentRamp))

    let bedBits = (DryStore.bed store).ToArray() |> Array.map numberOf

    DryBlock.frames block,
    DryBlock.first block,
    bedBits,
    Array.map voice (DryBlock.slots block)

/// <summary>
/// A pause drawn from a seeded schedule: most calls none, some a short spin, a few a yield of the thread's slice.
/// </summary>
/// <param name="random">The seeded source.</param>
let slowDown (random: Random) =
    match random.Next 256 with
    | 0 -> Thread.Yield() |> ignore
    | draw when draw < 24 -> Thread.SpinWait(random.Next(1, 600))
    | _ -> ()

/// <summary>
/// The content the block of a number has, by building it in a store of its own: the oracle for a block that came out of a queue.
/// </summary>
/// <param name="number">The block's number.</param>
/// <returns>The content.</returns>
let contentOfNumber number =
    let store = storeOf 3 7
    fillNumbered number store
    contentOf store
