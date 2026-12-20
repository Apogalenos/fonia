[<Xunit.Collection("allocation")>]
module Fonia.Place.Tests.DryStoreTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Tests.Allocation

/// <summary>
/// A store made for a size that must be accepted.
/// </summary>
/// <param name="slots">The slots.</param>
/// <param name="capacity">The capacity.</param>
/// <returns>The store.</returns>
let private storeOf slots capacity =
    match DryStore.make slots capacity with
    | Ok made -> made
    | Error refused -> failwith $"the store of the test was refused: %A{refused}"

/// <summary>
/// Starts a block on a store, which must be accepted.
/// </summary>
/// <param name="first">The first frame.</param>
/// <param name="frames">The frames.</param>
/// <param name="store">The store.</param>
let private started first frames store =
    match DryStore.start first frames store with
    | Ok() -> ()
    | Error refused -> failwith $"the block of the test was refused: %A{refused}"

/// <summary>
/// Gives a slot a voice whose dry samples count up from a base, which must be accepted.
/// </summary>
/// <param name="slot">The slot.</param>
/// <param name="generation">The generation.</param>
/// <param name="startFrame">The begin frame.</param>
/// <param name="ramp">The ramp.</param>
/// <param name="baseValue">The first dry sample; each next is one more.</param>
/// <param name="store">The store.</param>
let private voiced slot generation startFrame ramp baseValue store =
    match DryStore.voice slot generation startFrame ramp store with
    | Ok() -> ()
    | Error refused -> failwith $"the voice of the test was refused: %A{refused}"

    let span = DryStore.dryToWrite slot store

    for index in 0 .. span.Length - 1 do
        span[index] <- baseValue + float32 index

/// <summary>
/// A store of zero slots, of zero capacity, or whose arrays would pass the largest array are refused with their sizes.
/// </summary>
[<Fact>]
let ``a store of no slots, no room or too many samples is refused`` () =
    let refused slots capacity = DryStore.make slots capacity |> Result.map ignore
    same (Error(NoSlotsOrNoRoom(0, 8))) (refused 0 8)
    same (Error(NoSlotsOrNoRoom(3, 0))) (refused 3 0)
    same (Error(NoSlotsOrNoRoom(-1, 8))) (refused -1 8)
    same (Error(NoSlotsOrNoRoom(65536, 65536))) (refused 65536 65536)
    same (Ok()) (refused 1 1)

/// <summary>
/// A new store has no frames and no voice in any slot.
/// </summary>
[<Fact>]
let ``a new store is empty`` () =
    let store = storeOf 4 16
    same 4 (DryStore.slotCount store)
    same 16 (DryStore.capacity store)
    same 0 (DryStore.frames store)
    same [ Unvoiced; Unvoiced; Unvoiced; Unvoiced ] [ for slot in 0..3 -> DryStore.phase slot store ]

/// <summary>
/// A block of no frame or of more than the capacity is refused with the capacity and leaves the store empty; one frame and the capacity are accepted.
/// </summary>
[<Fact>]
let ``a block of no frame or too many frames is refused and leaves the store empty`` () =
    let store = storeOf 2 8
    started 5L 3 store
    voiced 0 1 5L (staysAt 0.0 0.0 0.0) 1.0f store
    same (Error(FramesBeyondCapacity(0, 8))) (DryStore.start 9L 0 store)
    same 0 (DryStore.frames store)
    same Unvoiced (DryStore.phase 0 store)
    same (Error(FramesBeyondCapacity(9, 8))) (DryStore.start 9L 9 store)
    same (Ok()) (DryStore.start 9L 1 store)
    same 1 (DryStore.frames store)
    same (Ok()) (DryStore.start 9L 8 store)
    same 8 (DryStore.frames store)
    same 9L (DryStore.first store)

/// <summary>
/// What is written to a voice and to the bed is read back as written, a slot with no voice reads as nothing, and a slot outside the store is refused or reads as nothing.
/// </summary>
[<Fact>]
let ``a voice and the bed read back as written`` () =
    let store = storeOf 3 8
    let ramp = rampOf 100L 200L (placeAt 0.0 0.0 0.0) (placeAt 10.0 -20.0 5.0)
    started 96L 5 store
    voiced 1 7 100L ramp 10.0f store
    let bed = DryStore.bedToWrite store

    for index in 0 .. bed.Length - 1 do
        bed[index] <- -1.0f - float32 index

    same (Error(SlotOutsideStore(3, 3))) (DryStore.voice 3 1 0L ramp store)
    same (Error(SlotOutsideStore(-1, 3))) (DryStore.voice -1 1 0L ramp store)
    same [ Unvoiced; Voiced; Unvoiced; Unvoiced ] [ for slot in 0 .. 3 -> DryStore.phase slot store ]
    same (ValueSome 7) (DryStore.generation 1 store)
    same (ValueSome 100L) (DryStore.begins 1 store)
    same (ValueSome(struct (5.0, -10.0, 2.5))) (DryStore.ramp 1 store |> ValueOption.map (fun held -> SourceRamp.positionAt held 150L))
    same [| 10.0f; 11.0f; 12.0f; 13.0f; 14.0f |] ((DryStore.dry 1 store).ToArray())
    same [| -1.0f; -2.0f; -3.0f; -4.0f; -5.0f |] ((DryStore.bed store).ToArray())
    same ValueNone (DryStore.generation 0 store)
    same ValueNone (DryStore.generation 3 store)
    same 0 (DryStore.dry 0 store).Length
    same 0 (DryStore.dryToWrite 3 store).Length
    same 96L (DryStore.first store)

/// <summary>
/// Starting a block again empties every voice and sizes the spans to the new frames, so that nothing of the last block is read.
/// </summary>
[<Fact>]
let ``a new block forgets the voices of the last`` () =
    let store = storeOf 2 8
    started 0L 8 store
    voiced 0 1 0L (staysAt 1.0 2.0 3.0) 1.0f store
    voiced 1 2 0L (staysAt 1.0 2.0 3.0) 1.0f store
    started 8L 2 store
    same [ Unvoiced; Unvoiced ] [ for slot in 0..1 -> DryStore.phase slot store ]
    same 2 (DryStore.bed store).Length
    same 2 (DryStore.dryToWrite 1 store).Length
    voiced 1 3 8L (staysAt 0.0 0.0 0.0) 5.0f store
    same [| 5.0f; 6.0f |] ((DryStore.dry 1 store).ToArray())

/// <summary>
/// The block a store makes is the block built by hand: its frames, its first frame, a silent slot, and for a voice its generation, its dry samples and one segment of all the frames with the ramp.
/// </summary>
[<Fact>]
let ``a store is the block built by hand`` () =
    let store = storeOf 3 8
    let ramp = rampOf 2L 6L (placeAt 1.0 1.0 1.0) (placeAt 5.0 5.0 5.0)
    started 4L 4 store
    voiced 2 9 4L ramp 0.5f store

    let expected =
        DryBlock.create 4 4L [ Silent; Silent; Sounding { VoiceGeneration = 9; VoiceBegin = 4L; VoiceDry = [| 0.5f; 1.5f; 2.5f; 3.5f |]; VoiceMotion = [ { SegmentLength = 4; SegmentRamp = ramp } ] } ]

    match expected, DryStore.toBlock store with
    | Ok hand, Ok made ->
        same (DryBlock.frames hand) (DryBlock.frames made)
        same (DryBlock.first hand) (DryBlock.first made)

        let describe slot =
            match slot with
            | Silent -> None
            | Sounding voice ->
                Some(voice.VoiceGeneration, voice.VoiceDry, voice.VoiceMotion |> List.map (fun segment -> segment.SegmentLength, SourceRamp.positionAt segment.SegmentRamp 4L, SourceRamp.positionAt segment.SegmentRamp 9L))

        same (DryBlock.slots hand |> Array.map describe) (DryBlock.slots made |> Array.map describe)
    | _ -> failwith "a block was refused"

    started 0L 1 store
    same (Ok()) (DryStore.toBlock store |> Result.map ignore)
    store |> DryStore.clear
    same (Error NoFrames) (DryStore.toBlock store |> Result.map ignore)

/// <summary>
/// A copy of a store holds the same block, bit for bit, at one frame and at the capacity, copies only the voiced slots, and is refused between stores of different sizes.
/// </summary>
[<Fact>]
let ``a copy holds the same block and different sizes are refused`` () =
    let ramp = rampOf 0L 10L (placeAt 0.0 0.0 0.0) (placeAt 1.0 2.0 3.0)

    for frames in [ 1; 7; 8 ] do
        let source = storeOf 3 8
        let target = storeOf 3 8
        started 40L frames source
        voiced 0 4 40L ramp 3.0f source
        voiced 2 5 41L ramp 100.0f source
        let bed = DryStore.bedToWrite source
        bed.Fill 0.25f
        same (Ok()) (DryStore.copy source target)
        same (DryStore.frames source) (DryStore.frames target)
        same (DryStore.first source) (DryStore.first target)
        same [ for slot in 0..2 -> DryStore.phase slot source ] [ for slot in 0..2 -> DryStore.phase slot target ]
        same [ for slot in 0..2 -> DryStore.generation slot source ] [ for slot in 0..2 -> DryStore.generation slot target ]
        same [ for slot in 0..2 -> DryStore.begins slot source ] [ for slot in 0..2 -> DryStore.begins slot target ]
        same [ for slot in 0..2 -> (DryStore.dry slot source).ToArray() ] [ for slot in 0..2 -> (DryStore.dry slot target).ToArray() ]
        same ((DryStore.bed source).ToArray()) ((DryStore.bed target).ToArray())

    same (Error(StoresDiffer(3, 8, 2, 8))) (DryStore.copy (storeOf 3 8) (storeOf 2 8))
    same (Error(StoresDiffer(3, 8, 3, 16))) (DryStore.copy (storeOf 3 8) (storeOf 3 16))

/// <summary>
/// Starting a block, giving voices, writing and reading, and copying allocate no byte once the store is made.
/// </summary>
[<Fact>]
let ``a store allocates nothing after it is made`` () =
    let source = storeOf 4 64
    let target = storeOf 4 64
    let ramp = staysAt 1.0 2.0 3.0
    let total = ref 0.0f

    let once () =
        source |> DryStore.start 0L 64 |> ignore
        source |> DryStore.voice 1 1 0L ramp |> ignore
        (DryStore.dryToWrite 1 source).Fill 0.5f
        (DryStore.bedToWrite source).Fill 0.25f
        let mutable sum = 0.0f
        sum <- sum + (DryStore.dry 1 source)[3] + (DryStore.bed source)[3]
        DryStore.copy source target |> ignore
        DryStore.generation 1 target |> ignore
        total.Value <- sum

    same 0L (bytesOf once)
    same 0.75f total.Value
