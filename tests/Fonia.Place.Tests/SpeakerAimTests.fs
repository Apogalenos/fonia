module Fonia.Place.Tests.SpeakerAimTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.PoseClockTests
open Fonia.Place.Tests.TrajectoryTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.SpeakerSupport
open Fonia.Place.Tests.StoreSupport

/// <summary>
/// The aims of the projection, counted: how a test sees how many aims a render makes.
/// </summary>
[<Struct>]
type CountingAiming =
    {
        /// The one cell that holds the count.
        Counted: int[]
    }

    interface IAiming with
        /// <summary>Makes the projection's aim and counts it.</summary>
        /// <param name="arrangement">The arrangement the aim is made on.</param>
        /// <param name="right">The component of the offset to the right.</param>
        /// <param name="front">The component to the front.</param>
        /// <param name="lift">The component upwards.</param>
        /// <returns>The aim of Projection.aimOf.</returns>
        member counting.Aim(arrangement, right, front, lift) =
            counting.Counted[0] <- counting.Counted[0] + 1
            Projection.aimOf arrangement right front lift

/// <summary>
/// The listener's trajectory over a block: still, or moving between poses given as ticks and places.
/// </summary>
/// <param name="poses">The ticks of the sample clock and the place of each pose, in order.</param>
/// <param name="first">The first frame of the block.</param>
/// <param name="count">The frames of the block.</param>
/// <returns>The trajectory.</returns>
let listenerOver poses first count =
    let clock = clockOf "test-samples" 48000L

    let samples =
        poses
        |> List.map (fun (ticks, x, y, z) -> { sampleAt ticks (poseOf x y z Quaternion.identity) with SampleClock = clock })

    match PoseHistory.create clock samples with
    | Ok history ->
        match Trajectory.over Horizon.standard (sampleMap ()) history first count with
        | Ok trajectory -> trajectory
        | Error fault -> failwith $"refused: %A{fault}"
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The gain of one channel for a source at a sample as the renderer made it up to 17 December 2026: the aim is made again for each channel.
/// </summary>
/// <param name="arrangement">The arrangement in use.</param>
/// <param name="fade">The change of layout during the block, begun.</param>
/// <param name="sample">The sample on the absolute clock.</param>
/// <param name="right">The offset to the right.</param>
/// <param name="front">The offset to the front.</param>
/// <param name="lift">The offset upwards.</param>
/// <param name="channel">The channel.</param>
/// <returns>The gain.</returns>
let oldGain arrangement fade sample right front lift channel =
    let fresh = Projection.aimGain arrangement (Projection.aimOf arrangement right front lift) channel

    match fade with
    | Crossing(leaving, start, frames) when sample < start + int64 frames ->
        let before = Projection.aimGain leaving (Projection.aimOf leaving right front lift) channel
        let rise = float32 (sample - start) / float32 frames
        before * (1.0f - rise) + fresh * rise
    | Entering(start, frames) when sample < start + int64 frames -> fresh * (float32 (sample - start) / float32 frames)
    | Crossing _
    | Entering _
    | PendingCrossing _
    | PendingEntry _
    | Settled -> fresh

/// <summary>
/// A block rendered the way the renderer did it up to 17 December 2026, element by element, from the store's content: the oracle of the edges, written out in the test from the public functions of the projection, the trajectory and the distance.
/// </summary>
/// <param name="arrangement">The arrangement in use.</param>
/// <param name="fade">The change of layout during the block, begun.</param>
/// <param name="store">The store.</param>
/// <param name="trajectory">The listener's trajectory.</param>
/// <returns>The interleaved output of the store's frames.</returns>
let oldOutput arrangement fade store trajectory =
    let channels = channelCountOf arrangement
    let first = DryStore.first store
    let pieces = Trajectory.pieces trajectory

    Array.init (DryStore.frames store * channels) (fun index ->
        let frame = index / channels
        let channel = index % channels
        let sample = first + int64 frame

        let voices =
            [ 0 .. DryStore.slotCount store - 1 ]
            |> List.fold
                (fun total slot ->
                    match DryStore.ramp slot store with
                    | ValueNone -> total
                    | ValueSome ramp ->
                        match pieces |> List.tryFind (fun piece -> sample >= piece.From && sample < piece.Until) with
                        | None -> total + 0.0f
                        | Some piece ->
                            let pose = Piece.poseAt piece sample
                            let struct (sx, sy, sz) = SourceRamp.positionAt ramp sample
                            let (Point.Axes(lx, ly, lz)) = pose.Position
                            let dx = sx - lx
                            let dy = sy - ly
                            let dz = sz - lz
                            let spatial = oldGain arrangement fade sample dx (0.0 - dz) dy channel
                            total + DryStore.dryAt slot frame store * (spatial * referenceAttenuation dx dy dz))
                0.0f

        voices + DryStore.bedAt frame store * oldGain arrangement fade sample 0.0 1.0 0.0 channel)

/// <summary>
/// Fails the test when two blocks differ in any bit.
/// </summary>
/// <param name="what">What was compared, for the message.</param>
/// <param name="expected">The block of the oracle.</param>
/// <param name="actual">The block the renderer gave.</param>
let sameBlock what expected actual =
    same (Array.length expected) (Array.length actual)

    match Array.zip (patternsOf expected) (patternsOf actual) |> Array.tryFindIndex (fun (left, right) -> left <> right) with
    | Some index -> Assert.Fail $"{what}: the first difference is at index {index}: expected {expected[index]} but got {actual[index]}"
    | None -> ()

/// <summary>
/// The six slots of the edge scenarios over a stretch of frames: a voice that moves (a ramp from frame 0 to 400), a silent slot, a voice of negative zeros (every contribution is a negative zero), a voice at the listening point, a voice overhead and a voice that stays in front.
/// </summary>
/// <param name="first">The first frame.</param>
/// <param name="count">The frames.</param>
/// <returns>The six slots.</returns>
let edgeSlots first count =
    let dryOf slot = Array.init count (fun index -> scenarioDry slot (first + index))
    let movingFrom = int64 (first / 400 * 400)

    [ Sounding(voiceOf 1 (dryOf 0) (rampOf movingFrom (movingFrom + 400L) (placeAt 3.0 0.0 0.0) (placeAt -3.0 0.5 0.1)))
      Silent
      Sounding(voiceOf 1 (Array.create count -0.0f) (staysAt 1.0 1.0 -1.0))
      Sounding(voiceOf 1 (dryOf 3) (staysAt 0.25 0.0 -0.5))
      Sounding(voiceOf 1 (dryOf 4) (staysAt 0.25 3.0 -0.5))
      Sounding(voiceOf 1 (dryOf 5) (staysAt 0.0 0.0 -2.0)) ]

/// <summary>
/// Where the arrangement and the change of layout stand after a block, worked by hand.
/// </summary>
/// <param name="fade">The change during the block.</param>
/// <param name="reached">The frame after the block's last.</param>
/// <returns>The change that goes on, or none when its last frame has gone by.</returns>
let fadeAfter fade reached =
    match fade with
    | Crossing(_, start, frames) when reached >= start + int64 frames -> Settled
    | Entering(start, frames) when reached >= start + int64 frames -> Settled
    | Crossing _
    | Entering _
    | PendingCrossing _
    | PendingEntry _
    | Settled -> fade

/// <summary>
/// Renders blocks of the edge slots through a store and compares every block, bit for bit, with the oracle that makes the aim for each channel.
/// </summary>
/// <param name="name">The name of the scenario, for the messages.</param>
/// <param name="layout">The layout the renderer starts on.</param>
/// <param name="poses">The listener's poses, as ticks and places.</param>
/// <param name="blocks">The blocks: the first frame, the frames, and the change of layout asked before it, if any, as the layout and the fade's frames.</param>
let compareBlocks name layout poses blocks =
    let store = madeStore 6 256

    blocks
    |> List.fold
        (fun (state, arrangement, fade) (first, count, change) ->
            let held, now, begun =
                match change with
                | None -> state, arrangement, fade
                | Some(layoutName, frames) ->
                    let next = standard layoutName

                    match SpeakerRenderer.change state next frames with
                    | Ok changed ->
                        if channelCountOf arrangement = channelCountOf next then
                            changed, next, Crossing(arrangement, int64 first, frames)
                        else
                            changed, next, Entering(int64 first, frames)
                    | Error fault -> failwith $"change refused: %A{fault}"

            fillStore (int64 first) count (edgeSlots first count) (bedCut first count) store
            let trajectory = listenerOver poses (int64 first) (int64 count)
            let output = Array.zeroCreate<float32> (count * channelCountOf now)

            match SpeakerRenderer.renderStore held store trajectory (Span<float32>(output)) with
            | Rendered next ->
                sameBlock $"{name} at frame {first}" (oldOutput now begun store trajectory) output
                next, now, fadeAfter begun (int64 (first + count))
            | Refused fault -> failwith $"refused: %A{fault}")
        (speakerStarted (standard layout), standard layout, Settled)
    |> ignore

/// <summary>
/// A listener who stays and a source at the listening point: the range is zero and the aim is of a direction that does not exist.
/// </summary>
[<Theory>]
[<InlineData("seven-one-windows")>]
[<InlineData("stereo")>]
[<InlineData("mono")>]
[<InlineData("quadraphonic")>]
let ``a render with a source at the listening point equals the oracle bit for bit`` layout =
    compareBlocks "at the listening point" layout [ 0L, 0.25, 0.0, -0.5 ] [ 0, 60, None; 60, 1, None; 61, 3, None ]

/// <summary>
/// A listener who moves between two poses far apart on the clock, the block in the gap between them.
/// </summary>
[<Theory>]
[<InlineData("seven-one-windows")>]
[<InlineData("stereo")>]
let ``a render in the gap between two poses equals the oracle bit for bit`` layout =
    compareBlocks "between poses" layout [ 0L, 0.0, 0.0, 0.0; 40000L, 1.0, 0.0, -1.0 ] [ 20000, 100, None; 20100, 29, None; 20129, 1, None ]

/// <summary>
/// A listener who moves again, with a block that starts exactly on a pose and a block that ends exactly on the next.
/// </summary>
[<Fact>]
let ``a render from one pose to the next equals the oracle bit for bit`` () =
    compareBlocks "from pose to pose" "seven-one-windows" [ 0L, 0.0, 0.0, 0.0; 100L, 0.5, 0.0, -0.5; 200L, 0.0, 0.0, 0.0 ] [ 0, 100, None; 100, 100, None; 200, 1, None ]

/// <summary>
/// A crossing that begins on a block's first frame and ends on its last, then a block after it.
/// </summary>
[<Fact>]
let ``a crossing from the first frame of a block to its last equals the oracle bit for bit`` () =
    compareBlocks "crossing in one block" "seven-one-windows" [ 0L, 0.25, 0.0, -0.5 ] [ 0, 30, Some("seven-one", 30); 30, 30, None; 60, 1, None ]

/// <summary>
/// A crossing of one frame, and a crossing that ends in the middle of the second block.
/// </summary>
[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(45)>]
[<InlineData(61)>]
let ``a crossing over any number of frames equals the oracle bit for bit`` frames =
    compareBlocks "crossing" "seven-one-windows" [ 0L, 0.25, 0.0, -0.5; 48000L, 1.0, 0.0, 0.0 ] [ 0, 30, Some("seven-one", frames); 30, 30, None; 60, 30, None ]

/// <summary>
/// A change asked between blocks, not at the start of the stream, and an entry to a layout with another number of channels.
/// </summary>
[<Fact>]
let ``a change asked between two blocks and an entry equal the oracle bit for bit`` () =
    compareBlocks "change between blocks" "seven-one-windows" [ 0L, 0.25, 0.0, -0.5 ] [ 0, 30, None; 30, 30, Some("seven-one", 10); 60, 30, None ]
    compareBlocks "entry" "stereo" [ 0L, 0.25, 0.0, -0.5 ] [ 0, 30, Some("seven-one-windows", 20); 30, 30, None ]
    compareBlocks "entry to one channel" "seven-one-windows" [ 0L, 0.25, 0.0, -0.5 ] [ 0, 10, Some("mono", 15); 10, 20, None ]

/// <summary>
/// The aims a window of frames makes, counted.
/// </summary>
/// <param name="layout">The layout the renderer starts on.</param>
/// <param name="change">The change asked before the window: the layout and the fade's frames.</param>
/// <param name="windows">The frames of each of the consecutive windows the block is rendered in.</param>
/// <returns>The aims made in each window.</returns>
let aimsMade layout change windows =
    let store = madeStore 6 256
    let total = List.sum windows
    fillStore 0L total (edgeSlots 0 total) (bedCut 0 total) store
    let trajectory = listenerOver [ 0L, 0.25, 0.0, -0.5 ] 0L (int64 total)
    let counted = Array.zeroCreate<int> 1
    let aiming = { Counted = counted }

    let asked =
        match change with
        | None -> speakerStarted (standard layout)
        | Some(layoutName, frames) ->
            match SpeakerRenderer.change (speakerStarted (standard layout)) (standard layoutName) frames with
            | Ok changed -> changed
            | Error fault -> failwith $"change refused: %A{fault}"

    windows
    |> List.fold
        (fun (state, offset, found) count ->
            counted[0] <- 0
            let output = Array.zeroCreate<float32> (count * SpeakerRenderer.channels state)

            match SpeakerRenderer.renderWindowAiming aiming state store offset count trajectory (Span<float32>(output)) with
            | Rendered next -> next, offset + count, found @ [ counted[0] ]
            | Refused fault -> failwith $"refused: %A{fault}")
        (asked, 0, [])
    |> fun (_, _, found) -> found

let soundingVoices =
    edgeSlots 0 1
    |> List.filter (fun slot ->
        match slot with
        | Sounding _ -> true
        | Silent -> false)
    |> List.length

/// <summary>
/// With no change of layout a render makes one aim for each sounding voice and one for the bed at every frame, however many channels there are.
/// </summary>
/// <param name="layout">The layout.</param>
[<Theory>]
[<InlineData("seven-one-windows")>]
[<InlineData("stereo")>]
[<InlineData("quadraphonic")>]
let ``a render makes one aim for each sounding voice and one for the bed at every frame`` layout =
    same [ 60 * (soundingVoices + 1) ] (aimsMade layout None [ 60 ])
    same (List.replicate 6 (soundingVoices + 1)) (aimsMade layout None (List.replicate 6 1))
    same [ 7 * (soundingVoices + 1); 13 * (soundingVoices + 1) ] (aimsMade layout None [ 7; 13 ])

/// <summary>
/// During a crossing both layouts' aims are made once for each sounding voice and for the bed at a frame, and one layout's after it; an entry makes the new layout's alone.
/// </summary>
[<Fact>]
let ``a crossing makes both aims and an entry makes one at each frame`` () =
    let each = soundingVoices + 1
    same [ 60 * 2 * each ] (aimsMade "seven-one-windows" (Some("seven-one", 60)) [ 60 ])
    same [ 45 * 2 * each + 15 * each ] (aimsMade "seven-one-windows" (Some("seven-one", 45)) [ 60 ])
    same [ 2 * each; 2 * each; each ] (aimsMade "seven-one-windows" (Some("seven-one", 2)) [ 1; 1; 1 ])
    same [ 60 * each ] (aimsMade "stereo" (Some("seven-one-windows", 45)) [ 60 ])

/// <summary>
/// A channel that is below zero, beyond the greatest channel of a seat, or fed by no loudspeaker (the low-frequency channel) has the gain of positive zero, for every aim, in a ring and for a single loudspeaker's channel.
/// </summary>
[<Theory>]
[<InlineData("seven-one-windows")>]
[<InlineData("stereo")>]
[<InlineData("quadraphonic")>]
[<InlineData("five-one")>]
let ``a channel outside the ring's seats has the gain of positive zero`` layout =
    let arrangement = standard layout

    for right, front, lift in [ 1.0, 2.0, 0.5; 0.0, 1.0, 0.0; -3.0, -0.5, 0.0; 0.0, 0.0, 2.0; 0.0, 0.0, 0.0 ] do
        let aim = Projection.aimOf arrangement right front lift

        for channel in [ -1; -100; 32; 1000; Int32.MaxValue ] do
            same 0 (BitConverter.SingleToInt32Bits(Projection.aimGain arrangement aim channel))

/// <summary>
/// The gains of the channels of an aim are the power law of its seats, read channel by channel, whether a channel is read first or last, and the sum of the squares of the gains of the seats is one.
/// </summary>
[<Theory>]
[<InlineData("seven-one-windows")>]
[<InlineData("quadraphonic")>]
let ``the gains of a ring's seats carry the whole power`` layout =
    let arrangement = standard layout
    let channels = channelCountOf arrangement

    for right, front, lift in [ 1.0, 2.0, 0.5; 0.3, -1.0, 0.0; -3.0, 0.1, 0.9 ] do
        let aim = Projection.aimOf arrangement right front lift
        let forward = [ for channel in 0 .. channels - 1 -> Projection.aimGain arrangement aim channel ]
        let backward = [ for channel in channels - 1 .. -1 .. 0 -> Projection.aimGain arrangement aim channel ] |> List.rev
        same (forward |> List.map BitConverter.SingleToInt32Bits) (backward |> List.map BitConverter.SingleToInt32Bits)
        same true (abs (float (forward |> List.sumBy (fun gain -> gain * gain)) - 1.0) < 1e-5)

/// <summary>
/// The slots of a store of which only some are voiced, and a bed: with voices in the first, in the last and in no slot, over a bed of zeros, of negative zeros and of one sample that sounds, the render equals the oracle that visits every slot and adds every bed, bit for bit.
/// </summary>
[<Fact>]
let ``a render that passes over empty slots and a silent bed equals the oracle bit for bit`` () =
    let count = 60
    let voiced slot = [ 0..5 ] |> List.map (fun each -> if List.contains each slot then (edgeSlots 0 count)[5] else Silent)
    let beds = [ Array.zeroCreate<float32> count; Array.create count -0.0f; Array.init count (fun frame -> if frame = 59 then 0.25f else 0.0f) ]

    for layout in [ "stereo"; "mono"; "seven-one-windows" ] do
        for slots in [ []; [ 0 ]; [ 5 ]; [ 0; 4 ] ] do
            for bed in beds do
                let store = madeStore 6 256
                fillStore 0L count (voiced slots) bed store
                same (match slots with | [] -> 0 | _ -> List.max slots + 1) (DryStore.voicedSlots store)
                let trajectory = listenerOver [ 0L, 0.25, 0.0, -0.5 ] 0L (int64 count)
                let output = Array.create (count * channelCountOf (standard layout)) 99.0f

                match SpeakerRenderer.renderStore (speakerStarted (standard layout)) store trajectory (Span<float32>(output)) with
                | Rendered next ->
                    same (ValueSome(int64 count)) (SpeakerRenderer.next next)
                    sameBlock $"{layout} with the slots %A{slots}" (oldOutput (standard layout) Settled store trajectory) output
                | Refused fault -> failwith $"refused: %A{fault}"
