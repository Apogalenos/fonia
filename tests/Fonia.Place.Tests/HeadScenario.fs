module Fonia.Place.Tests.HeadScenario

open Fonia.Place
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.PoseClockTests
open Fonia.Place.Tests.TrajectoryTests
open Fonia.Place.Tests.HeadSupport

/// <summary>
/// One instance of a slot in the scenario of the stored render: when it lives, when it is audible, its seed and the ramp of its source.
/// </summary>
type Instance =
    {
        /// The slot.
        InstanceSlot: int
        /// The generation.
        InstanceGeneration: int
        /// The first frame of the instance's interval.
        InstanceStart: int
        /// The frame after its interval.
        InstanceStop: int
        /// The frame after the last audible one: the dry sound is zero from here to the end of the interval.
        InstanceAudibleEnd: int
        /// The seed of the generator of its dry sound.
        InstanceSeed: int64
        /// The ramp of its source.
        InstanceRamp: SourceRamp
    }

/// <summary>
/// The instances of the scenario written in the specification of the stored render.
/// </summary>
/// <returns>The instances.</returns>
let instances () =
    [ { InstanceSlot = 0
        InstanceGeneration = 1
        InstanceStart = 0
        InstanceStop = 300
        InstanceAudibleEnd = 300
        InstanceSeed = 1L
        InstanceRamp = rampOf 0L 450L (placeAt 1.0 0.0 -1.0) (placeAt -1.0 0.5 -2.0) }
      { InstanceSlot = 0
        InstanceGeneration = 2
        InstanceStart = 300
        InstanceStop = 600
        InstanceAudibleEnd = 600
        InstanceSeed = 2L
        InstanceRamp = rampOf 300L 540L (placeAt -2.0 0.0 -1.0) (placeAt 2.0 0.0 -1.0) }
      { InstanceSlot = 1
        InstanceGeneration = 1
        InstanceStart = 150
        InstanceStop = 450
        InstanceAudibleEnd = 386
        InstanceSeed = 3L
        InstanceRamp = rampOf 150L 450L (placeAt 3.0 0.0 0.0) (placeAt -3.0 0.0 0.0) }
      { InstanceSlot = 2
        InstanceGeneration = 1
        InstanceStart = 0
        InstanceStop = 236
        InstanceAudibleEnd = 172
        InstanceSeed = 4L
        InstanceRamp = staysAt 0.5 1.0 -2.0 }
      { InstanceSlot = 2
        InstanceGeneration = 2
        InstanceStart = 300
        InstanceStop = 600
        InstanceAudibleEnd = 600
        InstanceSeed = 5L
        InstanceRamp = staysAt -1.0 -1.0 -3.0 } ]

/// <summary>
/// The dry sound of an instance over a stretch of frames: its generator's values inside the audible part, positive zero elsewhere.
/// </summary>
/// <param name="instance">The instance.</param>
/// <param name="first">The first frame.</param>
/// <param name="count">The number of frames.</param>
/// <returns>The samples.</returns>
let dryOf instance first count =
    let values = generated instance.InstanceSeed (instance.InstanceStop - instance.InstanceStart)

    Array.init count (fun index ->
        let frame = first + index

        if frame >= instance.InstanceStart && frame < instance.InstanceAudibleEnd then
            values[frame - instance.InstanceStart]
        else
            0.0f)

/// <summary>
/// What the block of a stretch holds for a slot: nothing when no instance of the slot lives in the stretch, else the instance as a voice.
/// </summary>
/// <param name="segmented">Whether a ramp that ends inside the stretch is followed by a segment that holds its end.</param>
/// <param name="first">The first frame.</param>
/// <param name="count">The number of frames.</param>
/// <param name="slot">The slot.</param>
/// <returns>The slot's content.</returns>
let slotOf segmented first count slot =
    match instances () |> List.filter (fun each -> each.InstanceSlot = slot && each.InstanceStart < first + count && each.InstanceStop > first) with
    | [] -> Silent
    | [ instance ] ->
        let voice = voiceBegunAt (int64 instance.InstanceStart) instance.InstanceGeneration (dryOf instance first count) instance.InstanceRamp

        if segmented && slot = 0 && instance.InstanceGeneration = 2 && first = 300 then
            Sounding
                { voice with
                    VoiceMotion =
                        [ { SegmentLength = 240
                            SegmentRamp = instance.InstanceRamp }
                          { SegmentLength = count - 240
                            SegmentRamp = staysAt 2.0 0.0 -1.0 } ] }
        else
            Sounding voice
    | _ -> failwith "two instances of a slot in one block"

/// <summary>
/// The block of the scenario over a stretch.
/// </summary>
/// <param name="segmented">Whether the last block's motion is in two segments.</param>
/// <param name="first">The first frame.</param>
/// <param name="count">The number of frames.</param>
/// <returns>The block.</returns>
let blockOfScenario segmented first count =
    blockOf count (int64 first) [ for slot in 0..2 -> slotOf segmented first count slot ]

/// <summary>
/// The history of the scenario's head: still, then turned 60 degrees to the left by sample 300, then 30 to the right and half a metre to the right by sample 600.
/// </summary>
/// <returns>The history.</returns>
let history () =
    let clock = clockOf "test-samples" 48000L
    let at ticks x orientationOf = { sampleAt ticks (poseOf x 0.0 0.0 orientationOf) with SampleClock = clock }

    match
        PoseHistory.create
            clock
            [ at 0L 0.0 (orientation 1.0 0.0 0.0 0.0)
              at 300L 0.0 (orientation 0.8660254037844386 0.0 0.5 0.0)
              at 600L 0.5 (orientation 0.9659258262890683 0.0 -0.25881904510252074 0.0) ]
    with
    | Ok found -> found
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The trajectory of the scenario's head over a stretch.
/// </summary>
/// <param name="first">The first frame.</param>
/// <param name="count">The number of frames.</param>
/// <returns>The trajectory.</returns>
let trajectoryOfScenario first count =
    match Trajectory.over Horizon.standard (sampleMap ()) (history ()) (int64 first) (int64 count) with
    | Ok trajectory -> trajectory
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// What a cut of the scenario into blocks renders: both channels in full and the state after the last block.
/// </summary>
/// <param name="segmented">Whether the last block's motion is in two segments.</param>
/// <param name="cuts">The first frames of the blocks after the first, ascending; the first block starts at zero and the last ends at 600.</param>
/// <returns>The channels and the state.</returns>
let renderCut segmented cuts =
    let starts = 0 :: cuts
    let ends = cuts @ [ 600 ]

    let final =
        List.zip starts ends
        |> List.fold
            (fun (state, lefts, rights) (first, stop) ->
                let count = stop - first
                let one = rendered state (blockOfScenario segmented first count) (trajectoryOfScenario first count)
                one.RenderedState, lefts @ [ one.RenderedLeft ], rights @ [ one.RenderedRight ])
            (started 3, [], [])

    let state, lefts, rights = final

    { RenderedLeft = Array.concat lefts
      RenderedRight = Array.concat rights
      RenderedState = state }
