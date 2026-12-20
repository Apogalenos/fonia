module Fonia.Place.Tests.HeadSplitTests

open System
open Xunit
open FsCheck.FSharp
open FsCheck.Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.HeadScenario

/// <summary>
/// The state's memories as numbers that compare: for each slot nothing, or the generation, the tail's bits and the delay's bits.
/// </summary>
/// <param name="state">The state.</param>
/// <returns>The memories.</returns>
let private memoriesOf state =
    HeadRenderer.memories state
    |> List.map (fun memory ->
        match memory with
        | Vacant -> None
        | Remembered(generation, tail, delay, _, _) -> Some(generation, bitsOf tail, BitConverter.SingleToUInt32Bits delay))

/// <summary>
/// What differs between two renders of one stream cut differently: both channels bit for bit and the memory of the slots that sound in the last block of both.
/// </summary>
/// <param name="reference">The render of the stream cut in the fewest blocks.</param>
/// <param name="cut">The render of the same stream cut another way.</param>
/// <returns>Nothing when they agree, else what differs.</returns>
let private differenceOf reference cut =
    let held = [ 0; 2 ]
    let pick state = memoriesOf state |> fun all -> [ for slot in held -> all[slot] ]

    [ (if bitsOf cut.RenderedLeft <> bitsOf reference.RenderedLeft then Some "left" else None)
      (if bitsOf cut.RenderedRight <> bitsOf reference.RenderedRight then Some "right" else None)
      (if pick cut.RenderedState <> pick reference.RenderedState then Some "memory" else None) ]
    |> List.choose id
    |> function
        | [] -> None
        | differing -> Some(String.concat ", " differing)

/// <summary>
/// The one cut every split of the scenario keeps, the frame where the instance of slots zero and two changes (a block holds one instance of a slot), joined by others.
/// </summary>
/// <param name="others">Further cuts, any frames between 1 and 599.</param>
/// <returns>The cuts, ascending and without repeats.</returns>
let private cutsOf others =
    300 :: others |> List.filter (fun frame -> frame > 0 && frame < 600) |> List.distinct |> List.sort

/// <summary>
/// The scenario cut at the one frame where an instance changes: the stream in two blocks, in which the third slot's voice begins at frame 150 inside the first.
/// </summary>
/// <returns>The render.</returns>
let private fewest () = renderCut false (cutsOf [])

/// <summary>
/// Splits that fall in the first frames of a voice that begins in the middle of a block, and blocks of one frame there, give the bits of the stream that is not cut there.
/// </summary>
[<Fact>]
let ``a split in the first frames of a voice that begins inside a block gives the same bits as no split there`` () =
    let reference = fewest ()

    let cases =
        [ [ 150 ]
          [ 149 ]
          [ 151 ]
          [ 100 ]
          [ 149; 150; 151; 152 ]
          [ 148 .. 160 ]
          [ 10; 151; 152; 400 ]
          [ 1 .. 5 ]
          [ 1 .. 599 ] ]

    let failures =
        cases
        |> List.choose (fun others -> differenceOf reference (renderCut false (cutsOf others)) |> Option.map (fun what -> $"cuts {others} differ in {what}"))

    same [] failures

/// <summary>
/// Any set of cuts, thick or thin, and often in the first frames of the voice that begins at frame 150, gives the bits of the stream cut only where an instance changes.
/// </summary>
[<Property(MaxTest = 60)>]
let ``any split of the scenario gives the same two channels and the same memory`` () =
    let reference = fewest ()

    let frame =
        Gen.frequency
            [ 3, Gen.choose (1, 599)
              2, Gen.choose (140, 170) ]

    let cuts =
        gen {
            let! count = Gen.choose (0, 40)
            return! Gen.listOfLength count frame
        }

    Prop.forAll (Arb.fromGen cuts) (fun others ->
        match differenceOf reference (renderCut false (cutsOf others)) with
        | Some what -> Assert.Fail $"cuts {others} differ in {what}"
        | None -> ()

        true)

/// <summary>
/// A voice of a generated stream: when it begins, its seed and the ramp of its source.
/// </summary>
type private Beginning =
    {
        /// The first frame of the voice.
        BeginningFrame: int
        /// The seed of its dry sound.
        BeginningSeed: int64
        /// Where its source starts, as tenths of a metre.
        BeginningFrom: int * int * int
        /// Where its source ends.
        BeginningTo: int * int * int
        /// The sample the ramp starts at.
        BeginningRampStart: int
        /// The ramp's length in samples.
        BeginningRampLength: int
        /// Whether the instance is removed at the stream's boundary, after which its slot is published Silent.
        BeginningRemoved: bool
    }

/// <summary>
/// The frames of a generated stream.
/// </summary>
/// <returns>The number of frames.</returns>
let private streamFrames () = 450

/// <summary>
/// One slot's content in the block of frames first to stop: Silent before its voice begins, else the voice's dry sound from its generator and the ramp of its source.
/// </summary>
/// <param name="boundary">The first frame at which a removed instance is no longer published.</param>
/// <param name="first">The first frame of the block.</param>
/// <param name="stop">The frame after the block's last.</param>
/// <param name="beginning">The slot's voice.</param>
/// <returns>The slot's content.</returns>
let private slotOfStream boundary first stop beginning =
    if beginning.BeginningFrame >= stop || (beginning.BeginningRemoved && first >= boundary) then
        Silent
    else
        let point (x, y, z) = placeAt (float x / 10.0) (float y / 10.0) (float z / 10.0)
        let values = generated beginning.BeginningSeed (streamFrames ())

        let dry =
            Array.init (stop - first) (fun index ->
                let frame = first + index
                if frame >= beginning.BeginningFrame then values[frame] else 0.0f)

        let ramp =
            rampOf
                (int64 beginning.BeginningRampStart)
                (int64 (beginning.BeginningRampStart + beginning.BeginningRampLength))
                (point beginning.BeginningFrom)
                (point beginning.BeginningTo)

        Sounding(voiceBegunAt (int64 beginning.BeginningFrame) 1 dry ramp)

/// <summary>
/// Renders a generated stream cut at some frames.
/// </summary>
/// <param name="boundary">The first frame at which a removed instance is no longer published; a cut.</param>
/// <param name="voices">The voices, one for each slot.</param>
/// <param name="cuts">The first frames of the blocks after the first, ascending.</param>
/// <returns>The channels and the state after the last block.</returns>
let private renderStream boundary voices cuts =
    let starts = 0 :: cuts
    let ends = cuts @ [ streamFrames () ]

    List.zip starts ends
    |> List.fold
        (fun (state, lefts, rights) (first, stop) ->
            let block = blockOf (stop - first) (int64 first) [ for beginning in voices -> slotOfStream boundary first stop beginning ]
            let one = rendered state block (trajectoryOfScenario first (stop - first))
            one.RenderedState, lefts @ [ one.RenderedLeft ], rights @ [ one.RenderedRight ])
        (started (List.length voices), [], [])
    |> fun (state, lefts, rights) ->
        { RenderedLeft = Array.concat lefts
          RenderedRight = Array.concat rights
          RenderedState = state }

/// <summary>
/// Streams of three voices that begin at any frames, with any ramps, some of them removed at a frame from which their slots are published Silent and play their tails out, under the head that turns, cut at any frames besides that one, give the bits of the same stream cut only there, and the same memory in every slot.
/// </summary>
[<Property(MaxTest = 60)>]
let ``any split of a stream of voices that begin anywhere gives the same two channels and the same memory`` () =
    let coordinate = Gen.choose (-30, 30)
    let point = Gen.map3 (fun x y z -> x, y, z) coordinate coordinate coordinate

    let beginning =
        gen {
            let! frame = Gen.choose (0, streamFrames () - 2)
            let! seed = Gen.choose (1, 1000)
            let! from = point
            let! target = point
            let! rampStart = Gen.choose (0, streamFrames () - 1)
            let! rampLength = Gen.choose (1, 300)
            let! removed = Gen.elements [ true; false ]

            return
                { BeginningFrame = frame
                  BeginningSeed = int64 seed
                  BeginningFrom = from
                  BeginningTo = target
                  BeginningRampStart = rampStart
                  BeginningRampLength = rampLength
                  BeginningRemoved = removed }
        }

    let frame = Gen.choose (1, streamFrames () - 1)

    let streams =
        gen {
            let! voices = Gen.listOfLength 3 beginning
            let! boundary = Gen.choose (60, 300)
            let! count = Gen.choose (0, 30)
            let! cuts = Gen.listOfLength count frame
            return boundary, voices, boundary :: cuts |> List.distinct |> List.sort
        }

    Prop.forAll (Arb.fromGen streams) (fun (boundary, voices, cuts) ->
        let reference = renderStream boundary voices [ boundary ]
        let cut = renderStream boundary voices cuts

        if bitsOf cut.RenderedLeft <> bitsOf reference.RenderedLeft || bitsOf cut.RenderedRight <> bitsOf reference.RenderedRight then
            Assert.Fail $"voices {voices} cuts {cuts}: the channels differ"

        if memoriesOf cut.RenderedState <> memoriesOf reference.RenderedState then
            Assert.Fail $"voices {voices} cuts {cuts}: the memory differs"

        true)

/// <summary>
/// A voice removed at the last frame of a block: its slot is published Silent from the next block and the renderer plays the tail of its ears out at the position the source had, for the capacity and no longer; a source at the right of the head makes the far ear's delay 32 frames, so the tail is heard well into the silent block, and any cut of the silent stretch gives the same bits.
/// </summary>
[<Fact>]
let ``a voice removed mid-stream is heard for the capacity of its tail and then nothing and any split gives the same bits`` () =
    let identity = orientation 1.0 0.0 0.0 0.0
    let right = staysAt 1.0 0.0 0.0
    let impulse = Array.init 50 (fun frame -> if frame = 49 then 1.0f else 0.0f)
    let before = rendered (started 1) (blockOf 50 0L [ Sounding(voiceOf 1 impulse right) ]) (stillHead 0.0 0.0 0.0 identity 0L 50L)

    let silent first count state =
        rendered state (blockOf count (int64 first) [ Silent ]) (stillHead 0.0 0.0 0.0 identity (int64 first) (int64 count))

    let whole = silent 50 100 before.RenderedState

    let delay = float32 (Woodworth.delaySamples (head ()) 1.0)
    let driving = 1.0f + delay
    let whole32 = int driving
    let fraction = driving - float32 whole32
    let nearer = 1.0f + fraction * (0.0f - 1.0f)
    let further = 0.0f + fraction * (1.0f - 0.0f)
    let gain = 0.5f * 1.0f
    let expectedLeft = Array.zeroCreate<float32> 100
    expectedLeft[whole32 - 1] <- nearer * gain
    expectedLeft[whole32] <- further * gain
    let expectedRight = Array.zeroCreate<float32> 100
    expectedRight[0] <- 1.0f
    same expectedLeft whole.RenderedLeft
    same expectedRight whole.RenderedRight
    same [ None ] (memoriesOf whole.RenderedState)

    let pieces =
        List.fold
            (fun (state, lefts, rights) (first, count) ->
                let one = silent first count state
                one.RenderedState, lefts @ [ one.RenderedLeft ], rights @ [ one.RenderedRight ])
            (before.RenderedState, [], [])
            [ for first in 50..99 -> first, 1 ]
        |> fun (state, lefts, rights) -> state, Array.concat lefts, Array.concat rights

    let state, lefts, rights = pieces
    same (bitsOf (Array.take 50 expectedLeft)) (bitsOf lefts)
    same (bitsOf (Array.take 50 expectedRight)) (bitsOf rights)
    same (memoriesOf state) (memoriesOf (silent 50 50 before.RenderedState).RenderedState)

/// <summary>
/// The source of a removed voice keeps, while its tail plays out, the position it had at the last frame it sounded, on the last segment of its motion: a source at the left of the head, so the near ear is the left, and a motion of two segments whose last is a ramp still under way at the last frame gives, at the first silent frame, the distance gain of that frame's position (the inverse model of the tests makes it one over the distance), and neither the first segment's place, nor the ramp's continuation, nor the first silent frame's position.
/// </summary>
[<Fact>]
let ``the source of a removed voice keeps the position of its last sounding frame while the tail plays out`` () =
    let identity = orientation 1.0 0.0 0.0 0.0
    let impulse = Array.init 50 (fun frame -> if frame = 49 then 1.0f else 0.0f)
    let aside = staysAt -4.0 0.0 -2.0
    let underway = rampOf 25L 75L (placeAt -1.0 0.0 -1.0) (placeAt -5.0 0.0 -1.0)

    let voice =
        Sounding
            { VoiceGeneration = 1
              VoiceBegin = 0L
              VoiceDry = impulse
              VoiceMotion =
                [ { SegmentLength = 25; SegmentRamp = aside }
                  { SegmentLength = 25; SegmentRamp = underway } ] }

    let before = rendered (started 1) (blockOf 50 0L [ voice ]) (stillHead 0.0 0.0 0.0 identity 0L 50L)
    let after = rendered before.RenderedState (blockOf 10 50L [ Silent ]) (stillHead 0.0 0.0 0.0 identity 50L 10L)
    let x = -1.0 + (-5.0 - -1.0) * (float (49 - 25) / 50.0)
    let expected = float32 (1.0 / sqrt (x * x + 1.0))
    same true (abs (after.RenderedLeft[0] - expected) < 3.0e-6f)
