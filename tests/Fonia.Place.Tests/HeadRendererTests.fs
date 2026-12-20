module Fonia.Place.Tests.HeadRendererTests

open System
open System.Security.Cryptography
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.HeadScenario

/// <summary>
/// A block of one voice with the dry sound of an impulse of one at a frame, a still source and a head that stands at the origin turned by an angle.
/// </summary>
/// <param name="degrees">The turn of the head to the left, 0, 30, 60 or 90.</param>
/// <param name="toTheRight">Whether the turn is to the right instead.</param>
/// <returns>The two channels.</returns>
let private impulseHeard degrees toTheRight =
    let struct (cosine, sine) = halfOf degrees
    let turned = yawOf (struct (cosine, (if toTheRight then -sine else sine)))
    let dry = Array.init 120 (fun frame -> if frame = 40 then 1.0f else 0.0f)
    let block = blockOf 120 0L [ Sounding(voiceOf 1 dry (staysAt 0.0 0.0 -2.0)) ]
    rendered (started 1) block (stillHead 0.0 0.0 0.0 turned 0L 120L)

/// <summary>
/// What an impulse at frame 40 becomes at an ear that reads one sample plus a delay behind: weights on the two frames either side of the delayed frame.
/// </summary>
/// <param name="channel">The channel.</param>
/// <param name="delay">The delay between the ears in samples, zero for the near ear.</param>
/// <param name="gain">The gain.</param>
/// <param name="bound">The bound of a sample's difference.</param>
let private expectImpulse channel delay gain bound =
    let position = 1.0 + delay
    let whole = int (floor position)
    let fraction = position - float whole

    for frame in 0..119 do
        let expected =
            if frame = 40 + whole then (1.0 - fraction) * gain
            elif frame = 40 + whole + 1 then fraction * gain
            else 0.0

        let heard = Array.item frame channel

        if expected = 0.0 && heard <> 0.0f then
            Assert.Fail $"frame {frame}: {heard} where nothing is expected"

        if not (abs (float heard - expected) <= bound) then
            Assert.Fail $"frame {frame}: {heard} against {expected}"

/// <summary>
/// A source fixed in the world straight ahead at two metres, and a head that turns to the left by 0, 30, 60 and 90 degrees (the head-relative lateral share is sine of the turn, worked by hand): the ear on the side of the source hears it at one sample, the other at one sample plus Woodworth's delay, with the gains of the law.
/// </summary>
[<Fact>]
let ``a source fixed in the world is heard at the head-relative direction as the head turns each way`` () =
    let shares = [ 0, 0.0, 0.0; 30, 0.5, 12.533862558346517; 60, 0.8660254037844386, 23.427219856910646; 90, 1.0, 31.479138695447713 ]

    for degrees, share, delay in shares do
        let far = (1.0 - 0.5 * share * share) * 0.5
        let toLeft = impulseHeard degrees false
        expectImpulse toLeft.RenderedRight 0.0 0.5 1e-7
        expectImpulse toLeft.RenderedLeft delay far 1.5e-6

        let toRight = impulseHeard degrees true
        expectImpulse toRight.RenderedLeft 0.0 0.5 1e-7
        expectImpulse toRight.RenderedRight delay far 1.5e-6

/// <summary>
/// The same sound heard by a head turned 30 degrees with the source fixed in the world and by a head that does not turn with the source moved to where the turn puts it in the head's axes: the same two channels within rounding.
/// </summary>
[<Fact>]
let ``a turned head and a source moved the other way give the same ears`` () =
    let dry = generated 7L 200
    let turned = stillHead 0.0 0.0 0.0 (yawOf (halfOf 30)) 0L 200L
    let straight = stillHead 0.0 0.0 0.0 (orientation 1.0 0.0 0.0 0.0) 0L 200L
    let world = rendered (started 1) (blockOf 200 0L [ Sounding(voiceOf 1 dry (staysAt 0.0 0.0 -2.0)) ]) turned
    let moved = rendered (started 1) (blockOf 200 0L [ Sounding(voiceOf 1 dry (staysAt 1.0 0.0 -1.7320508075688772)) ]) straight

    for frame in 0..199 do
        if not (abs (world.RenderedLeft[frame] - moved.RenderedLeft[frame]) <= 2e-6f) then
            Assert.Fail $"left {frame}: {world.RenderedLeft[frame]} against {moved.RenderedLeft[frame]}"

        if not (abs (world.RenderedRight[frame] - moved.RenderedRight[frame]) <= 2e-6f) then
            Assert.Fail $"right {frame}: {world.RenderedRight[frame]} against {moved.RenderedRight[frame]}"

    same true (Array.exists (fun value -> abs value > 0.1f) world.RenderedLeft)

/// <summary>
/// A constant dry sound of one and a source that crosses in front of a head that does not move: after the delay line has filled, each ear's output is the gain the law gives at the lateral share and the distance of the source at that sample, worked here from the position.
/// </summary>
[<Fact>]
let ``a head that stands still hears a source cross with the gains of each sample`` () =
    let dry = Array.create 400 1.0f
    let ramp = rampOf 0L 400L (placeAt -2.0 0.0 -1.0) (placeAt 2.0 0.0 -1.0)
    let block = blockOf 400 0L [ Sounding(voiceOf 1 dry ramp) ]
    let heard = rendered (started 1) block (stillHead 0.0 0.0 0.0 (orientation 1.0 0.0 0.0 0.0) 0L 400L)

    for frame in 40..399 do
        let x = -2.0 + 4.0 * float frame / 400.0
        let distance = sqrt (x * x + 1.0)
        let share = x / distance
        let left = (1.0 - 0.5 * (max share 0.0) ** 2.0) / distance
        let right = (1.0 - 0.5 * (max (-share) 0.0) ** 2.0) / distance

        if not (abs (float heard.RenderedLeft[frame] - left) <= 1e-6) then
            Assert.Fail $"left {frame}: {heard.RenderedLeft[frame]} against {left}"

        if not (abs (float heard.RenderedRight[frame] - right) <= 1e-6) then
            Assert.Fail $"right {frame}: {heard.RenderedRight[frame]} against {right}"

/// <summary>
/// A listener who walks: the head one metre in front of the origin and a source one metre behind it hears the source at two metres, not at one.
/// </summary>
[<Fact>]
let ``the distance gain is of the distance from the listener and not from the origin`` () =
    let dry = Array.create 100 1.0f
    let block = blockOf 100 0L [ Sounding(voiceOf 1 dry (staysAt 0.0 0.0 -1.0)) ]
    let heard = rendered (started 1) block (stillHead 0.0 0.0 1.0 (orientation 1.0 0.0 0.0 0.0) 0L 100L)
    same 0.5f heard.RenderedLeft[99]
    same 0.5f heard.RenderedRight[99]

/// <summary>
/// A source that goes out and comes back within one block ends where it began and sounds unlike a source that stays: its ears' delays and gains follow the whole ramp, and cutting the block where the ramp turns changes no bit.
/// </summary>
[<Fact>]
let ``a source that moves out and back within one block differs from a still one and cuts anywhere to the same bits`` () =
    let dry = generated 11L 200
    let near = placeAt 2.0 0.0 -1.0
    let far = placeAt -2.0 0.0 -1.0
    let out = rampOf 0L 100L near far
    let back = rampOf 100L 200L far near
    let head = stillHead 0.0 0.0 0.0 (orientation 1.0 0.0 0.0 0.0) 0L 200L

    let moving =
        { VoiceGeneration = 1
          VoiceBegin = 0L
          VoiceDry = dry
          VoiceMotion =
            [ { SegmentLength = 100; SegmentRamp = out }
              { SegmentLength = 100; SegmentRamp = back } ] }

    let whole = rendered (started 1) (blockOf 200 0L [ Sounding moving ]) head
    let still = rendered (started 1) (blockOf 200 0L [ Sounding(voiceOf 1 dry (SourceRamp.held near)) ]) head
    let largest = Array.map2 (fun a b -> abs (a - b)) whole.RenderedLeft still.RenderedLeft |> Array.max
    same true (largest > 0.1f)

    let cutAt = 77
    let firstHalf = rendered (started 1) (blockOf cutAt 0L [ Sounding { moving with VoiceDry = dry[.. cutAt - 1]; VoiceMotion = [ { SegmentLength = cutAt; SegmentRamp = out } ] } ]) (stillHead 0.0 0.0 0.0 (orientation 1.0 0.0 0.0 0.0) 0L (int64 cutAt))

    let secondVoice =
        { moving with
            VoiceDry = dry[cutAt..]
            VoiceMotion =
              [ { SegmentLength = 100 - cutAt; SegmentRamp = out }
                { SegmentLength = 100; SegmentRamp = back } ] }

    let secondHalf = rendered firstHalf.RenderedState (blockOf (200 - cutAt) (int64 cutAt) [ Sounding secondVoice ]) (stillHead 0.0 0.0 0.0 (orientation 1.0 0.0 0.0 0.0) (int64 cutAt) (int64 (200 - cutAt)))
    same (bitsOf whole.RenderedLeft) (bitsOf (Array.append firstHalf.RenderedLeft secondHalf.RenderedLeft))
    same (bitsOf whole.RenderedRight) (bitsOf (Array.append firstHalf.RenderedRight secondHalf.RenderedRight))

/// <summary>
/// The cuts of the scenario's stream that every test of cutting keeps: the frame where the instance of a slot changes and the frame where a voice's slew starts from its first block.
/// </summary>
/// <param name="others">Further cuts, any frames between 1 and 599.</param>
/// <returns>The cuts, ascending and without repeats.</returns>
let private cutsWith others = 150 :: 300 :: others |> List.filter (fun frame -> frame > 0 && frame < 600) |> List.distinct |> List.sort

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
/// The fixed cuts of one frame, an odd number, the delay's capacity, one more and a block shorter than the longest delay, and a hundred cuts drawn from a seeded generator, all give the same two channels, bit for bit, as the cut at the two frames every cut keeps, and the same memory in the slots whose instances reach the end.
/// </summary>
[<Fact>]
let ``any cut of the stream into blocks gives the same two channels and the same memory`` () =
    let reference = renderCut false (cutsWith [])

    let sameAsReference what cuts =
        let cut = renderCut false cuts

        if bitsOf cut.RenderedLeft <> bitsOf reference.RenderedLeft then
            Assert.Fail $"{what}: left differs"

        if bitsOf cut.RenderedRight <> bitsOf reference.RenderedRight then
            Assert.Fail $"{what}: right differs"

        let heldSlots state = memoriesOf state |> fun all -> [ all[0]; all[2] ]

        if heldSlots cut.RenderedState <> heldSlots reference.RenderedState then
            Assert.Fail $"{what}: memory differs"

    for size in [ 1; 5; 7; 33; 34; 35; 101; 599 ] do
        sameAsReference $"blocks of {size}" (cutsWith [ for frame in size .. size .. 599 -> frame ])

    let mutable seed = 20261218L

    for trial in 1..100 do
        let cuts =
            [ for _ in 1 .. 1 + int (seed % 9L) ->
                seed <- (seed * 1103515245L + 12345L) % 2147483648L
                1 + int (seed >>> 7) % 599 ]

        sameAsReference $"trial {trial}" (cutsWith cuts)

    same true (Array.exists (fun value -> value <> 0.0f) reference.RenderedLeft)

/// <summary>
/// A segment of motion cut anywhere gives the same bits as the ramp in one piece.
/// </summary>
[<Fact>]
let ``a ramp followed by a segment that holds its end is the ramp in one piece`` () =
    let plain = renderCut false [ 150; 300 ]
    let segmented = renderCut true [ 150; 300 ]
    same (bitsOf plain.RenderedLeft) (bitsOf segmented.RenderedLeft)
    same (bitsOf plain.RenderedRight) (bitsOf segmented.RenderedRight)

/// <summary>
/// A slot taken by another instance starts from silence: the old instance's sound, which was one at every frame, does not leak into the first frames of the new one, which is silent but for an impulse.
/// </summary>
[<Fact>]
let ``a slot reused by another instance drops the old tail at the first frame of the new one`` () =
    let ahead = staysAt 0.0 0.0 -1.0
    let identity = orientation 1.0 0.0 0.0 0.0
    let old = blockOf 300 0L [ Sounding(voiceOf 1 (Array.create 300 1.0f) ahead) ]
    let first = rendered (started 1) old (stillHead 0.0 0.0 0.0 identity 0L 300L)
    same 1.0f first.RenderedLeft[299]

    let impulse = Array.init 100 (fun frame -> if frame = 10 then 1.0f else 0.0f)
    let next = blockOf 100 300L [ Sounding(voiceBegunAt 300L 2 impulse ahead) ]
    let second = rendered first.RenderedState next (stillHead 0.0 0.0 0.0 identity 300L 100L)

    for frame in 0..99 do
        let expected = if frame = 11 then 1.0f else 0.0f
        same expected second.RenderedLeft[frame]
        same expected second.RenderedRight[frame]

    let kept = blockOf 100 300L [ Sounding(voiceOf 1 impulse ahead) ]
    let third = rendered first.RenderedState kept (stillHead 0.0 0.0 0.0 identity 300L 100L)
    same 1.0f third.RenderedLeft[0]

/// <summary>
/// A Silent slot that remembers a tail plays it out with no dry sound and is forgotten once the tail is zero: the ones of an instance that ended are heard for the frames the tail reaches back and then nothing is left.
/// </summary>
[<Fact>]
let ``a silent slot plays its tail out and is then forgotten`` () =
    let ahead = staysAt 0.0 0.0 -1.0
    let identity = orientation 1.0 0.0 0.0 0.0
    let first = rendered (started 2) (blockOf 50 0L [ Sounding(voiceOf 1 (Array.create 50 1.0f) ahead); Sounding(voiceOf 1 (Array.create 50 1.0f) ahead) ]) (stillHead 0.0 0.0 0.0 identity 0L 50L)
    let second = rendered first.RenderedState (blockOf 10 50L [ Silent; Sounding(voiceOf 1 (Array.zeroCreate 10) ahead) ]) (stillHead 0.0 0.0 0.0 identity 50L 10L)
    same (Array.append [| 2.0f |] (Array.zeroCreate 9)) second.RenderedLeft
    let kept = Some(1, bitsOf (Array.append (Array.create 24 1.0f) (Array.zeroCreate 10)), 0u)
    same [ kept; kept ] (memoriesOf second.RenderedState)
    let third = rendered second.RenderedState (blockOf 10 60L [ Silent; Sounding(voiceOf 1 (Array.zeroCreate 10) ahead) ]) (stillHead 0.0 0.0 0.0 identity 60L 10L)
    same (Array.create 10 0.0f) third.RenderedLeft
    let older = Some(1, bitsOf (Array.append (Array.create 14 1.0f) (Array.zeroCreate 20)), 0u)
    same [ older; older ] (memoriesOf third.RenderedState)
    let fourth = rendered third.RenderedState (blockOf 40 70L [ Silent; Silent ]) (stillHead 0.0 0.0 0.0 identity 70L 40L)
    same (Array.create 40 0.0f) fourth.RenderedLeft
    same [ None; None ] (memoriesOf fourth.RenderedState)

/// <summary>
/// A sine of 1000 hertz and amplitude one half at 48000 hertz, whose greatest step from one sample to the next is 0.5 * 2 * pi * 1000 / 48000 = 0.06545.
/// </summary>
/// <param name="frames">The number of frames.</param>
/// <returns>The samples.</returns>
let private tone frames = Array.init frames (fun frame -> float32 (0.5 * Math.Sin(2.0 * Math.PI * 1000.0 * float frame / 48000.0)))

/// <summary>
/// A head that is still for 200 samples and then turns 90 degrees to the left within one sample, a jump of the pose: the source ahead at one metre goes from the middle to the right, the delay between the ears from zero to 31.5 samples, and the gains by 0.5 at most. The ears' delays are slewed, so the step from one output sample to the next is bounded by (1 + slew) times the dry sound's greatest step plus the gain's step times the amplitude: 1.03125 * 0.06545 + 0.5 * 0.5.
/// </summary>
[<Fact>]
let ``a jump of the pose does not click because the delay between the ears is slewed`` () =
    let clock = Fonia.Place.Tests.PoseClockTests.clockOf "test-samples" 48000L
    let at ticks turned = { Fonia.Place.Tests.TrajectoryTests.sampleAt ticks (Fonia.Place.Tests.TrajectoryTests.poseOf 0.0 0.0 0.0 turned) with SampleClock = clock }

    let history =
        match PoseHistory.create clock [ at 0L (orientation 1.0 0.0 0.0 0.0); at 200L (orientation 1.0 0.0 0.0 0.0); at 201L (yawOf (halfOf 90)) ] with
        | Ok found -> found
        | Error fault -> failwith $"refused: %A{fault}"

    let trajectory =
        match Trajectory.over Horizon.standard (sampleMap ()) history 0L 600L with
        | Ok found -> found
        | Error fault -> failwith $"refused: %A{fault}"

    let heard = rendered (started 1) (blockOf 600 0L [ Sounding(voiceOf 1 (tone 600) (staysAt 0.0 0.0 -1.0)) ]) trajectory
    let bound = 1.03125 * 0.0654498 + 0.25 + 1e-6

    for channel in [ heard.RenderedLeft; heard.RenderedRight ] do
        let steps = channel |> Array.pairwise |> Array.map (fun (before, after) -> abs (float after - float before))

        if Array.max steps > bound then
            Assert.Fail $"a step of {Array.max steps} above {bound}"

    let jumped = heard.RenderedLeft |> Array.pairwise |> Array.map (fun (before, after) -> abs (float after - float before)) |> Array.skip 200 |> Array.max
    same true (jumped > 0.0)

/// <summary>
/// The memory after a block is, for a slot that sounded, its instance, the last samples of its dry sound behind the older ones, and its delay: worked by hand for a block shorter than the longest delay.
/// </summary>
[<Fact>]
let ``the tail of a slot after a short block is the older tail and the block's dry sound`` () =
    let identity = orientation 1.0 0.0 0.0 0.0
    let ramp = Array.init 40 (fun frame -> float32 (frame + 1))
    let first = rendered (started 1) (blockOf 40 0L [ Sounding(voiceOf 4 ramp (staysAt 0.0 0.0 -1.0)) ]) (stillHead 0.0 0.0 0.0 identity 0L 40L)

    same [ Some(4, bitsOf (Array.init 34 (fun index -> float32 (index + 7))), 0u) ] (memoriesOf first.RenderedState)

    let short = Array.init 5 (fun frame -> float32 (frame + 41))
    let second = rendered first.RenderedState (blockOf 5 40L [ Sounding(voiceOf 4 short (staysAt 0.0 0.0 -1.0)) ]) (stillHead 0.0 0.0 0.0 identity 40L 5L)
    same [ Some(4, bitsOf (Array.init 34 (fun index -> float32 (index + 12))), 0u) ] (memoriesOf second.RenderedState)
    same (Array.init 5 (fun frame -> float32 (frame + 40))) second.RenderedLeft

/// <summary>
/// A block that is refused writes nothing and says why, in the order slots, sequence, trajectory, outputs; a first block may start at any frame.
/// </summary>
[<Fact>]
let ``a block that cannot be rendered is refused with its facts and writes nothing`` () =
    let identity = orientation 1.0 0.0 0.0 0.0
    let block first count = blockOf count first [ Sounding(voiceBegunAt first 1 (Array.create count 1.0f) (staysAt 0.0 0.0 -1.0)) ]

    let attempt state blockValue trajectory leftLength =
        let left = Array.create 100 7.0f
        let right = Array.create 100 7.0f
        let result = HeadRenderer.render state blockValue trajectory (ReadOnlySpan<float32>()) (workspaceOf state 100) (Span<float32>(left, 0, leftLength)) (Span<float32>(right))
        Result.map ignore result, left, right

    let fresh = started 1
    let result, left, _ = attempt fresh (blockOf 10 0L [ Silent; Silent ]) (stillHead 0.0 0.0 0.0 identity 0L 10L) 100
    same (Error(SlotCountDiffers(1, 2))) result
    same (Array.create 100 7.0f) left

    let result, _, _ = attempt fresh (block 5L 10) (stillHead 0.0 0.0 0.0 identity 5L 3L) 100
    same (Error(TrajectoryDoesNotCover(10, 3))) result

    let result, left, _ = attempt fresh (block 5L 10) (stillHead 0.0 0.0 0.0 identity 5L 10L) 9
    same (Error(OutputShorter(10, 9, 100))) result
    same (Array.create 100 7.0f) left

    let first = rendered fresh (block 5L 10) (stillHead 0.0 0.0 0.0 identity 5L 10L)
    let result, _, _ = attempt first.RenderedState (block 16L 10) (stillHead 0.0 0.0 0.0 identity 16L 10L) 100
    same (Error(OutOfSequence(15L, 16L))) result
    same true (Result.isOk (let result, _, _ = attempt first.RenderedState (block 15L 10) (stillHead 0.0 0.0 0.0 identity 15L 10L) 100 in result))

/// <summary>
/// A renderer is refused with no slot or with a slew outside zero to one.
/// </summary>
[<Fact>]
let ``a renderer with no slots or a slew outside its range is refused`` () =
    same (Error NoSlots) (HeadRenderer.start (setting ()) 0 |> Result.map ignore)
    same (Error(SlewOutsideRange 0.0f)) (HeadRenderer.start { setting () with SettingSlew = 0.0f } 1 |> Result.map ignore)
    same (Error(SlewOutsideRange 1.5f)) (HeadRenderer.start { setting () with SettingSlew = 1.5f } 1 |> Result.map ignore)
    same true (Result.isOk (HeadRenderer.start { setting () with SettingSlew = 1.0f } 1))
    same true (match HeadRenderer.start { setting () with SettingSlew = nanf } 1 with Error(SlewOutsideRange value) -> value <> value | _ -> false)
    same 34 (HeadRenderer.capacity (started 1))

/// <summary>
/// The scenario of the stored render, cut at 128, 240 and 300 with the last block's motion in two segments, gives the stored hash of the independent Python evaluation, left channel then right, as float32 little-endian bytes.
/// </summary>
[<Fact>]
let ``the scenario renders to the hash of the independent evaluation`` () =
    let heard = renderCut true [ 128; 240; 300 ]
    let bytes = Array.append heard.RenderedLeft heard.RenderedRight |> Array.collect BitConverter.GetBytes
    same (storedHash "place-head-render") (Convert.ToHexString(SHA256.HashData bytes).ToLowerInvariant())
