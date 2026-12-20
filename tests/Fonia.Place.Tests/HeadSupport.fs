module Fonia.Place.Tests.HeadSupport

open System
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.PoseClockTests
open Fonia.Place.Tests.TrajectoryTests

/// <summary>
/// The clock whose ticks are the samples of the engine at 48000 hertz, and its map.
/// </summary>
/// <returns>The map.</returns>
let sampleMap () = validMap (clockOf "test-samples" 48000L) [ 0L, 0L; 48000L, 48000L ]

/// <summary>
/// The head of the defaults at 48000 hertz.
/// </summary>
/// <returns>The head.</returns>
let head () =
    match HeadModel.create (HeadModel.defaultRadius ()) (HeadModel.defaultSpeedOfSound ()) 48000.0 with
    | Ok found -> found
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The renderer's setting of the tests: the default head, a far ear at half gain at 90 degrees, the inverse model with reference one and rolloff one, a slew of 1/32.
/// </summary>
/// <returns>The setting.</returns>
let setting () =
    let model =
        match InverseAttenuation.create 1.0f<metre> 1.0f with
        | Ok found -> InverseModel found
        | Error fault -> failwith $"refused: %A{fault}"

    let ears =
        match EarFilter.headShadow 0.5f with
        | Ok found -> found
        | Error fault -> failwith $"refused: %A{fault}"

    { SettingHead = head ()
      SettingEars = ears
      SettingAttenuation = model
      SettingSlew = HeadRenderer.defaultSlew () }

/// <summary>
/// A renderer of some slots with the tests' setting.
/// </summary>
/// <param name="slots">The number of slots.</param>
/// <returns>The state before any block.</returns>
let started slots =
    match HeadRenderer.start (setting ()) slots with
    | Ok state -> state
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// An orientation turned by an angle about the up axis, positive to the left.
/// </summary>
/// <param name="half">The cosine and sine of half the angle.</param>
/// <returns>The orientation.</returns>
let yawOf half =
    let struct (cosine, sine) = half
    orientation cosine 0.0 sine 0.0

/// <summary>
/// The orientations of turns of 0, 30, 60 and 90 degrees to the left, written by hand from the cosine and sine of 0, 15, 30 and 45 degrees.
/// </summary>
/// <param name="degrees">One of 0, 30, 60, 90.</param>
/// <returns>The cosine and sine of half the angle.</returns>
let halfOf degrees =
    match degrees with
    | 0 -> struct (1.0, 0.0)
    | 30 -> struct (0.9659258262890683, 0.25881904510252074)
    | 60 -> struct (0.8660254037844387, 0.5)
    | _ -> struct (0.7071067811865476, 0.7071067811865476)

/// <summary>
/// A trajectory in which the head stands still at a place with an orientation for the whole stretch.
/// </summary>
/// <param name="x">The first coordinate of the head's place.</param>
/// <param name="y">The second coordinate.</param>
/// <param name="z">The third coordinate.</param>
/// <param name="turned">The orientation.</param>
/// <param name="first">The first sample.</param>
/// <param name="count">The number of samples.</param>
/// <returns>The trajectory.</returns>
let stillHead x y z turned first count =
    let clock = clockOf "test-samples" 48000L
    let sample = { sampleAt 0L (poseOf x y z turned) with SampleClock = clock }

    match PoseHistory.create clock [ sample ] with
    | Ok history ->
        match Trajectory.over Horizon.standard (sampleMap ()) history first count with
        | Ok trajectory -> trajectory
        | Error fault -> failwith $"refused: %A{fault}"
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// A source that stays at a place.
/// </summary>
/// <param name="x">The first coordinate.</param>
/// <param name="y">The second coordinate.</param>
/// <param name="z">The third coordinate.</param>
/// <returns>The ramp.</returns>
let staysAt x y z = SourceRamp.held (placeAt x y z)

/// <summary>
/// A ramp the test knows is forward.
/// </summary>
/// <param name="start">The first sample.</param>
/// <param name="ending">The last sample.</param>
/// <param name="fromPoint">Where it starts.</param>
/// <param name="toPoint">Where it ends.</param>
/// <returns>The ramp.</returns>
let rampOf start ending fromPoint toPoint =
    match SourceRamp.between start ending fromPoint toPoint with
    | Ok ramp -> ramp
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// A voice of one segment whose instance began at a frame of the sample clock.
/// </summary>
/// <param name="began">The first frame of the instance.</param>
/// <param name="generation">The generation.</param>
/// <param name="dry">The dry samples.</param>
/// <param name="ramp">The ramp of its source.</param>
/// <returns>The voice.</returns>
let voiceBegunAt began generation dry ramp =
    { VoiceGeneration = generation
      VoiceBegin = began
      VoiceDry = dry
      VoiceMotion =
        [ { SegmentLength = Array.length dry
            SegmentRamp = ramp } ] }

/// <summary>
/// A voice of one segment whose instance began at frame zero of the sample clock.
/// </summary>
/// <param name="generation">The generation.</param>
/// <param name="dry">The dry samples.</param>
/// <param name="ramp">The ramp of its source.</param>
/// <returns>The voice.</returns>
let voiceOf generation dry ramp = voiceBegunAt 0L generation dry ramp

/// <summary>
/// A block the test knows is valid.
/// </summary>
/// <param name="frames">The number of frames.</param>
/// <param name="first">The first frame.</param>
/// <param name="slots">The slots.</param>
/// <returns>The block.</returns>
let blockOf frames first slots =
    match DryBlock.create frames first slots with
    | Ok block -> block
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// What a render gives: the two channels and the next state.
/// </summary>
type Rendered =
    {
        /// The left channel.
        RenderedLeft: float32[]
        /// The right channel.
        RenderedRight: float32[]
        /// The state after the block.
        RenderedState: HeadState
    }

/// <summary>
/// The memory lent to the renders of a state, for blocks of up to some frames.
/// </summary>
/// <param name="state">The state.</param>
/// <param name="largest">The largest block.</param>
/// <returns>The workspace.</returns>
let workspaceOf state largest =
    match HeadRenderer.workspace state largest with
    | Ok found -> found
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// Renders a block the test knows is acceptable.
/// </summary>
/// <param name="state">The state before.</param>
/// <param name="block">The block.</param>
/// <param name="trajectory">The trajectory.</param>
/// <returns>The channels and the next state.</returns>
let rendered state block trajectory =
    let left = Array.zeroCreate<float32> (DryBlock.frames block)
    let right = Array.zeroCreate<float32> (DryBlock.frames block)

    match HeadRenderer.render state block trajectory (ReadOnlySpan<float32>()) (workspaceOf state (DryBlock.frames block)) (Span<float32>(left)) (Span<float32>(right)) with
    | Ok next ->
        { RenderedLeft = left
          RenderedRight = right
          RenderedState = next }
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The first frame of the generator's value for a voice: the linear congruential generator of the specification.
/// </summary>
/// <param name="seed">The voice's seed.</param>
/// <param name="frames">The number of values from frame zero.</param>
/// <returns>The values in float32: (x shifted right by 7) / 8388608 - 1, exact.</returns>
let generated seed frames =
    Array.scan (fun state _ -> (state * 1103515245L + 12345L) % 2147483648L) seed (Array.create frames 0)
    |> Array.skip 1
    |> Array.map (fun state -> float32 (state >>> 7) / 8388608.0f - 1.0f)

/// <summary>
/// The bit patterns of float32 numbers.
/// </summary>
/// <param name="values">The numbers.</param>
/// <returns>Their patterns.</returns>
let bitsOf values = values |> Array.map patternOf
