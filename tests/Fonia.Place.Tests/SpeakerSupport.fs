module Fonia.Place.Tests.SpeakerSupport

open System
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.LayoutSupport

/// <summary>
/// The distance model of the loudspeaker tests: the inverse model with reference one and rolloff one.
/// </summary>
/// <returns>The model.</returns>
let inverseModel () =
    match InverseAttenuation.create 1.0f<metre> 1.0f with
    | Ok found -> InverseModel found
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The arrangement of a standard layout.
/// </summary>
/// <param name="name">One of mono, stereo, quadraphonic, five-one, seven-one, seven-one-windows.</param>
/// <returns>The arrangement.</returns>
let standard name =
    match name with
    | "mono" -> arrangementOf StandardLayout.mono
    | "stereo" -> arrangementOf StandardLayout.stereo
    | "quadraphonic" -> arrangementOf StandardLayout.quadraphonic
    | "five-one" -> arrangementOf StandardLayout.fivePointOne
    | "seven-one" -> arrangementOf StandardLayout.sevenPointOneCoreAudio
    | "seven-one-windows" -> arrangementOf StandardLayout.sevenPointOneWindows
    | other -> failwith $"no layout {other}"

/// <summary>
/// The five layouts of the stored references, in their order.
/// </summary>
/// <returns>The names.</returns>
let fiveLayouts () = [ "mono"; "stereo"; "quadraphonic"; "five-one"; "seven-one" ]

/// <summary>
/// The number of channels of an arrangement.
/// </summary>
/// <param name="arrangement">The arrangement.</param>
/// <returns>The count.</returns>
let channelCountOf arrangement =
    let (Arrangement.Channels channelList) = arrangement
    List.length channelList

/// <summary>
/// The start of a renderer on an arrangement with the tests' model.
/// </summary>
/// <param name="arrangement">The arrangement.</param>
/// <returns>The state.</returns>
let speakerStarted arrangement =
    SpeakerRenderer.start (inverseModel ()) arrangement

/// <summary>
/// The sine and cosine of an azimuth written by hand, for the azimuths the standard layouts use.
/// </summary>
/// <param name="degrees">The size of the azimuth, one of 0, 30, 45, 90, 110, 135, 180.</param>
/// <returns>The sine and the cosine.</returns>
let sineAndCosine degrees =
    match degrees with
    | 0 -> 0.0, 1.0
    | 30 -> 0.5, 0.8660254037844386
    | 45 -> 0.7071067811865476, 0.7071067811865476
    | 90 -> 1.0, 0.0
    | 110 -> 0.9396926207859084, -0.3420201433256687
    | 135 -> 0.7071067811865476, -0.7071067811865476
    | 180 -> 0.0, -1.0
    | other -> failwith $"no azimuth {other}"

/// <summary>
/// The place of a source at an azimuth and a distance from a listener at the origin facing forward, worked by hand: x is minus the sine (the left is positive), z is minus the cosine.
/// </summary>
/// <param name="azimuth">The azimuth in degrees, positive to the left.</param>
/// <param name="radius">The distance.</param>
/// <returns>The ramp that holds there.</returns>
let sourceAt azimuth radius =
    let sine, cosine = sineAndCosine (abs azimuth)
    let side = if azimuth < 0 then 1.0 else -1.0
    staysAt (side * sine * radius + 0.0) 0.0 (-(cosine * radius) + 0.0)

/// <summary>
/// The result of rendering a stream: every output, concatenated, and the state at its end.
/// </summary>
type Stream =
    {
        /// The interleaved samples of every block, one after another.
        StreamOutput: float32[]
        /// The state after the last block.
        StreamState: SpeakerState
    }

/// <summary>
/// Renders one block of the given slots and bed.
/// </summary>
/// <param name="state">The state before.</param>
/// <param name="first">The first frame.</param>
/// <param name="slots">The slots.</param>
/// <param name="bed">The bed, or none.</param>
/// <param name="listener">The listener's place.</param>
/// <param name="turned">The listener's orientation.</param>
/// <param name="count">The number of frames.</param>
/// <returns>The next state and the block's output.</returns>
let renderBlock state first slots bed listener turned count =
    let output = Array.zeroCreate<float32> (count * SpeakerRenderer.channels state)
    let x, y, z = listener
    let trajectory = stillHead x y z turned (int64 first) (int64 count)

    match SpeakerRenderer.render state (blockOf count (int64 first) slots) trajectory bed (Span<float32>(output)) with
    | Rendered next -> next, output
    | Refused fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The corners of the diamond a voice circles, front, left, back, right.
/// </summary>
/// <returns>The four points.</returns>
let corners () =
    [| placeAt 0.0 0.0 -2.0; placeAt -2.0 0.0 0.0; placeAt 0.0 0.0 2.0; placeAt 2.0 0.0 0.0 |]

/// <summary>
/// The ramp of one side of the diamond: thirty samples from a corner to the next.
/// </summary>
/// <param name="side">The side, from zero to three.</param>
/// <returns>The ramp.</returns>
let diamondRamp side =
    let points = corners ()
    rampOf (int64 (30 * side)) (int64 (30 * side + 30)) points[side] points[(side + 1) % 4]

/// <summary>
/// The dry sample of a slot of the scenario at a frame, exact in float32.
/// </summary>
/// <param name="slot">The slot.</param>
/// <param name="frame">The frame on the sample clock.</param>
/// <returns>((frame * 7 + 3 * (slot + 1)) mod 17 - 8) / 8.</returns>
let scenarioDry slot frame = float32 ((frame * 7 + 3 * (slot + 1)) % 17 - 8) / 8.0f

/// <summary>
/// The bed's sample at a frame, exact in float32.
/// </summary>
/// <param name="frame">The frame.</param>
/// <returns>((frame * 5 + 2) mod 13 - 6) / 8.</returns>
let scenarioBed frame = float32 ((frame * 5 + 2) % 13 - 6) / 8.0f

/// <summary>
/// The bed of a stretch of the scenario.
/// </summary>
/// <param name="first">The first frame.</param>
/// <param name="count">The frames.</param>
/// <returns>The samples.</returns>
let bedCut first count = Array.init count (fun index -> scenarioBed (first + index))

/// <summary>
/// The slots of the scenario over a stretch of frames: the circling voice, a silent slot, and three voices that stay.
/// </summary>
/// <param name="first">The first frame.</param>
/// <param name="count">The frames.</param>
/// <returns>The five slots.</returns>
let scenarioSlots first count =
    let motion =
        [ for side in 0..3 do
              let low = max first (30 * side)
              let high = min (first + count) (30 * side + 30)

              if high > low then
                  { SegmentLength = high - low
                    SegmentRamp = diamondRamp side } ]

    let staying slot x y z =
        Sounding(voiceOf 1 (Array.init count (fun index -> scenarioDry slot (first + index))) (staysAt x y z))

    [ Sounding
          { VoiceGeneration = 1
            VoiceBegin = int64 first
            VoiceDry = Array.init count (fun index -> scenarioDry 0 (first + index))
            VoiceMotion = motion }
      Silent
      staying 2 1.0 1.0 -1.0
      staying 3 0.25 3.0 -0.5
      staying 4 0.25 0.0 -0.5 ]

/// <summary>
/// The scenario's listener: still, at a place away from the origin.
/// </summary>
/// <returns>The place.</returns>
let scenarioListener () = 0.25, 0.0, -0.5

/// <summary>
/// The identity orientation.
/// </summary>
/// <returns>The orientation.</returns>
let facingForward () = orientation 1.0 0.0 0.0 0.0

/// <summary>
/// Renders the scenario's 120 frames in blocks cut at given frames, a change of layout asked at a frame.
/// </summary>
/// <param name="start">The state before the first block.</param>
/// <param name="turned">The listener's orientation.</param>
/// <param name="withBed">Whether the bed sounds.</param>
/// <param name="changes">Changes asked before the block that starts at a frame: the frame, the new arrangement, the fade's frames.</param>
/// <param name="cuts">The frames at which a new block starts, increasing, inside 1 to 119.</param>
/// <returns>The output and the final state.</returns>
let renderScenario start turned withBed changes cuts =
    let starts = 0 :: cuts
    let ends = cuts @ [ 120 ]

    let state, outputs =
        List.zip starts ends
        |> List.fold
            (fun (state, outputs) (first, stop) ->
                let count = stop - first

                let asked =
                    changes
                    |> List.fold
                        (fun held (at, layout, frames) ->
                            if at = first then
                                match SpeakerRenderer.change held layout frames with
                                | Ok changed -> changed
                                | Error fault -> failwith $"change refused: %A{fault}"
                            else
                                held)
                        state

                let next, output = renderBlock asked first (scenarioSlots first count) (if withBed then bedCut first count else [||]) (scenarioListener ()) turned count
                next, outputs @ [ output ])
            (start, [])

    { StreamOutput = Array.concat outputs
      StreamState = state }

/// <summary>
/// The scenario in one block on a standard layout.
/// </summary>
/// <param name="name">The layout's name.</param>
/// <returns>The output of the 120 frames.</returns>
let wholeScenario name =
    (renderScenario (speakerStarted (standard name)) (facingForward ()) true [] []).StreamOutput

/// <summary>
/// The aspect of the offset of a source from the listening point, made as the specification says, for the oracle.
/// </summary>
/// <param name="right">The offset to the right.</param>
/// <param name="front">The offset to the front.</param>
/// <param name="lift">The offset upwards.</param>
/// <returns>The aspect.</returns>
let aspectOfOffset right front lift =
    if right = 0.0 && front = 0.0 && lift = 0.0 then
        Unplaced
    else
        let size = sqrt ((right * right + front * front) + lift * lift)
        let r = right / size
        let f = front / size
        let l = lift / size

        if r <> 0.0 || f <> 0.0 then
            Sighted { SightRight = r; SightFront = f; SightLift = l }
        elif l > 0.0 then
            Overhead
        elif l < 0.0 then
            Underfoot
        else
            Unplaced

/// <summary>
/// The distance gain of the tests' model at an offset, written out in the test by the specification's formulas.
/// </summary>
/// <param name="dx">The first component.</param>
/// <param name="dy">The second.</param>
/// <param name="dz">The third.</param>
/// <returns>The gain.</returns>
let referenceAttenuation dx dy dz =
    let largest = max (abs dx) (max (abs dy) (abs dz))

    let range =
        if largest = 0.0 then
            0.0
        else
            let a = dx / largest
            let b = dy / largest
            let c = dz / largest
            largest * sqrt ((a * a + b * b) + c * c)

    match Separation.create (float32 (min range 3.0e38) * 1.0f<metre>) with
    | Ok separation -> Distance.gain (inverseModel ()) separation
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// The positions of the scenario's four sounding voices at a frame, by the ramp formula.
/// </summary>
/// <param name="frame">The frame.</param>
/// <returns>The slot and the position of each.</returns>
let scenarioPositions frame =
    let positionOf ramp = SourceRamp.positionAt ramp (int64 frame)
    let staying x y z = positionOf (staysAt x y z)

    [ 0, positionOf (diamondRamp (frame / 30))
      2, staying 1.0 1.0 -1.0
      3, staying 0.25 3.0 -0.5
      4, staying 0.25 0.0 -0.5 ]

/// <summary>
/// The scenario rendered slowly, sample by sample, from Projection.gains and the distance model, as the oracle for the whole path.
/// </summary>
/// <param name="arrangement">The arrangement.</param>
/// <returns>The 120 frames, interleaved, with the bed.</returns>
let referenceScenario arrangement =
    let count = channelCountOf arrangement
    let lx, ly, lz = scenarioListener ()
    let frontGains = Projection.gains arrangement (aspectOfOffset 0.0 1.0 0.0)

    Array.init (120 * count) (fun index ->
        let frame = index / count
        let channel = index % count

        let voices =
            scenarioPositions frame
            |> List.fold
                (fun total (slot, struct (sx, sy, sz)) ->
                    let dx = sx - lx
                    let dy = sy - ly
                    let dz = sz - lz
                    let gains = Projection.gains arrangement (aspectOfOffset dx (0.0 - dz) dy)
                    total + scenarioDry slot frame * (gains[channel] * referenceAttenuation dx dy dz))
                0.0f

        voices + scenarioBed frame * frontGains[channel])

/// <summary>
/// The bit patterns of a run of samples.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The patterns.</returns>
let patternsOf samples = samples |> Array.map patternOf

/// <summary>
/// The stored reference output of a file of the hashes folder, as float32 samples.
/// </summary>
/// <param name="name">The name without extension.</param>
/// <returns>The samples.</returns>
let storedOutput name =
    let bytes = IO.File.ReadAllBytes(IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".output"))
    Array.init (bytes.Length / 4) (fun index -> BitConverter.ToSingle(bytes, 4 * index))

/// <summary>
/// The stored digests of a file with a name and a digest on each line.
/// </summary>
/// <param name="name">The name without extension.</param>
/// <returns>The names and digests in order.</returns>
let storedDigests name =
    IO.File.ReadAllLines(IO.Path.Combine(AppContext.BaseDirectory, "vectors", "hashes", name + ".sha256"))
    |> Array.filter (fun line -> line.Trim() <> "")
    |> Array.map (fun line ->
        let parts = line.Split ' '
        parts[0], parts[1])

/// <summary>
/// The SHA-256 of float32 samples as their little-endian bytes.
/// </summary>
/// <param name="samples">The samples.</param>
/// <returns>The lower-case hexadecimal digest.</returns>
let digestOf samples =
    let bytes = samples |> Array.map patternOf |> Array.collect (fun pattern -> BitConverter.GetBytes pattern)
    Convert.ToHexString(Security.Cryptography.SHA256.HashData bytes).ToLowerInvariant()
