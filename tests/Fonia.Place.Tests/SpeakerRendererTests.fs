module Fonia.Place.Tests.SpeakerRendererTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.LayoutSupport
open Fonia.Place.Tests.SpeakerSupport

/// <summary>
/// One block of four frames, a listener at the origin, one sounding voice of dry one that stays at a place.
/// </summary>
/// <param name="name">The layout.</param>
/// <param name="ramp">Where the voice stays.</param>
/// <returns>The four frames' output, interleaved.</returns>
let private oneVoice name ramp =
    let state = speakerStarted (standard name)
    let slots = [ Sounding(voiceOf 1 (Array.create 4 1.0f) ramp) ]
    snd (renderBlock state 0 slots [||] (0.0, 0.0, 0.0) (facingForward ()) 4)

/// <summary>
/// The loudspeakers of the standard layouts by hand: the azimuth of each channel, none for a low-frequency channel.
/// </summary>
/// <param name="name">The layout.</param>
/// <returns>The azimuths in channel order.</returns>
let private azimuthsByHand name =
    match name with
    | "mono" -> [ Some 0 ]
    | "stereo" -> [ Some 30; Some -30 ]
    | "quadraphonic" -> [ Some 45; Some -45; Some 135; Some -135 ]
    | "five-one" -> [ Some 30; Some -30; Some 0; None; Some 110; Some -110 ]
    | _ -> [ Some 30; Some -30; Some 0; None; Some 90; Some -90; Some 135; Some -135 ]

/// <summary>
/// A voice that stays at each loudspeaker of the stereo, quadraphonic, 5.1 and 7.1 layouts sounds on that channel alone, scaled by the distance gain of two metres, which is one half by hand.
/// </summary>
[<Fact>]
let ``a voice at each loudspeaker sounds on that channel alone scaled by the distance gain`` () =
    for name in [ "mono"; "stereo"; "quadraphonic"; "five-one"; "seven-one" ] do
        let azimuths = azimuthsByHand name

        azimuths
        |> List.iteri (fun channel azimuth ->
            match azimuth with
            | None -> ()
            | Some degrees ->
                let output = oneVoice name (sourceAt degrees 2.0)

                for frame in 0..3 do
                    azimuths
                    |> List.iteri (fun other _ ->
                        let expected = if other = channel then 0.5 else 0.0
                        close $"{name} {degrees} degrees frame {frame} channel {other}" 1e-6 expected output[frame * List.length azimuths + other]))

/// <summary>
/// A voice midway between the two front loudspeakers of the stereo layout gives each the tangent law's 0.7071 times one half.
/// </summary>
[<Fact>]
let ``a voice midway between two loudspeakers gives each the root of one half`` () =
    let output = oneVoice "stereo" (sourceAt 0 2.0)
    close "left" 1e-6 (0.5 * 0.7071067811865476) output[0]
    close "right" 1e-6 (0.5 * 0.7071067811865476) output[1]
    same (patternOf output[0]) (patternOf output[1])

/// <summary>
/// One channel receives every voice at a gain of one, whatever the direction, times the distance gain.
/// </summary>
[<Fact>]
let ``one channel is a gain of one whatever the direction`` () =
    for degrees in [ 0; 30; 90; 135; 180; -110 ] do
        let output = oneVoice "mono" (sourceAt degrees 2.0)
        same [| 0.5f; 0.5f; 0.5f; 0.5f |] output

/// <summary>
/// The low-frequency channel of 5.1 and 7.1 stays at positive zero whatever sounds, voices and bed together.
/// </summary>
[<Fact>]
let ``a low-frequency channel is silent for every voice and the bed`` () =
    for name, count in [ "five-one", 6; "seven-one", 8 ] do
        let output = wholeScenario name

        for frame in 0..119 do
            same 0u (patternOf output[frame * count + 3])

/// <summary>
/// Three voices at one metre in a single channel are summed in slot order from positive zero: one hundred million, minus it, then one gives one; the order one hundred million, one, minus it gives zero.
/// </summary>
[<Fact>]
let ``the voices are summed in slot order`` () =
    let at = sourceAt 0 1.0

    let sounding value =
        Sounding(voiceOf 1 (Array.create 2 value) at)

    let total values =
        let state = speakerStarted (standard "mono")
        let output = snd (renderBlock state 0 (values |> List.map sounding) [||] (0.0, 0.0, 0.0) (facingForward ()) 2)
        output[0]

    same 1.0f (total [ 1e8f; -1e8f; 1.0f ])
    same 0.0f (total [ 1e8f; 1.0f; -1e8f ])
    same 0.0f (total [ 1.0f; -1e8f; 1e8f ])

/// <summary>
/// A silent slot adds nothing and a block of silent slots is positive zero at every sample.
/// </summary>
[<Fact>]
let ``silent slots make positive zero`` () =
    let state = speakerStarted (standard "seven-one")
    let output = snd (renderBlock state 0 [ Silent; Silent ] [||] (0.0, 0.0, 0.0) (facingForward ()) 5)
    same (Array.create 40 0u) (patternsOf output)

/// <summary>
/// The bed is a source straight ahead with no loss by distance: stereo gives each channel 0.7071, quadraphonic the two front channels 0.7071, 5.1 and 7.1 the centre alone, one channel a gain of one.
/// </summary>
[<Fact>]
let ``the bed sounds from the layout's own front with no loss`` () =
    let bedOnly name =
        let state = speakerStarted (standard name)
        snd (renderBlock state 0 [ Silent ] [| 1.0f; 1.0f |] (3.0, 2.0, 1.0) (facingForward ()) 2)

    let mono = bedOnly "mono"
    close "mono" 1e-7 1.0 mono[0]
    let stereo = bedOnly "stereo"
    close "stereo left" 1e-6 0.7071067811865476 stereo[0]
    close "stereo right" 1e-6 0.7071067811865476 stereo[1]
    let quad = bedOnly "quadraphonic"
    close "quad front left" 1e-6 0.7071067811865476 quad[0]
    close "quad front right" 1e-6 0.7071067811865476 quad[1]
    close "quad rear left" 1e-6 0.0 quad[2]
    close "quad rear right" 1e-6 0.0 quad[3]

    for name, centre, count in [ "five-one", 2, 6; "seven-one", 2, 8 ] do
        let output = bedOnly name

        for channel in 0 .. count - 1 do
            close $"{name} channel {channel}" 1e-6 (if channel = centre then 1.0 else 0.0) output[channel]

/// <summary>
/// The output of the whole path equals, bit for bit, the slow reference built in the test from Projection.gains and the distance model, for each of the five layouts.
/// </summary>
[<Fact>]
let ``the renderer equals Projection.gains times the distance gain at every sample of the scenario`` () =
    for name in fiveLayouts () do
        let expected = referenceScenario (standard name)
        same (patternsOf expected) (patternsOf (wholeScenario name))

/// <summary>
/// The five stored references of the independent evaluation: the scenario rendered to each layout equals its stored bytes, and the digest equals the stored one.
/// </summary>
[<Fact>]
let ``each of the five layouts renders to the stored reference of the independent evaluation`` () =
    let stored = storedOutput "place-speaker-render"
    let digests = storedDigests "place-speaker-render"
    let counts = [ 1; 2; 4; 6; 8 ]

    same 5 digests.Length
    same (120 * List.sum counts) stored.Length

    List.zip (fiveLayouts ()) counts
    |> List.fold
        (fun offset (name, count) ->
            let expected = stored[offset .. offset + 120 * count - 1]
            let actual = wholeScenario name
            same (patternsOf expected) (patternsOf actual)
            same (snd (Array.item (List.findIndex ((=) name) (fiveLayouts ())) digests)) (digestOf actual)
            offset + 120 * count)
        0
    |> ignore

/// <summary>
/// Any split of the stream into blocks, one-frame blocks included, gives the same samples and the same final state.
/// </summary>
[<Fact>]
let ``any split of the stream gives the same bits and the same final state`` () =
    for name in [ "stereo"; "five-one"; "seven-one" ] do
        let start = speakerStarted (standard name)
        let whole = renderScenario start (facingForward ()) true [] []

        let fixedCuts =
            [ [ 1 ]; [ 119 ]; [ 60 ]; [ 30; 60; 90 ]; [ 29; 31 ]; [ 1 .. 119 ]; [ 2; 3; 5; 8; 13; 21; 34; 55; 89 ] ]

        let random = Random 11

        let drawn =
            [ for _ in 1..60 ->
                  [ 1..119 ] |> List.filter (fun _ -> random.Next 100 < random.Next(1, 40)) ]

        for cuts in fixedCuts @ drawn do
            let split = renderScenario start (facingForward ()) true [] cuts
            same (patternsOf whole.StreamOutput) (patternsOf split.StreamOutput)
            same (SpeakerRenderer.next whole.StreamState) (SpeakerRenderer.next split.StreamState)
            same true (obj.ReferenceEquals(SpeakerRenderer.arrangement whole.StreamState, SpeakerRenderer.arrangement split.StreamState))

/// <summary>
/// A listener who turns hears no change: the orientation is not read.
/// </summary>
[<Fact>]
let ``the listener's orientation changes nothing`` () =
    let start = speakerStarted (standard "five-one")
    let facing = renderScenario start (facingForward ()) true [] [ 40 ]

    for degrees in [ 30; 60; 90 ] do
        let turned = renderScenario start (yawOf (halfOf degrees)) true [] [ 40 ]
        same (patternsOf facing.StreamOutput) (patternsOf turned.StreamOutput)

/// <summary>
/// The listener's position is the listening point: a listener one metre to the right of the origin with a source at one metre right and two in front hears what a listener at the origin hears with the source straight ahead.
/// </summary>
[<Fact>]
let ``the listener's position is the listening point`` () =
    let state = speakerStarted (standard "five-one")
    let dry = Array.create 3 0.75f
    let heard listener ramp = snd (renderBlock state 0 [ Sounding(voiceOf 1 dry ramp) ] [||] listener (facingForward ()) 3)
    same (patternsOf (heard (0.0, 0.0, 0.0) (staysAt 0.0 0.0 -2.0))) (patternsOf (heard (1.0, 0.0, 0.0) (staysAt 1.0 0.0 -2.0)))

/// <summary>
/// The midpoints of the four sides of the diamond lie at azimuths 45, 135, minus 135 and minus 45: the loudest channel of the quadraphonic layout is the front left, rear left, rear right and front right in turn.
/// </summary>
[<Fact>]
let ``a voice that circles the listener once is loudest at each loudspeaker in turn`` () =
    let state = speakerStarted (standard "quadraphonic")

    let diamond =
        [ for side in 0..3 -> { SegmentLength = 30; SegmentRamp = diamondRamp side } ]

    let voice =
        { VoiceGeneration = 1
          VoiceBegin = 0L
          VoiceDry = Array.create 120 1.0f
          VoiceMotion = diamond }

    let output = snd (renderBlock state 0 [ Sounding voice ] [||] (0.0, 0.0, 0.0) (facingForward ()) 120)

    let loudest frame =
        [ 0..3 ] |> List.maxBy (fun channel -> output[frame * 4 + channel])

    same [ 0; 2; 3; 1 ] [ for frame in [ 15; 45; 75; 105 ] -> loudest frame ]

/// <summary>
/// The two blocks of a layout change at frame 40 render, with a fade of 40 frames, to the stored reference of the independent evaluation, however the stream is cut.
/// </summary>
[<Fact>]
let ``a layout changed in the middle renders to the stored reference however the stream is cut`` () =
    let stored = storedOutput "place-speaker-change"
    let digest = snd (Array.head (storedDigests "place-speaker-change"))
    let start = speakerStarted (standard "seven-one")
    let changes = [ 40, standard "seven-one-windows", 40 ]

    for cuts in [ [ 40 ]; [ 20; 40; 50; 79; 80; 81 ]; [ 1..119 ]; [ 39; 40; 41 ] ] do
        let split = renderScenario start (facingForward ()) true changes cuts
        same (patternsOf stored) (patternsOf split.StreamOutput)
        same digest (digestOf split.StreamOutput)
        same true (match SpeakerRenderer.fade split.StreamState with Settled -> true | _ -> false)

/// <summary>
/// A change of layout between devices of different channel counts fades the new layout in from silence, exactly by the rise: the bed alone on the centre of 5.1 after a stereo block.
/// </summary>
[<Fact>]
let ``a device that changed fades the new layout in from silence`` () =
    let stereoState = speakerStarted (standard "stereo")
    let afterStereo, stereoOut = renderBlock stereoState 0 [ Silent ] (Array.create 4 1.0f) (0.0, 0.0, 0.0) (facingForward ()) 4
    same 8 stereoOut.Length

    match SpeakerRenderer.change afterStereo (standard "five-one") 8 with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok changed ->
        same 6 (SpeakerRenderer.channels changed)
        let next, output = renderBlock changed 4 [ Silent ] (Array.create 12 1.0f) (0.0, 0.0, 0.0) (facingForward ()) 12

        for frame in 0..11 do
            let rise = if frame < 8 then float32 frame / 8.0f else 1.0f

            for channel in 0..5 do
                same (patternOf (if channel = 2 then rise else 0.0f)) (patternOf output[frame * 6 + channel])

        same (ValueSome 16L) (SpeakerRenderer.next next)
        same true (match SpeakerRenderer.fade next with Settled -> true | _ -> false)

/// <summary>
/// A change between layouts of one channel count crosses over the fade: a voice hard to the left of stereo moves to the right channel linearly in amplitude as the layout is reversed, and keeps its place in the world.
/// </summary>
[<Fact>]
let ``a crossing between equal channel counts is linear in amplitude`` () =
    let reversed =
        arrangementOfDegrees [ speaker -30.0; speaker 30.0 ]

    let state = speakerStarted (standard "stereo")
    let first, _ = renderBlock state 0 [ Silent ] [||] (0.0, 0.0, 0.0) (facingForward ()) 4

    match SpeakerRenderer.change first reversed 8 with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok changed ->
        let slots = [ Sounding(voiceOf 1 (Array.create 12 1.0f) (sourceAt 30 1.0)) ]
        let _, output = renderBlock changed 4 slots [||] (0.0, 0.0, 0.0) (facingForward ()) 12

        for frame in 0..11 do
            let rise = if frame < 8 then float frame / 8.0 else 1.0
            close $"frame {frame} channel 0" 1e-6 (1.0 - rise) output[frame * 2]
            close $"frame {frame} channel 1" 1e-6 rise output[frame * 2 + 1]

/// <summary>
/// A change is refused when its fade has no frames or is too long, and while another is waiting or under way.
/// </summary>
[<Fact>]
let ``a change is refused for a fade with no frames, a fade too long and a change underway`` () =
    let state = speakerStarted (standard "stereo")
    same (Error(FadeWithoutFrames 0)) (SpeakerRenderer.change state (standard "stereo") 0 |> Result.map ignore)
    same (Error(FadeTooLong 16777217)) (SpeakerRenderer.change state (standard "stereo") 16777217 |> Result.map ignore)

    match SpeakerRenderer.change state (standard "quadraphonic") 10 with
    | Ok waiting -> same (Error ChangeUnderway) (SpeakerRenderer.change waiting (standard "stereo") 10 |> Result.map ignore)
    | Error fault -> failwith $"refused: %A{fault}"

/// <summary>
/// A refused block writes nothing: a block out of sequence, a trajectory that falls short, an output too short, a bed too short.
/// </summary>
[<Fact>]
let ``a refused block names its fault and writes nothing`` () =
    let state = speakerStarted (standard "stereo")
    let block first = blockOf 4 first [ Sounding(voiceOf 1 (Array.create 4 1.0f) (staysAt 0.0 0.0 -2.0)) ]
    let head count = stillHead 0.0 0.0 0.0 (facingForward ()) 0L count
    let sentinel = Array.create 8 7.0f

    let attempt block trajectory bed length =
        let output = Array.copy sentinel
        let result = SpeakerRenderer.render state block trajectory bed (Span<float32>(output, 0, length))
        result, output

    match attempt (block 0L) (head 4L) [||] 8 with
    | Rendered next, _ -> same (ValueSome 4L) (SpeakerRenderer.next next)
    | Refused fault, _ -> failwith $"refused: %A{fault}"

    let afterFirst =
        match SpeakerRenderer.render state (block 0L) (head 4L) [||] (Span<float32>(Array.zeroCreate 8)) with
        | Rendered next -> next
        | Refused fault -> failwith $"refused: %A{fault}"

    let refusedBy result =
        match result with
        | Refused fault, output ->
            same (patternsOf sentinel) (patternsOf output)
            fault
        | Rendered _, _ -> failwith "rendered"

    let withState state' block trajectory bed length =
        let output = Array.copy sentinel
        SpeakerRenderer.render state' block trajectory bed (Span<float32>(output, 0, length)), output

    same (NotTheNextBlock(4L, 10L)) (refusedBy (withState afterFirst (block 10L) (stillHead 0.0 0.0 0.0 (facingForward ()) 10L 4L) [||] 8))
    same (TrajectoryShort(4, 2)) (refusedBy (attempt (block 0L) (head 2L) [||] 8))
    same (OutputTooShort(8L, 7)) (refusedBy (attempt (block 0L) (head 4L) [||] 7))
    same (BedTooShort(4, 2)) (refusedBy (attempt (block 0L) (head 4L) [| 1.0f; 1.0f |] 8))
