module Fonia.Place.Tests.SpeakerStoreTests

open System
open Xunit
open Fonia.Place
open Fonia.Place.Tests.PlaceSupport
open Fonia.Place.Tests.PoseTests
open Fonia.Place.Tests.HeadSupport
open Fonia.Place.Tests.SpeakerSupport
open Fonia.Place.Tests.StoreSupport

/// <summary>
/// The five stored references of the independent evaluation, fed through a store in blocks cut at the circling voice's ramps, equal their stored bytes and digests: the stored hashes come out unchanged.
/// </summary>
[<Fact>]
let ``each of the five layouts fed through a store renders to the stored reference`` () =
    let stored = storedOutput "place-speaker-render"
    let digests = storedDigests "place-speaker-render"
    let counts = [ 1; 2; 4; 6; 8 ]

    same 5 digests.Length

    List.zip (fiveLayouts ()) counts
    |> List.fold
        (fun offset (name, count) ->
            let expected = stored[offset .. offset + 120 * count - 1]

            for cuts in [ []; [ 1 ]; [ 17; 119 ] ] do
                let actual = (renderScenarioThroughStore (speakerStarted (standard name)) (facingForward ()) true [] cuts).StreamOutput
                same (patternsOf expected) (patternsOf actual)
                same (snd (Array.item (List.findIndex ((=) name) (fiveLayouts ())) digests)) (digestOf actual)

            offset + 120 * count)
        0
    |> ignore

/// <summary>
/// The layout change at frame 40 with a fade of 40 frames, fed through a store, renders to the stored reference however the stream is cut.
/// </summary>
[<Fact>]
let ``a layout changed in the middle, fed through a store, renders to the stored reference`` () =
    let stored = storedOutput "place-speaker-change"
    let digest = snd (Array.head (storedDigests "place-speaker-change"))
    let start = speakerStarted (standard "seven-one")
    let changes = [ 40, standard "seven-one-windows", 40 ]

    for cuts in [ [ 40 ]; [ 20; 40; 50; 79; 80; 81 ]; [ 1..119 ]; [ 39; 40; 41 ] ] do
        let split = renderScenarioThroughStore start (facingForward ()) true changes cuts
        same (patternsOf stored) (patternsOf split.StreamOutput)
        same digest (digestOf split.StreamOutput)
        same 0 (let tag, _, _ = fadeShape (SpeakerRenderer.fade split.StreamState) in tag)

/// <summary>
/// A block of a store's reading of one sample at a frame is what the spans give.
/// </summary>
[<Fact>]
let ``the point readers of a store equal its spans and read zero outside`` () =
    let store = madeStore 3 16
    fillStore 5L 10 [ Sounding(voiceOf 1 (Array.init 10 (fun index -> float32 index + 0.5f)) (staysAt 0.0 0.0 -1.0)); Silent ] (Array.init 10 (fun index -> float32 index * 0.25f)) store

    for frame in 0..9 do
        same (DryStore.bed store).[frame] (DryStore.bedAt frame store)
        same (DryStore.dry 0 store).[frame] (DryStore.dryAt 0 frame store)
        same 0.0f (DryStore.dryAt 1 frame store)
        same 0.0f (DryStore.dryAt 2 frame store)

    same 0.0f (DryStore.bedAt -1 store)
    same 0.0f (DryStore.bedAt 10 store)
    same 0.0f (DryStore.dryAt 0 -1 store)
    same 0.0f (DryStore.dryAt 0 10 store)
    same 0.0f (DryStore.dryAt 7 3 store)

/// <summary>
/// A generated block of voices with one ramp each, as a block's slots and as a store's, with the bed.
/// </summary>
type private Generated =
    {
        /// The frames of the block.
        GeneratedFrames: int
        /// The slots, all of the store's.
        GeneratedSlots: DrySlot list
        /// The bed, or none.
        GeneratedBed: float32[]
        /// The listener.
        GeneratedListener: float * float * float
        /// The listener's orientation.
        GeneratedTurned: Quaternion
    }

/// <summary>
/// A dyadic number from a generator: exact in float32 and in double.
/// </summary>
/// <param name="draw">The generator's draw of an integer from a least value to one below a limit.</param>
/// <param name="range">The largest magnitude times eight.</param>
/// <returns>The number.</returns>
let private dyadic draw range = float (draw (-range) (range + 1)) / 8.0

/// <summary>
/// A block generated from a generator.
/// </summary>
/// <param name="draw">The generator's draw of an integer from a least value to one below a limit.</param>
/// <param name="first">The first frame of the block.</param>
/// <param name="slotCount">The number of slots.</param>
/// <returns>The block.</returns>
let private generated draw first slotCount =
    let frames = draw 1 41

    let ramp () =
        let start = int64 first + int64 (draw -10 frames)
        let from = placeAt (dyadic draw 40) (dyadic draw 16) (dyadic draw 40)

        match draw 0 3 with
        | 0 -> SourceRamp.held from
        | _ -> rampOf start (start + int64 (draw 1 50)) from (placeAt (dyadic draw 40) (dyadic draw 16) (dyadic draw 40))

    let slot index =
        match draw 0 4 with
        | 0 -> Silent
        | _ -> Sounding(voiceOf (index + 1) (Array.init frames (fun _ -> float32 (dyadic draw 16))) (ramp ()))

    { GeneratedFrames = frames
      GeneratedSlots = List.init slotCount slot
      GeneratedBed = if draw 0 3 = 0 then [||] else Array.init frames (fun _ -> float32 (dyadic draw 16))
      GeneratedListener = dyadic draw 16, dyadic draw 8, dyadic draw 16
      GeneratedTurned = if draw 0 2 = 0 then facingForward () else yawOf (halfOf (30 * draw 1 4)) }

/// <summary>
/// What one block of a generated chain showed.
/// </summary>
type private Seen =
    {
        /// Whether a change of layout was waiting or under way after the block.
        SeenChanging: bool
        /// Whether the block had a bed.
        SeenBed: bool
        /// Whether the block had a silent slot.
        SeenSilent: bool
        /// Whether any sample of the block was not zero.
        SeenSound: bool
    }

/// <summary>
/// Renders a chain of generated blocks through both entries, asserting the same bits and the same next state at each block.
/// </summary>
/// <param name="draw">The generator's draw of an integer from a least value to one below a limit.</param>
/// <param name="layouts">The names of the layouts a change may ask for.</param>
/// <param name="store">The store, as large as the blocks need.</param>
/// <param name="slotCount">The store's slots.</param>
/// <param name="state">The state before the block.</param>
/// <param name="first">The block's first frame.</param>
/// <param name="remaining">The blocks still to render.</param>
/// <returns>What each block showed.</returns>
let rec private chained draw layouts store slotCount state first remaining =
    if remaining = 0 then
        []
    else
        let made = generated draw first slotCount

        let asked =
            if draw 0 4 = 0 then
                match SpeakerRenderer.change state (standard (List.item (draw 0 (List.length layouts)) layouts)) (draw 1 60) with
                | Ok changed -> changed
                | Error _ -> state
            else
                state

        let nextBlock, expected = renderBlock asked first made.GeneratedSlots made.GeneratedBed made.GeneratedListener made.GeneratedTurned made.GeneratedFrames
        let nextStore, actual = renderStoreBlock asked store first made.GeneratedSlots made.GeneratedBed made.GeneratedListener made.GeneratedTurned made.GeneratedFrames

        same (patternsOf expected) (patternsOf actual)
        same (SpeakerRenderer.next nextBlock) (SpeakerRenderer.next nextStore)
        same (fadeShape (SpeakerRenderer.fade nextBlock)) (fadeShape (SpeakerRenderer.fade nextStore))
        same (SpeakerRenderer.channels nextBlock) (SpeakerRenderer.channels nextStore)
        same true (obj.ReferenceEquals(SpeakerRenderer.arrangement nextBlock, SpeakerRenderer.arrangement nextStore))

        let seen =
            { SeenChanging = (let tag, _, _ = fadeShape (SpeakerRenderer.fade nextBlock) in tag <> 0)
              SeenBed = not (Array.isEmpty made.GeneratedBed)
              SeenSilent = made.GeneratedSlots |> List.exists (function Silent -> true | Sounding _ -> false)
              SeenSound = expected |> Array.exists (fun sample -> sample <> 0.0f) }

        seen :: chained draw layouts store slotCount nextBlock (first + made.GeneratedFrames) (remaining - 1)

/// <summary>
/// For the same content, the entry on a store and the entry on a block give the same bits and the same next state, over generated chains of blocks whose slots have one segment each, with layout changes, beds and silent slots, the store being larger than the block.
/// </summary>
[<Fact>]
let ``the store entry and the block entry give the same bits and the same next state`` () =
    let random = Random 20261217
    let draw least limit = random.Next(least, limit)
    let layouts = [ "mono"; "stereo"; "quadraphonic"; "five-one"; "seven-one"; "seven-one-windows" ]

    let seen =
        [ for _ in 1..120 do
              let slotCount = draw 1 7
              let store = madeStore slotCount (48 + draw 0 3)
              let start = speakerStarted (standard (List.item (draw 0 (List.length layouts)) layouts))
              yield! chained draw layouts store slotCount start (draw 0 1000) 4 ]

    let count test = seen |> List.filter test |> List.length

    Assert.True(
        count _.SeenChanging > 30 && count _.SeenBed > 100 && count _.SeenSilent > 100 && count _.SeenSound > 400,
        $"the generator did not reach its targets: {count _.SeenChanging} {count _.SeenBed} {count _.SeenSilent} {count _.SeenSound}"
    )

/// <summary>
/// A store whose frame count is zero renders nothing and changes no state: the output is untouched, a waiting change stays waiting and the next frame is still unknown.
/// </summary>
[<Fact>]
let ``a store of no frames renders nothing and changes no state`` () =
    let store = madeStore 3 32
    let waiting =
        match SpeakerRenderer.change (speakerStarted (standard "stereo")) (standard "quadraphonic") 10 with
        | Ok changed -> changed
        | Error fault -> failwith $"refused: %A{fault}"

    let output = Array.create 64 0.25f
    let trajectory = stillHead 0.0 0.0 0.0 (facingForward ()) 0L 8L
    same 0 (DryStore.frames store)

    match SpeakerRenderer.renderStore waiting store trajectory (Span<float32>(output)) with
    | Rendered next ->
        same ValueNone (SpeakerRenderer.next next)
        same (fadeShape (SpeakerRenderer.fade waiting)) (fadeShape (SpeakerRenderer.fade next))
        same true (obj.ReferenceEquals(SpeakerRenderer.arrangement waiting, SpeakerRenderer.arrangement next))
    | Refused fault -> failwith $"refused: %A{fault}"

    same (patternsOf (Array.create 64 0.25f)) (patternsOf output)

    let started = speakerStarted (standard "stereo")
    let used = madeStore 2 16
    let _, _ = renderStoreBlock started used 0 [ Sounding(voiceOf 1 (Array.create 4 1.0f) (staysAt 1.0 0.0 -1.0)) ] [||] (0.0, 0.0, 0.0) (facingForward ()) 4
    DryStore.clear used

    match SpeakerRenderer.renderStore started used trajectory (Span<float32>(output)) with
    | Rendered next -> same ValueNone (SpeakerRenderer.next next)
    | Refused fault -> failwith $"refused: %A{fault}"

    same (patternsOf (Array.create 64 0.25f)) (patternsOf output)

/// <summary>
/// A block that does not follow the last, a trajectory that does not cover the block and an output too short for its frames are refused with their numbers and write nothing.
/// </summary>
[<Fact>]
let ``a store that does not fit is refused with its numbers and writes nothing`` () =
    let store = madeStore 2 64
    let slots = [ Sounding(voiceOf 1 (Array.create 10 1.0f) (staysAt 1.0 0.0 -1.0)); Silent ]
    let state = speakerStarted (standard "five-one")
    let trajectory = stillHead 0.0 0.0 0.0 (facingForward ()) 0L 100L
    let shortTrajectory = stillHead 0.0 0.0 0.0 (facingForward ()) 0L 6L
    let sentinel = Array.create 80 0.5f

    let outcome stateBefore first trajectoryUsed length =
        fillStore (int64 first) 10 slots [||] store
        let output = Array.copy sentinel

        let result =
            match SpeakerRenderer.renderStore stateBefore store trajectoryUsed (Span<float32>(output, 0, length)) with
            | Rendered _ -> None
            | Refused fault -> Some fault

        result, patternsOf output = patternsOf sentinel

    same (Some(OutputTooShort(60L, 59)), true) (outcome state 0 trajectory 59)
    same (Some(TrajectoryShort(10, 6)), true) (outcome state 0 shortTrajectory 80)

    let afterFirst =
        match SpeakerRenderer.renderStore state store trajectory (Span<float32>(Array.zeroCreate 60)) with
        | Rendered next -> next
        | Refused fault -> failwith $"refused: %A{fault}"

    same (Some(NotTheNextBlock(10L, 12L)), true) (outcome afterFirst 12 trajectory 80)
