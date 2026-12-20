module Fonia.Device.Tests.LayoutChangePlayerTests

open System
open System.Threading
open Xunit
open Fonia.Engine
open Fonia.Place
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Device.Tests.PlacedSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// A listener six metres along the line the sources of the chord stand on, who has them all behind him: they sound in the channels the two orders of the 7.1 layouts put differently.
/// </summary>
/// <returns>The pose sample.</returns>
let private behind () =
    let at = yawPose 0L 0.0
    { at with SamplePose = { at.SamplePose with Position = made (Point.create 0.0 0.0 -6.0) } }

/// <summary>
/// The settings of a player of loudspeakers over a score.
/// </summary>
/// <param name="layout">The layout at the start.</param>
/// <returns>The settings.</returns>
let private speakersWith layout =
    { PlacedLayout = layout
      QueueBlocks = 4
      PlacedLargest = 256
      TurnBlocks = 8
      PlacedAdmissible = 16
      PlacedModel = inverseModel ()
      PlacedHead = handHead ()
      PlacedListener = listenerWith [ behind () ] }

/// <summary>
/// The offline composition with a change of layout at a frame: the published blocks rendered in windows, the first windows to the old arrangement, the change made at the frame, the rest to the new.
/// </summary>
/// <param name="engine">The engine with every event entered.</param>
/// <param name="total">The frames to render.</param>
/// <param name="first">The arrangement at the start.</param>
/// <param name="second">The arrangement after the change.</param>
/// <param name="frame">The frame at which the change begins.</param>
/// <param name="fade">The frames of the fade.</param>
/// <returns>The interleaved samples.</returns>
let private offlineWithChange engine total first second frame fade =
    let channels = match first with | Arrangement.Channels each -> List.length each
    let stores = publishedStores engine total
    let result = Array.zeroCreate<float32> (total * channels)
    let listening = wholeTrajectory [ behind () ] 4000000L

    let rec run state sample =
        match sample >= int64 total with
        | true -> ()
        | false ->
            let store = stores |> Array.find (fun held -> DryStore.first held <= sample && sample < DryStore.first held + int64 (DryStore.frames held))
            let offset = int (sample - DryStore.first store)
            let limit = if sample < frame then int (min (int64 (DryStore.frames store - offset)) (frame - sample)) else DryStore.frames store - offset

            let changed =
                match sample = frame with
                | true -> made (SpeakerRenderer.change state second fade)
                | false -> state

            match SpeakerRenderer.renderWindow changed store offset limit listening (Span<float32>(result, int sample * channels, limit * channels)) with
            | Rendered next -> run next (sample + int64 limit)
            | Refused fault -> failwith $"the offline composition was refused: %A{fault}"

    run (SpeakerRenderer.start (inverseModel ()) first) 0L
    result

/// <summary>
/// A change of layout asked of a player of 7.1 loudspeakers while it plays, with the sources of the chord behind the listener, to the Windows order of the same eight channels over forty frames, begins at a block boundary the player records, and what the device heard equals bit for bit the offline composition with the change at that frame; a second request while the first waits is refused.
/// </summary>
[<Fact>]
let ``a change of layout while playing begins at the recorded frame and equals the offline composition`` () =
    let script = read keyOfLabel "placed-chord"
    let engine = Engine.enter (delivered script) (engineForScript script)
    let total = totalOf script
    let start = arrangementIn (layoutOf StandardLayout.sevenPointOneCoreAudio)
    let after = arrangementIn (layoutOf StandardLayout.sevenPointOneWindows)
    let simulation = deviceOfChannels 8 (List.init 400 (fun _ -> 64))
    let reached = ref 0
    let gate = ref 0

    let stepped =
        deviceWrapping simulation.Device (fun source ->
            let calls = ref 0

            { new IFrameSource with
                /// <summary>Fills the block whole and waits for the host after the fortieth call.</summary>
                /// <param name="target">The block lent.</param>
                /// <returns>The real frames.</returns>
                member _.Fill target =
                    let given = patientFill source 8 target 0 0
                    calls.Value <- calls.Value + 1
                    Volatile.Write(&reached.contents, calls.Value)

                    match calls.Value = 40 with
                    | true ->
                        let spun = Seq.tryFind (fun _ -> Volatile.Read(&gate.contents) = 1 || (Thread.Yield() |> ignore; false)) (seq { 1 .. 20000000 })
                        ignore spun
                    | false -> ()

                    given })

    match Player.startPlaced (speakersWith (layoutOf StandardLayout.sevenPointOneCoreAudio)) engine stepped with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player ->
        let waited = Seq.tryFind (fun _ -> Volatile.Read(&reached.contents) >= 40 || (Thread.Yield() |> ignore; false)) (seq { 1 .. 20000000 })
        Assert.True(waited.IsSome, "the device did not reach the fortieth call")
        let first = Player.changeLayout after 40 player
        let second = Player.changeLayout start 40 player
        Volatile.Write(&gate.contents, 1)
        Assert.True(first.IsOk, $"the change was refused: %A{first}")
        Assert.True((match second with | Error LayoutChangeUnderway -> true | _ -> false), $"a second request while the first waits must be refused: %A{second}")

        match Player.stop player with
        | Error fault -> failwith $"could not stop: %A{fault}"
        | Ok _ ->
            same 0 (Player.refusals player)
            let changes = Player.layoutChanges player
            same 1 (List.length changes)
            let number, frame = List.head changes
            same 1 number
            Assert.True(frame > 0L, "the change began at no frame")
            let heard = receivedChannels 8 (simulation.Heard())
            Assert.True(heard.Length >= total * 8, "the device heard fewer frames than the score has")
            let offline = offlineWithChange engine total start after frame 40
            let differing = Seq.tryFindIndex (fun index -> BitConverter.SingleToUInt32Bits(Array.item index heard) <> BitConverter.SingleToUInt32Bits(Array.item index offline)) (seq { 0 .. total * 8 - 1 })
            Assert.True(differing.IsNone, $"the device differs from the offline composition at {differing}, the change at frame {frame}")
            let without = offlineWithChange engine total start start frame 40
            Assert.True((Seq.tryFindIndex (fun index -> BitConverter.SingleToUInt32Bits(Array.item index heard) <> BitConverter.SingleToUInt32Bits(Array.item index without)) (seq { 0 .. total * 8 - 1 })).IsSome, "the change changed nothing: the test shows nothing")

/// <summary>
/// A change that would need another device is refused with RestartOnNewDevice and changes nothing: another number of channels, and any change on headphones; a fade of no frames is refused with its typed fault.
/// </summary>
[<Fact>]
let ``a change to another channel count or on headphones asks for a new device and changes nothing`` () =
    let script = read keyOfLabel "placed-chord"
    let engine = Engine.enter (delivered script) (engineForScript script)
    let stereo = layoutOf StandardLayout.stereo
    let simulation = deviceOfChannels 2 [ 64; 64 ]

    match Player.startPlaced (speakersWith stereo) engine simulation.Device with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player ->
        Assert.True((match Player.changeLayout (arrangementIn (layoutOf StandardLayout.quadraphonic)) 40 player with | Error RestartOnNewDevice -> true | _ -> false), "another channel count must ask for a new device")
        Assert.True((match Player.changeLayout (arrangementIn stereo) 0 player with | Error(LayoutChangeRefused(FadeWithoutFrames 0)) -> true | _ -> false), "a fade of no frames must be refused")
        Player.stop player |> made |> ignore
        same 0 (List.length (Player.layoutChanges player))

    let headphones = deviceOfChannels 2 [ 64; 64 ]

    match Player.startPlaced { speakersWith Headphones with PlacedLayout = Headphones } engine headphones.Device with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok player ->
        Assert.True((match Player.changeLayout (arrangementIn stereo) 40 player with | Error RestartOnNewDevice -> true | _ -> false), "headphones must ask for a new device")
        Player.stop player |> made |> ignore
