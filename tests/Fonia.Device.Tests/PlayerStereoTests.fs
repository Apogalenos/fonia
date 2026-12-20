module Fonia.Device.Tests.PlayerStereoTests

open System
open System.Threading
open Xunit
open Fonia.Engine
open Fonia.Patch
open Fonia.Place
open Fonia.Primitives
open Fonia.Output
open Fonia.Device
open Fonia.Device.Tests.DeviceSupport
open Fonia.Device.Tests.PlayerSupport
open Fonia.Engine.Tests.EventSupport
open Fonia.Engine.Tests.ScriptReader
open Fonia.Engine.Tests.EngineSupport

/// <summary>
/// The request for two true channels of floating-point samples.
/// </summary>
/// <returns>The request.</returns>
let private twoChannelRequest () =
    { Request.automatic 7UL with
        AskedEncoding = EncodingOf FloatingPoint32
        AskedChannels = ChannelsOf 2 }

/// <summary>
/// A stored placed score made ready: its script, an engine holding every event of the script as pending, the buffers and its length.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The script, the engine, the buffers and the length.</returns>
let private placedScore name =
    let script = read keyOfLabel name
    let engine = engineForScript script
    let total = totalOf script
    script, Engine.enter (delivered script) engine, lentFor total engine, total

/// <summary>
/// Starts a player, which must be started.
/// </summary>
/// <param name="settings">The settings.</param>
/// <param name="engine">The engine.</param>
/// <param name="device">The device.</param>
/// <returns>The result.</returns>
let private started settings engine device =
    match Player.start settings (LateStage.identity ()) engine device with
    | Ok player -> player
    | Error fault -> failwith $"the player was refused: %A{fault}"

/// <summary>
/// Stops a player, which must stop.
/// </summary>
/// <param name="player">The player.</param>
/// <returns>The result.</returns>
let private stopped player =
    match Player.stop player with
    | Ok ended -> ended
    | Error fault -> failwith $"the player could not stop: %A{fault}"

/// <summary>
/// The sizes of the blocks a device asks for, taken in turn until the frames are asked.
/// </summary>
/// <param name="sizes">The sizes.</param>
/// <param name="frames">The frames to ask for.</param>
/// <returns>The result.</returns>
let private blocksOf sizes frames =
    let rec go asked blocks index =
        match asked >= frames with
        | true -> List.rev blocks
        | false ->
            let size = List.item (index % List.length sizes) sizes
            go (asked + size) (size :: blocks) (index + 1)

    go 0 [] 0

/// <summary>
/// A stored placed score played through the thread, the ring and a device of two channels gives the stored frames and journal; the engine's output is one channel now, so the device is granted one channel, only placed-onechannel has a stored bed and the others are compared bit for bit with their offline render because no stored bed exists yet for the other three.
/// </summary>
/// <param name="name">The name of the case.</param>
/// <param name="ring">The ring of the case.</param>
/// <param name="largest">The largest of the case.</param>
/// <param name="sizes">The sizes of the case.</param>
[<Theory>]
[<InlineData("placed-chord", 1000, 128, "1")>]
[<InlineData("placed-chord", 64, 64, "100;1000")>]
[<InlineData("placed-glide", 4096, 512, "7;13;1;999")>]
[<InlineData("placed-glide", 8, 3, "5;2;11")>]
[<InlineData("placed-steals", 333, 100, "480")>]
[<InlineData("placed-steals", 1, 1, "1;2")>]
[<InlineData("placed-chord", 5000, 4096, "4000;3;4001")>]
[<InlineData("placed-onechannel", 1000, 128, "1")>]
let ``a stored placed score played through the thread, the ring and a device of two channels gives the stored frames and journal`` name ring largest (sizes: string) =
    let script, engine, lent, total = placedScore name
    let blocks = blocksOf (sizes.Split ';' |> List.ofArray |> List.map int) (min total 6000)
    let simulation = deviceAsking blocks
    let player = started (Player.settings monoLayout ring largest) engine simulation.Device
    let _, journal = stopped player
    let heard = received (simulation.Heard())
    Assert.True(heard.Length > 0, "the device heard nothing")
    let offline = play lent engine script.ScriptCommands
    sameSamples (Array.sub offline.Heard 0 heard.Length) heard

    match name with
    | "placed-onechannel" -> sameSamples (Array.sub (storedSamplesOf name) 0 heard.Length) heard
    | _ -> ()

    same (storedJournalOf name |> List.map byName |> List.truncate (List.length journal.Entries)) (linesOf journal)

/// <summary>
/// An engine of two channels is refused by a device granted one channel and the reverse.
/// </summary>
[<Fact>]
let ``an engine of two channels is refused by a device granted one channel and the reverse`` () =
    let _, voices, _, _ = placedScore "placed-chord"
    let mono, _ = emptyEngine ()
    let monoDevice = (opened (scriptOf []) (floatRequest ())).Device
    let stereoDevice = (opened (scriptOf []) (twoChannelRequest ())).Device
    same WithVoices (Engine.delivery voices)

    match Player.start (Player.settings stereoLayout 64 64) (LateStage.identity ()) voices stereoDevice with
    | Error fault -> same (EngineChannelsDiffer(1, 2)) fault
    | Ok _ -> Assert.Fail "the engine that delivers voices was started on a device of two channels"

    started (Player.settings monoLayout 64 64) voices monoDevice |> stopped |> ignore

    match Player.start (Player.settings stereoLayout 64 64) (LateStage.identity ()) mono stereoDevice with
    | Error fault -> same (EngineChannelsDiffer(1, 2)) fault
    | Ok _ -> Assert.Fail "the engine of one channel was started on a device of two"

/// <summary>
/// A layout whose channels are not the device's is refused with both counts, when the engine agrees with the device.
/// </summary>
[<Fact>]
let ``a layout whose channels are not the device's is refused`` () =
    let mono, _ = emptyEngine ()
    let _, stereo, _, _ = placedScore "placed-chord"
    let monoDevice = (opened (scriptOf []) (floatRequest ())).Device
    let stereoDevice = (opened (scriptOf []) (twoChannelRequest ())).Device

    match Player.start (Player.settings stereoLayout 64 64) (LateStage.identity ()) mono monoDevice with
    | Error fault -> same (LayoutChannelsDiffer(2, 1)) fault
    | Ok _ -> Assert.Fail "a layout of two channels was started on a device of one"

    match Player.start (Player.settings monoLayout 64 64) (LateStage.identity ()) stereo stereoDevice with
    | Error fault -> same (LayoutChannelsDiffer(1, 2)) fault
    | Ok _ -> Assert.Fail "a layout of one channel was started on a device of two"

/// <summary>
/// A layout that differs from the device's is refused before the engine's channels are checked.
/// </summary>
[<Fact>]
let ``a layout is checked before the engine's channels`` () =
    let mono, _ = emptyEngine ()
    let monoDevice = (opened (scriptOf []) (floatRequest ())).Device

    match Player.start (Player.settings stereoLayout 64 64) (LateStage.identity ()) mono monoDevice with
    | Error fault -> same (LayoutChannelsDiffer(2, 1)) fault
    | Ok _ -> Assert.Fail "a player was started with a layout and an engine of different channels"

/// <summary>
/// What a device of two channels heard, unpacked, is the frames of the engine; the engine's output is one channel now.
/// </summary>
[<Fact>]
let ``what a device of two channels heard, unpacked, is the frames of the engine`` () =
    let script, engine, lent, _ = placedScore "placed-glide"
    let simulation = deviceAsking (blocksOf [ 480 ] 4800)
    let player = started (Player.settings monoLayout 2048 256) engine simulation.Device
    stopped player |> ignore
    let heard = received (simulation.Heard())
    let offline = play lent engine script.ScriptCommands
    Assert.True(heard.Length > 0, "the device heard nothing")
    sameSamples (Array.sub offline.Heard 0 heard.Length) heard

/// <summary>
/// Frames pulled from a source in blocks of the sizes given in turn, until there are enough.
/// </summary>
/// <param name="source">The source.</param>
/// <param name="sizes">The sizes of the blocks, in frames, taken in turn.</param>
/// <param name="frames">The frames wanted in all.</param>
/// <param name="have">The samples already pulled.</param>
/// <returns>The samples, one for each frame, at least as many as wanted.</returns>
let private pullFrames source sizes frames have =
    let rec go asked have turns =
        match Array.length have >= frames, turns with
        | true, _ -> have
        | false, 0 -> failwith "the player did not give the frames"
        | false, _ ->
            let size = List.item (asked % List.length sizes) sizes
            let block = Array.create size 99.0f
            let given = (source: IFrameSource).Fill(Span<float32>(block))

            match given with
            | 0 ->
                Thread.Sleep 1
                go (asked + 1) have (turns - 1)
            | _ -> go (asked + 1) (Array.append have (Array.sub block 0 given)) 20000

    go 0 have 20000

/// <summary>
/// The journal of a live run of two channels replayed offline gives what the device received; the engine's output is one channel now.
/// </summary>
/// <param name="sizes">The sizes of the case.</param>
[<Theory>]
[<InlineData("1")>]
[<InlineData("7;13;1;999")>]
[<InlineData("3000")>]
let ``the journal of a live run of two channels replayed offline gives what the device received`` (sizes: string) =
    let script = read keyOfLabel "placed-chord"
    let engine = engineForScript script
    let lent = lentFor 4096 engine
    let device, held = drivenDevice ()
    let player = started (Player.settings monoLayout 512 128) engine device
    let source = (held ()).Value
    let sizes = sizes.Split ';' |> List.ofArray |> List.map int

    let send event =
        Player.send [ event ] player |> Result.defaultWith (fun fault -> failwith $"%A{fault}")

    let place position distance =
        match Point.create (float position) 0.0 (-float distance) with
        | Ok made -> made
        | Error fault -> failwith $"the place of the test was refused: %A{fault}"

    let startAt number position distance =
        StartPlaced(DefinitionId 1L, InstanceId number, Map.ofList [ ParameterName "pitch", 440.0f * float32 number ], place position distance)

    send (ev 0L 1L (startAt 1L 0.1f 1.0f))
    send (ev 700L 2L (startAt 2L 0.8f 3.0f))
    let first = pullFrames source sizes 1500 [||]
    send (ev 100L 3L (SetPlace(InstanceId 1L, place 0.9f 2.0f)))
    send (ev 2000L 4L (RampPlace(InstanceId 2L, place 0.2f 5.0f, 1000L<sample>)))
    send (ev 100000L 5L (ReleaseInstance(InstanceId 1L)))
    let all = pullFrames source sizes 4000 first |> Array.truncate 4000

    let entries = ResizeArray()
    eventually "four events journalled" (fun () ->
        entries.AddRange (Player.takeJournal player).Entries
        entries.Count >= 4)

    let _, remainder = stopped player
    let journal = { Entries = List.ofSeq entries @ remainder.Entries }
    same 4 (List.length journal.Entries)

    let events = Journal.replay journal |> Pending.toList
    let replay = play lent engine (deliveredFirst events [ 4000 ])
    same 4000 all.Length
    sameSamples replay.Heard all
