module Fonia.Device.Tests.PlacedPlayerTests

open System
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
/// A stored placed score as an engine with every event entered, and its length.
/// </summary>
/// <param name="name">The name of the score.</param>
/// <returns>The engine and the length in samples.</returns>
let private placedEngine name =
    let script = read keyOfLabel name
    Engine.enter (delivered script) (engineForScript script), totalOf script

/// <summary>
/// The sizes of the blocks a device asks for, taken in turn until the frames are asked.
/// </summary>
/// <param name="sizes">The sizes.</param>
/// <param name="frames">The frames to ask for.</param>
/// <returns>The sizes in order.</returns>
let private blocksOf sizes frames =
    let rec go asked blocks index =
        match asked >= frames with
        | true -> List.rev blocks
        | false ->
            let size = List.item (index % List.length sizes) sizes
            go (asked + size) (size :: blocks) (index + 1)

    go 0 [] 0

/// <summary>
/// Plays a stored placed score through the real render thread, the block queue, the loudspeaker stage and a simulated device on its own thread, and gives what the device heard with the number of underruns.
/// </summary>
/// <param name="name">The score.</param>
/// <param name="layout">The layout, whose channels the device is granted.</param>
/// <param name="queueBlocks">The blocks of the queue.</param>
/// <param name="largest">The largest block of a turn.</param>
/// <param name="sizes">The sizes of the blocks the device asks for, in frames.</param>
/// <param name="frames">The frames to ask for.</param>
/// <returns>The refusals, the samples heard, the engine and its length.</returns>
let private played name layout queueBlocks largest sizes frames =
    let engine, total = placedEngine name
    let channels = Layout.channelCount layout
    let simulation = deviceOfChannels channels (blocksOf sizes (min total frames))

    let settings =
        { PlacedLayout = layout
          QueueBlocks = queueBlocks
          PlacedLargest = largest
          TurnBlocks = 8
          PlacedAdmissible = 16
          PlacedModel = inverseModel ()
          PlacedHead = handHead ()
          PlacedListener = stillSettings () }

    match Player.startPlaced settings engine (deviceWrapping simulation.Device (patientSource channels)) with
    | Error fault -> failwith $"the placed player was refused: %A{fault}"
    | Ok player ->
        match Player.stop player with
        | Error fault -> failwith $"the placed player could not stop: %A{fault}"
        | Ok _ ->
            Player.refusals player, receivedChannels channels (simulation.Heard()), engine, total

/// <summary>
/// Over the stored placed scores, the five layouts and device blocks of one frame, an odd number and more than a turn, what the simulated device heard, through the thread, the queue and the stage, equals bit for bit the offline composition of the engine's published blocks (or of its bed) through the loudspeaker renderer.
/// </summary>
/// <param name="name">The score.</param>
/// <param name="queueBlocks">The blocks of the queue.</param>
/// <param name="largest">The largest block of a turn.</param>
/// <param name="sizes">The sizes of the blocks the device asks for.</param>
[<Theory>]
[<InlineData("placed-chord", 4, 512, "1")>]
[<InlineData("placed-chord", 2, 100, "7;13;1;999")>]
[<InlineData("placed-glide", 8, 64, "3000")>]
[<InlineData("placed-steals", 1, 1000, "480;5")>]
[<InlineData("placed-onechannel", 3, 256, "1;64;4097")>]
let ``what the device heard through the queue equals the offline composition on every layout`` name queueBlocks largest (sizes: string) =
    for layoutName, layout in fiveLayouts () do
        let gave, heard, engine, total = played name layout queueBlocks largest (sizes.Split ';' |> List.ofArray |> List.map int) 6000
        same 0 gave
        Assert.True(heard.Length > 0, $"the device heard nothing on {layoutName}")
        let offline = offlineSpeakers engine (max total (heard.Length / Layout.channelCount layout)) (arrangementIn layout) (stillListener 4000000L)
        Assert.True(heard.Length <= offline.Length, $"{layoutName}: the device heard {heard.Length} samples, the offline composition holds {offline.Length} (score {name}, {total} frames, device blocks {sizes})")
        let differing = Seq.tryFindIndex (fun index -> BitConverter.SingleToUInt32Bits heard[index] <> BitConverter.SingleToUInt32Bits offline[index]) (seq { 0 .. heard.Length - 1 })
        Assert.True(differing.IsNone, $"{layoutName}: first difference at {differing} of {heard.Length}")

/// <summary>
/// Over the stored placed scores and device blocks of one frame, an odd number and more than a turn, what the simulated device heard on headphones, through the thread, the queue and the head stage, equals bit for bit the offline composition of the engine's published blocks (or of its bed) through the head renderer, and it is not silence.
/// </summary>
/// <param name="name">The score.</param>
/// <param name="queueBlocks">The blocks of the queue.</param>
/// <param name="largest">The largest block of a turn.</param>
/// <param name="sizes">The sizes of the blocks the device asks for.</param>
[<Theory>]
[<InlineData("placed-chord", 4, 512, "1")>]
[<InlineData("placed-chord", 2, 100, "7;13;1;999")>]
[<InlineData("placed-glide", 8, 64, "3000")>]
[<InlineData("placed-steals", 1, 1000, "480;5")>]
[<InlineData("placed-onechannel", 3, 256, "1;64;4097")>]
let ``what the device heard on headphones through the queue equals the offline head composition`` name queueBlocks largest (sizes: string) =
    let gave, heard, engine, total = played name Headphones queueBlocks largest (sizes.Split ';' |> List.ofArray |> List.map int) 6000
    same 0 gave
    Assert.True(Array.exists (fun sample -> sample <> 0.0f) heard, "the device heard only silence")
    let offline = offlineHeadphones engine (max total (heard.Length / 2)) (handHead ()) (stillListener 4000000L)
    Assert.True(heard.Length > 0, "the device heard nothing")
    Assert.True(heard.Length <= offline.Length, $"the device heard {heard.Length} samples, the offline composition holds {offline.Length} (score {name}, {total} frames, device blocks {sizes})")
    let differing = Seq.tryFindIndex (fun index -> BitConverter.SingleToUInt32Bits heard[index] <> BitConverter.SingleToUInt32Bits offline[index]) (seq { 0 .. heard.Length - 1 })
    Assert.True(differing.IsNone, $"first difference at {differing} of {heard.Length}")

/// <summary>
/// The head a player states as its standard is the head made by hand from the stated numbers: 0.0875 metres, 343 metres a second, a far ear at one half, a slew of one thirty-second.
/// </summary>
[<Fact>]
let ``the standard head is the stated one`` () =
    match Player.standardHead 48000.0 (inverseModel ()) with
    | Error fault -> failwith $"refused: %A{fault}"
    | Ok made -> Assert.True((made = handHead ()), "the standard head differs from the one made by hand")

/// <summary>
/// A head outside the range of the model is refused with a typed fault, not made.
/// </summary>
[<Fact>]
let ``a rate outside the head model's range is refused`` () =
    match Player.standardHead 1000.0 (inverseModel ()) with
    | Error(HeadOutsideRange _) -> ()
    | other -> failwith $"expected the head refused: %A{other}"
