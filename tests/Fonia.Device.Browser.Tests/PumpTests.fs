module Fonia.Device.Browser.Tests.PumpTests

open Xunit
open Fonia.Device.Browser
open Fonia.Device.Browser.Tests.FakePage
open Fonia.Device.Browser.Tests.ProtocolTests

/// <summary>
/// A stream of numbered frames: each sample is its own number plus the channel as a fraction, so that no two samples are alike.
/// </summary>
/// <param name="channels">The channels of a frame.</param>
/// <returns>A fill function in the shape the pump asks for, and a function that says how many frames it has made.</returns>
let numbered channels =
    let counter = ref 0
    let fill =
      fun block frames ->
        for frame in 0 .. frames - 1 do
            for channel in 0 .. channels - 1 do
                Array.set block (frame * channels + channel) (float32 (counter.Value + frame) + float32 channel / 8.0f)

        counter.Value <- counter.Value + frames
        frames

    fill, (fun () -> counter.Value)

/// <summary>
/// The numbered samples of the first frames.
/// </summary>
/// <param name="channels">The channels of a frame.</param>
/// <param name="frames">The frames.</param>
/// <returns>The samples.</returns>
let expectedNumbers channels frames =
    [ for frame in 0 .. frames - 1 do
        for channel in 0 .. channels - 1 -> float32 frame + float32 channel / 8.0f ]

/// <summary>
/// Pumps a numbered stream through a ring and a worklet model, draining quanta of the given sizes between turns, and gives what the worklet put out.
/// </summary>
/// <param name="delivery">The delivery.</param>
/// <param name="frames">The ring's frames.</param>
/// <param name="channels">The channels.</param>
/// <param name="chunk">The block's frames.</param>
/// <param name="quanta">The quanta, repeated in turn.</param>
/// <param name="turns">The number of pump turns.</param>
/// <returns>All the samples the worklet put out, the worklet and the frames written.</returns>
let played delivery frames channels chunk quanta turns =
    let ring = shapeOf frames channels
    let model = worklet ring
    let sink = sinkOver delivery model ignore
    let fill, made = numbered channels
    let block = Array.zeroCreate (chunk * channels)
    let write = ref 0
    let out = ref []

    for turn in 0 .. turns - 1 do
        let struct (next, _) = Pump.tick fill block ring sink write.Value
        write.Value <- next
        let quantum = List.item (turn % List.length quanta) quanta
        out.Value <- out.Value @ List.ofArray (drainReal 3 model quantum)

    out.Value, model, made ()

/// <summary>
/// The worklet puts out every numbered frame once and in order, whatever the ring, the block, the quantum and the delivery.
/// </summary>
[<Fact>]
let ``the worklet puts out every numbered frame once and in order, whatever the ring, the block, the quantum and the delivery`` () =
    for delivery in [ SharedRing; Messages ] do
        for frames in [ 1; 5; 127; 128; 129; 1000; 4097 ] do
            for channels in [ 1; 2 ] do
                for quanta in [ [ 128 ]; [ 1 ]; [ 127 ]; [ 129 ]; [ 128; 1; 300; 129 ] ] do
                    let heard, _, written = played delivery frames channels 300 quanta 300
                    same (expectedNumbers channels (List.length heard / channels)) heard
                    same true (List.length heard > 0 && written >= List.length heard / channels)

/// <summary>
/// A quantum the ring cannot fill is silence after the frames it held and is counted once.
/// </summary>
[<Fact>]
let ``a quantum the ring cannot fill is silence after the frames it held and is counted once`` () =
    let ring = shapeOf 1000 1
    let model = worklet ring
    let sink = sinkOver SharedRing model ignore
    let fill, _ = numbered 1
    let block = Array.zeroCreate 100
    let struct (next, given) = Pump.tick fill block ring sink 0
    same 100 given
    same 100 next
    let first = drain 1 model 128
    same (expectedNumbers 1 100 @ List.replicate 28 0.0f) (List.ofArray first)
    same 1 model.Starved.Value
    let second = drain 1 model 128
    same (List.replicate 128 0.0f) (List.ofArray second)
    same 2 model.Starved.Value

/// <summary>
/// A full ring gets nothing written and nothing published.
/// </summary>
[<Fact>]
let ``a full ring gets nothing written and nothing published`` () =
    let ring = shapeOf 4 1
    let model = worklet ring
    let published = ref []
    let sink = { sinkOver SharedRing model ignore with Publish = fun next -> published.Value <- next :: published.Value }
    let fill, _ = numbered 1
    let block = Array.zeroCreate 10
    let struct (next, given) = Pump.tick fill block ring sink 4
    same (4, 0) (next, given)
    same [] published.Value

/// <summary>
/// A source that gives fewer frames than asked writes only those and a source that claims more is held to the room.
/// </summary>
[<Fact>]
let ``a source that gives fewer frames than asked writes only those and a source that claims more is held to the room`` () =
    let ring = shapeOf 50 1
    let model = worklet ring
    let sink = sinkOver SharedRing model ignore
    let block = Array.zeroCreate 20
    let struct (next, given) = Pump.tick (fun _ _ -> 7) block ring sink 0
    same (7, 7) (next, given)
    let struct (next, given) = Pump.tick (fun _ asked -> asked + 1000) block ring sink next
    same (27, 20) (next, given)
    let struct (next, given) = Pump.tick (fun _ _ -> -5) block ring sink next
    same (27, 0) (next, given)

/// <summary>
/// A messages delivery whose read index is old only makes the room look smaller.
/// </summary>
[<Fact>]
let ``a messages delivery whose read index is old only makes the room look smaller`` () =
    let heard, model, _ = played Messages 200 1 64 [ 128 ] 400
    same (expectedNumbers 1 (List.length heard)) heard
    same true (Protocol.fill (shapeOf 200 1) model.Read.Value model.Reported.Value <= 200)
