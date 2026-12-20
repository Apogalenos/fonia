module Fonia.Device.Browser.Tests.ProtocolTests

open Xunit
open Fonia.Device.Browser
open Fonia.Device.Browser.Tests.FakePage

/// <summary>
/// A ring shape that the test knows to be allowed.
/// </summary>
/// <param name="frames">The frames.</param>
/// <param name="channels">The channels.</param>
/// <returns>The shape.</returns>
let shapeOf frames channels =
    match Protocol.shape frames channels with
    | Ok made -> made
    | Error fault -> failwith $"the shape of the test was refused: %A{fault}"

/// <summary>
/// A shape of no frames, no channels or too many is refused with its reason.
/// </summary>
[<Fact>]
let ``a shape of no frames, no channels or too many is refused with its reason`` () =
    same (Error(FramesNotPositive 0)) (Protocol.shape 0 1)
    same (Error(FramesNotPositive -3)) (Protocol.shape -3 2)
    same (Error(ChannelsNotPositive 0)) (Protocol.shape 10 0)
    same (Error(TooLarge(Protocol.longestFrames + 1, 1))) (Protocol.shape (Protocol.longestFrames + 1) 1)
    same (Error(TooLarge(1 <<< 24, 16))) (Protocol.shape (1 <<< 24) 16)
    same (Ok { Frames = 1; Channels = 1 }) (Protocol.shape 1 1)

/// <summary>
/// The header's slots are the ones the script reads.
/// </summary>
[<Fact>]
let ``the header's slots are the ones the script reads`` () =
    same [ 0; 1; 2; 3; 4; 5 ] [ Protocol.versionSlot; Protocol.writeSlot; Protocol.readSlot; Protocol.underrunSlot; Protocol.framesSlot; Protocol.channelsSlot ]
    same 32 Protocol.headerBytes
    same 1 Protocol.version

/// <summary>
/// Fill, free, advance and slot are worked by hand on a ring of five frames.
/// </summary>
[<Fact>]
let ``fill, free, advance and slot are worked by hand on a ring of five frames`` () =
    let ring = shapeOf 5 1
    same 0 (Protocol.fill ring 0 0)
    same 5 (Protocol.fill ring 5 0)
    same 3 (Protocol.fill ring 2 9)
    same 2 (Protocol.fill ring 9 7)
    same 5 (Protocol.free ring 0 0)
    same 0 (Protocol.free ring 5 0)
    same 0 (Protocol.advance ring 9 1)
    same 9 (Protocol.advance ring 7 2)
    same 3 (Protocol.advance ring 8 5)
    same 4 (Protocol.slot ring 4)
    same 0 (Protocol.slot ring 5)
    same 4 (Protocol.slot ring 9)
    same 2 (Protocol.firstPart ring 3 4)
    same 3 (Protocol.firstPart ring 7 3)
    same 0 (Protocol.firstPart ring 4 0)

/// <summary>
/// A ring of any length keeps the order of numbered frames under writes and reads of any size against a queue.
/// </summary>
[<Fact>]
let ``a ring of any length keeps the order of numbered frames under writes and reads of any size against a queue`` () =
    for frames in [ 1; 2; 3; 5; 127; 128; 129; 1000; 4097 ] do
        let ring = shapeOf frames 1
        let random = System.Random(frames)
        let queue = System.Collections.Generic.Queue<int>()
        let storage = Array.zeroCreate<int> frames
        let write = ref 0
        let read = ref 0
        let next = ref 0

        for _ in 1..3000 do
            match random.Next 2 with
            | 0 ->
                let count = min (random.Next(0, frames + 1)) (Protocol.free ring write.Value read.Value)
                let first = Protocol.firstPart ring write.Value count

                for offset in 0 .. count - 1 do
                    let place =
                        match offset < first with
                        | true -> Protocol.slot ring write.Value + offset
                        | false -> offset - first

                    storage[place] <- next.Value
                    queue.Enqueue next.Value
                    next.Value <- next.Value + 1

                write.Value <- Protocol.advance ring write.Value count
            | _ ->
                let count = min (random.Next(0, frames + 1)) (Protocol.fill ring write.Value read.Value)
                let got = [ for offset in 0 .. count - 1 -> storage[Protocol.slot ring (Protocol.advance ring read.Value offset)] ]
                let expected = [ for _ in 1..count -> queue.Dequeue() ]
                same expected got
                read.Value <- Protocol.advance ring read.Value count

            same queue.Count (Protocol.fill ring write.Value read.Value)
